//===--- SemaContract.cpp - Semantic Analysis for Contracts ---------------===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//
//
//  This file implements semantic analysis for contracts.
//
//===----------------------------------------------------------------------===//

#include "TreeTransform.h"
#include "TypeLocBuilder.h"
#include "clang/AST/ASTConcept.h"
#include "clang/AST/ASTContext.h"
#include "clang/AST/ASTDiagnostic.h"
#include "clang/AST/ASTLambda.h"
#include "clang/AST/CharUnits.h"
#include "clang/AST/EvaluatedExprVisitor.h"
#include "clang/AST/ExprCXX.h"
#include "clang/AST/ExprConcepts.h"
#include "clang/AST/IgnoreExpr.h"
#include "clang/AST/Mangle.h"
#include "clang/AST/RecursiveASTVisitor.h"
#include "clang/AST/StmtCXX.h"
#include "clang/AST/TypeLoc.h"
#include "clang/Basic/ContractOptions.h"
#include "clang/Basic/Module.h"
#include "clang/Lex/Preprocessor.h"
#include "clang/Sema/EnterExpressionEvaluationContext.h"
#include "clang/Sema/Initialization.h"
#include "clang/Sema/Lookup.h"
#include "clang/Sema/Overload.h"
#include "clang/Sema/Ownership.h"
#include "clang/Sema/Scope.h"
#include "clang/Sema/ScopeInfo.h"
#include "clang/Sema/SemaInternal.h"
#include "clang/Sema/SemaProxy.h"
#include "clang/Sema/Template.h"
#include "llvm/ADT/ArrayRef.h"
#include "llvm/ADT/DenseMap.h"
#include "llvm/ADT/DenseSet.h"
#include "llvm/ADT/STLExtras.h"
#include "clang/AST/ODRHash.h"
#include "llvm/ADT/ScopeExit.h"
#include "llvm/ADT/SmallVector.h"
#include "llvm/Support/SaveAndRestore.h"

using namespace clang;
using namespace sema;
using llvm::DenseMap;
using llvm::DenseSet;

class clang::SemaContractHelper {
public:
  static SmallVector<const Attr *>
  buildAttributesWithDummyNode(Sema &S, ParsedAttributes &Attrs,
                               ContractKind CK, SourceLocation Loc,
                               Expr *Cond) {
    if (Attrs.empty())
      return {};
    // The attributes are checked against a stand-in for the assertion, since
    // the real one is built with them.  The stand-in is a whole statement
    // holding the predicate, so an attribute that looks inside the statement
    // -- [[clang::nomerge]] looks for calls -- sees what the assertion will
    // hold.  An on-stack shell with no storage for its children was walked
    // past its end there.
    Expr *StandIn = Cond ? Cond : S.BuildInvalidContractCondition(Loc, Loc);
    ContractStmt *Dummy = ContractStmt::Create(S.Context, CK, Loc, StandIn);
    // [dcl.attr.likelihood]: the likelihood attributes apply to labels and
    // statements, and this attribute-specifier-seq appertains to the
    // contract assertion, not to a statement (one written before
    // contract_assert does, and does not come here).  So they are ignored
    // with a warning, as an attribute
    // that cannot apply is elsewhere.
    SmallVector<ParsedAttr *, 1> Likelihood;
    for (ParsedAttr &A : Attrs)
      if (A.getKind() == ParsedAttr::AT_Likely ||
          A.getKind() == ParsedAttr::AT_Unlikely)
        Likelihood.push_back(&A);
    for (ParsedAttr *A : Likelihood) {
      S.Diag(A->getLoc(), diag::warn_attribute_ignored) << *A;
      Attrs.remove(A);
    }
    SmallVector<const Attr *> Result;
    S.ProcessStmtAttributes(Dummy, Attrs, Result);
    return Result;
  }
};

ExprResult Sema::ActOnContractAssertCondition(Expr *Cond) {
  assert(currentEvaluationContext().isContractAssertionContext() &&
         "Wrong context for statement");

  // A type-dependent predicate is finished as a full-expression all the same:
  // that is where a generic lambda commits the potential captures the
  // predicate names, and without it they wait for the next full-expression in
  // the body, if there is one, and are otherwise never made -- so an entity
  // the lambda's contract assertions alone name went uncaptured and was
  // reported at instantiation as a reference to a local of the enclosing
  // function, not as a capture for contract assertions only.
  if (Cond->isTypeDependent())
    return ActOnFinishFullExpr(Cond, Cond->getExprLoc(),
                               /*DiscardedValue=*/false);

  ConditionResult Res =
      ActOnCondition(getCurScope(), Cond->getExprLoc(), Cond,
                     Sema::ConditionKind::Boolean, /*MissingOK=*/false);
  if (Res.isInvalid())
    return ExprError();
  Cond = Res.get().second;
  assert(Cond && "a usable condition has an expression");
  return Cond;
}

/// The library's std::contracts::contract_violation, or a null QualType when
/// <contracts> is not in scope.
static QualType getStdContractsTagType(Sema &S, StringRef Name,
                                       SourceLocation Loc) {
  NamespaceDecl *Std = S.getStdNamespace();
  if (!Std) {
    LookupResult SR(S, &S.Context.Idents.get("std"), Loc,
                    Sema::LookupNamespaceName);
    bool Found = S.LookupQualifiedName(SR, S.Context.getTranslationUnitDecl());
    SR.suppressDiagnostics();
    if (!Found)
      return QualType();
    Std = SR.getAsSingle<NamespaceDecl>();
    if (!Std)
      return QualType();
  }

  LookupResult NR(S, &S.Context.Idents.get("contracts"), Loc,
                  Sema::LookupNamespaceName);
  bool FoundContracts = S.LookupQualifiedName(NR, Std);
  NR.suppressDiagnostics();
  if (!FoundContracts)
    return QualType();
  auto *Contracts = NR.getAsSingle<NamespaceDecl>();
  if (!Contracts)
    return QualType();

  LookupResult CR(S, &S.Context.Idents.get(Name), Loc, Sema::LookupTagName);
  bool FoundTag = S.LookupQualifiedName(CR, Contracts);
  CR.suppressDiagnostics();
  if (!FoundTag)
    return QualType();
  auto *TD = CR.getAsSingle<TagDecl>();
  if (!TD)
    return QualType();
  return S.Context.getCanonicalTagType(TD);
}

static QualType getContractViolationType(Sema &S, SourceLocation Loc) {
  QualType T = getStdContractsTagType(S, "contract_violation", Loc);
  return !T.isNull() && T->getAsCXXRecordDecl() ? T : QualType();
}

std::optional<ExprResult> Sema::BuildImplicitMemberExprInContract(
    const CXXScopeSpec &SS, SourceLocation TemplateKWLoc, LookupResult &R,
    const TemplateArgumentListInfo *TemplateArgs) {
  // [over.call.func]/3.1 and [expr.prim.id.general]: an unqualified reference
  // to a non-static member -- which forms an implied 'this' access here -- is
  // ill-formed in a constructor precondition or a destructor postcondition,
  // because no object is within its lifetime at that point.  Only a
  // potentially evaluated reference is: the paragraph's own example has
  // `C() pre(sizeof(b) > 0);  // OK, b is not potentially evaluated`.
  if (isUnevaluatedContext())
    return std::nullopt;
  const DeclContext *FnDC = getFunctionLevelDeclContext();
  // Where the reference is, as the diagnostic's %select: a constructor's
  // precondition (0), a destructor's postcondition (1); -1 where the rule
  // does not apply. Match the contract scope belonging to FnDC itself rather
  // than the innermost contract scope (which may belong to a lambda inside the
  // constructor/destructor body or nested inside the ctor precondition).
  unsigned DiagID = diag::err_contract_member_access_without_object;
  int Where = -1;
  if (isa_and_nonnull<CXXConstructorDecl>(FnDC) ||
      isa_and_nonnull<CXXDestructorDecl>(FnDC)) {
    for (const ContractScopeRecord &CSR : llvm::reverse(ContractScopeStack)) {
      if (CSR.ContextAtPush && CSR.ContextAtPush->Equals(FnDC)) {
        if (CSR.Kind == ContractKind::Pre && isa<CXXConstructorDecl>(FnDC))
          Where = 0;
        else if (CSR.Kind == ContractKind::Post && isa<CXXDestructorDecl>(FnDC))
          Where = 1;
        break;
      }
    }
  }
  if (Where < 0)
    return std::nullopt;
  // A call is ill-formed only if overload resolution selects a
  // non-static member function ([over.call.func]/3).  For an overload set
  // that also has a static member, build the reference as in a static
  // member function, where resolution diagnoses a non-static selection.
  bool HasStatic = llvm::any_of(R, [](const NamedDecl *D) {
    const auto *MD = dyn_cast<CXXMethodDecl>(D->getUnderlyingDecl());
    if (const auto *FTD =
            dyn_cast<FunctionTemplateDecl>(D->getUnderlyingDecl()))
      MD = dyn_cast<CXXMethodDecl>(FTD->getTemplatedDecl());
    return MD && MD->isStatic();
  });
  if (HasStatic) {
    if (TemplateArgs || TemplateKWLoc.isValid())
      return BuildTemplateIdExpr(SS, TemplateKWLoc, R,
                                 /*RequiresADL=*/false, TemplateArgs);
    return BuildDeclarationNameExpr(SS, R, /*NeedsADL=*/false,
                                    /*AcceptInvalidDecl=*/false);
  }
  Diag(R.getNameLoc(), DiagID) << R.getLookupName() << Where;
  // Recover a data member as an erroneous expression of its type, so the
  // expression around it keeps its type: a lambda in the predicate that
  // returns it then deduces the right return type, instead of void and a
  // second error where the predicate is converted to bool.
  if (const auto *FD = R.getAsSingle<FieldDecl>())
    return CreateRecoveryExpr(R.getNameLoc(), R.getNameLoc(), {},
                              FD->getType().getNonReferenceType());
  return ExprResult(ExprError());
}

bool Sema::isReplaceableContractViolationHandler(const FunctionDecl *FD) {
  if (!getLangOpts().Contracts || !getLangOpts().CPlusPlus)
    return false;
  if (!FD->getDeclName().isIdentifier() ||
      FD->getName() != "handle_contract_violation")
    return false;
  if (FD->isFunctionTemplateSpecialization())
    return false;
  if (!FD->getDeclContext()->getRedeclContext()->isTranslationUnit())
    return false;
  // [dcl.fct.def.replace] constrains a declaration of the replaceable
  // function, whose parameter-type-list is exactly
  // (const std::contracts::contract_violation&).  A function of that name
  // with any other parameter list is an overload, a different function, and
  // the name is not reserved.
  if (FD->getNumParams() != 1 || FD->isVariadic())
    return false;
  QualType ParmTy = FD->getParamDecl(0)->getType();
  if (!ParmTy->isLValueReferenceType())
    return false;
  // Exactly const: a const volatile reference is another parameter type.
  QualType RefTy = ParmTy->getPointeeType();
  if (RefTy.getQualifiers() != Qualifiers::fromCVRMask(Qualifiers::Const))
    return false;
  QualType ViolationTy = getContractViolationType(*this, FD->getLocation());
  return !ViolationTy.isNull() &&
         Context.hasSameUnqualifiedType(RefTy, ViolationTy);
}

void Sema::CheckContractViolationHandler(FunctionDecl *FD) {
  if (!isReplaceableContractViolationHandler(FD))
    return;

  SourceLocation Loc = FD->getLocation();

  // constexpr and consteval make a function implicitly inline
  // ([dcl.constexpr]), which a replacement function must not be.
  if (FD->isInlineSpecified() || FD->isConstexpr())
    Diag(Loc, diag::err_contract_violation_handler_invalid) << 0;

  if (FD->isExternC())
    Diag(Loc, diag::err_contract_violation_handler_invalid) << 1;

  if (FD->getOwningModule() && FD->getOwningModule()->isNamedModule())
    Diag(Loc, diag::err_contract_violation_handler_invalid) << 2;

  // Its exception specification is free: noexcept and noexcept(false) are
  // both a replacement.
  QualType RetTy = FD->getReturnType();
  if (!RetTy->isVoidType())
    Diag(Loc, diag::err_contract_violation_handler_invalid) << 3;
}

StmtResult Sema::BuildContractStmt(ContractKind CK, SourceLocation KeywordLoc,
                                   Expr *Cond, const ContractStmtParts &Parts) {
  StmtResult Res = ContractStmt::Create(Context, CK, KeywordLoc, Cond, Parts);

  if (Parts.IsTerminating)
    if (auto *CS = Res.getAs<ContractStmt>())
      CS->setTerminating();

  if (auto *CS = Res.getAs<ContractStmt>()) {
    // Whether the predicate can throw decides whether CodeGen guards it for an
    // evaluation_exception violation.  Only Sema can answer that completely
    // (callees' exception specifications, constructors, destructors of
    // temporaries and of deleted objects, default arguments and member
    // initializers, ...), so the answer is computed here and kept on the
    // contract.  A dependent predicate keeps the conservative default; its
    // instantiation comes back through here.
    if (getLangOpts().CXXExceptions && Cond &&
        !Cond->isInstantiationDependent())
      CS->setPredicateCanThrow(canThrow(Cond) != CT_Cannot);

  }

  return Res;
}

StmtResult Sema::ActOnContractAssert(ContractKind CK, SourceLocation KeywordLoc,
                                     Expr *Cond, ContractResultBindingDecl *RND,
                                     ParsedAttributes &ContractAttrs,
                                     ContractStmtParts Parts) {

  // A contract condition is a full-expression and, like any other, must not
  // contain an unexpanded parameter pack.  Diagnose this here on the primary
  // parse; this path is not taken during template instantiation (which goes
  // through TreeTransform::RebuildContractStmt -> BuildContractStmt), where the
  // pack has already been expanded.  Without this an unexpanded pack such as
  // `pre(args[0])` slips through to instantiation and trips an assertion in
  // DiagnoseUnexpandedParameterPack.  Pack expansions and pack indexing leave
  // no unexpanded pack behind, so they are unaffected.
  if (Cond && DiagnoseUnexpandedParameterPack(Cond))
    return StmtError();

  Parts.ResultName = nullptr;
  if (RND) {
    StmtResult NewDeclStmt = ActOnDeclStmt(
        ConvertDeclToDeclGroup(RND), RND->getLocation(), RND->getLocation());

    if (NewDeclStmt.isInvalid())
      return StmtError();
    Parts.ResultName = NewDeclStmt.getAs<DeclStmt>();
  }

  auto BuiltAttrs = SemaContractHelper::buildAttributesWithDummyNode(
      *this, ContractAttrs, CK, KeywordLoc, Cond);
  Parts.Attrs = BuiltAttrs;

  StmtResult Res = BuildContractStmt(CK, KeywordLoc, Cond, Parts);

  if (Res.isInvalid())
    return StmtError();

  if (RND && RND->getType()->isUndeducedType()) {
    return Res;
  }

  // Deliberately NOT ActOnFinishFullStmt: a contract assertion is not an
  // expression-statement, and the generic full-statement finalization would
  // rewrite it into something that is no longer a ContractStmt.  Whenever
  // Cleanup is still dirty, MaybeCreateStmtWithCleanups wraps its argument in
  // CompoundStmt -> StmtExpr -> ExprWithCleanups; every caller then files the
  // result away with ActionResult::getAs<ContractStmt>(), which is a
  // static_cast, so the wrapper lands in the ContractSpecifierDecl as a bogus
  // ContractStmt and the next walk of the contract list reads garbage.
  //
  // The predicate's own cleanups are already an ExprWithCleanups on the
  // condition: ActOnContractAssertCondition finishes it as a full-expression,
  // type-dependent or not.  Anything else left pending must still be
  // discharged rather than merely skipped: the contract's expression
  // evaluation context is potentially-evaluated, so
  // PopExpressionEvaluationContext MERGES its cleanup state into the parent
  // instead of restoring it, and the flag would escape all the way out to
  // ActOnFinishFunctionBody's "Unaccounted cleanups in function" assertion.
  // Discarding them is right, and is the only thing ActOnFinishFullStmt would
  // usefully do here.
  CleanupVarDeclMarking();
  DiscardCleanupsInEvaluationContext();
  return Res;
}

bool Sema::CheckTerminatingSpecifier(SourceLocation Loc, bool IsName,
                                     bool Global,
                                     ArrayRef<IdentifierLoc> Names,
                                     Scope *S) {
  // The library declaration is whatever qualified lookup finds -- under
  // -fcontracts-p4451 alone libc++ declares it in an inline namespace -- and
  // lookup finds only what is visible: declared earlier, or exported from an
  // imported unit.
  auto LookupIn = [&](DeclContext *DC, StringRef Name,
                      LookupNameKind Kind) -> NamedDecl * {
    LookupResult R(*this, &Context.Idents.get(Name), Loc, Kind);
    bool Found = LookupQualifiedName(R, DC);
    R.suppressDiagnostics();
    if (!Found || !R.isSingleResult())
      return nullptr;
    return R.getFoundDecl()->getUnderlyingDecl();
  };
  DeclContext *Std = getStdNamespace();
  if (!Std)
    Std = dyn_cast_if_present<NamespaceDecl>(LookupIn(
        Context.getTranslationUnitDecl(), "std", LookupNamespaceName));
  VarDecl *Entity = nullptr;
  if (Std)
    if (auto *Contracts = dyn_cast_if_present<NamespaceDecl>(
            LookupIn(Std, "contracts", LookupNamespaceName)))
      if (auto *Controls = dyn_cast_if_present<NamespaceDecl>(
              LookupIn(Contracts, "controls", LookupNamespaceName)))
        Entity = dyn_cast_if_present<VarDecl>(
            LookupIn(Controls, "enforced", LookupOrdinaryName));

  // One diagnostic per specifier: why it does not name the label, a note per
  // declaration lookup found instead, and where the label comes from when it
  // is not visible at all.
  enum { NotAName, FindsNothing, FindsOther, FindsAmbiguous, IsDependent };
  auto Fail = [&](unsigned Why, const LookupResult *R = nullptr) {
    Diag(Loc, diag::err_contract_terminating_specifier) << Why;
    if (R)
      for (NamedDecl *D : *R)
        Diag(D->getLocation(), diag::note_entity_declared_at) << D;
    if (!Entity)
      Diag(Loc, diag::note_contract_terminating_declared_by);
    return false;
  };
  if (!IsName || Names.empty())
    return Fail(NotAName);

  // The nested-name-specifier: each name is looked up as one, from the
  // specifier's scope first (unqualified) and then in the namespace before
  // it.  Only a namespace (or a namespace alias) can lead to a variable at
  // namespace scope; a dependent type makes the id-expression dependent, and
  // any other type names something that is not the label.
  DeclContext *DC = Global ? Context.getTranslationUnitDecl() : nullptr;
  for (const IdentifierLoc &Q : Names.drop_back()) {
    LookupResult R(*this, Q.getIdentifierInfo(), Q.getLoc(),
                   LookupNestedNameSpecifierName);
    if (DC)
      LookupQualifiedName(R, DC);
    else
      LookupName(R, S);
    R.suppressDiagnostics();
    if (R.isAmbiguous())
      return Fail(FindsAmbiguous, &R);
    if (R.empty())
      return Fail(FindsNothing);
    NamedDecl *D = R.getRepresentativeDecl()->getUnderlyingDecl();
    if (auto *Alias = dyn_cast<NamespaceAliasDecl>(D))
      D = Alias->getNamespace();
    if (auto *NS = dyn_cast<NamespaceDecl>(D)) {
      DC = NS;
      continue;
    }
    if (auto *TD = dyn_cast<TypeDecl>(D))
      if (Context.getCanonicalTypeDeclType(TD)->isDependentType())
        return Fail(IsDependent, &R);
    return Fail(FindsOther, &R);
  }

  // The name itself: ordinary lookup, unqualified from the specifier (for a
  // function's contract its parameters are in scope, and a member function's
  // is parsed in complete-class context, so a member declared later is
  // found) or qualified in the namespace.
  const IdentifierLoc &Last = Names.back();
  LookupResult R(*this, Last.getIdentifierInfo(), Last.getLoc(),
                 LookupOrdinaryName);
  if (DC)
    LookupQualifiedName(R, DC);
  else
    LookupName(R, S);
  R.suppressDiagnostics();
  if (R.isAmbiguous())
    return Fail(FindsAmbiguous, &R);
  if (R.empty())
    return Fail(FindsNothing);
  if (Entity && llvm::all_of(R, [&](NamedDecl *D) {
        return D->getUnderlyingDecl()->getCanonicalDecl() ==
               Entity->getCanonicalDecl();
      }))
    return true;
  // A template parameter makes the id-expression dependent.
  if (llvm::any_of(R, [](NamedDecl *D) {
        return isa<NonTypeTemplateParmDecl, TemplateTypeParmDecl,
                   TemplateTemplateParmDecl>(D->getUnderlyingDecl());
      }))
    return Fail(IsDependent, &R);
  return Fail(FindsOther, &R);
}

/// Whether \p PVD is a parameter of the function whose contract is being
/// parsed in the contract scope \p S: one declared between \p S and the
/// nearest function boundary.  That boundary is a function prototype scope
/// (a declarator's parameters, also when they are re-entered to late-parse
/// its contracts) or, for a lambda, its body scope, which holds the lambda's
/// parameters and init-captures.
static bool isOwnParameterScope(Scope *S, const ParmVarDecl *PVD) {
  for (Scope *Sc = S ? S->getParent() : nullptr; Sc; Sc = Sc->getParent()) {
    if (Sc->isDeclScope(PVD))
      return true;
    if (Sc->isFunctionPrototypeScope() || (Sc->getFlags() & Scope::BlockScope))
      return false;
  }
  return false;
}

/// ActOnResultNameDeclarator - Called from Parser::ParseFunctionDeclarator()
/// to introduce parameters into function prototype scope.
ContractResultBindingDecl *
Sema::ActOnResultNameDeclarator(ContractKind CK, Scope *S, QualType RetType,
                                SourceLocation IDLoc, IdentifierInfo *II,
                                unsigned FunctionScopeDepth) {
  assert(II && "ResultName requires an identifier");

  bool IsInvalid = false;

  // A result name is only meaningful on a postcondition.  Check that FIRST:
  // it is the fundamental error, and `contract_assert` has no return type at
  // all (the parser supplies no resolver), so RetType is null there and none
  // of the return-type reasoning below could run.  Substitute a placeholder
  // type so we can still build a node and keep parsing the predicate.
  if (CK != ContractKind::Post) {
    Diag(IDLoc, diag::err_contract_result_name_not_allowed) << II;
    IsInvalid = true;
    if (RetType.isNull())
      RetType = Context.IntTy;
  } else if (RetType->isVoidType()) {
    // Adjust the type of the result name to be int so we can actually produce a
    // node.
    RetType = Context.IntTy;
    Diag(IDLoc, diag::err_contract_result_name_void_return) << II;
    IsInvalid = true;
  }

  // If needed, invent a fake placeholder type to represent the result name.
  // This is needed when we encounter a deduced return type on a non-template
  // function. We'll replace this once we've completed the function definition
  // (which must be attached to this declaration).
  bool HasInventedPlaceholderTypes =
      RetType->isUndeducedType() && !RetType->isDependentType();
  if (HasInventedPlaceholderTypes)
    RetType = Context.getAutoType(DeducedKind::DeducedAsDependent, QualType(),
                                  AutoTypeKeyword::Auto);
  auto *New = ContractResultBindingDecl::Create(
      Context, CurContext, IDLoc, II, RetType, HasInventedPlaceholderTypes,
      FunctionScopeDepth);

  if (IsInvalid)
    New->setInvalidDecl();

  // Check for redeclaration of parameters, e.g. int foo(int x, int x);
  //
  // Only on the parser's path (S non-null).  The other callers -- template
  // instantiation and the rebuilds that replace a placeholder result type or
  // move a declaration's contracts onto its definition -- make a copy of a
  // result name that was checked when it was parsed, and have no scope to
  // look anything up in.
  //
  // A name-independent result name (`_`, [basic.scope.scope]) conflicts with
  // nothing: [basic.scope.contract] restricts only a result-name-introducer
  // that is not name-independent.
  if (II && S && !(getLangOpts().CPlusPlus && II->isPlaceholder())) {
    LookupResult R(*this, II, IDLoc, LookupOrdinaryName,
                   RedeclarationKind::ForVisibleRedeclaration);
    LookupName(R, S);
    if (!R.empty()) {
      NamedDecl *PrevDecl = *R.begin();
      if (R.isSingleResult() && PrevDecl->isTemplateParameter()) {
        // Maybe we will complain about the shadowed template parameter.
        DiagnoseTemplateParameterShadow(IDLoc, PrevDecl);
        // Just pretend that we didn't see the previous declaration.
        PrevDecl = nullptr;
      }
      // NOTE: PrevDecl is deliberately cleared above for a shadowed template
      // parameter, so this must tolerate null.
      //
      // [basic.scope.contract]: the conflict is with a parameter of the
      // function this postcondition belongs to.  Lookup from a lambda's
      // contract scope carries on past the lambda into the enclosing
      // function, whose parameters are simply hidden by the result name.
      auto *PVD = dyn_cast_if_present<ParmVarDecl>(PrevDecl);
      if (PVD && !isOwnParameterScope(S, PVD))
        PVD = nullptr;
      if (PVD) {
        Diag(IDLoc, diag::err_contract_result_name_shadows_param) << II;
        Diag(PVD->getLocation(), diag::note_previous_declaration);
        New->setInvalidDecl(true);
      } else if (auto *VD = dyn_cast_if_present<VarDecl>(PrevDecl);
                 VD && VD->isInitCapture()) {
        // [basic.scope.contract]/2: for a lambda, a declaration whose target
        // scope is the nearest enclosing lambda scope -- an init-capture of
        // the lambda whose postcondition this is.  (A simple capture
        // declares nothing.)
        const LambdaScopeInfo *LSI = getCurLambda();
        if (LSI && LSI->CallOperator &&
            VD->getDeclContext() == LSI->CallOperator) {
          Diag(IDLoc, diag::err_contract_result_name_shadows_capture) << II;
          Diag(VD->getLocation(), diag::note_previous_declaration);
          New->setInvalidDecl(true);
        }
      }
      // Anything else it hides draws -Wshadow, as a structured binding's
      // would.
      if (PrevDecl && !New->isInvalidDecl())
        if (NamedDecl *Shadowed = getShadowedDeclaration(New, R))
          CheckShadow(New, Shadowed, R);
    }
  }

  assert((!S || S->isContractAssertScope()) &&
         "a contract scope is a contract-assertion scope");

  // Add the parameter declaration into this scope.  Without a scope nothing
  // would ever remove it from the identifier resolver again, and the copy
  // would go on hiding whatever the name means in the enclosing scope for
  // the rest of the translation unit -- a lambda whose return type is
  // deduced has its result names rebuilt that way once the body is parsed.
  // The copies are found through the rebuild's own declaration map.
  if (S) {
    S->AddDecl(New);
    IdResolver.AddDecl(New);
  }

  return New;
}

using ContractScopeRecord = Sema::ContractScopeRecord;

namespace {
struct ScopeEntry {
  const DeclContext *Ctx = nullptr;
  const FunctionScopeInfo *FSI = nullptr;
  const ContractScopeRecord *CSR = nullptr;

  ScopeEntry(const DeclContext *DC, const FunctionScopeInfo *FSI,
             const ContractScopeRecord *CSR)
      : Ctx(DC), FSI(FSI), CSR(CSR) {}
};
} // namespace

/// The context a use in \p DC is judged from.  A requires-expression's body
/// is a DeclContext of its own but pushes no function scope, so a use inside
/// one (in a predicate, as `pre(!requires { ++x; })') is judged from the
/// enclosing context; judged from the body it matches no contract scope, and
/// the use is taken to be outside every contract.
static const DeclContext *walkStartContext(const DeclContext *DC) {
  while (DC && isa<RequiresExprBodyDecl>(DC))
    DC = DC->getParent();
  return DC;
}

namespace {
struct ScopeWalker {
  explicit ScopeWalker(const Sema &S)
      : S(S), CurCtx(walkStartContext(S.CurContext)),
        FunctionScopes(S.FunctionScopes),
        FunctionScopeIndex(FunctionScopes.size()) {
    assert(CurCtx && "the walk starts in a context");
  }

  ScopeWalker(ScopeWalker const &) = delete;
  ScopeWalker &operator=(ScopeWalker const &) = delete;

  FunctionScopeInfo *nextFuncScope() {
    --FunctionScopeIndex;
    assert(FunctionScopeIndex < FunctionScopes.size() &&
           "more contexts than function scopes");
    return FunctionScopes[FunctionScopeIndex];
  }

  SmallVector<ScopeEntry> doIt() {
    while (CurCtx) {
      auto *FSI = nextFuncScope();
      assert(FSI && "every function scope is live");
      const ContractScopeRecord *CSR = nullptr;
      if (FSI->ContractScopeIndex != unsigned(-1)) {
        CSR = &S.ContractScopeStack[FSI->ContractScopeIndex];
        assert(CSR->FunctionScopeAtPush == FSI &&
               "a contract scope belongs to the function scope that pushed it");
      }
      Scopes.emplace_back(CurCtx, FSI, CSR);

      // We must be in a function declaration
      if (!CurCtx->isFunctionOrMethod()) {
        break;
      }

      CurCtx =
          getLambdaAwareParentOfDeclContext(const_cast<DeclContext *>(CurCtx));
      if (!CurCtx || !CurCtx->isFunctionOrMethod())
        break;
      if (Scopes.size() == FunctionScopes.size())
        break;
    }

    // The walk stops early at a class: a use in a local class's member
    // function, at any depth of lambdas and contracts, sees nothing of the
    // enclosing functions' scopes.
    const bool StoppedAtClass = CurCtx && CurCtx->isRecord();
    assert((Scopes.size() <= FunctionScopes.size() &&
            Scopes.size() >= S.getFunctionScopes().size()) ||
           (Scopes.size() < FunctionScopes.size() && StoppedAtClass));
    assert(Scopes.size() >= S.getContractScopes().size() || StoppedAtClass);
    std::reverse(Scopes.begin(), Scopes.end());
    return Scopes;
  }

  const Sema &S;
  const DeclContext *CurCtx;

  SmallVector<FunctionScopeInfo *, 4> FunctionScopes;
  unsigned FunctionScopeIndex;

  SmallVector<ScopeEntry> Scopes;
};
} // namespace

static SmallVector<ScopeEntry> getScopeEntries(const Sema &S) {
  ScopeWalker Walker(S);
  return Walker.doIt();
}

static SmallVector<ScopeEntry>
getInterveningScopeEntries(const Sema &S, const ValueDecl *Var) {
  // A local variable or parameter, or a result name, which a lambda in a
  // postcondition captures as it would a parameter.
  ValueDecl *VD = const_cast<ValueDecl *>(Var);
  if (auto *V = dyn_cast<VarDecl>(VD)) {
    if (!V->isLocalVarDeclOrParm())
      return {};
    VD = V->getCanonicalDecl();
  } else if (auto *BD = dyn_cast<BindingDecl>(VD)) {
    const auto *DD = BD->getDecomposedDecl();
    if (!DD || !DD->isLocalVarDeclOrParm())
      return {};
  } else if (!isa<ContractResultBindingDecl>(VD)) {
    return {};
  }
  [[maybe_unused]] ValueDecl *OldVD = const_cast<ValueDecl *>(Var);

  SmallVector<ScopeEntry> Result = getScopeEntries(S);
  if (Result.empty())
    return Result;

  const DeclContext *VarCtx = VD->getDeclContext();
  assert(VarCtx && VarCtx->isFunctionOrMethod() &&
         "a local variable belongs to a function");

  // A use from a local class's member function does not reach the variable's
  // scope at all (the walk stops at the class).  Such a use is ill-formed,
  // and diagnosed when the capture is attempted; nothing intervenes.
  if (std::none_of(Result.begin(), Result.end(),
                   [&](ScopeEntry Ent) { return Ent.Ctx->Equals(VarCtx); }))
    return {};

  ArrayRef ScopeEntries = Result;

  while (!ScopeEntries.empty() && !VarCtx->Equals(ScopeEntries.front().Ctx)) {
    ScopeEntries = ScopeEntries.drop_front(1);
  }

  std::optional<unsigned> LastCopyCaptureIdx;
  unsigned Idx = 0;
  for (auto Pos = ScopeEntries.begin(); Pos != ScopeEntries.end();
       ++Pos, ++Idx) {

    assert(VarCtx->Encloses(Pos->Ctx) &&
           "the walk visits contexts inside the variable's");
    auto *CSI = dyn_cast<CapturingScopeInfo>(Pos->FSI);
    if (!CSI)
      continue;
    // A capture is recorded against the canonical declaration.
    assert((OldVD == VD || !CSI->isCaptured(OldVD)) &&
           "a capture is recorded against the canonical declaration");
    if (CSI->isCaptured(VD)) {
      Capture C = CSI->getCapture(VD);
      if (C.isCopyCapture()) {
        LastCopyCaptureIdx = Idx;
      }
    } else if (Idx != 0 &&
               CSI->ImpCaptureStyle == CapturingScopeInfo::ImpCap_LambdaByval) {
      // An implicit capture under a [=] default is a copy, although it is not
      // yet recorded when this is asked.  (Not in the variable's own scope,
      // where it is a local and nothing captures it.)
      LastCopyCaptureIdx = Idx;
    }
  }
  // The innermost copy names the lambda's own member, which is declared
  // outside every contract scope that lambda opened: keep its entry, whose
  // contract scope, if any, encloses this use (a contract assertion in the
  // body of a mutable `[=]` lambda whose predicate's lambda captures the copy
  // by reference).  Only the scopes outside the copy stop counting.
  if (LastCopyCaptureIdx) {
    ScopeEntries = ScopeEntries.drop_front(LastCopyCaptureIdx.value());
  }
  return SmallVector<ScopeEntry>(ScopeEntries.begin(), ScopeEntries.end());
}

static const ContractScopeRecord *
getInterveningContractEntry(const Sema &S, const ValueDecl *VD) {
  auto Entries = getInterveningScopeEntries(S, VD);
  for (auto &Ent : Entries) {
    if (Ent.CSR)
      return Ent.CSR;
  }
  return nullptr;
}

/// Whether \p FD is the pattern of a member template of a class template
/// specialization that has been explicitly specialized.  The member template
/// the class specialization instantiated is marked too, before the
/// specialization's own declaration is merged with it.
static bool isMemberTemplateSpecialization(const FunctionDecl *FD) {
  const FunctionTemplateDecl *FTD = FD->getDescribedFunctionTemplate();
  return FTD && FTD->isMemberSpecialization();
}

/// Whether \p S is or contains a lambda-expression (including inside TypeLocs
/// such as `sizeof(decltype([]{}))`).
static bool containsLambdaExpr(const Stmt *S) {
  if (!S)
    return false;
  struct Finder : RecursiveASTVisitor<Finder> {
    bool Found = false;
    bool VisitLambdaExpr(LambdaExpr *) {
      Found = true;
      return false;
    }
  } F;
  F.TraverseStmt(const_cast<Stmt *>(S));
  return F.Found;
}

/// Whether two locations name the same offset in the same source file, both
/// where they are spelled and where they are expanded.
static bool isSameSourcePosition(const SourceManager &SM, SourceLocation A,
                                 SourceLocation B) {
  if (A.isInvalid() || B.isInvalid())
    return false;
  auto Same = [&](SourceLocation X, SourceLocation Y) {
    FileIDAndOffset DX = SM.getDecomposedLoc(X);
    FileIDAndOffset DY = SM.getDecomposedLoc(Y);
    OptionalFileEntryRef FX = SM.getFileEntryRefForID(DX.first);
    OptionalFileEntryRef FY = SM.getFileEntryRefForID(DY.first);
    return FX && FY && &FX->getFileEntry() == &FY->getFileEntry() &&
           DX.second == DY.second;
  };
  return Same(SM.getExpansionLoc(A), SM.getExpansionLoc(B)) &&
         Same(SM.getSpellingLoc(A), SM.getSpellingLoc(B));
}

/// Whether \p OC and \p NC, contract assertions of declarations of one
/// function at least one of which was read from a module file, are the same
/// tokens of one source file: a textual header declaring the function,
/// included in the global module fragments of two module units, in two header
/// units, or in a module's global module fragment and in a translation unit
/// that imports the module.  Such declarations satisfy the one-definition
/// rule even when a predicate contains a lambda-expression, whose closure
/// types then correspond ([basic.def.odr], [dcl.contract.func]).
static bool isSameAssertionFromModuleFiles(const ASTContext &Ctx,
                                           const FunctionDecl *OrigDecl,
                                           const FunctionDecl *NewDecl,
                                           const ContractStmt *OC,
                                           const ContractStmt *NC) {
  if ((!OrigDecl->isFromASTFile() && !NewDecl->isFromASTFile()) ||
      OrigDecl->getOwningModule() == NewDecl->getOwningModule())
    return false;
  const SourceManager &SM = Ctx.getSourceManager();
  return isSameSourcePosition(SM, OC->getBeginLoc(), NC->getBeginLoc()) &&
         isSameSourcePosition(SM, OC->getEndLoc(), NC->getEndLoc());
}

/// Whether two definitions that name \p VD in corresponding places can
/// satisfy the one-definition rule although each names an object of its own:
/// \p VD is a non-volatile const object with internal or no linkage, of
/// literal type, initialized with a constant expression ([basic.def.odr]).
static bool isConstantExemptFromODR(const ASTContext &Ctx, const VarDecl *VD) {
  QualType T = VD->getType();
  Linkage L = VD->getFormalLinkage();
  return T.isConstQualified() && !T.isVolatileQualified() &&
         T->isLiteralType(Ctx) &&
         (L == Linkage::Internal || L == Linkage::None) &&
         VD->evaluateValue();
}

/// Appends the DeclRefExprs of \p S to \p Refs, in the order in which
/// profiling the statement visits them.
static void collectDeclRefs(const Stmt *S,
                            SmallVectorImpl<const DeclRefExpr *> &Refs) {
  if (!S)
    return;
  if (const auto *DRE = dyn_cast<DeclRefExpr>(S))
    Refs.push_back(DRE);
  for (const Stmt *Child : S->children())
    collectDeclRefs(Child, Refs);
}

/// Whether \p A and \p B, predicates of declarations of one function merged
/// from different module files, are the same under the one-definition rule
/// although they name different objects: a name that refers to a different
/// object in each is not odr-used, and each object is a constant
/// [basic.def.odr] exempts (isConstantExemptFromODR), of the same type and with
/// the same value -- a constant from an unnamed namespace in a header that
/// both module files include.  Any other difference, including any other
/// entity with internal linkage, still makes them differ.
static bool isSamePredicateUpToParmCVAndInternalConstants(
    ASTContext &Ctx, const FunctionDecl *OrigDecl, const FunctionDecl *NewDecl,
    const Expr *A, const Expr *B) {
  bool CrossModule = (OrigDecl->isFromASTFile() || NewDecl->isFromASTFile()) &&
                     OrigDecl->getOwningModule() != NewDecl->getOwningModule();
  SmallVector<const DeclRefExpr *, 8> RefsA, RefsB;
  collectDeclRefs(A, RefsA);
  collectDeclRefs(B, RefsB);
  if (RefsA.size() != RefsB.size())
    return false;
  SmallVector<std::pair<DeclRefExpr *, ValueDecl *>, 4> Renamed;
  for (auto [RefA, RefB] : llvm::zip_equal(RefsA, RefsB)) {
    const auto *ParmA = dyn_cast<ParmVarDecl>(RefA->getDecl());
    const auto *ParmB = dyn_cast<ParmVarDecl>(RefB->getDecl());
    if (ParmA && ParmB && ParmA->getDeclContext() == OrigDecl &&
        ParmB->getDeclContext() == NewDecl &&
        ParmA->getFunctionScopeDepth() == ParmB->getFunctionScopeDepth() &&
        ParmA->getFunctionScopeIndex() == ParmB->getFunctionScopeIndex()) {
      if (!Ctx.hasSameType(ParmA->getType(), ParmB->getType()) &&
          Ctx.hasSameUnqualifiedType(ParmA->getType(), ParmB->getType()))
        Renamed.push_back({const_cast<DeclRefExpr *>(RefB),
                           const_cast<ParmVarDecl *>(ParmA)});
      continue;
    }
    if (!CrossModule)
      continue;
    const auto *VarA = dyn_cast<VarDecl>(RefA->getDecl());
    const auto *VarB = dyn_cast<VarDecl>(RefB->getDecl());
    if (!VarA || !VarB || VarA->isLocalVarDeclOrParm() ||
        VarB->isLocalVarDeclOrParm() ||
        VarA->getCanonicalDecl() == VarB->getCanonicalDecl())
      continue;
    if (RefA->isNonOdrUse() != NOUR_Constant ||
        RefB->isNonOdrUse() != NOUR_Constant ||
        VarA->getDeclName() != VarB->getDeclName() ||
        !Ctx.hasSameType(VarA->getType(), VarB->getType()) ||
        !isConstantExemptFromODR(Ctx, VarA) ||
        !isConstantExemptFromODR(Ctx, VarB))
      return false;
    llvm::FoldingSetNodeID ValueA, ValueB;
    VarA->evaluateValue()->Profile(ValueA);
    VarB->evaluateValue()->Profile(ValueB);
    if (ValueA != ValueB)
      return false;
    Renamed.push_back({const_cast<DeclRefExpr *>(RefB),
                       const_cast<VarDecl *>(VarA)});
  }
  if (Renamed.empty())
    return false;
  SmallVector<ValueDecl *, 4> Original;
  for (auto [Ref, DeclPtr] : Renamed) {
    Original.push_back(Ref->getDecl());
    Ref->setDecl(DeclPtr);
  }
  bool Same = Ctx.hasSameExpr(A, B);
  for (auto [Entry, DeclPtr] : llvm::zip_equal(Renamed, Original))
    Entry.first->setDecl(DeclPtr);
  return Same;
}

void Sema::CheckMergedFunctionContracts(FunctionDecl *FD) {
  // [dcl.contract.func]: a declaration that is not a first declaration has
  // no function-contract-specifier-seq or the same as a first declaration
  // reachable from it; across translation units a diagnostic is required
  // only for declarations attached to a named module.  Declarations from
  // different module files merged into one entity are checked as in one
  // translation unit wherever both have contracts: named modules, header
  // units, global module fragments.  Two from the same module file were
  // checked when it was built.
  if (!getLangOpts().Contracts || FD->isInvalidDecl() ||
      (FD->getTemplatedKind() != FunctionDecl::TK_NonTemplate &&
       FD->getTemplatedKind() != FunctionDecl::TK_FunctionTemplate))
    return;
  FunctionDecl *Canon = FD->getCanonicalDecl();
  if (Canon == FD || !FD->hasContracts() || !Canon->hasContracts() ||
      Canon->isInvalidDecl() ||
      FD->getOwningModule() == Canon->getOwningModule())
    return;
  if (CheckEquivalentContractSequence(Canon, FD))
    FD->setInvalidDecl();
}

bool Sema::CheckEquivalentContractSequence(FunctionDecl *OldDecl,
                                           FunctionDecl *NewDecl) {
  // If the new declaration doesn't contain any contracts, that's fine, they can
  // be omitted.
  if (!NewDecl->hasContracts())
    return false;

  // For explicit specializations, we need to find the first declaration of the
  // explicit specialization itself, not the implicit instantiation that may be
  // in the redeclaration chain. The implicit instantiation won't have
  // contracts per [temp.expl.spec]p12.
  FunctionDecl *OrigDecl = nullptr;
  if (NewDecl->getTemplateSpecializationKind() == TSK_ExplicitSpecialization) {
    // If OldDecl is not an explicit specialization, then NewDecl is the first
    // explicit specialization declaration - no previous contracts to compare.
    if (OldDecl->getTemplateSpecializationKind() != TSK_ExplicitSpecialization)
      return false;

    // Compare against the first declaration of the explicit specialization
    // itself: the explicit specialization is a function of its own, and a
    // later declaration of it may not add contracts that its first
    // declaration lacks.  The canonical declaration is the specialization
    // that template argument deduction made, which
    // CheckFunctionTemplateSpecialization marks explicit and moves to the
    // first explicit declaration; that one follows it in the chain.
    FunctionDecl *Canonical = OldDecl->getCanonicalDecl();
    if (OldDecl == Canonical)
      return false;
    for (auto *Redecl : OldDecl->redecls()) {
      if (Redecl->getPreviousDecl() == Canonical) {
        OrigDecl = Redecl;
        break;
      }
    }
    if (!OrigDecl || OrigDecl == NewDecl)
      return false;
  } else if (NewDecl->getDescribedFunctionTemplate() &&
             isMemberTemplateSpecialization(OldDecl)) {
    // An explicit specialization of a member template of a class template
    // specialization -- `template<> template<class Q> void A<int>::f(Q)` --
    // is likewise a function template of its own, but it is not marked by
    // its specialization kind.  Its chain starts with the member template
    // the class specialization instantiated, whose contracts are the primary
    // template's: redeclaring that is the specialization's first
    // declaration, with nothing to compare against, and a later declaration
    // compares with the one that follows it.
    FunctionDecl *Canonical = OldDecl->getCanonicalDecl();
    if (OldDecl == Canonical)
      return false;
    for (auto *Redecl : OldDecl->redecls()) {
      if (Redecl->getPreviousDecl() == Canonical) {
        OrigDecl = Redecl;
        break;
      }
    }
    if (!OrigDecl || OrigDecl == NewDecl)
      return false;
  } else {
    OrigDecl = OldDecl->getCanonicalDecl();
  }

  // A predicate that failed to build leaves the whole sequence invalid, and
  // there is then nothing to compare: the contracts it should hold were never
  // formed.  The error has already been reported, so stop here.
  //
  // This must not be an assertion.  It is reachable with no `this`, no
  // member function and no contract on the other declaration at all --
  //
  //   void f();
  //   void f() pre(nonesuch) { }
  //
  // -- because ParseContractSpecifierSequence stores the sequence on the
  // declarator whether or not the predicate built, so an invalid one reaches
  // declaration merging like any other.
  if (NewDecl->getContracts()->isInvalidDecl()) {
    NewDecl->setInvalidDecl(true);
    return true;
  }
  if (OrigDecl->hasContracts() && OrigDecl->getContracts()->isInvalidDecl()) {
    NewDecl->getContracts()->setInvalidDecl(true);
    NewDecl->setInvalidDecl(true);
    return true;
  }
  ContractSpecifierDecl *OrigContractSpec = OrigDecl->getContracts();
  ContractSpecifierDecl *NewContractSpec = NewDecl->getContracts();
  ArrayRef<const ContractStmt *> OrigContracts, NewContracts;
  if (OrigContractSpec)
    OrigContracts = OrigContractSpec->contracts();

  NewContracts = NewContractSpec->contracts();

  enum DifferenceKind {
    DK_None = -1,
    DK_OrigMissing,
    DK_NumContracts,
    DK_Kind,
    DK_ResultName,
    DK_Cond,
    // P4451: the assertion-control-specifier.
    DK_Terminating,
  };
  unsigned ContractIndex = 0;

  // [dcl.contract.func] (P2900)
  // A declaration E of a function f that is not a first declaration shall have
  // either no function contract-specifier-seq or the same
  // function-contract-specifier-seq as any first declaration D reachable from
  // E.
  const DifferenceKind DK = [&] {
    // Contracts may be omitted from following declarations.
    if (NewContracts.empty())
      return DK_None;

    // ... But if they exist, they must be present on the original declaration.
    if (OrigContracts.empty())
      return DK_OrigMissing;

    if (OrigContracts.size() != NewContracts.size())
      return DK_NumContracts;

    // ... And if they exist on the original declaration, they must be the same.
    for (; ContractIndex < OrigContracts.size(); ++ContractIndex) {
      auto *OC = OrigContracts[ContractIndex];
      auto *NC = NewContracts[ContractIndex];

      if (OC->getContractKind() != NC->getContractKind())
        return DK_Kind;
      if (OC->hasResultName() != NC->hasResultName())
        return DK_ResultName;
      // Each lambda-expression has a closure type of its own, so a predicate
      // containing one that is written again is never the same
      // ([dcl.contract.func]).  In one translation unit the closure types
      // already differ; declarations merged from different module files may
      // share them, and are rejected all the same wherever both are visible.
      // But the same tokens of one header, one of them read from a module
      // file, are one predicate under the ODR, not a lambda written again.
      bool HasLambda = containsLambdaExpr(OC->getCond()) ||
                       containsLambdaExpr(NC->getCond());
      if (HasLambda && OC != NC) {
        if (!isSameAssertionFromModuleFiles(Context, OrigDecl, NewDecl, OC, NC))
          return DK_Cond;
        ODRHash H1, H2;
        H1.AddStmt(OC->getCond());
        H2.AddStmt(NC->getCond());
        if (H1.CalculateHash() != H2.CalculateHash())
          return DK_Cond;
      }
      if (!HasLambda && !Context.hasSameExpr(OC->getCond(), NC->getCond()) &&
          !isSamePredicateUpToParmCVAndInternalConstants(
              Context, OrigDecl, NewDecl, OC->getCond(), NC->getCond()))
        return DK_Cond;
      // P4451: both have an assertion-control-specifier or neither does.
      if (OC->isTerminating() != NC->isTerminating())
        return DK_Terminating;
    }
    return DK_None;
  }();

  // Nothing to diagnose.
  if (DK == DK_None)
    return false;

  NewContractSpec->setInvalidDecl(true);

  assert(!NewContracts.empty() && "Cannot diagnose empty contract sequence");
  SourceRange NewContractRange = SourceRange(
      NewContracts.front()->getBeginLoc(), NewContracts.back()->getEndLoc());
  SourceRange OrigContractRange =
      OrigContracts.empty()
          ? SourceRange(OrigDecl->getEndLoc(), OrigDecl->getEndLoc())
          : SourceRange(OrigContracts.front()->getBeginLoc(),
                        OrigContracts.back()->getEndLoc());

  // Otherwise, we're producing a diagnostic.
  // A friend redeclaring a member of another class is not its out-of-line
  // definition.
  Diag(NewDecl->getLocation(), diag::err_function_different_contract_seq)
      << (isa<CXXMethodDecl>(NewDecl) && !NewDecl->getFriendObjectKind())
      << NewContractRange;

  if (DK == DK_NumContracts || DK == DK_OrigMissing) {
    int PluralSelect =
        OrigContracts.empty() + (OrigContracts.size() < NewContracts.size());
    Diag(OrigDecl->getLocation(), diag::note_contract_spec_seq_arity_mismatch)
        << PluralSelect << OrigContracts.size() << NewContracts.size()
        << OrigContractRange;
    return true;
  }

  auto *OC = OrigContracts[ContractIndex];
  auto *NC = NewContracts[ContractIndex];

  // The part of each assertion that differs, which both notes mark.
  auto GetRangeForNote = [&](const ContractStmt *CS) -> SourceRange {
    switch (DK) {
    case DK_Kind:
      return SourceRange(CS->getBeginLoc(), CS->getBeginLoc());
    case DK_ResultName:
      return CS->hasResultName() ? CS->getResultName()->getSourceRange()
                                 : CS->getCond()->getSourceRange();
    case DK_Cond:
      return CS->getCond()->getSourceRange();
    // P4451: the assertion-control-specifier.
    case DK_Terminating:
      return SourceRange(CS->getBeginLoc(), CS->getBeginLoc());
    case DK_OrigMissing:
    case DK_NumContracts:
    case DK_None:
      break;
    }
    llvm_unreachable("unhandled enum value");
  };

  Diag(NC->getBeginLoc(), diag::note_mismatched_contract)
      << GetRangeForNote(NC);

  // The note saying what the earlier declaration had: one per kind of
  // difference, each part of an assertion naming its own.
  switch (DK) {
  case DK_Kind:
  case DK_ResultName:
  case DK_Cond:
    // The note's %select starts at DK_Kind: the kinds before it are diagnosed
    // above without one.
    Diag(OC->getBeginLoc(), diag::note_previous_contracts)
        << (DK - DK_Kind) << (int)OC->getContractKind() << OC->hasResultName()
        << GetRangeForNote(OC);
    break;
  // P4451: the assertion-control-specifier.
  case DK_Terminating:
    Diag(OC->getBeginLoc(), diag::note_previous_contracts_terminating)
        << OC->isTerminating() << GetRangeForNote(OC);
    break;
  case DK_OrigMissing:
  case DK_NumContracts:
  case DK_None:
    llvm_unreachable("diagnosed above");
  }

  return true;
}

/// The name to give FD's parameter \p Idx in a diagnostic.  The declaration
/// whose parameters a check sees -- a definition, or an instantiation from
/// one -- may leave the parameter unnamed, where the declaration whose
/// postcondition names it does not: then take the name from another
/// declaration of FD, or of the template it was instantiated from
/// (rather than printing "(null)" in the diagnostic).
static const IdentifierInfo *getParamNameForDiag(const FunctionDecl *FD,
                                                 unsigned Idx) {
  auto NameIn = [&](const FunctionDecl *D) -> const IdentifierInfo * {
    for (const FunctionDecl *R : D->redecls())
      if (R->getNumParams() == FD->getNumParams())
        if (const IdentifierInfo *II = R->getParamDecl(Idx)->getIdentifier())
          return II;
    return nullptr;
  };
  if (const IdentifierInfo *II = FD->getParamDecl(Idx)->getIdentifier())
    return II;
  if (const IdentifierInfo *II = NameIn(FD))
    return II;
  if (const FunctionDecl *Pattern = FD->getTemplateInstantiationPattern())
    if (const IdentifierInfo *II = NameIn(Pattern))
      return II;
  if (const FunctionTemplateDecl *FTD = FD->getPrimaryTemplate())
    return NameIn(FTD->getTemplatedDecl());
  return nullptr;
}

/// Is USAGE an odr-use of one of FD's own non-reference parameters?  That is
/// what makes [dcl.contract.func]'s const requirement apply at all (and what
/// [dcl.fct.def.coroutine] forbids in a coroutine's postcondition), and it is
/// a separate question from whether any particular declaration's parameter
/// satisfies it.
static bool isOwnValueParmOdrUse(const FunctionDecl *FD, const ParmVarDecl *PVD,
                                 const DeclRefExpr *Usage) {
  if (PVD->getFunctionScopeIndex() >= FD->getNumParams() ||
      FD->getParamDecl(PVD->getFunctionScopeIndex()) != PVD)
    return false;
  // [dcl.contract.func] p2900r8 --
  //   If a  postcondition  odr-uses ([basic.def.odr]) a non-reference
  //   parameter...
  return !PVD->getType()->isReferenceType() && !Usage->isNonOdrUse();
}

// The odr-uses of a function's parameters in its postconditions
// ([dcl.contract.func]).
namespace {
template <class T> struct ValueRAII {
  ValueRAII(T &XDest, T const &Value, bool Enter = true) : Dest(&XDest) {
    if (Enter)
      push(Value);
  }

  ~ValueRAII() { pop(); }

  ValueRAII(ValueRAII const &) = delete;
  ValueRAII &operator=(ValueRAII const &) = delete;

  void push(T const &Value) {
    assert(!Entered && "a ValueRAII sets its value once");
    OldValue = *Dest;
    *Dest = Value;
    Entered = true;
  }

  void pop() {
    if (Entered)
      *Dest = OldValue;
    Entered = false;
  }

private:
  bool Entered = false;
  T *Dest;
  T OldValue;
};

template <class T> ValueRAII(T &, T const &) -> ValueRAII<T>;

/// A visitor of a postcondition that does not visit the potential results of
/// a discarded-value expression in it, which are not odr-used: the visitors
/// that look for the odr-uses of a function's parameters there derive from
/// it.
template <typename Derived>
struct PostconditionOdrUseVisitor : RecursiveASTVisitor<Derived> {
  using super = RecursiveASTVisitor<Derived>;

  Derived &derived() { return *static_cast<Derived *>(this); }

  // [expr.context]: the left operand of a comma is a discarded-value
  // expression, and the lvalue-to-rvalue conversion is applied to one only
  // when it is a volatile glvalue.  So by [basic.def.odr]/5 a parameter that
  // is among its POTENTIAL RESULTS is not odr-used, and
  // [dcl.contract.func]/7 does not reach it:
  // `void f (bool b) post ((b, true)) {}`.
  bool TraverseBinaryOperator(BinaryOperator *E) {
    if (E->getOpcode() != BO_Comma)
      return super::TraverseBinaryOperator(E);
    if (!TraverseDiscardedValue(E->getLHS()))
      return false;
    return derived().TraverseStmt(E->getRHS());
  }

  bool TraverseExplicitCastExpr(ExplicitCastExpr *E) {
    if (E->getCastKind() == CK_ToVoid)
      return TraverseDiscardedValue(E->getSubExpr());
    return super::TraverseExplicitCastExpr(E);
  }

  bool TraverseCStyleCastExpr(CStyleCastExpr *E) {
    if (E->getCastKind() == CK_ToVoid)
      return TraverseDiscardedValue(E->getSubExpr());
    return super::TraverseCStyleCastExpr(E);
  }

  bool TraverseCXXStaticCastExpr(CXXStaticCastExpr *E) {
    if (E->getCastKind() == CK_ToVoid)
      return TraverseDiscardedValue(E->getSubExpr());
    return super::TraverseCXXStaticCastExpr(E);
  }

  bool TraverseCXXFunctionalCastExpr(CXXFunctionalCastExpr *E) {
    if (E->getCastKind() == CK_ToVoid)
      return TraverseDiscardedValue(E->getSubExpr());
    return super::TraverseCXXFunctionalCastExpr(E);
  }

  bool TraversePackIndexingExpr(PackIndexingExpr *E) {
    if (!super::TraversePackIndexingExpr(E))
      return false;
    // A pack-indexing expression (args...[i]) odr-uses only the *selected*
    // element, which lives among the trailing substituted expressions rather
    // than children().
    if (E->isFullySubstituted())
      return derived().TraverseStmt(E->getSelectedExpr());
    return true;
  }

  // Traverse E as a discarded-value expression.  Its potential results
  // ([basic.def.odr]/2) are exempt; everything else in it is traversed
  // normally, because a subexpression that is not a potential result -- an
  // argument to a call, the condition of a ?: -- is evaluated and odr-uses
  // whatever it names.  So `(f (b), true)` still diagnoses `b`.
  //
  // The AST already draws this line where the wording does: in `(b, true)`
  // the operand is a bare lvalue DeclRefExpr, while in `(true, b)` the
  // LValueToRValue conversion wraps the whole comma -- so the potential
  // result there IS converted, and stays an odr-use.
  bool TraverseDiscardedValue(Expr *E) {
    if (!E)
      return true;

    Expr *S = E->IgnoreParens();

    if (auto *CE = dyn_cast<CastExpr>(S)) {
      if (CE->getCastKind() == CK_ToVoid)
        return TraverseDiscardedValue(CE->getSubExpr());
      if (isa<ImplicitCastExpr>(CE) &&
          (CE->getCastKind() == CK_NoOp ||
           CE->getCastKind() == CK_DerivedToBase ||
           CE->getCastKind() == CK_UncheckedDerivedToBase))
        return TraverseDiscardedValue(CE->getSubExpr());
    }

    if (auto *BO = dyn_cast<BinaryOperator>(S)) {
      if (BO->getOpcode() == BO_Comma) {
        // `(a, b)` discarded: b supplies the potential results, and a is
        // itself a discarded-value expression.  `(x, y, true)` parses as
        // `((x, y), true)`, so this has to recurse.
        if (!TraverseDiscardedValue(BO->getLHS()))
          return false;
        return TraverseDiscardedValue(BO->getRHS());
      }
      if (BO->getOpcode() == BO_PtrMemD) {
        if (!TraverseDiscardedValue(BO->getLHS()))
          return false;
        return derived().TraverseStmt(BO->getRHS());
      }
    }

    if (auto *ASE = dyn_cast<ArraySubscriptExpr>(S)) {
      Expr *Base = ASE->getBase()->IgnoreImpCasts();
      if (Base->getType()->isArrayType()) {
        if (!TraverseDiscardedValue(Base))
          return false;
        return derived().TraverseStmt(ASE->getIdx());
      }
    }

    if (auto *CO = dyn_cast<ConditionalOperator>(S)) {
      // The condition is evaluated for its value; the arms supply the
      // potential results.
      if (!derived().TraverseStmt(CO->getCond()))
        return false;
      if (!TraverseDiscardedValue(CO->getTrueExpr()))
        return false;
      return TraverseDiscardedValue(CO->getFalseExpr());
    }

    // A class member access naming a non-static data member has the
    // potential results of its object expression ([basic.def.odr]/2), so
    // `(s.m, true)` does not odr-use `s` either.  A `->` operand is a prvalue,
    // which is evaluated, and a volatile member is loaded: the lvalue-to-
    // rvalue conversion wraps it, as it wraps a volatile parameter, so neither
    // reaches here.
    if (auto *ME = dyn_cast<MemberExpr>(S))
      if (!ME->isArrow() && isa<FieldDecl>(ME->getMemberDecl()))
        return TraverseDiscardedValue(ME->getBase());

    // A potential result naming a parameter: exempt, and nothing below it
    // needs visiting.
    if (isa<DeclRefExpr>(S))
      return true;

    return derived().TraverseStmt(E);
  }
};

/// Finds, in the postcondition predicates of a function, the odr-uses of its
/// non-reference parameters that [dcl.contract.func]/7 requires to be const.
struct ParamReferenceChecker
    : PostconditionOdrUseVisitor<ParamReferenceChecker> {
  using super = PostconditionOdrUseVisitor<ParamReferenceChecker>;

private:
  Sema &Actions;
  const FunctionDecl *FD;

public:
  ContractStmt *CurrentContract = nullptr;
  ContractSpecifierDecl *CSD = nullptr;

public:
  /// \p CSD is \p FD's own specifier, or that of the declaration that
  /// introduces the contracts \p FD omits, whose parameters stand for \p FD's.
  ParamReferenceChecker(Sema &S, const FunctionDecl *FD,
                        ContractSpecifierDecl *CSD)
      : Actions(S), FD(FD), CSD(CSD) {
    assert(CSD && "only functions with contracts are checked");
  }

  bool TraverseContractStmt(ContractStmt *CS) {
    ValueRAII<ContractStmt *> SetCurrent(CurrentContract, CS,
                                         CurrentContract == nullptr);
    if (CS->getCond())
      TraverseStmt(CS->getCond());
    return true;
  }

  enum DiagSelector {
    DS_None = -1,
    DS_Array = 0,
    DS_Function = 1,
    DS_NotConst = 2
  };

  /// Which requirement, if any, the non-dependent PVD violates, given that a
  /// postcondition odr-uses it (isOwnValueParmOdrUse).
  DiagSelector classifyDiagnosableParmVar(const ParmVarDecl *PVD) const {
    QualType PVDType = PVD->getOriginalType();

    // that parameter shall not have an array type...
    if (PVDType->isArrayType() || PVDType->isArrayParameterType())
      return DS_Array;

    // or function type...
    if (PVDType->isFunctionType())
      return DS_Function;

    // ...and that parameter shall be declared const
    if (!PVDType.isConstQualified())
      return DS_NotConst;

    return DS_None;
  }

  bool VisitDeclRefExpr(DeclRefExpr *E) {
    assert(CurrentContract && "No current contract to use in diagnostics?");

    // [dcl.contract.func] p2900r8 --
    //   If a  postcondition  odr-uses ([basic.def.odr]) a non-reference
    //   parameter, ... that parameter shall be declared const and shall not
    //   have array or function type. [ Note: This requirement applies even to
    //   declarations that do not specify the postcondition-specifier.]
    auto *PVD = dyn_cast_if_present<ParmVarDecl>(E->getDecl());
    if (PVD)
      PVD = const_cast<ParmVarDecl *>(FD->getCorrespondingParam(PVD));
    if (!PVD || PVD->getType()->isDependentType() || DiagnosedDecls.count(PVD))
      return true;

    // Record it whether or not THIS declaration's parameter is const: the rule
    // reaches the corresponding parameter on every declaration, and the one
    // that violates it may have been merged away.
    if (!isOwnValueParmOdrUse(FD, PVD, E))
      return true;
    OdrUsedParms.try_emplace(PVD->getFunctionScopeIndex(), E->getLocation());

    if (DiagSelector DiagSelect = classifyDiagnosableParmVar(PVD);
        DiagSelect != DS_None) {
      DiagnosedDecls.insert(PVD);
      // Another declaration's contracts are not invalid for this one's
      // parameter.
      if (CSD->getDeclContext() == FD)
        CSD->setInvalidDecl(true);

      Actions.Diag(E->getLocation(),
                   diag::err_contract_postcondition_parameter_type_invalid)
          << getParamNameForDiag(FD, PVD->getFunctionScopeIndex())
          << DiagSelect
          << CurrentContract->getSourceRange();
      Actions.Diag(PVD->getTypeSpecStartLoc(), diag::note_parameter_type)
          << (DiagSelect == DS_NotConst ? PVD->getType()
                                        : PVD->getOriginalType())
          << PVD->getSourceRange();
    }

    return true;
  }

  /// Index -> location of the first odr-use, for each of FD's own
  /// non-reference parameters a postcondition odr-uses.
  llvm::MapVector<unsigned, SourceLocation> OdrUsedParms;

private:
  DenseSet<ParmVarDecl *> DiagnosedDecls;
};

} // namespace

/// [dcl.contract.func]: a parameter a postcondition odr-uses must have const
/// type on that declaration "and the corresponding parameter on all
/// declarations of f".  A declaration that violates it may no longer exist by
/// the time the question can be answered: redeclarations are merged, one set
/// of parameters survives, and with a DEPENDENT parameter type there is
/// nothing to judge until the template arguments are known.  So consult the
/// other declarations of the pattern here, substituting each one's written
/// parameter type with this specialization's arguments.
///
/// Substituting is what makes this correct rather than approximate.  The
/// declarations may disagree about writing `const` and still both be const
/// after substitution -- `f<const int>` for `T a` and `T const a` -- so
/// comparing the written qualifiers would reject a well-formed program.
static void diagnoseRedeclParamConst(
    Sema &S, FunctionDecl *FD,
    const llvm::MapVector<unsigned, SourceLocation> &Used) {
  if (Used.empty())
    return;

  // Only an instantiation can have lost a declaration this way: every
  // declaration of a non-template function is checked when it is written
  // (Sema::CheckPostconditionParamsOnRedecl).  The declarations to consult are
  // those of the function template, or of the member function of a class
  // template that this specializes, with the matching template arguments.
  FunctionTemplateDecl *FTD = FD->getPrimaryTemplate();
  struct PatternWithArgs {
    const FunctionDecl *Pattern;
    const MultiLevelTemplateArgumentList *Args;
  };
  SmallVector<PatternWithArgs, 4> Patterns;
  std::optional<MultiLevelTemplateArgumentList> OwnTemplateArgs;
  std::optional<MultiLevelTemplateArgumentList> MemberTemplateArgs;

  if (FTD && FD->getTemplateSpecializationArgs()) {
    // Exactly one level for FTD's own redeclarations: FTD belongs to an
    // already-instantiated enclosing class if there is one, so its template
    // parameters are at depth 0.
    OwnTemplateArgs.emplace(FTD, FD->getTemplateSpecializationArgs()->asArray(),
                            /*Final=*/true);
    for (auto *RD : FTD->redecls())
      Patterns.push_back(
          {cast<FunctionTemplateDecl>(RD)->getTemplatedDecl(),
           &*OwnTemplateArgs});
    // Out-of-line member function template redeclarations on the uninstantiated
    // member template use the full multi-level instantiation arguments.
    if (FunctionTemplateDecl *MemberFTD =
            FTD->getInstantiatedFromMemberTemplate()) {
      MemberTemplateArgs = S.getTemplateInstantiationArgs(FD);
      for (auto *RD : MemberFTD->redecls())
        Patterns.push_back(
            {cast<FunctionTemplateDecl>(RD)->getTemplatedDecl(),
             &*MemberTemplateArgs});
    }
  } else if (FunctionDecl *Member = FD->getInstantiatedFromMemberFunction()) {
    MemberTemplateArgs = S.getTemplateInstantiationArgs(FD);
    for (const FunctionDecl *RD : Member->redecls())
      Patterns.push_back({RD, &*MemberTemplateArgs});
  } else {
    return;
  }

  for (const auto &[Idx, UseLoc] : Used) {
    // Already ill-formed on its own account and diagnosed there; saying it
    // twice for one parameter helps nobody.  This exists for the case where
    // the surviving parameter looks fine and another declaration did not.
    if (!FD->getParamDecl(Idx)->getOriginalType().isConstQualified() ||
        FD->getParamDecl(Idx)->getOriginalType()->isArrayType() ||
        FD->getParamDecl(Idx)->getOriginalType()->isFunctionType())
      continue;

    for (const auto &[Pattern, PArgs] : Patterns) {
      // Leading non-pack parameters before the first parameter pack preserve
      // exact index correspondence even when a trailing pack expands to N!=1.
      unsigned FirstPackIdx = Pattern->getNumParams();
      for (unsigned I = 0, N = Pattern->getNumParams(); I != N; ++I) {
        if (Pattern->getParamDecl(I)->isParameterPack()) {
          FirstPackIdx = I;
          break;
        }
      }
      if (Idx >= FirstPackIdx)
        continue;

      const ParmVarDecl *P = Pattern->getParamDecl(Idx);
      QualType T = P->getOriginalType();
      if (T->isReferenceType() || T->containsUnexpandedParameterPack())
        continue;

      if (T->isDependentType()) {
        Sema::InstantiatingTemplate Inst(S, UseLoc, FD);
        if (Inst.isInvalid())
          return;
        Sema::SFINAETrap Trap(S);
        QualType Subst =
            S.SubstType(T, *PArgs, P->getLocation(), P->getDeclName());
        if (Subst.isNull() || Trap.hasErrorOccurred())
          continue;
        // Still dependent means this declaration's parameter type mentions
        // something these arguments do not supply; there is nothing to judge.
        if (Subst->isDependentType())
          continue;
        T = Subst;
      }

      ParamReferenceChecker::DiagSelector Selector =
          ParamReferenceChecker::DS_None;
      if (T->isArrayType() || T->isArrayParameterType())
        Selector = ParamReferenceChecker::DS_Array;
      else if (T->isFunctionType())
        Selector = ParamReferenceChecker::DS_Function;
      else if (!T.isConstQualified())
        Selector = ParamReferenceChecker::DS_NotConst;
      if (Selector == ParamReferenceChecker::DS_None)
        continue;

      S.Diag(UseLoc, diag::err_contract_postcondition_parameter_type_invalid)
          << getParamNameForDiag(FD, Idx) << Selector;
      S.Diag(P->getTypeSpecStartLoc(), diag::note_parameter_type)
          << T << P->getSourceRange();
      FD->getContracts()->setInvalidDecl(true);
      FD->setInvalidDecl(true);
      break;
    }
  }
}

static void diagnoseParamTypes(Sema &S, FunctionDecl *FD,
                               ContractSpecifierDecl *CSD) {

  // Diagnose postconditions that odr-use a non-reference parameter of
  // non-const, array, or function type ([dcl.contract.func]).  The checker
  // emits the diagnostics as it traverses each postcondition predicate.
  ParamReferenceChecker Checker(S, FD, CSD);
  for (auto *CS : CSD->postconditions())
    Checker.TraverseContractStmt(CS);

  diagnoseRedeclParamConst(S, FD, Checker.OdrUsedParms);
}

// The parameters a redeclaration's postconditions odr-use.
namespace {
/// Collects the parameters of a function -- by index, with the first odr-use
/// and the parameter it names -- that its postconditions odr-use:
/// non-reference parameters of the function itself, not of a lambda in a
/// predicate.
class PostconditionParamUseCollector
    : public PostconditionOdrUseVisitor<PostconditionParamUseCollector> {
  const FunctionDecl *Owner;

public:
  explicit PostconditionParamUseCollector(const FunctionDecl *Owner)
      : Owner(Owner) {}
  struct Use {
    SourceLocation Loc;
    const ParmVarDecl *Parm;
  };
  llvm::MapVector<unsigned, Use> Used;

  bool VisitDeclRefExpr(DeclRefExpr *E) {
    const auto *PVD = dyn_cast_if_present<ParmVarDecl>(E->getDecl());
    if (!PVD || !Owner || !isOwnValueParmOdrUse(Owner, PVD, E))
      return true;
    Used.insert({PVD->getFunctionScopeIndex(), {E->getExprLoc(), PVD}});
    return true;
  }
};
} // namespace

void Sema::CheckPostconditionParamsOnRedecl(FunctionDecl *OldDecl,
                                            FunctionDecl *NewDecl) {
  // The contracts in effect, not OldDecl's own: a redeclaration that omits
  // them carries none, and the rule binds every declaration after the one
  // that introduced them, however many come between.
  ContractSpecifierDecl *CSD = OldDecl->getContractsInEffect();
  if (!CSD || CSD->isInvalidDecl())
    return;
  const FunctionDecl *Owner = OldDecl->getContractsOwner();
  PostconditionParamUseCollector Collector(Owner);
  for (ContractStmt *CS : CSD->postconditions())
    Collector.TraverseStmt(CS);

  for (const auto &[Idx, Use] : Collector.Used) {
    if (Idx >= NewDecl->getNumParams())
      continue;
    const ParmVarDecl *P = NewDecl->getParamDecl(Idx);
    QualType T = P->getOriginalType();
    // A dependent type is judged on instantiation (diagnoseRedeclParamConst),
    // and a pack does not correspond by index.
    if (T->isDependentType() || T->isReferenceType() || P->isParameterPack())
      continue;
    ParamReferenceChecker::DiagSelector Selector =
        ParamReferenceChecker::DS_None;
    if (T->isArrayType() || T->isArrayParameterType())
      Selector = ParamReferenceChecker::DS_Array;
    else if (T->isFunctionType())
      Selector = ParamReferenceChecker::DS_Function;
    else if (!T.isConstQualified())
      Selector = ParamReferenceChecker::DS_NotConst;
    if (Selector == ParamReferenceChecker::DS_None)
      continue;
    // The redeclaration may leave the parameter unnamed; then name it as the
    // postcondition does.
    const IdentifierInfo *Name =
        P->getIdentifier() ? P->getIdentifier() : Use.Parm->getIdentifier();
    Diag(P->getTypeSpecStartLoc(),
         diag::err_contract_postcondition_parameter_type_invalid)
        << Name << Selector;
    Diag(Use.Loc, diag::note_contract_postcondition_parameter_use);
  }
}

// The parameters a coroutine's postconditions odr-use.
namespace {
/// Finds an odr-use of a non-reference parameter of FD in a postcondition.
class CoroutineParamUseFinder
    : public PostconditionOdrUseVisitor<CoroutineParamUseFinder> {
  const FunctionDecl *FD;

public:
  llvm::SmallVector<const ParmVarDecl *, 4> Found;

  explicit CoroutineParamUseFinder(const FunctionDecl *FD) : FD(FD) {}

  bool VisitDeclRefExpr(DeclRefExpr *E) {
    // A reference parameter is fine: [dcl.fct.def.coroutine]/5 binds its copy
    // to the same object.
    const auto *PVD = dyn_cast_if_present<ParmVarDecl>(E->getDecl());
    if (!PVD || !isOwnValueParmOdrUse(FD, PVD, E))
      return true;
    if (!llvm::is_contained(Found, PVD))
      Found.push_back(PVD);
    return true;
  }
};
} // namespace

void Sema::diagnoseCoroutinePostconditionParams(FunctionDecl *FD) {
  const ContractSpecifierDecl *CSD = FD->getContractsInEffect();
  if (!CSD)
    return;

  // [dcl.contract.func] requires a non-reference parameter odr-used in a
  // postcondition to be const, and [dcl.fct.def.coroutine]/5 makes the
  // coroutine's copy of such a parameter direct-initialized from an xvalue of
  // the UNQUALIFIED type -- which cannot be formed from a const parameter.
  // The two cannot both be satisfied, and [dcl.fct.def.coroutine] says so
  // directly: "An odr-use of a non-reference parameter in a postcondition
  // assertion of a coroutine is ill-formed."
  //
  // So the non-const spelling is rejected by the const rule and the const
  // spelling by this one; there is no third.  A precondition is unaffected,
  // being outside the const rule.
  // The predicates name the parameters of the declaration that owns them,
  // which a definition omitting the contracts is not; diagnose this one's.
  CoroutineParamUseFinder Finder(FD->getContractsOwner());
  for (auto *CS : CSD->postconditions())
    Finder.TraverseStmt(CS);

  for (const ParmVarDecl *OwnerPVD : Finder.Found) {
    const ParmVarDecl *PVD = FD->getCorrespondingParam(OwnerPVD);
    Diag(PVD->getLocation(), diag::err_contract_coroutine_postcondition_param)
        << getParamNameForDiag(FD, PVD->getFunctionScopeIndex());
    Diag(PVD->getLocation(), diag::note_contract_coroutine_postcondition_param);
    FD->setInvalidDecl();
  }
}

void Sema::DiagnoseContractOnDeletedOrDefaulted(FunctionDecl *FD) {
  if (!FD->hasContracts())
    return;
  bool Deleted = FD->isDeletedAsWritten();
  if (!Deleted && !(FD->isExplicitlyDefaulted() && FD->isFirstDecl()))
    return;
  Diag(FD->getLocation(), diag::err_contract_on_deleted_or_defaulted)
      << !Deleted << FD;
}

/// [dcl.contract.func]: a virtual function shall not have a
/// function-contract-specifier-seq.  True if \p FD is one, which is then
/// diagnosed -- once, where a member of a class template is virtual already
/// in its pattern.
static bool diagnoseContractOnVirtualFunction(Sema &S, FunctionDecl *FD,
                                              bool IsInstantiation) {
  const auto *MD = dyn_cast<CXXMethodDecl>(FD);
  if (!MD || !MD->isVirtual())
    return false;
  // P3097 allows contracts on a virtual function.
  if (S.getLangOpts().ContractsP3097)
    return false;
  const auto *Pattern = dyn_cast_if_present<CXXMethodDecl>(
      IsInstantiation ? FD->getTemplateInstantiationPattern() : nullptr);
  if (Pattern && Pattern->isVirtual())
    return true;
  S.Diag(FD->getLocation(), diag::err_contract_on_virtual_function) << FD;
  // P3097: name the flag that allows it.
  S.Diag(FD->getLocation(), diag::note_contract_on_virtual_function_p3097);
  return true;
}

void Sema::CheckFunctionContracts(FunctionDecl *FD, bool IsDefinition,
                                  bool IsInstantiation) {
  assert(FD && FD->hasContracts() &&
         "only functions with contracts are checked");

  DiagnoseContractOnDeletedOrDefaulted(FD);
  if (diagnoseContractOnVirtualFunction(*this, FD, IsInstantiation))
    return;

  // [temp.deduct.guide]: a deduction guide is not a function, and its
  // grammar has no function-contract-specifier-seq.
  if (isa<CXXDeductionGuideDecl>(FD)) {
    Diag(FD->getContracts()->getLocation(),
         diag::err_contract_on_deduction_guide);
    return;
  }

  // [dcl.contract.func]: the parameters the postconditions odr-use.
  diagnoseParamTypes(*this, FD, FD->getContracts());
}

void Sema::InstantiateFunctionContractsOnUse(
    SourceLocation PointOfInstantiation, FunctionDecl *Function) {
  if (!getLangOpts().Contracts)
    return;

  // Why this exists is on its declaration.  Among what a never-substituted
  // predicate escapes is [dcl.contract.func]/7, the rule that a non-reference
  // parameter odr-used by a postcondition be const.

  // Only for template instantiations: the pattern must carry contracts, and
  // the instantiation must not already have a substituted specifier of its own
  // (e.g. because its definition was instantiated first), in which case there
  // is nothing to do.
  //
  // Two states mean "not yet substituted".  A member of a class template
  // instantiation is handed the pattern's own (dependent) specifier as a
  // placeholder by VisitCXXMethodDecl -- and it may have come from any
  // declaration on the pattern's redeclaration chain, not necessarily
  // PatternDecl, hence holdsPatternContractSpecifier.  A function template
  // specialization formed by deduction, on the other hand, simply has NO
  // contracts until its definition is instantiated, so the placeholder must
  // not be required here: requiring it makes this a no-op for a
  // declaration-only function template, which is the [dcl.contract.func]/9
  // case above.
  const FunctionDecl *PatternDecl = Function->getTemplateInstantiationPattern();
  if (!PatternDecl || !PatternDecl->hasContractsInEffect())
    return;
  if (Function->getContracts() &&
      !holdsPatternContractSpecifier(Function, PatternDecl))
    return;
  if (Function->isInvalidDecl() || Function->isDependentContext())
    return;

  // Guard against recursive / re-entrant instantiation.
  // [dcl.contract.func]: contract assertions are not part of the immediate
  // context during substitution.
  NonSFINAEContext _(*this);
  InstantiatingTemplate Inst(*this, PointOfInstantiation, Function);
  if (Inst.isInvalid())
    return;

  // Break cycles between contracts.  Substituting a predicate odr-uses what it
  // calls, so two functions whose predicates call each other ask for each
  // other's contracts without end.  Whichever request came first is still on
  // the stack and will set this function's contracts when it returns, so the
  // re-entrant one has nothing to add.
  if (!ContractInstantiationsInProgress.insert(Function).second)
    return;
  llvm::scope_exit LeaveInProgress(
      [&] { ContractInstantiationsInProgress.erase(Function); });

  Sema::ContextRAII SavedContext(*this, Function);

  // Substitute in a function scope and an expression evaluation context of our
  // own, rather than borrowing whatever the odr-use happened to occur in.
  //
  // This runs from MarkFunctionReferenced, so it is reachable while some
  // *other* function's contract predicate is still being transformed: that
  // predicate odr-uses a function which itself has contracts, and lands right
  // here.  PushContractScope records its state on getCurFunction() and asserts
  // that scope is not already inside a contract -- which the enclosing
  // function's scope is.  The two functions are unrelated, and neither should
  // see the other's scope, so give this substitution its own.
  //
  // The expression evaluation context matters for the same reason: entering
  // Function resets the immediate-function-context tracking, so a predicate
  // substituted from inside a consteval function's contract does not inherit
  // that function's immediate context.
  //
  // A lambda's call operator gets the lambda's own scope instead, rebuilt
  // from its closure type, as for its exception specification: a predicate
  // may name the lambda's captures, and capturing finds them only in a
  // lambda scope.  This path is reached for one before its body is
  // instantiated (which would otherwise provide that scope) when the
  // call operator's return type is not deduced, so that a call can be formed
  // without the definition.
  LocalInstantiationScope Scope(*this);

  MultiLevelTemplateArgumentList TemplateArgs = getTemplateInstantiationArgs(
      Function, Function->getLexicalDeclContext(), /*Final=*/false,
      /*Innermost=*/std::nullopt, /*RelativeToPrimary=*/false, PatternDecl);

  const bool IsLambda = isLambdaCallOperator(Function);
  std::optional<LambdaScopeForCallOperatorInstantiationRAII> LambdaScope;
  if (IsLambda)
    LambdaScope.emplace(*this, Function, TemplateArgs, Scope,
                        /*ShouldAddDeclsFromParentScope=*/false);
  else
    PushFunctionScope();
  PushExpressionEvaluationContextForFunction(
      ExpressionEvaluationContext::PotentiallyEvaluated, Function);
  llvm::scope_exit LeaveFunctionScope([&] {
    PopExpressionEvaluationContext();
    if (!IsLambda)
      PopFunctionScopeInfo();
  });

  // Make the instantiated parameters visible so the contract predicate's
  // references resolve to this function's own parameters.
  if (addInstantiatedParametersToScope(Function, PatternDecl, Scope,
                                       TemplateArgs))
    return;

  // And a lambda's init-captures, which the predicate names as the pattern's.
  // Their instantiations are the closure type's captures, which a closure
  // type still being instantiated does not have yet.
  if (IsLambda) {
    const CXXRecordDecl *Closure = cast<CXXMethodDecl>(Function)->getParent();
    const CXXRecordDecl *ClosurePattern =
        cast<CXXMethodDecl>(PatternDecl)->getParent();
    if (Closure->capture_size() || !ClosurePattern->capture_size())
      if (addInstantiatedCapturesToScope(Function, PatternDecl, Scope,
                                         TemplateArgs))
        return;
  }

  InstantiateContractSpecifier(PointOfInstantiation, Function, PatternDecl,
                               TemplateArgs);
}

bool Sema::holdsPatternContractSpecifier(const FunctionDecl *Instantiation,
                                         const FunctionDecl *Pattern) {
  const ContractSpecifierDecl *CSD = Instantiation->getContracts();
  if (!CSD)
    return false;
  for (const FunctionDecl *RD : Pattern->redecls())
    if (RD->getContracts() == CSD)
      return true;
  return false;
}

void Sema::InstantiateContractSpecifier(
    SourceLocation PointOfInstantiation, FunctionDecl *Instantiation,
    const FunctionDecl *Pattern,
    const MultiLevelTemplateArgumentList &TemplateArgs) {

  // The pattern's contracts may be those of another declaration of the
  // template, which the pattern (its definition, say) omits.  Their
  // predicates name that declaration's parameters, which the enclosing
  // LocalInstantiationScope maps as it maps Pattern's: it keys a parameter by
  // the corresponding one of the first declaration.
  ContractSpecifierDecl *PatternCSD = Pattern->getContractsInEffect();
  if (!PatternCSD)
    return;

  // Idempotent: at class-template instantiation the member is given a
  // pattern's own (dependent) contract specifier as a placeholder
  // (VisitCXXMethodDecl).  Once we have replaced it with a substituted
  // specifier, the instantiation carries a ContractSpecifierDecl that belongs
  // to no redeclaration chain, so there is nothing more to do.  This lets the
  // contracts be instantiated on-demand at the point of an odr-use (see
  // InstantiateVirtualFunctionContractsOnUse) without being re-substituted
  // when the function's definition is later instantiated.
  //
  // Ask the whole chain, not just PatternCSD: for a member declared in-class
  // and defined out-of-line repeating the contracts, the placeholder comes
  // from the declaration while PatternCSD is the definition's own, so
  // comparing against PatternCSD alone reads the placeholder as
  // already-substituted and leaves the instantiation holding a predicate that
  // references the *pattern's* parameters -- which CodeGen then trips over.
  if (Instantiation->getContracts() &&
      !holdsPatternContractSpecifier(Instantiation, Pattern))
    return;

  // [dcl.contract.func]: contract assertions are not part of the immediate
  // context during substitution.
  NonSFINAEContext _(*this);

  auto *Method = const_cast<CXXMethodDecl *>(
      dyn_cast_if_present<CXXMethodDecl>(Instantiation));

  Sema::ContextRAII SavedContext(*this, Instantiation);
  // A function's preconditions and postconditions are not its function-body
  // ([dcl.contract.func]), so an immediate invocation in them never makes the
  // function immediate-escalating ([expr.const]): one that is not a constant
  // expression is ill-formed, in a specialization as in a non-template
  // function.
  llvm::SaveAndRestore NotEscalating(
      currentEvaluationContext().InImmediateEscalatingFunctionContext, false);
  Sema::CXXThisScopeRAII ThisScope(
      SemaRef, Method ? Method->getParent() : nullptr,
      Method ? Method->getMethodQualifiers() : Qualifiers{},
      Method != nullptr);

  LocalInstantiationScope Scope(*this, true);

  // If the substitution discards every contract (SetTransformedContracts),
  // the instantiation's contracts are cleared rather than left alone.  Leaving
  // them would leave the instantiation pointing at the pattern's dependent
  // contract specifier (the placeholder installed at class-template
  // instantiation), so downstream consumers would emit the pattern's
  // discarded contract and reference the pattern's parameters (crashing in
  // CodeGen).  A null specifier makes hasContracts() false, so no check is
  // emitted; the on-use re-entry guard also treats a null specifier as
  // "already resolved".
  if (!SetTransformedContracts(
          Instantiation, PatternCSD->contracts(), PatternCSD->getLocation(),
          [&](ContractStmt *CS) { return SubstStmt(CS, TemplateArgs); }))
    return;

  if (!Instantiation->isDependentContext())
    CheckFunctionContracts(Instantiation, /*IsDefinition=*/false,
                           /*IsInstantiation=*/true);
}

ContractSpecifierDecl *Sema::SetTransformedContracts(
    FunctionDecl *FD, ArrayRef<ContractStmt *> Contracts, SourceLocation Loc,
    llvm::function_ref<StmtResult(ContractStmt *)> Transform) {
  SmallVector<ContractStmt *> NewContracts;
  for (auto [Index, CS] : llvm::enumerate(Contracts)) {
    // The lambda-expressions in each specifier are numbered within it, at
    // the position the specifier was written at.
    ContractSpecifierManglingRAII Mangling(*this, FD, Index);
    StmtResult NewStmt = Transform(CS);
    if (NewStmt.isInvalid())
      NewContracts.push_back(
          BuildInvalidContractStmt(CS->getContractKind(), CS->getKeywordLoc()));
    // dyn_cast, not ActionResult::getAs, which is a static_cast: a contract
    // the transform discards comes back as a NullStmt and must be dropped,
    // not stored as a bogus ContractStmt.
    else if (auto *NewCS = dyn_cast_if_present<ContractStmt>(NewStmt.get()))
      NewContracts.push_back(NewCS);
  }

  // Every contract discarded is not an error: the function simply has no
  // contracts, and a specifier has at least one.
  if (NewContracts.empty()) {
    FD->setContracts(nullptr);
    return nullptr;
  }
  auto *CSD = ContractSpecifierDecl::Create(Context, FD, Loc, NewContracts);
  FD->setContracts(CSD);
  return CSD;
}

/// ActOnFinishContractSpecifierSequence - This is called after a
/// contract-specifier-seq has been parsed.
ContractSpecifierDecl *
Sema::ActOnFinishContractSpecifierSequence(ArrayRef<ContractStmt *> Contracts,
                                           SourceLocation Loc) {
  assert(!Contracts.empty() && "Expected at least one contract");

  return ContractSpecifierDecl::Create(Context, CurContext, Loc, Contracts);
}

Expr *Sema::BuildInvalidContractCondition(SourceLocation Begin,
                                          SourceLocation End) {
  // ContractStmt requires a condition, and CreateRecoveryExpr makes none
  // under -fno-recovery-ast.
  ExprResult Recovery = CreateRecoveryExpr(Begin, End, {}, Context.BoolTy);
  if (Recovery.isUsable())
    return Recovery.get();
  return CXXBoolLiteralExpr::Create(Context, true, Context.BoolTy, Begin);
}

ContractStmt *Sema::BuildInvalidContractStmt(ContractKind CK,
                                             SourceLocation KeywordLoc) {
  Expr *Cond = BuildInvalidContractCondition(KeywordLoc, KeywordLoc);
  ContractStmt *CS = ContractStmt::Create(Context, CK, KeywordLoc, Cond);
  CS->setInvalid();
  return CS;
}

void Sema::ActOnLateParsedFunctionContracts(FunctionDecl *FD,
                                            bool IsDefinition) {
  FunctionDecl *Prev = FD->getPreviousDecl();
  // As MergeFunctionDecl does for contracts parsed with the declarator, a
  // redeclaration whose contracts differ is invalid and goes no further.
  if (Prev && !FD->isInvalidDecl() &&
      CheckEquivalentContractSequence(Prev, FD)) {
    FD->setInvalidDecl();
    return;
  }
  ActOnContractsOnFinishFunctionDecl(FD, IsDefinition);
  if (!IsDefinition && Prev && !FD->isInvalidDecl())
    CheckPostconditionParamsOnRedecl(Prev, FD);
}

/// A definition that omits its function's contracts does not name its own
/// parameters in them, but the contracts read those parameters whenever it is
/// called, so a parameter they name is used (no -Wunused-parameter).
static void markParamsNamedInContractsReferenced(const FunctionDecl *Owner,
                                                 const FunctionDecl *FD) {
  struct Finder : RecursiveASTVisitor<Finder> {
    const FunctionDecl *Owner, *FD;
    Finder(const FunctionDecl *Owner, const FunctionDecl *FD)
        : Owner(Owner), FD(FD) {}
    bool VisitDeclRefExpr(DeclRefExpr *E) {
      if (auto *PVD = dyn_cast<ParmVarDecl>(E->getDecl());
          PVD && PVD->getDeclContext() == Owner)
        const_cast<ParmVarDecl *>(FD->getCorrespondingParam(PVD))
            ->setReferenced();
      return true;
    }
  } F(Owner, FD);
  F.TraverseDecl(Owner->getContracts());
}

void Sema::ActOnContractsOnFinishFunctionDecl(FunctionDecl *FD,
                                              bool IsDefinition) {
  // Checked with the contracts, once the parser attaches them.
  if (FunctionContractsPending)
    return;

  // [temp.expl.spec]p12
  // ... and function-contract-specifier appearing in the declaration of a
  // template have no effect on an explicit specialization of
  // that template.
  //
  // An explicit specialization inherits from an earlier declaration of that
  // same specialization that has contracts -- not from the declaration an
  // implicit instantiation of the enclosing class template made for the
  // member, which carries the template's.  (The specialization kind cannot
  // tell them apart: it is shared by the whole redeclaration chain.)
  FunctionDecl *First = FD->getFirstDecl();
  // An explicit specialization of a member template of a class template
  // specialization is not marked by its specialization kind, but its chain
  // starts the same way, with the member template the class specialization
  // instantiated (which is marked a member specialization); that
  // declaration's contracts are the primary template's, not its own.
  if (FD->getTemplateSpecializationKind() == TSK_ExplicitSpecialization ||
      (FD->getDescribedFunctionTemplate() && First != FD &&
       isMemberTemplateSpecialization(First))) {
    First = FD;
    for (FunctionDecl *P = FD->getPreviousDecl(); P; P = P->getPreviousDecl()) {
      auto *RD = dyn_cast<CXXRecordDecl>(P->getLexicalDeclContext());
      if (RD && RD->getTemplateSpecializationKind() == TSK_ImplicitInstantiation)
        continue;
      if (P->hasContracts()) {
        First = P;
        break;
      }
    }
  }

  // If the new declaration/definition doesn't have contracts, and its previous
  // declarations didn't have contracts or it's a specialization which doesn't
  // inherit the contracts, then there's nothing to do.

  if (!FD->hasContracts() && !First->hasContracts()) {
    return;
  }

  // A naked function has no prologue or epilogue in which a contract
  // assertion could be evaluated, and its parameters cannot be named
  // outside inline assembly.  Checked here, where the
  // declaration's attributes are known, for the declaration introducing the
  // contracts and for any later one that adds the attribute.
  if (const auto *NA = FD->getAttr<NakedAttr>()) {
    Diag(NA->getLocation(), diag::err_contract_on_naked_function) << FD;
    return;
  }

  // A definition that omits the contracts of the declaration introducing them
  // gets no copy of its own: they stay with that declaration, whose
  // parameters constant evaluation and code generation map to the
  // definition's (FunctionDecl::getContractsInEffect).  An instantiation gets
  // its own, substituted from the pattern that owns them.  The definition's
  // parameters are still subject to the rules the contracts impose on every
  // declaration, and are used by them.
  if (First->hasContracts() && !FD->hasContracts()) {
    assert(First->getContracts() == FD->getContractsInEffect() &&
           "the contracts in effect are those of the introducing declaration");
    if (IsDefinition && !FD->isTemplateInstantiation() &&
        !FD->isInvalidDecl()) {
      diagnoseParamTypes(*this, FD, First->getContracts());
      markParamsNamedInContractsReferenced(First, FD);
    }
    return;
  }

  if (!FD->hasContracts())
    return;

  assert(FD->hasContracts() && "only functions with contracts are checked");

  ContractSpecifierDecl *CSD = FD->getContracts();

  if (!FD->isTemplateInstantiation()) {
    // Note: IsInstantiation here means whether we're calling during the
    // instantiation of the contract specifier, rather than whether the FD
    // declares a function instantiation.
    CheckFunctionContracts(FD, IsDefinition, /*IsInstantiation=*/false);
  }

  // When the declared return type of a non-templated function contains a
  // placeholder type, a postcondition-specifier with a result-name-introducer
  // shall be present only on a definition.
  if (CSD->hasInventedPlaceholderTypes() && !FD->isTemplateInstantiation() &&
      !FD->isTemplated()) {
    if (!IsDefinition && !FD->isThisDeclarationADefinition()) {
      Diag(CSD->getCanonicalResultName()->getLocation(),
           diag::err_contract_result_name_deduced_non_definition)
          << CSD->getCanonicalResultName();
      Diag(FD->getReturnTypeSourceRange().getBegin(),
           diag::note_contract_function_return_type)
          << FD->getReturnTypeSourceRange();
      for (auto *RND : CSD->result_names())
        RND->setInvalidDecl(true);
    }
  }
}

// Rebuilding contracts once a placeholder return type is deduced.
namespace {

/// Rebuilds a contract specifier once the return type it names as a
/// placeholder is deduced (RebuildContractsWithPlaceholderReturnType);
/// AlwaysRebuild forces a fresh copy of every node rather than reusing
/// unchanged ones.
struct RebuildFunctionContracts
    : public TreeTransform<RebuildFunctionContracts> {
  bool IsAlwaysRebuild = false;
  bool AlwaysRebuild() const { return IsAlwaysRebuild; }
  /// A lambda's copy replaces it, and keeps the number it was given when the
  /// predicate was parsed.
  bool ReplacingOriginal() const { return true; }

  RebuildFunctionContracts(Sema &S, bool Rebuild = false)
      : TreeTransform<RebuildFunctionContracts>(S), IsAlwaysRebuild(Rebuild) {}

  /// The function whose own local variables the predicates may declare -- in
  /// a GNU statement expression, which only a lambda's contract can contain
  /// -- and whose predicates' lambdas may declare theirs.  Null when no such
  /// variable can occur.
  const DeclContext *LocalsOf = nullptr;

  /// A lambda in a predicate naming a result name of placeholder type was
  /// made dependent (Sema::ActOnLambdaExpressionAfterIntroducer); its copy,
  /// built with the deduced type, is dependent only if its context makes it
  /// so.
  CXXRecordDecl::LambdaDependencyKind
  ComputeLambdaDependency(LambdaScopeInfo *LSI) {
    return CXXRecordDecl::LDK_Unknown;
  }

  /// A local variable declared in a predicate gets a copy whose type and
  /// initializer are rebuilt with the rest of it.  The default keeps the
  /// original declaration, whose initializer may name a result name of the
  /// placeholder type this rebuild exists to replace, and that type would
  /// then reach code generation undeduced.  A local of a lambda in the
  /// predicate gets one in the copy of the lambda's call operator, being
  /// built now; kept, it would be a variable of the original lambda, which
  /// the copy could name only by capturing it.
  Decl *TransformDefinition(SourceLocation Loc, Decl *D) {
    auto *OldVar = dyn_cast<VarDecl>(D);
    if (!LocalsOf || !OldVar || !OldVar->hasLocalStorage() ||
        isa<ParmVarDecl>(OldVar))
      return TreeTransform::TransformDefinition(Loc, D);
    DeclContext *NewDC = OldVar->getDeclContext();
    if (NewDC != LocalsOf) {
      if (!isLambdaCallOperator(NewDC) || !LocalsOf->Encloses(NewDC) ||
          !isLambdaCallOperator(SemaRef.CurContext))
        return TreeTransform::TransformDefinition(Loc, D);
      NewDC = SemaRef.CurContext;
    }

    TypeSourceInfo *TSI =
        getDerived().TransformType(OldVar->getTypeSourceInfo());
    if (!TSI)
      return nullptr;
    VarDecl *NewVar = nullptr;
    if (auto *OldDD = dyn_cast<DecompositionDecl>(OldVar)) {
      SmallVector<BindingDecl *, 8> NewBindings;
      for (BindingDecl *OldBD : OldDD->bindings()) {
        auto *NewBD = BindingDecl::Create(
            SemaRef.Context, NewDC, OldBD->getLocation(),
            OldBD->getIdentifier(), SemaRef.Context.DependentTy);
        NewDC->addHiddenDecl(NewBD);
        transformedLocalDecl(OldBD, {NewBD});
        NewBindings.push_back(NewBD);
      }
      NewVar = DecompositionDecl::Create(
          SemaRef.Context, NewDC, OldDD->getInnerLocStart(),
          OldDD->getLocation(), OldDD->getEndLoc(), TSI->getType(), TSI,
          OldDD->getStorageClass(), NewBindings);
    } else {
      NewVar = VarDecl::Create(
          SemaRef.Context, NewDC, OldVar->getInnerLocStart(),
          OldVar->getLocation(), OldVar->getIdentifier(), TSI->getType(), TSI,
          OldVar->getStorageClass());
    }
    NewVar->setConstexpr(OldVar->isConstexpr());
    NewDC->addHiddenDecl(NewVar);
    transformedLocalDecl(OldVar, {NewVar});

    if (Expr *OldInit = OldVar->getInit()) {
      ExprResult Init = getDerived().TransformInitializer(
          OldInit, OldVar->getInitStyle() == VarDecl::CallInit);
      if (Init.isInvalid())
        NewVar->setInvalidDecl();
      else
        SemaRef.AddInitializerToDecl(NewVar, Init.get(),
                                     OldVar->isDirectInit());
    } else {
      SemaRef.ActOnUninitializedDecl(NewVar);
    }
    if (auto *NewDD = dyn_cast<DecompositionDecl>(NewVar);
        NewDD && !NewDD->isInvalidDecl())
      SemaRef.CheckCompleteVariableDeclaration(NewDD);
    return NewVar;
  }
};

} // namespace

DeclResult Sema::RebuildContractsWithPlaceholderReturnType(FunctionDecl *FD) {

  ContractSpecifierDecl *CSD = FD->getContracts();
  assert(CSD && CSD->hasInventedPlaceholderTypes() &&
         "Cannot rebuild contracts without placeholders");
  if (FD->isInvalidDecl() || CSD->isInvalidDecl()) {
    CSD->setInvalidDecl(true);
    return DeclResult(/*IsInvalid*/ true);
  }

  RebuildFunctionContracts Rebuilder(*this, true);
  Rebuilder.LocalsOf = FD;
  // Not the function-body: no immediate escalation (as in
  // InstantiateContractSpecifier).
  llvm::SaveAndRestore NotEscalating(
      currentEvaluationContext().InImmediateEscalatingFunctionContext, false);

  QualType Replacement;
  auto CheckFunctionReturnType = [&](SourceLocation Loc) -> bool {
    if (!Replacement.isNull())
      return false;

    if (FD->getReturnType()->isUndeducedType()) {
      assert(!FD->isInvalidDecl() &&
             "an invalid function has no undeduced return type to wait for");
      assert(!CSD->isInvalidDecl() &&
             "an invalid specifier has no placeholder to rebuild");
      // DeduceReturnType emits its own diagnostic on failure.
      if (DeduceReturnType(FD, Loc, true))
        return true;
    }
    assert(!FD->getReturnType()->isUndeducedType() &&
           "the return type is deduced by now");
    Replacement = FD->getReturnType();
    return false;
  };

  SmallVector<
      std::pair<ContractResultBindingDecl *, ContractResultBindingDecl *>>
      Transformed;

  for (auto *RND : FD->getContracts()->result_names()) {
    if (Replacement.isNull()) {
      if (CheckFunctionReturnType(RND->getLocation())) {
        FD->setInvalidDecl(true);
        return DeclResult(/*IsInvalid*/ true);
      }
    }
    assert(!Replacement.isNull() && "every placeholder has a replacement");
    auto *NewRND = ActOnResultNameDeclarator(
        ContractKind::Post, nullptr, Replacement, RND->getLocation(),
        RND->getIdentifier(), RND->getFunctionScopeDepth());
    Transformed.emplace_back(RND, NewRND);
  }

  for (auto [K, V] : Transformed)
    Rebuilder.transformedLocalDecl(K, {V});

  ContractSpecifierDecl *NewCSD = SetTransformedContracts(
      FD, FD->contracts(), FD->getContracts()->getLocation(),
      [&](ContractStmt *CS) { return Rebuilder.TransformContractStmt(CS); });
  if (!NewCSD)
    return DeclResult(/*IsInvalid*/ false);
  if (NewCSD->isInvalidDecl())
    FD->setInvalidDecl();
  return NewCSD;
}

/// Once a definition's body is complete, a placeholder return type its
/// contracts name (a result name's type) is deduced, so the contracts are
/// rebuilt with the deduced type (RebuildContractsWithPlaceholderReturnType).
void Sema::ActOnContractsOnFinishFunctionBody(FunctionDecl *Def) {
  assert(Def && "the function has a definition");
  // If we had a deduced return type on a non-template function, we can now
  // attempt to deduce the return type and rebuild the contracts with the
  // deduced return type.
  if (Def->hasContracts() && !Def->isDependentContext() &&
      Def->getContracts()->hasInventedPlaceholderTypes()) {
    assert((Def->isThisDeclarationADefinition() ||
            Def->isTemplateInstantiation()) &&
           "Wrong declaration passed?");

    DeclResult Res = RebuildContractsWithPlaceholderReturnType(Def);
    if (Res.isInvalid()) {
      Def->setInvalidDecl(true);
      return;
    }
    // Null when the rebuild discarded every contract (SetTransformedContracts);
    // it has already cleared the specifier.
    if (auto *NewCSD = dyn_cast_if_present<ContractSpecifierDecl>(Res.get())) {
      Def->setContracts(NewCSD);
      if (NewCSD->isInvalidDecl())
        Def->setInvalidDecl(true);
      else if (!Def->isInvalidDecl())
        CheckFunctionContracts(Def, /*IsDefinition=*/true,
                               /*IsInstantiation=*/false);
    }
  }
}

bool Sema::isUsageAcrossContract(const ValueDecl *VD) {
  // There's no contract scope anywhere above us.
  if (!getCurrentContractEntry())
    return false;

  // Fast Path: We're in an immediate contract assertion expression evaluation
  // context.
  if (isDirectlyInContractPredicate())
    return true;

  // A variable that needs no capture to be named is visible everywhere, so
  // there is nothing to walk: if a contract scope is current at all, naming it
  // here is a use from inside a predicate.  That covers both a variable that
  // is not local to a function AND a local one with static or thread storage
  // duration.
  //
  // The intervening-scope walk below exists to decide the case those exclude:
  // a variable an intervening lambda may have COPY-CAPTURED, where which
  // object is named depends on the captures in between.  A local static is
  // never captured, so putting it through that walk would ask a question with
  // no answer: it would be constified when named directly in a predicate (the
  // fast path above) and not when named from inside a lambda there.
  //
  // The non-local half must answer true as well: P2900R9 constifies every
  // variable, not only those with automatic storage duration, so
  // namespace-scope variables, thread_locals and static data members named in
  // a predicate are across the contract too.
  if (const auto *Var = dyn_cast<VarDecl>(VD))
    if (!Var->isLocalVarDeclOrParm() ||
        Var->getStorageDuration() == SD_Static ||
        Var->getStorageDuration() == SD_Thread)
      return true;
  if (const auto *BD = dyn_cast<BindingDecl>(VD))
    if (const auto *DD = BD->getDecomposedDecl())
      if (!DD->isLocalVarDeclOrParm() ||
          DD->getStorageDuration() == SD_Static ||
          DD->getStorageDuration() == SD_Thread)
        return true;
  // Nor is a template parameter captured.
  if (isa<NonTypeTemplateParmDecl>(VD))
    return true;

  // Nothing has pushed a function scope, so there is no scope stack to walk
  // and nothing can lie between this use and the contract.  A contract scope
  // is current -- checked at the top -- so the use is inside a predicate.
  //
  // A function's contracts are late-parsed (ParseContracts.cpp, CES_Function),
  // which pushes a FunctionScopeInfo, so this is only a contract parsed where
  // it appears on a declarator that declares no function, which is diagnosed
  // and discarded.
  //
  // Reaching here at all requires an unevaluated operand in the predicate: the
  // isDirectlyInContractPredicate() fast path above answers every use that is
  // directly in the predicate.  A requires-expression is the case that gets
  // this far, and without this guard it walks off the bottom of the scope
  // stack and fails ScopeWalker::nextFuncScope's assertion.
  if (FunctionScopes.empty())
    return true;

  assert(VD && "only a declaration is asked about");
  return getInterveningContractEntry(*this, VD) != nullptr;
}

/// [expr.prim.id.unqual]/3+d
/// Within the predicate of a contract assertion C, an id-expression naming a
/// variable declared outside of C of object type T -- or of type "reference to
/// T", or a structured binding whose variable is declared outside of C -- has
/// type const T.  There is no storage-duration restriction: P2900R9 removed
/// one ("Made implicit const in contract predicates apply to all variables,
/// rather than just those with automatic storage duration"), and the
/// paragraph's own example opens with a namespace-scope `int n` and
/// `pre(++n) // error: attempting to modify const lvalue`.
ContractConstification Sema::getContractConstification(const ValueDecl *VD) {
  assert(VD && "only a declaration is asked about");
  const ContractScopeRecord *CSR = getCurrentContractEntry();

  // Only constify entities that are declared *outside* the contract predicate
  // and referenced across the contract boundary.  An entity declared *inside*
  // the predicate itself (e.g. a local of a lambda that appears in the
  // predicate) is not constified.
  //
  // ContextAtPush is the DeclContext active when the contract scope was
  // entered: the enclosing namespace/class for a function pre/post (parsed at
  // declarator stage), or the function itself for a body-level
  // contract_assert.  A predicate-local entity is one whose DeclContext is
  // *strictly* enclosed by ContextAtPush.  A parameter, result name, or local
  // of the contracted function has a DeclContext that is equal to (or
  // encloses) ContextAtPush, and must be constified -- so we must not treat the
  // equal case as "declared inside the predicate" (DeclContext::Encloses is
  // reflexive, hence the explicit !Equals).
  //
  // The enclosure test is only a proxy for "declared inside the predicate",
  // and it is the wrong proxy for a variable that is not local to a function:
  // a static data member's DeclContext is its CLASS, which the enclosing
  // namespace strictly encloses, so `void f() pre(++H::s)` read as though
  // `H::s` had been declared inside the predicate.  Nothing declared inside a
  // predicate is a non-local variable -- what can be declared there are the
  // parameters and locals of lambdas within it -- so exempt those from the
  // proxy entirely.  This also covers [expr.prim.id.qual]/5+a, which P2900
  // adds alongside the unqualified rule in the same words.
  if (!CSR)
    return CC_None;
  const auto *AsVar = dyn_cast<VarDecl>(VD);
  const bool NonLocalVar = AsVar && !AsVar->isLocalVarDeclOrParm();
  if (!NonLocalVar && CSR->ContextAtPush->Encloses(VD->getDeclContext()) &&
      !CSR->ContextAtPush->Equals(VD->getDeclContext()))
    return CC_None;

  // A local variable declared in a statement expression in the predicate is
  // declared inside C too, but a statement expression opens no DeclContext,
  // so the proxy above sees a local of the function.  While the contract is
  // being parsed or instantiated, a local variable declared after its keyword
  // can only be one of the predicate's own.  (The result name follows the
  // keyword too, and is not a VarDecl of this kind.)
  if (AsVar && AsVar->isLocalVarDecl() &&
      CSR->KeywordLoc.isValid() &&
      AsVar->getLocation().isValid() &&
      getSourceManager().isBeforeInTranslationUnit(CSR->KeywordLoc,
                                                   AsVar->getLocation()))
    return CC_None;

  // If there is no contract scope that encloses the current context, then we
  // don't need to constify the variable.
  if (getLastEnclosingContractScopeForContext(CurContext) == nullptr)
    return CC_None;

  // Make sure that there's a contract scope intervening between the current
  // context and the declaration of the variable. If there isn't, we don't need
  // to constify the variable.
  if (!isUsageAcrossContract(VD))
    return CC_None;

  // if the unqualified-id appears in the predicate of a contract assertion
  //  ([basic.contract]) and the entity is
  // ...

  // -- the result object of (possibly deduced, see [dcl.spec.auto]) type T of a
  // function
  //  call and the unqualified-id is the result name ([dcl.contract.res]) in a
  //  postcondition assertion,
  if (isa<ContractResultBindingDecl>(VD))
    return CC_ApplyConst;

  // -- a structured binding of type T whose corresponding variable is declared
  //  outside of C, or
  //
  // "Declared outside of C" is what the checks above already established, so
  // there is nothing further to test here: a binding of any storage duration
  // qualifies.
  if (isa<BindingDecl>(VD))
    return CC_ApplyConst;

  // -- a template parameter of type "reference to T", which names an object
  //  declared outside of C as a reference variable does ([expr.prim.id.unqual]
  //  example, `R' in the pre of f).
  if (auto *NTTP = dyn_cast<NonTypeTemplateParmDecl>(VD))
    if (NTTP->getType()->isReferenceType() &&
        NTTP->getType().getNonReferenceType()->isObjectType())
      return CC_ApplyConst;

  // -- a variable declared outside of C ...
  //
  // Any storage duration: a namespace-scope variable, a function-local static,
  // a thread_local and a static data member are all "a variable declared
  // outside of C".  Restricting this to automatic storage was P2900's pre-R9
  // rule.
  if (auto Var = dyn_cast<VarDecl>(VD)) {
    // ... of object type T, or
    if (Var->getType()->isObjectType())
      return CC_ApplyConst;

    // of type 'reference to T'
    if (Var->getType()->isReferenceType() &&
        Var->getType().getNonReferenceType()->isObjectType())
      return CC_ApplyConst;
  }

  return CC_None;
}

static const DeclContext *
walkUpDeclContextToThisOwner(const DeclContext *DC, bool AllowLambda = false) {
  while (DC) {
    if (isa<BlockDecl>(DC) || isa<EnumDecl>(DC) || isa<CapturedDecl>(DC) ||
        isa<RequiresExprBodyDecl>(DC) || isa<LinkageSpecDecl>(DC) ||
        (isa<CXXRecordDecl>(DC) && cast<CXXRecordDecl>(DC)->isLambda())) {
      DC = DC->getParent();
    } else if (!AllowLambda && isa<CXXMethodDecl>(DC) &&
               cast<CXXMethodDecl>(DC)->getOverloadedOperator() == OO_Call &&
               cast<CXXRecordDecl>(DC->getParent())->isLambda()) {
      DC = DC->getParent()->getParent();
    } else
      break;
  }
  return DC;
}

QualType Sema::adjustCXXThisTypeForContracts(QualType QT) {
  if (!getCurrentContractEntry())
    return QT;

  // 'this' is constified when it belongs to the same enclosing function,
  // class (for default member initializers), or namespace/TU (for eager
  // out-of-line member function contracts) as the active contract scope, and
  // not when we have entered an unrelated nested class or member function.
  const DeclContext *ContractContext =
      walkUpDeclContextToThisOwner(getCurrentContractEntry()->ContextAtPush);
  if (!ContractContext)
    return QT;
  const DeclContext *QTContext = walkUpDeclContextToThisOwner(CurContext);
  if (!QTContext)
    return QT;
  if (!ContractContext->Equals(QTContext))
    return QT;

  return Context.getPointerType(QT->getPointeeType().withConst());
}

namespace {
struct CaptureUsage {
  clang::LambdaCapture Capture;
  const ContractStmt *UsedInContract = nullptr;
  const Expr *UsageExpr = nullptr;
  SourceLocation UsageLoc = SourceLocation();

  CaptureUsage(clang::LambdaCapture Capture) : Capture(Capture) {}
};

/// Diagnoses a lambda's implicit captures that are odr-used only in contract
/// assertions (its own contracts or a contract_assert in its body), which
/// [expr.prim.lambda.capture] makes ill-formed.  Run once the lambda is
/// complete, since only then is it known whether a capture is used elsewhere.
struct LambdaCaptureChecker : RecursiveASTVisitor<LambdaCaptureChecker> {
  Sema &Actions;
  const LambdaExpr *const CurLambda = nullptr;
  const ContractStmt *CurContract = nullptr;

  // Note: The value `nullptr` is used to denote a capture of CXXThis.
  DenseMap<const ValueDecl *, CaptureUsage> Captures;

  // The entities the lambda captures explicitly, and those it names outside
  // its contract assertions without odr-using them (see VisitDeclRefExpr).
  DenseSet<const ValueDecl *> ExplicitCaptures;
  DenseSet<const ValueDecl *> NamedOutsideContracts;

  // Within an unevaluated operand, where `this` is not odr-used and so
  // captures nothing.  A DeclRefExpr or MemberExpr says so
  // itself (NOUR_Unevaluated); a CXXThisExpr does not.
  unsigned UnevaluatedDepth = 0;

  void observeUsage(const ValueDecl *VD, const Expr *E, SourceLocation Loc) {
    if (auto Pos = Captures.find(VD); Pos != Captures.end()) {
      if (!CurContract)
        Captures.erase(VD);
      else {
        auto &Usage = Pos->second;
        if (Usage.UsageExpr == nullptr ||
            (isa<LambdaExpr>(Usage.UsageExpr) && !isa<LambdaExpr>(E))) {
          Usage.UsedInContract = CurContract;
          Usage.UsageExpr = E;
          Usage.UsageLoc = Loc;
        }
      }
    }
  }

private:
  LambdaCaptureChecker(Sema &S, LambdaExpr *LE) : Actions(S), CurLambda(LE) {
    Init();
  }

  void Run() {
    // Traverse the lambdas function-level contracts and body to find the bad
    // captures.
    FunctionDecl *FD = CurLambda->getCallOperator();
    assert(FD->getBody() && "a lambda is checked once its body is parsed");
    if (FD->hasContracts())
      TraverseDecl(FD->getContracts());
    TraverseStmt(CurLambda->getBody());

    // Finally, diagnose any captures that still remain, since they do not have
    // any non-contract usages.
    for (auto &[Var, Bad] : Captures) {
      // We likely didn't see the usage because there was a intervening lambda
      // that captured by copy.
      if (Bad.UsedInContract == nullptr)
        continue;
      bool CapturesThis = Bad.Capture.capturesThis();
      auto *ND = cast_if_present<NamedDecl>(Var);
      Actions.Diag(CurLambda->getCaptureDefaultLoc(),
                   diag::err_contract_lambda_implicit_capture_only)
          << (int)CapturesThis << ND;
      SourceLocation UsageLoc = Bad.UsageLoc;
      Actions.Diag(UsageLoc, diag::note_contract_lambda_implicit_capture_usage)
          << (int)CapturesThis << ND;
      if (Bad.UsedInContract)
        Actions.Diag(Bad.UsedInContract->getBeginLoc(),
                     diag::note_contract_context);

      // Reaching here means the lambda has a capture-default (the capture is
      // implicit), so its introducer is never empty and the entity can always
      // be appended to the list as ", x" just inside the ']'.
      std::string Insertion =
          CapturesThis ? std::string(", this") : (", " + ND->getNameAsString());
      Actions.Diag(CurLambda->getIntroducerRange().getEnd(),
                   diag::note_contract_lambda_implicit_capture_explicit)
          << (int)CapturesThis << ND
          << FixItHint::CreateInsertion(
                 CurLambda->getIntroducerRange().getEnd(), Insertion);
    }
  }

  void Init() {
    // Collect all of the implicit captures of the lambda.
    // If the lambda capture hasn't been removed after traversing the tree then
    // that lambda capture is bad, and must be diagnosed as only being used
    // inside of a contract.
    for (auto C : CurLambda->captures()) {
      if (C.capturesThis() && C.isImplicit())
        Captures.insert({nullptr, {C}});
      if (!C.capturesVariable())
        continue;
      if (C.isExplicit()) {
        ExplicitCaptures.insert(C.getCapturedVar());
        continue;
      }
      Captures.insert({C.getCapturedVar(), {C}});
    }
  }

public:
  bool shouldVisitLambdaBody() const { return false; }

  bool TraverseContractStmt(ContractStmt *CS) {
    assert(CS->getCond() && "a contract has a predicate");
    const ContractStmt *Prev = CurContract;
    CurContract = CS;
    TraverseStmt(CS->getCond());
    CurContract = Prev;
    return true;
  }

  bool TraverseLambdaCapture(LambdaExpr *LE, const LambdaCapture *C,
                             Expr *Init) {
    return true;
  }

  bool TraverseLambdaExpr(LambdaExpr *LE) {
    assert(LE != CurLambda && "Revisiting the root lambda?");
    // Iterate over the captures of the nested lambda, and mark any of our
    // captures as having been seen outside of a contract. This assumes that the
    // inner lambda has a valid usage of the capture. If it doesn't, we'll
    // diagnose that separately.
    for (auto C : LE->captures()) {
      // A capture of a VLA's type carries the array's bound, which names no
      // entity: the array itself, and any variable the bound uses, are
      // captured as variables wherever they are named.  So it takes no part
      // in the rule, here or among the captures Init collects.
      if (C.capturesVLAType())
        continue;

      assert((C.capturesThis() || C.capturesVariable()) &&
             "the remaining captures are of this or a variable");
      observeUsage(C.capturesThis() ? nullptr : C.getCapturedVar(), LE,
                   C.getLocation());
    }
    return true;
  }

  bool VisitDeclRefExpr(DeclRefExpr *E) {
    auto *VD = dyn_cast<ValueDecl>(E->getDecl());
    if (!VD || E->isNonOdrUse() == NOUR_Unevaluated)
      return true;
    // [expr.prim.lambda.capture]: an entity potentially referenced in a
    // potentially-evaluated expression is implicitly captured by a lambda
    // with a capture-default, odr-use or not -- a constant named without an
    // odr-use too, though Clang forms no capture for it.  Named only in
    // contract assertions, it is captured only for them, which is
    // ill-formed as for any other capture.  The body is visited without
    // nested lambdas, so a reference to an enclosing variable here is one this
    // lambda captures.
    // Judged on instantiation in a template, where whether the reference is
    // an odr-use can depend on the arguments.
    if (E->isNonOdrUse() != NOUR_None && E->refersToEnclosingVariableOrCapture() &&
        CurLambda->getCaptureDefault() != LCD_None &&
        !CurLambda->getLambdaClass()->isDependentContext() &&
        !ExplicitCaptures.count(VD) && !Captures.count(VD)) {
      if (!CurContract)
        NamedOutsideContracts.insert(VD);
      else if (!NamedOutsideContracts.count(VD))
        Captures.insert({VD, {LambdaCapture(E->getExprLoc(),
                                            /*Implicit=*/true, LCK_ByCopy,
                                            VD)}});
    }
    observeUsage(VD, E, E->getExprLoc());
    return true;
  }

  bool VisitMemberExpr(MemberExpr *E) {
    if (E->isNonOdrUse() != NOUR_Unevaluated)
      observeUsage(nullptr, E, E->getExprLoc());
    return true;
  }

  bool VisitCXXThisExpr(CXXThisExpr *E) {
    if (!UnevaluatedDepth)
      observeUsage(nullptr, E, E->getExprLoc());
    return true;
  }

  // The unevaluated operands ([expr.context]).
  template <typename Fn> bool unevaluated(Fn F) {
    ++UnevaluatedDepth;
    bool Result = F();
    --UnevaluatedDepth;
    return Result;
  }
  bool TraverseUnaryExprOrTypeTraitExpr(UnaryExprOrTypeTraitExpr *E) {
    return unevaluated([&] {
      return RecursiveASTVisitor::TraverseUnaryExprOrTypeTraitExpr(E);
    });
  }
  bool TraverseCXXNoexceptExpr(CXXNoexceptExpr *E) {
    return unevaluated(
        [&] { return RecursiveASTVisitor::TraverseCXXNoexceptExpr(E); });
  }
  bool TraverseCXXTypeidExpr(CXXTypeidExpr *E) {
    if (E->isPotentiallyEvaluated())
      return RecursiveASTVisitor::TraverseCXXTypeidExpr(E);
    return unevaluated(
        [&] { return RecursiveASTVisitor::TraverseCXXTypeidExpr(E); });
  }
  bool TraverseRequiresExpr(RequiresExpr *E) {
    return unevaluated(
        [&] { return RecursiveASTVisitor::TraverseRequiresExpr(E); });
  }
  bool TraverseDecltypeTypeLoc(DecltypeTypeLoc TL, bool TraverseQualifier) {
    return unevaluated([&] {
      return RecursiveASTVisitor::TraverseDecltypeTypeLoc(TL,
                                                          TraverseQualifier);
    });
  }

public:
  static void Check(Sema &Actions, LambdaExpr *LE) {
    LambdaCaptureChecker Checker(Actions, LE);
    Checker.Run();
  }
};

} // namespace

void Sema::CheckLambdaCapturesForContracts(LambdaExpr *LE) {
  // Like the other contract hooks called from outside this file, decide here,
  // and cheaply, that there is nothing to do: without contracts there is no
  // contract assertion for a capture to be used in.
  if (!getLangOpts().Contracts)
    return;
  LambdaCaptureChecker::Check(*this, LE);
}

bool Sema::isInPredicateWithUndeducedResultName(const Scope *S) const {
  // A by-copy capture of such a result name would give a non-dependent
  // closure type a member of undeduced type, and a generic
  // lambda's call would be instantiated with it.  Every lambda in
  // the predicate is made dependent, whether or not it names the result
  // name: which it does is known only once the lambda is complete.
  for (; S; S = S->getParent()) {
    if (!S->isContractAssertScope())
      continue;
    for (const Decl *D : S->decls())
      if (const auto *RND = dyn_cast<ContractResultBindingDecl>(D);
          RND && RND->hasInventedPlaceholderType())
        return true;
  }
  return false;
}

bool Sema::isSubstitutingPredicateWithUndeducedResultName() const {
  // Lambdas in the predicate, at any depth, are transformed while the
  // postcondition's own contract scope is the innermost one.
  return !ContractScopeStack.empty() &&
         ContractScopeStack.back().UndeducedResultName;
}

bool Sema::isDirectlyInContractPredicate() const {
  auto *CR = getCurrentContractEntry();
  if (!CR)
    return false;

  // A requires-expression in the predicate has a body DeclContext of its own;
  // a use inside it is still directly in the predicate.
  return CR->ContextAtPush->Equals(walkStartContext(CurContext));
}

ArrayRef<Sema::ContractScopeRecord> Sema::getContractScopes() const {
  return llvm::ArrayRef(ContractScopeStack.begin(), ContractScopeStack.end());
}

const DeclContext *
Sema::ContractScopeRecord::getFunctionContext(bool AllowLambda) const {
  if (!ContextAtPush->isFunctionOrMethod() ||
      (isLambdaCallOperator(ContextAtPush) && !AllowLambda)) {
    const DeclContext *Owner =
        walkUpDeclContextToThisOwner(ContextAtPush, AllowLambda);
    return Owner && Owner->isFunctionOrMethod() ? Owner : nullptr;
  }
  return ContextAtPush;
}

const Sema::ContractScopeRecord *Sema::getCurrentContractEntry() const {
  auto EntryList = getContractScopes();
  if (EntryList.empty())
    return nullptr;
  return &EntryList.back();
}

Sema::ContractScopeRAII::ContractScopeRAII(Sema &S, ContractKind CK,
                                           ContractScopeOffset ScopeOffset,
                                           SourceLocation Loc)
    : S(S) {
  S.PushContractScope(CK, ScopeOffset, Loc);
}

Sema::ContractScopeRAII::~ContractScopeRAII() { S.PopContractScope(); }

void Sema::PushContractScope(ContractKind Kind, ContractScopeOffset ScopeOffset,
                             SourceLocation Loc) {
  ContractScopeRecord Record{};
  Record.Index = static_cast<unsigned>(ContractScopeStack.size());
  Record.Kind = Kind;
  Record.ScopeOffset = ScopeOffset;
  Record.KeywordLoc = Loc;
  Record.ContextAtPush = CurContext;
  Record.PreviousCXXThisType = CXXThisTypeOverride;
  Record.FunctionIndex = static_cast<unsigned>(
      FunctionScopes.empty() ? 0ul : FunctionScopes.size() - 1);
  Record.FunctionScopeAtPush = getCurFunction();
  Record.AddedConstToCXXThis = false;
  Record.WasInContractContext = ExprEvalContexts.back().InContractAssertion;

  // Setup the constification context when building declref expressions.
  ExprEvalContexts.back().InContractAssertion = true;
  assert(CurContext && "a contract is parsed in a context");

  if (auto Pos = ContractScopeIndexMap.find(CurContext);
      Pos != ContractScopeIndexMap.end())
    Record.PrevIndexForContext = Pos->second;
  ContractScopeIndexMap[CurContext] = Record.Index;
  // Record whether the contract constifies a non-const CXXThisTypeOverride
  // (used for the diagnostic note when calling a non-const member function).
  // Do NOT mutate CXXThisTypeOverride in place: getCurrentThisType() applies
  // contract constification via adjustCXXThisTypeForContracts() while keeping
  // UncontractedThisTy clean for [*this]() mutable copy captures.
  if (!CXXThisTypeOverride.isNull()) {
    assert(CXXThisTypeOverride->isPointerType() && "'this' has pointer type");
    if (!CXXThisTypeOverride->getPointeeType().isConstQualified())
      Record.AddedConstToCXXThis = true;
  }

  if (Record.FunctionScopeAtPush) {
    auto *LastScope = Record.FunctionScopeAtPush;
    Record.PrevFunctionScopeContractIndex = LastScope->ContractScopeIndex;
    LastScope->ContractScopeIndex = Record.Index;
  }

  ContractScopeStack.push_back(Record);
}

ContractScopeRecord Sema::PopContractScope() {
  assert(!ContractScopeStack.empty() &&
         "a contract scope is popped only after it was pushed");

  auto Record = ContractScopeStack.back();
  ContractScopeStack.pop_back();

  assert(ContractScopeIndexMap.contains(Record.ContextAtPush) &&
         ContractScopeIndexMap[Record.ContextAtPush] == Record.Index);
  if (Record.PrevIndexForContext != unsigned(-1))
    ContractScopeIndexMap[Record.ContextAtPush] = Record.PrevIndexForContext;
  else
    ContractScopeIndexMap.erase(Record.ContextAtPush);

  assert(ExprEvalContexts.back().InContractAssertion == true &&
         "a contract scope is popped in its own evaluation context");
  ExprEvalContexts.back().InContractAssertion = Record.WasInContractContext;
  CXXThisTypeOverride = Record.PreviousCXXThisType;

  if (Record.FunctionScopeAtPush) {

    if (FunctionScopes.back() == Record.FunctionScopeAtPush) {
      assert(FunctionScopes.back()->ContractScopeIndex != unsigned(-1) &&
             "the function scope records the contract scope it pushed");
      FunctionScopes.back()->ContractScopeIndex =
          Record.PrevFunctionScopeContractIndex;
    } else {
      assert(getFunctionScopes().empty() ||
             FunctionScopes.size() < Record.FunctionIndex);
    }
  }

  return Record;
}

const ContractScopeRecord *
Sema::getFirstEnclosingContractScopeForContext(const DeclContext *DC) const {
  for (unsigned I = 0; I < ContractScopeStack.size(); ++I) {
    if (ContractScopeStack[I].ContextAtPush->Encloses(DC)) {
      return &ContractScopeStack[I];
    }
  }
  return nullptr;
}

const ContractScopeRecord *
Sema::getLastEnclosingContractScopeForContext(const DeclContext *DC) const {
  unsigned LastEnclosingIdx = unsigned(-1);
  for (unsigned I = 0; I < ContractScopeStack.size(); ++I) {
    if (ContractScopeStack[I].ContextAtPush->Encloses(DC)) {
      LastEnclosingIdx = I;
    }
  }
  if (LastEnclosingIdx == unsigned(-1))
    return nullptr;
  assert(ContractScopeStack.size() > LastEnclosingIdx &&
         "the enclosing contract scope is on the stack");
  return &ContractScopeStack[LastEnclosingIdx];
}

const ContractScopeRecord *
Sema::getFirstEnclosedContractScopeForContext(const DeclContext *DC) const {
  for (unsigned I = 0; I < ContractScopeStack.size(); ++I) {
    if (DC->Encloses(ContractScopeStack[I].ContextAtPush) ||
        DC->Equals(ContractScopeStack[I].ContextAtPush))
      return &ContractScopeStack[I];
  }
  return nullptr;
}

// Contract violations found where an evaluation keeps its value.
namespace {
/// Sema's ASTContext::ContractReportContext.
class SemaContractReportContext final
    : public ASTContext::ContractReportContext {
  Sema &S;

  /// The template contexts reports have been made in; an ID is an index + 1.
  struct TemplateContext {
    const Decl *Template;
    SmallVector<TemplateArgument, 4> Args;
  };
  SmallVector<TemplateContext, 4> Contexts;

public:
  explicit SemaContractReportContext(Sema &S) : S(S) {}
  ~SemaContractReportContext() override {
    if (S.Context.ContractReports == this)
      S.Context.ContractReports = nullptr;
  }

  unsigned getTemplateContextID() override {
    using CSC = Sema::CodeSynthesisContext;
    for (const CSC &C : llvm::reverse(S.CodeSynthesisContexts)) {
      const Decl *D;
      switch (C.Kind) {
      // The entity is the template substituted into, or the specialization
      // instantiated.
      case CSC::TemplateInstantiation:
      case CSC::ExceptionSpecInstantiation:
      case CSC::ExplicitTemplateArgumentSubstitution:
      case CSC::DeducedTemplateArgumentSubstitution:
      case CSC::TypeAliasTemplateInstantiation:
      case CSC::ConstraintsCheck:
        D = C.Entity;
        break;
      // The entity is a parameter of the template.
      case CSC::DefaultTemplateArgumentInstantiation:
      case CSC::PriorTemplateArgumentSubstitution:
      case CSC::DefaultTemplateArgumentChecking:
        D = C.Template;
        break;
      // No template, or a template without its arguments (a constraint's
      // substitution, inside the ConstraintsCheck that has them).
      default:
        continue;
      }
      if (!D)
        continue;
      ArrayRef<TemplateArgument> Args = C.template_arguments();
      // The substitution of explicitly specified arguments is entered before
      // they are known; the deduction's TemplateDeductionInfo has them.
      if (C.Kind == CSC::ExplicitTemplateArgumentSubstitution && Args.empty())
        if (Sema::SFINAETrap *Trap = S.getSFINAEContext())
          if (sema::TemplateDeductionInfo *Info = Trap->getDeductionInfo())
            if (const TemplateArgumentList *L = Info->peekCanonical())
              Args = L->asArray();
      return getID(D->getCanonicalDecl(), Args);
    }
    return 0;
  }

  void emitKeptValueContractDiagnostics(
      ArrayRef<PartialDiagnosticAt> Diags) override {
    S.EmitKeptValueContractDiagnostics(Diags);
  }

private:
  unsigned getID(const Decl *D, ArrayRef<TemplateArgument> Args) {
    SmallVector<TemplateArgument, 4> Canon;
    for (const TemplateArgument &A : Args)
      Canon.push_back(A.isNull() ? A
                                 : S.Context.getCanonicalTemplateArgument(A));
    // The same template with arguments that agree where both lists have one:
    // the explicitly specified arguments, then the deduced ones.  An exact
    // match first.
    unsigned Compatible = 0;
    for (unsigned I = 0, E = Contexts.size(); I != E; ++I) {
      const TemplateContext &C = Contexts[I];
      if (C.Template != D)
        continue;
      bool Agree = true;
      for (size_t J = 0, N = std::min(C.Args.size(), Canon.size());
           Agree && J != N; ++J)
        Agree = C.Args[J].structurallyEquals(Canon[J]);
      if (!Agree)
        continue;
      if (C.Args.size() == Canon.size())
        return I + 1;
      if (!Compatible)
        Compatible = I + 1;
    }
    if (Compatible)
      return Compatible;
    Contexts.push_back({D, std::move(Canon)});
    return Contexts.size();
  }
};
} // namespace

void Sema::installContractReportContext() {
  ContractReports = std::make_unique<SemaContractReportContext>(*this);
  Context.ContractReports = ContractReports.get();
}

void Sema::EmitKeptValueContractDiagnostics(
    ArrayRef<PartialDiagnosticAt> Diags) {
  // A contract violation in a constant evaluation that is part of a
  // declaration is always reported: never a substitution failure, never
  // suppressed, whether or not overload resolution then selects the
  // candidate.
  NonSFINAEContext NonSFINAE(*this);
  for (const PartialDiagnosticAt &D : Diags)
    Diag(D.first, D.second);
}
