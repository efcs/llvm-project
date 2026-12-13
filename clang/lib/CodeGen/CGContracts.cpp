//===--- CGContracts.cpp - Emit LLVM Code for C++ contracts -----*- C++ -*-===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//
//
// This contains code to emit contract assertions.
//
//===----------------------------------------------------------------------===//

#include "CGCXXABI.h"
#include "CGCall.h"
#include "CGCleanup.h"
#include "CGDebugInfo.h"
#include "CodeGenFunction.h"
#include "CodeGenModule.h"
#include "ConstantEmitter.h"
#include "TargetInfo.h"
#include "clang/AST/Attr.h"
#include "clang/AST/DeclCXX.h"
#include "clang/AST/RecordLayout.h"
#include "clang/AST/StmtCXX.h"
#include "clang/Basic/DiagnosticFrontend.h"
#include "clang/Basic/SourceManager.h"
#include "llvm/ADT/DenseMap.h"
#include "llvm/ADT/StringExtras.h"
#include "llvm/IR/DataLayout.h"
#include "llvm/IR/Intrinsics.h"
#include "llvm/IR/MDBuilder.h"
#include "llvm/IR/Module.h"
#include "llvm/Support/ScopedPrinter.h"
#include <algorithm>
#include <optional>

using namespace clang;
using namespace CodeGen;

constexpr ContractEvaluationSemantic Enforce =
    ContractEvaluationSemantic::Enforce;
constexpr ContractEvaluationSemantic QuickEnforce =
    ContractEvaluationSemantic::QuickEnforce;
constexpr ContractEvaluationSemantic Observe =
    ContractEvaluationSemantic::Observe;
constexpr ContractDetectionMode PredicateFailed =
    ContractDetectionMode::PredicateFailed;

static llvm::Value *emitContractDataBlock(CodeGenFunction &CGF,
                                          const ContractStmt &S,
                                          llvm::Value *BasicBlock);
constexpr ContractDetectionMode ExceptionRaised =
    ContractDetectionMode::ExceptionRaised;

namespace clang::CodeGen {

enum class ContractEmissionStyle {
  /// Emit the contract violation as an inline basic block immediately following
  /// the predicate. The basic block is not shared by other contracts.
  Inline,

  /// Emit a single shared contract violation handler per-function.
  /// This only works when exceptions are disabled, otherwise the violation
  /// handler
  /// may throw from the violation handler.
  Shared
};

struct CurrentContractInfo {

  const ContractStmt *Contract;
  ContractEmissionStyle Style;
  ContractEvaluationSemantic Semantic;

  llvm::BasicBlock *Violation = nullptr;
  llvm::BasicBlock *End = nullptr;

  llvm::Constant *ViolationInfoGV = nullptr;
};

// A contract enforce block is a block used to create and call the violation
// handler for contracts set to 'enforce'. Such contracts never return after
// reporting a violation.
//
// It is used to create a single block per assertion kind that can be used to
// handle all contract violations of that kind in a function.  The kind is part
// of the __cxa violation entry-point name, so a 'pre'/'post' contract must not
// share a block with an 'assert' contract -- otherwise the enforced violation
// would be reported with the wrong kind.
//
// The block is created lazily, and is only created if a contract of the given
// kind is emitted with an enforce semantic.
struct SharedEnforceBlock {
  static SharedEnforceBlock Create(CodeGenFunction &CGF, ContractKind Kind) {
    SharedEnforceBlock This;

    auto SavedIP = CGF.Builder.saveAndClearIP();

    This.Block = CGF.createBasicBlock("contract.violation.handler");
    CGF.Builder.SetInsertPoint(This.Block);
    This.IncomingPHI = CGF.Builder.CreatePHI(CGF.VoidPtrTy, 4);

    CGF.EmitCxaContractViolationCall(Kind, Enforce, PredicateFailed,
                                     This.IncomingPHI);
    CGF.Builder.restoreIP(SavedIP);

    return This;
  }

  llvm::BasicBlock *Block = nullptr;
  llvm::PHINode *IncomingPHI = nullptr;

private:
  SharedEnforceBlock() = default;
};

static void CreateTrap(CodeGenFunction &CGF) {
  auto &Builder = CGF.Builder;
  llvm::CallInst *TrapCall = CGF.EmitTrapCall(llvm::Intrinsic::trap);
  TrapCall->setDoesNotReturn();
  TrapCall->setDoesNotThrow();
  Builder.CreateUnreachable();
  Builder.ClearInsertionPoint();
}

static llvm::BasicBlock *CreateTrapBlock(CodeGenFunction &CGF) {
  auto &Builder = CGF.Builder;
  CGBuilderTy::InsertPoint SavedIP = Builder.saveAndClearIP();
  // Set up the terminate handler.  This block is inserted at the very
  // end of the function by FinishFunction.
  llvm::BasicBlock *ContractViolationTrapBlock =
      CGF.createBasicBlock("contract.violation.trap.handler");
  Builder.SetInsertPoint(ContractViolationTrapBlock);

  CreateTrap(CGF);

  Builder.restoreIP(SavedIP);
  return ContractViolationTrapBlock;
}

struct SharedTrapBlock {
  static SharedTrapBlock Create(CodeGenFunction &CGF) {
    SharedTrapBlock This;
    This.Block = CreateTrapBlock(CGF);
    return This;
  }

  llvm::BasicBlock *Block = nullptr;

private:
  SharedTrapBlock() = default;
};

struct CGContractData {
  // One shared enforce block per kind of written contract (Pre/Post/Assert),
  // indexed by the ContractKind value, so the enforced-violation handler is
  // reported with the contract's real kind rather than a single hardcoded kind.
  // Implicit checks report through their own entry points and have none.
  static constexpr unsigned NumEnforceBlockKinds = 3;
  std::optional<SharedEnforceBlock> EnforceBlocks[NumEnforceBlockKinds];
  std::optional<SharedTrapBlock> TrapBlock;
  std::optional<CurrentContractInfo> CurContract;

  SharedTrapBlock &GetSharedTrapBlock(CodeGenFunction &CGF) {
    if (!TrapBlock)
      TrapBlock = SharedTrapBlock::Create(CGF);
    return *TrapBlock;
  }

  SharedEnforceBlock &GetSharedEnforceBlock(CodeGenFunction &CGF,
                                            ContractKind Kind) {
    auto Idx = static_cast<unsigned>(Kind);
    assert(Idx < NumEnforceBlockKinds && "unexpected contract kind");
    if (!EnforceBlocks[Idx])
      EnforceBlocks[Idx] = SharedEnforceBlock::Create(CGF, Kind);
    return *EnforceBlocks[Idx];
  }
};

} // namespace clang::CodeGen

CurrentContractInfo *CodeGenFunction::CurContract() {
  return ContractData->CurContract ? &ContractData->CurContract.value()
                                   : nullptr;
}

// Saves and restores the enclosing contract: a contract_assert in a statement
// expression in another contract's predicate is emitted while the outer one
// is current.
namespace {
struct CurrentContractRAII {
  CurrentContractRAII(CodeGenFunction &CGF, CurrentContractInfo CurContract)
      : CGF(CGF), Outer(std::move(CGF.ContractData->CurContract)) {
    CGF.ContractData->CurContract.emplace(std::move(CurContract));
  }
  ~CurrentContractRAII() {
    assert(CGF.ContractData->CurContract);
    CGF.ContractData->CurContract = std::move(Outer);
  }
  CodeGenFunction &CGF;
  std::optional<CurrentContractInfo> Outer;
};
} // namespace

CGContractData *CGContractDataDeleter::Create() { return new CGContractData(); }
void CGContractDataDeleter::operator()(CGContractData *Data) const {
  delete Data;
}

llvm::BasicBlock *
CodeGenFunction::GetSharedContractViolationEnforceBlock(ContractKind Kind,
                                                        bool Create) {
  auto Idx = static_cast<unsigned>(Kind);
  assert(Idx < CGContractData::NumEnforceBlockKinds &&
         "unexpected contract kind");
  if (!ContractData->EnforceBlocks[Idx] && !Create)
    return nullptr;
  return ContractData->GetSharedEnforceBlock(*this, Kind).Block;
}

llvm::BasicBlock *
CodeGenFunction::GetSharedContractViolationTrapBlock(bool Create) {
  if (!ContractData->TrapBlock && !Create)
    return nullptr;
  return ContractData->GetSharedTrapBlock(*this).Block;
}

// -------------------------------------------------------------------
// New ABI: __cxa_contract_violation_* entry points
// -------------------------------------------------------------------

static bool isContractCallNoexcept(CodeGenFunction &CGF) {
  if (!CGF.getLangOpts().Exceptions)
    return true;
  // If the innermost active EH scope is a Terminate scope with no intervening
  // Catch, Filter, or EHCleanup, an escaping exception terminates immediately
  // without running any local cleanups, so the _noexcept entry point avoids a
  // landing pad altogether.
  for (auto I = CGF.EHStack.begin(), E = CGF.EHStack.end(); I != E; ++I) {
    switch (I->getKind()) {
    case EHScope::Terminate:
      return true;
    case EHScope::Cleanup:
      if (cast<EHCleanupScope>(*I).isEHCleanup())
        return false;
      continue;
    case EHScope::Catch:
    case EHScope::Filter:
      return false;
    }
  }
  return false;
}

// Map (kind, semantic, mode, is_noexcept) to the entry point name string.
static std::string GetCxaEntryPointName(
    ContractKind Kind, ContractEvaluationSemantic Semantic,
    ContractDetectionMode Mode, bool IsNoexcept,
    const ContractViolationCallExtras &Extras) {
  const char *KindStr = nullptr;
  switch (Kind) {
  case ContractKind::Pre:
    KindStr = "pre";
    break;
  case ContractKind::Post:
    KindStr = "post";
    break;
  case ContractKind::Assert:
    KindStr = "assert";
    break;
  }
  const char *SemStr;
  switch (Semantic) {
  case Enforce:
    SemStr = "enforce";
    break;
  case Observe:
    SemStr = "observe";
    break;
  default:
    llvm_unreachable("bad semantic for cxa entry point");
  }

  const char *ModeStr = Mode == PredicateFailed ? "pf" : "ex";

  std::string Name = (llvm::Twine("__cxa_contract_violation_") + KindStr +
                      "_" + SemStr + "_" + ModeStr +
                      (IsNoexcept ? "_noexcept" : ""))
                         .str();
  return Name;
}

// Get or create the per-TU descriptor table global constant \p Name.
// Basic layout (2 entries): source_location (0x01) and comment (0x02).
// The descriptor table matches __cxa_descriptor_table_t (aligned to
// alignof(__cxa_descriptor_data_t)):
//   header (1 byte), num_entries (1 byte), field_ids[N], padding, offsets[N]
static llvm::Constant *
getOrCreateDescriptorTable(CodeGenModule &CGM,
                           StringRef Name = "__clang_contract_desc_basic") {
  // The tables are internal, which getGlobalVariable skips unless asked.
  if (auto *Existing =
          CGM.getModule().getGlobalVariable(Name, /*AllowInternal=*/true))
    return Existing;

  llvm::LLVMContext &LLVMCtx = CGM.getLLVMContext();
  llvm::Type *I8Ty = llvm::Type::getInt8Ty(LLVMCtx);
  llvm::Type *PtrSizeTy = CGM.IntPtrTy;

  // Derive field offsets directly from the builtin violation record's layout
  // rather than hardcoding pointer/integer sizes:
  //   [0] __descriptor_, [1] __next_,
  //   [2] __file_, [3] __function_, [4] __line_, [5] __column_,
  //   [6] __comment_
  const RecordDecl *ViolationRD =
      CGM.getContext().getBuiltinContractViolationRecordDecl();
  const ASTRecordLayout &Layout =
      CGM.getContext().getASTRecordLayout(ViolationRD);
  const llvm::DataLayout &DL = CGM.getModule().getDataLayout();
  unsigned PtrSize = DL.getPointerSize();

  uint64_t OffSrcLoc = Layout.getFieldOffset(2) / 8;
  uint64_t OffComment = Layout.getFieldOffset(6) / 8;

  SmallVector<uint8_t, 2> FieldIDs = {0x01, 0x02};
  SmallVector<uint64_t, 2> Offsets = {OffSrcLoc, OffComment};

  unsigned NumEntries = FieldIDs.size();
  uint8_t Header = (1u << 4) | 0x2; // table_version = 1, vendor = Clang

  unsigned HeaderSize = 2 + NumEntries;
  unsigned AlignTo = PtrSize;
  unsigned Padding = (AlignTo - (HeaderSize % AlignTo)) % AlignTo;

  SmallVector<llvm::Type *, 4> ElemTypes;
  unsigned ByteCount = 2 + NumEntries + Padding;
  ElemTypes.push_back(llvm::ArrayType::get(I8Ty, ByteCount));
  ElemTypes.push_back(llvm::ArrayType::get(PtrSizeTy, NumEntries));

  llvm::StructType *DescTy = llvm::StructType::get(LLVMCtx, ElemTypes,
                                                   /*isPacked=*/false);

  SmallVector<llvm::Constant *, 16> HeaderBytes;
  HeaderBytes.push_back(llvm::ConstantInt::get(I8Ty, Header));
  HeaderBytes.push_back(llvm::ConstantInt::get(I8Ty, NumEntries));
  for (uint8_t FID : FieldIDs)
    HeaderBytes.push_back(llvm::ConstantInt::get(I8Ty, FID));
  for (unsigned i = 0; i < Padding; ++i)
    HeaderBytes.push_back(llvm::ConstantInt::get(I8Ty, 0));

  llvm::Constant *HeaderArr = llvm::ConstantArray::get(
      llvm::ArrayType::get(I8Ty, ByteCount), HeaderBytes);

  SmallVector<llvm::Constant *, 4> OffsetConsts;
  for (uint64_t Off : Offsets)
    OffsetConsts.push_back(llvm::ConstantInt::get(PtrSizeTy, Off));

  llvm::Constant *OffsetArr = llvm::ConstantArray::get(
      llvm::ArrayType::get(PtrSizeTy, NumEntries), OffsetConsts);

  llvm::Constant *Init =
      llvm::ConstantStruct::get(DescTy, {HeaderArr, OffsetArr});

  auto *GV =
      new llvm::GlobalVariable(CGM.getModule(), DescTy, /*isConstant=*/true,
                               llvm::GlobalValue::InternalLinkage, Init, Name);
  GV->setAlignment(DL.getPointerABIAlignment(0));
  GV->setUnnamedAddr(llvm::GlobalValue::UnnamedAddr::Global);

  return GV;
}

void CodeGenFunction::EmitCxaContractViolationCall(
    ContractKind Kind, ContractEvaluationSemantic Semantic,
    ContractDetectionMode Mode, llvm::Value *DataBlockPtr,
    ContractViolationCallExtras Extras) {
  bool IsEnforce = isEnforcingContractSemantic(Semantic);
  bool IsNoexcept = isContractCallNoexcept(*this);

  std::string EntryName =
      GetCxaEntryPointName(Kind, Semantic, Mode, IsNoexcept, Extras);

  auto &Ctx = getContext();
  CanQualType ArgTypes[1] = {Ctx.VoidPtrTy};

  const CGFunctionInfo &VFuncInfo =
      CGM.getTypes().arrangeBuiltinFunctionDeclaration(getContext().VoidTy,
                                                       ArgTypes);

  llvm::FunctionType *VFTy = CGM.getTypes().GetFunctionType(VFuncInfo);
  llvm::FunctionCallee VFunc = CGM.CreateRuntimeFunction(VFTy, EntryName);

  // Mark enforce entry points as noreturn, and _noexcept variants as nounwind.
  if (auto *Fn = dyn_cast<llvm::Function>(VFunc.getCallee())) {
    if (IsEnforce)
      Fn->addFnAttr(llvm::Attribute::NoReturn);
    if (IsNoexcept)
      Fn->addFnAttr(llvm::Attribute::NoUnwind);
  }

  if (IsEnforce) {
    llvm::Value *Args[1] = {DataBlockPtr};
    if (IsNoexcept) {
      llvm::CallInst *Call = EmitNounwindRuntimeCall(VFunc, Args);
      Call->setDoesNotReturn();
      Builder.CreateUnreachable();
    } else {
      EmitNoreturnRuntimeCallOrInvoke(VFunc, Args);
    }
    Builder.ClearInsertionPoint();
  } else {
    llvm::Value *Args[1] = {DataBlockPtr};
    if (IsNoexcept) {
      EmitNounwindRuntimeCall(VFunc, Args);
    } else {
      CallArgList CallArgs;
      CallArgs.add(RValue::get(DataBlockPtr), getContext().VoidPtrTy);
      EmitCall(VFuncInfo, CGCallee::forDirect(VFunc), ReturnValueSlot(),
               CallArgs);
    }
  }
}

// Emit the contract expression.
void CodeGenFunction::EmitContractStmt(const ContractStmt &S) {
  EmitContractStmtAsFullStmt(S);
}

// Build a synthetic try/catch whose sole handler is a catch-all with an empty
// body.  The empty bodies are placeholders: this node is only used to drive the
// EH-scope machinery (EnterCXXTryStmt / ExitCXXTryStmtWithCatchIR).  The
// guarded code and the handler body are both emitted as direct IR by the
// caller, so neither the try body nor the catch body of this node is ever
// emitted via EmitStmt -- in particular, the contract statement is never
// re-emitted.
static CXXTryStmt *BuildContractCatchAllTry(SourceLocation Loc,
                                            CodeGenFunction &CGF) {
  auto &Ctx = CGF.getContext();
  auto *CatchBody =
      CompoundStmt::Create(Ctx, {}, FPOptionsOverride(), Loc, Loc);
  auto *Catch =
      new (Ctx) CXXCatchStmt(Loc, /*exDecl=*/nullptr, /*block=*/CatchBody);
  auto *TryBody = CompoundStmt::Create(Ctx, {}, FPOptionsOverride(), Loc, Loc);
  return CXXTryStmt::Create(Ctx, Loc, TryBody, Catch);
}

// Build the violation-info global constant (data block) for a contract,
// patching the descriptor-table pointer into field 0 in place so no dead
// unpatched duplicate global is left in the module.
static llvm::Constant *
FinishViolationInfo(CodeGenFunction &CGF,
                    UnnamedGlobalConstantDecl *ViolationGV) {
  CodeGenModule &CGM = CGF.CGM;
  llvm::Constant *DataGV =
      CGM.GetAddrOfUnnamedGlobalConstantDecl(ViolationGV, "contract.loc")
          .getPointer();

  if (auto *OrigGV = dyn_cast<llvm::GlobalVariable>(DataGV)) {
    if (auto *OrigStruct =
            dyn_cast_or_null<llvm::ConstantStruct>(OrigGV->getInitializer())) {
      if (OrigStruct->getNumOperands() > 0 &&
          OrigStruct->getOperand(0)->isNullValue()) {
        llvm::Constant *DescTable = getOrCreateDescriptorTable(CGM);
        SmallVector<llvm::Constant *, 8> NewFields;
        NewFields.push_back(DescTable);
        for (unsigned i = 1; i < OrigStruct->getNumOperands(); ++i)
          NewFields.push_back(OrigStruct->getOperand(i));
        OrigGV->setInitializer(
            llvm::ConstantStruct::get(OrigStruct->getType(), NewFields));
      }
    }
  }
  return DataGV;
}

static llvm::Constant *BuildContractViolationInfo(CodeGenFunction &CGF,
                                                  const ContractStmt &S) {
  return FinishViolationInfo(
      CGF, CGF.getContext().BuildViolationObject(
               &S, dyn_cast_or_null<FunctionDecl>(CGF.CurFuncDecl)));
}

bool CodeGenModule::checkContractCodeGenABI(const ContractStmt &S) {
  // The evaluation of contract assertions is laid out
  // for the Itanium C++ ABI -- its constructor and destructor variants and
  // its caller-destroyed parameters -- and not yet for the Microsoft one,
  // where every class-type parameter is destroyed in the callee.  The error
  // is given for every assertion that reaches code generation, whatever its
  // semantic, ignore included, although an ignored one generates no check:
  // the scope of the initial implementation is deliberately conservative,
  // and easy to relax once the Microsoft ABI is supported.
  if (getTarget().getCXXABI().isItaniumFamily())
    return true;
  if (ContractsDiagnosedForABI.insert(&S).second)
    getDiags().Report(S.getBeginLoc(), diag::err_contract_codegen_cxx_abi)
        << "Microsoft";
  return false;
}

void CodeGenFunction::EmitContractStmtAsFullStmt(const ContractStmt &S) {
  if (!CGM.checkContractCodeGenABI(S))
    return;
  noteContractEvaluation(S);

  const DeclContext *FnCtx =
      CurFuncDecl ? CurFuncDecl->getDeclContext() : nullptr;
  ContractEvaluationSemantic Semantic = S.ensureRuntimeSemantic(getContext(),
                                                                FnCtx);

  emitCheckForSemantic(S, Semantic);
}

/// Build the per-assertion data block the runtime walks, and return the
/// pointer to hand the entry point: the global block \p BasicBlock, unless
/// the assertion needs one of its own.
static llvm::Value *emitContractDataBlock(CodeGenFunction &CGF,
                                          const ContractStmt &S,
                                          llvm::Value *BasicBlock) {
  return BasicBlock;
}

void CodeGenFunction::emitCheckForSemantic(
    const ContractStmt &S, ContractEvaluationSemantic Semantic) {
  // A semantic that checks nothing emits nothing.
  if (isNonCheckingContractSemantic(Semantic)) {
    return;
  }

  const auto Style = [&]() {
    switch (Semantic) {
    case Enforce: {
      if (!getLangOpts().Exceptions)
        return ContractEmissionStyle::Shared;
    }
      [[fallthrough]];
    case Observe:
      return ContractEmissionStyle::Inline;
    case QuickEnforce:
      return ContractEmissionStyle::Shared;
    case ContractEvaluationSemantic::Ignore:
    case ContractEvaluationSemantic::End:
      llvm_unreachable("unhandled semantic");
    }
    llvm_unreachable("unhandled contract evaluation semantic");
  }();

  auto Violation = [&]() {
    switch (Style) {
    case ContractEmissionStyle::Inline:
      return createBasicBlock("contract.violation");
    case ContractEmissionStyle::Shared:
      assert(Semantic == Enforce || Semantic == QuickEnforce);
      return Semantic == Enforce
                 ? GetSharedContractViolationEnforceBlock(S.getContractKind())
                 : GetSharedContractViolationTrapBlock();
    }
    llvm_unreachable("unhandled contract emission style");
  }();

  llvm::BasicBlock *End = createBasicBlock("contract.end");

  // The violation's data block, with the basic descriptor-table pointer
  // patched in.
  llvm::Constant *ViolationInfo =
      Semantic != ContractEvaluationSemantic::QuickEnforce
          ? BuildContractViolationInfo(*this, S)
          : nullptr;

  CurrentContractInfo CCInfo{};
  CCInfo.Contract = &S;
  CCInfo.Style = Style;
  CCInfo.Semantic = Semantic;
  CCInfo.Violation = Violation;
  CCInfo.End = End;
  CCInfo.ViolationInfoGV = ViolationInfo;
  CurrentContractRAII CurContractRAII(*this, CCInfo);

  llvm::Value *BranchOn;
  bool GuardPredicate = getLangOpts().CXXExceptions && S.predicateCanThrow();
  if (GuardPredicate) {
    // Base P2900 evaluation_exception: a predicate that itself throws is a
    // violation with detection_mode ExceptionRaised.  Evaluate the predicate
    // inside a synthetic catch-all try (emitting both the guarded predicate and
    // the handler as direct IR), storing the predicate's boolean into a slot
    // pre-initialized to true so that, if it threw (under observe), the
    // post-catch load skips the predicate-false path and continues to End.
    Address EHPredicateStore = CreateTempAlloca(
        Builder.getInt1Ty(), CharUnits::One(), "contract.pred.value");
    Builder.CreateStore(Builder.getTrue(), EHPredicateStore);

    assert(Builder.GetInsertBlock());
    EnsureInsertPoint();

    auto *Try = BuildContractCatchAllTry(S.getCond()->getExprLoc(), *this);
    EnterCXXTryStmt(*Try);

    // Try body: evaluate the predicate directly and record its value.
    llvm::Value *CondVal = EmitScalarExpr(S.getCond());
    if (CondVal->getType() != Builder.getInt1Ty())
      CondVal = Builder.CreateIsNotNull(CondVal, "contract.tobool");
    Builder.CreateStore(CondVal, EHPredicateStore);

    // Catch body: report the ExceptionRaised violation while the exception is
    // still live (so the handler can observe it via std::current_exception).
    ExitCXXTryStmtWithCatchIR(*Try, [&] {
      if (isEnforcingContractSemantic(Semantic) ||
          isObservingContractSemantic(Semantic)) {
        // The same data block the predicate-false path builds.
        llvm::Value *DataPtr = emitContractDataBlock(*this, S, ViolationInfo);
        EmitCxaContractViolationCall(S.getContractKind(), Semantic,
                                     ExceptionRaised, DataPtr);
      } else if (Semantic == QuickEnforce) {
        CreateTrap(*this);
      } else {
        llvm_unreachable("Unhandled semantic");
      }
    });

    BranchOn = Builder.CreateLoad(EHPredicateStore);
  } else {
    BranchOn = EmitScalarExpr(S.getCond());
    // In C mode, the condition may be an integer rather than i1.
    // Convert to boolean for the branch.
    if (BranchOn->getType() != Builder.getInt1Ty())
      BranchOn = Builder.CreateIsNotNull(BranchOn, "contract.tobool");
  }

  if (Style == ContractEmissionStyle::Shared && Semantic == Enforce) {
    assert(!getLangOpts().Exceptions &&
           "an enforce check shares its violation block only without "
           "exceptions");
    EnsureInsertPoint();
    ContractData->GetSharedEnforceBlock(*this, S.getContractKind())
        .IncomingPHI->addIncoming(ViolationInfo, Builder.GetInsertBlock());
  }

  // The violation arm is unlikely, as [[unlikely]] would mark it, under every
  // semantic that checks.  The enforce semantics' entry points are noreturn,
  // which already says as much; observe and quick_enforce (whose trap block
  // is shared) had no hint.
  Builder.CreateCondBr(
      BranchOn, End, Violation,
      llvm::MDBuilder(getLLVMContext()).createLikelyBranchWeights());

  // If we're creating a trap, the violation block will be created once for the
  // function. Otherwise, we need to create a call to the violation handler.
  if (Style == ContractEmissionStyle::Inline) {
    EmitBlock(CurContract()->Violation);
    Builder.SetInsertPoint(CurContract()->Violation);

    llvm::Value *DataPtr =
        emitContractDataBlock(*this, S, CurContract()->ViolationInfoGV);

    // For the _pf path, call the predicate_false entry point.
    EmitCxaContractViolationCall(S.getContractKind(), Semantic,
                                 PredicateFailed, DataPtr);

    // For observe semantics, emit an observable checkpoint after the
    // entry point returns, then branch to the end block.
    if (isObservingContractSemantic(Semantic)) {
      // The observe entry point returns. Continue to end.
      Builder.CreateBr(End);
    }
    // For enforce, the entry point is noreturn, so no branch needed.
  }

  EmitBlock(End);

}

void CodeGenFunction::MapContractParameters(const FunctionDecl *FD) {
  const FunctionDecl *Owner = FD->getContractsOwner();
  if (!Owner || Owner == FD)
    return;
  for (const ParmVarDecl *OPD : Owner->parameters()) {
    const ParmVarDecl *PD = FD->getCorrespondingParam(OPD);
    if (PD == OPD || LocalDeclMap.count(OPD))
      continue;
    if (auto It = LocalDeclMap.find(PD); It != LocalDeclMap.end())
      setAddrOfLocalVar(OPD, It->second);
  }
}

//===----------------------------------------------------------------------===//
// P3097: Virtual Function Contract Wrappers
//===----------------------------------------------------------------------===//

void CodeGenFunction::EmitInterfacePreconditionsAndCaptures(
    const CXXMethodDecl *MD) {
  for (auto *CS : MD->contracts()) {
    if (CS->getContractKind() == ContractKind::Pre) {
      EmitStmt(CS);
    }
  }
}

/// Whether an exception from the evaluation of \p FD's interface contracts
/// outside its body -- in its P3097 wrapper, or at a call that checks them
/// (a C-variadic function, a virtual destructor) -- must terminate the
/// program: \p FD is noexcept, so it would in \p FD's body.
static bool interfaceContractsTerminateOnThrow(CodeGenFunction &CGF,
                                               const FunctionDecl *FD) {
  if (!CGF.getLangOpts().CXXExceptions)
    return false;
  const auto *FPT = FD->getType()->getAs<FunctionProtoType>();
  return FPT && !isUnresolvedExceptionSpec(FPT->getExceptionSpecType()) &&
         FPT->isNothrow();
}

llvm::Function *
CodeGenModule::getOrEmitVirtualContractWrapper(const CXXMethodDecl *MD) {
  const CXXMethodDecl *CanonMD = MD->getCanonicalDecl();
  auto It = VirtualContractWrappers.find(CanonMD);
  if (It != VirtualContractWrappers.end())
    return It->second;

  // Build the wrapper function type (same as the method).
  const CGFunctionInfo &FnInfo = getTypes().arrangeCXXMethodDeclaration(MD);
  llvm::FunctionType *FnTy = getTypes().GetFunctionType(FnInfo);

  // Mangle the wrapper name.
  SmallString<256> WrapperName;
  {
    llvm::raw_svector_ostream OS(WrapperName);
    getCXXABI().getMangleContext().mangleName(GlobalDecl(MD), OS);
    OS << ".__contract_wrapper";
  }

  // Create the function with internal linkage and proper ABI/target attributes
  // (sret, byval, signext/zeroext, calling convention, uwtable, target-cpu).
  llvm::Function *WrapperFn = llvm::Function::Create(
      FnTy, llvm::GlobalValue::InternalLinkage,
      getDataLayout().getProgramAddressSpace(), WrapperName, &getModule());
  SetLLVMFunctionAttributes(GlobalDecl(MD), FnInfo, WrapperFn,
                            /*IsThunk=*/true);
  SetLLVMFunctionAttributesForDefinition(MD, WrapperFn);
  getTargetCodeGenInfo().setTargetAttributes(MD, WrapperFn, *this);
  // The wrapper runs contract checks and calls through the vtable, so strip
  // conflicting inline/memory attributes inherited from MD before marking
  // NoInline.
  WrapperFn->removeFnAttr(llvm::Attribute::AlwaysInline);
  WrapperFn->removeFnAttr(llvm::Attribute::Memory);
  WrapperFn->addFnAttr(llvm::Attribute::NoInline);

  VirtualContractWrappers[CanonMD] = WrapperFn;

  // Emit the wrapper body.
  CodeGenFunction CGF(*this);
  CGF.EmitVirtualContractWrapperBody(WrapperFn, MD);

  return WrapperFn;
}

void CodeGenFunction::EmitVirtualDtorCallWithContracts(
    const CXXDestructorDecl *Dtor, llvm::Value *This,
    llvm::function_ref<void()> EmitCall) {
  bool AnyActive = false;
  if (getLangOpts().ContractsP3097)
    for (auto *CS : Dtor->contracts())
      // As for EmitCXXMemberOrOperatorMemberCallExpr's wrapper: the P4405
      // analysis evaluations need no wrapper.
      if (CS->ensureRuntimeSemantic(getContext(), Dtor->getDeclContext()) !=
          ContractEvaluationSemantic::Ignore) {
        AnyActive = true;
        break;
      }
  if (!AnyActive) {
    EmitCall();
    return;
  }
  // Checked at the call: this caller's own code, which another TU's copy of
  // it may leave out, so never settled (noteContractEvaluation).
  CurFnHoldsUnsettledContract = true;

  // As EmitCallWithCallSiteContracts, with no parameters to bind: look at
  // the call through the destructor for the state the contract emitters
  // read.
  const Decl *SavedCodeDecl = CurCodeDecl;
  const Decl *SavedFuncDecl = CurFuncDecl;
  llvm::Value *SavedThis = CXXThisValue;
  CharUnits SavedThisAlign = CXXThisAlignment;
  auto EnterDtor = [&] {
    CurCodeDecl = Dtor;
    CurFuncDecl = Dtor;
    CXXThisValue = This;
    CXXThisAlignment = CharUnits();
  };
  auto LeaveDtor = [&] {
    CurCodeDecl = SavedCodeDecl;
    CurFuncDecl = SavedFuncDecl;
    CXXThisValue = SavedThis;
    CXXThisAlignment = SavedThisAlign;
  };

  // For a noexcept destructor, as in its body, an exception from the
  // evaluation terminates (interfaceContractsTerminateOnThrow).
  bool TerminateOnThrow = interfaceContractsTerminateOnThrow(*this, Dtor);
  if (TerminateOnThrow)
    EHStack.pushTerminate();
  RunCleanupsScope CaptureScope(*this);
  EnterDtor();
  EmitInterfacePreconditionsAndCaptures(Dtor);
  LeaveDtor();
  EmitCall();
  if (HaveInsertPoint()) {
    EnterDtor();
    EmitPostContracts(nullptr);
    LeaveDtor();
  }
  CaptureScope.ForceCleanup();
  if (TerminateOnThrow)
    EHStack.popTerminate();

}

RValue CodeGenFunction::EmitCallWithCallSiteContracts(
    const CXXMethodDecl *MD, const CGFunctionInfo &FnInfo,
    const CGCallee &Callee, ReturnValueSlot Slot, CallArgList &Args,
    llvm::Value *ContractThis, const CallExpr *CE,
    llvm::CallBase **CallOrInvoke) {
  // The contracts name MD's parameters, and are emitted here as they would
  // be in MD's wrapper: bind each parameter to the argument evaluated for
  // it, and look at the call through MD for the rest of the state the
  // contract emitters read.  Entries this displaces are put back at the end.
  SmallVector<std::pair<const Decl *, std::optional<Address>>, 8> SavedDecls;
  auto Unbind = [&](const Decl *D) {
    auto It = LocalDeclMap.find(D);
    if (It == LocalDeclMap.end()) {
      SavedDecls.push_back({D, std::nullopt});
      return;
    }
    SavedDecls.push_back({D, It->second});
    LocalDeclMap.erase(It);
  };

  // A scalar argument is copied to a temporary the predicates can name, and
  // passed on from there, so the call sees what the preconditions saw.
  struct Reload {
    CallArg *Arg;
    Address Temp;
    QualType Ty;
  };
  SmallVector<Reload, 4> Reloads;
  unsigned ArgIdx = 1; // Args[0] is the object argument.
  for (const ParmVarDecl *PD : MD->parameters()) {
    CallArg &A = Args[ArgIdx++];
    Unbind(PD);
    if (A.hasLValue()) {
      RValue RV = A.getRValue(*this);
      A = CallArg(RV, A.Ty);
    }
    RValue RV = A.getKnownRValue();
    Address Addr = Address::invalid();
    if (RV.isAggregate()) {
      Addr = RV.getAggregateAddress().withElementType(
          ConvertTypeForMem(PD->getType()));
    } else {
      Addr = CreateMemTemp(PD->getType(), "contract.arg");
      LValue LV = MakeAddrLValue(Addr, PD->getType());
      if (RV.isComplex())
        EmitStoreOfComplex(RV.getComplexVal(), LV, /*isInit=*/true);
      else
        EmitStoreOfScalar(RV.getScalarVal(), LV, /*isInit=*/true);
      Reloads.push_back({&A, Addr, PD->getType()});
    }
    LocalDeclMap.insert({PD, Addr});
  }
  // The contracts in effect may be another declaration's, naming its
  // parameters (MapContractParameters).
  if (const FunctionDecl *Owner = MD->getContractsOwner(); Owner && Owner != MD)
    for (const ParmVarDecl *OPD : Owner->parameters())
      if (const ParmVarDecl *PD = MD->getCorrespondingParam(OPD); PD != OPD) {
        Unbind(OPD);
        LocalDeclMap.insert({OPD, LocalDeclMap.find(PD)->second});
      }

  // The state the contract emitters read: the function whose contracts
  // these are, and its object.
  const Decl *SavedCodeDecl = CurCodeDecl;
  const Decl *SavedFuncDecl = CurFuncDecl;
  llvm::Value *SavedThis = CXXThisValue;
  CharUnits SavedThisAlign = CXXThisAlignment;
  auto EnterMD = [&] {
    CurCodeDecl = MD;
    CurFuncDecl = MD;
    CXXThisValue = ContractThis;
    CXXThisAlignment = CharUnits();
  };
  auto LeaveMD = [&] {
    CurCodeDecl = SavedCodeDecl;
    CurFuncDecl = SavedFuncDecl;
    CXXThisValue = SavedThis;
    CXXThisAlignment = SavedThisAlign;
  };

  // For a noexcept MD, as in its body, an exception from the evaluation
  // terminates (interfaceContractsTerminateOnThrow).
  bool TerminateOnThrow = interfaceContractsTerminateOnThrow(*this, MD);
  if (TerminateOnThrow)
    EHStack.pushTerminate();

  // The captures are destroyed after the postconditions, before the rest of
  // the full-expression.
  RunCleanupsScope CaptureScope(*this);

  EnterMD();
  EmitInterfacePreconditionsAndCaptures(MD);
  LeaveMD();

  for (const Reload &R : Reloads) {
    LValue LV = MakeAddrLValue(R.Temp, R.Ty);
    R.Arg->setRValue(R.Ty->isAnyComplexType()
                         ? RValue::getComplex(
                               EmitLoadOfComplex(LV, CE->getExprLoc()))
                         : RValue::get(EmitLoadOfScalar(LV, CE->getExprLoc())));
  }

  QualType ResultTy = MD->getReturnType();
  ReturnValueSlot CallSlot = Slot;
  if (hasAggregateEvaluationKind(ResultTy) && Slot.isNull())
    CallSlot = ReturnValueSlot(CreateMemTemp(ResultTy, "contract.result"),
                               /*IsVolatile=*/false);
  RValue RV = EmitCall(FnInfo, Callee, CallSlot, Args, CallOrInvoke,
                       /*IsMustTail=*/false, CE->getExprLoc());

  llvm::Value *ScalarResult = nullptr;
  if (HaveInsertPoint()) {
    Address SavedReturnValue = ReturnValue;
    bool SavedBound = ContractResultBoundToReturnSlot;
    EnterMD();
    if (ResultTy->isVoidType()) {
      EmitPostContracts(nullptr);
    } else if (RV.isScalar()) {
      ReturnValue = CreateMemTemp(ResultTy, "contract.retval");
      EmitStoreOfScalar(RV.getScalarVal(),
                        MakeAddrLValue(ReturnValue, ResultTy),
                        /*isInit=*/true);
      EmitPostContracts(nullptr);
      if (HaveInsertPoint())
        ScalarResult = EmitLoadOfScalar(MakeAddrLValue(ReturnValue, ResultTy),
                                        CE->getExprLoc());
    } else if (RV.isComplex()) {
      ReturnValue = CreateMemTemp(ResultTy, "contract.retval");
      EmitStoreOfComplex(RV.getComplexVal(),
                         MakeAddrLValue(ReturnValue, ResultTy),
                         /*isInit=*/true);
      EmitPostContracts(nullptr);
      RV = RValue::getComplex(EmitLoadOfComplex(
          MakeAddrLValue(ReturnValue, ResultTy), CE->getExprLoc()));
    } else {
      // The call has initialized the result, and nothing owns it yet: a
      // handler that throws must destroy it ([except.ctor]/2).
      ReturnValue = RV.getAggregateAddress();
      RunCleanupsScope ResultScope(*this);
      if (getLangOpts().Exceptions)
        if (QualType::DestructionKind DK = ResultTy.isDestructedType())
          if (DK != QualType::DK_nontrivial_c_struct ||
              CallSlot.isExternallyDestructed())
            pushDestroy(EHCleanup, ReturnValue, ResultTy, getDestroyer(DK),
                        /*useEHCleanupForArray=*/true);
      EmitPostContracts(nullptr);
      ResultScope.ForceCleanup();
    }
    LeaveMD();
    ReturnValue = SavedReturnValue;
    ContractResultBoundToReturnSlot = SavedBound;
  }

  if (ScalarResult)
    CaptureScope.ForceCleanup({&ScalarResult});
  else
    CaptureScope.ForceCleanup();
  if (TerminateOnThrow)
    EHStack.popTerminate();
  if (ScalarResult)
    RV = RValue::get(ScalarResult);

  for (auto &[D, Addr] : llvm::reverse(SavedDecls)) {
    LocalDeclMap.erase(D);
    if (Addr)
      LocalDeclMap.insert({D, *Addr});
  }
  return RV;
}

void CodeGenFunction::EmitVirtualContractWrapperBody(llvm::Function *Fn,
                                                     const CXXMethodDecl *MD) {
  GlobalDecl GD(MD);
  const FunctionProtoType *FPT = MD->getType()->castAs<FunctionProtoType>();
  QualType ResultType = FPT->getReturnType();

  // Set up the function like a thunk.
  const CGFunctionInfo &FnInfo = CGM.getTypes().arrangeCXXMethodDeclaration(MD);
  CurGD = GD;
  CurFuncIsThunk = true;

  // Build FunctionArgs.
  FunctionArgList FunctionArgs;
  CGM.getCXXABI().buildThisParam(*this, FunctionArgs);
  FunctionArgs.append(MD->param_begin(), MD->param_end());

  // Start the function.
  auto NL = ApplyDebugLocation::CreateEmpty(*this);
  StartFunction(GlobalDecl(), ResultType, Fn, FnInfo, FunctionArgs,
                MD->getLocation());
  auto AL = ApplyDebugLocation::CreateArtificial(*this);

  // Set up the this pointer and CurCodeDecl so contract emission works.
  CGM.getCXXABI().EmitInstanceFunctionProlog(*this);
  CXXThisValue = CXXABIThisValue;
  CurCodeDecl = MD;
  CurFuncDecl = MD;
  MapContractParameters(MD);
  // If any parameter is destroyed in the callee (e.g. [[clang::trivial_abi]]),
  // the wrapper owns it until the virtual call runs. Push a cleanup so a
  // throwing interface precondition does not leak it, and deactivate it as
  // control transfers to the virtual callee.
  for (const ParmVarDecl *PD : MD->parameters()) {
    QualType Ty = PD->getType();
    if (Ty->isRecordType() &&
        Ty->castAsRecordDecl()->isParamDestroyedInCallee()) {
      if (QualType::DestructionKind DtorKind =
              PD->needsDestruction(getContext())) {
        Address DeclPtr = LocalDeclMap.find(PD)->second;
        pushDestroy(DtorKind, DeclPtr, Ty);
        CalleeDestructedParamCleanups[PD] = EHStack.stable_begin();
      }
    }
  }
  // The interface contracts are evaluated as in MD's body: for a noexcept
  // MD, an exception from a violation handler, the selector, or a capture
  // terminates the program rather than leave the wrapper (the vtable call is
  // to a noexcept function in any case).  StartFunction had no declaration
  // to take the exception specification from, so enter it here, above the
  // prologue's cleanups, and leave it below after popping the body's.
  bool TerminateOnThrow = interfaceContractsTerminateOnThrow(*this, MD);
  if (TerminateOnThrow)
    EHStack.pushTerminate();
  EHScopeStack::stable_iterator BodyDepth = EHStack.stable_begin();

  // Phase 1: Emit interface preconditions and initialize postcondition
  // captures in lexical order (same as normal function prologue).
  EmitInterfacePreconditionsAndCaptures(MD);

  // Phase 2: Virtual dispatch through the vtable.
  // Build call arguments: this + parameters.
  CallArgList CallArgs;
  QualType ThisType = MD->getThisType();
  CallArgs.add(RValue::get(LoadCXXThis()), ThisType);
  for (const ParmVarDecl *PD : MD->parameters()) {
    EmitDelegateCallArg(CallArgs, PD, SourceLocation());
    if (auto It = CalleeDestructedParamCleanups.find(PD);
        It != CalleeDestructedParamCleanups.end()) {
      llvm::Instruction *IsActive =
          Builder.CreateFlagLoad(llvm::Constant::getNullValue(Int8PtrTy));
      CallArgs.addArgCleanupDeactivation(It->second, IsActive);
    }
  }

  // Use virtual call mechanism.
  llvm::FunctionType *CallFnTy = CGM.getTypes().GetFunctionType(FnInfo);
  Address ThisAddr = LoadCXXThisAddress();
  CGCallee Callee = CGCallee::forVirtual(nullptr, GD, ThisAddr, CallFnTy);

  // Determine return value slot.
  ReturnValueSlot Slot;
  if (!ResultType->isVoidType() &&
      (FnInfo.getReturnInfo().getKind() == ABIArgInfo::Indirect ||
       hasAggregateEvaluationKind(ResultType)))
    Slot = ReturnValueSlot(ReturnValue, ResultType.isVolatileQualified(),
                           /*IsUnused=*/false, /*IsExternallyDestructed=*/true);

  // Emit the virtual call.
  llvm::CallBase *CallOrInvoke = nullptr;
  RValue RV = EmitCall(FnInfo, Callee, Slot, CallArgs, &CallOrInvoke);

  // Phase 3: Emit interface postconditions using the standard path.
  // The call has initialized the returned object, which a handler that
  // throws must destroy ([except.ctor]/2).  A thunk gets no live flag from
  // StartFunction, so make one here, set now that the object exists.
  if (getLangOpts().Exceptions && !Slot.isNull())
    if (ResultType.isDestructedType()) {
      RawAddress Flag = CreateTempAlloca(Builder.getInt1Ty(), CharUnits::One(),
                                         "retval.live");
      Builder.CreateStore(Builder.getTrue(), Flag);
      ReturnValueLiveFlag = Flag.getPointer();
    }

  if (ResultType->isVoidType() || !Slot.isNull()) {
    EmitPostContractsWithRetvalCleanup(nullptr);
  } else if (RV.isComplex()) {
    Address SavedReturnValue = ReturnValue;
    ReturnValue = CreateMemTemp(ResultType, "contract.retval");
    EmitStoreOfComplex(RV.getComplexVal(),
                       MakeAddrLValue(ReturnValue, ResultType),
                       /*isInit=*/true);
    EmitPostContractsWithRetvalCleanup(nullptr);
    if (HaveInsertPoint())
      RV = RValue::getComplex(EmitLoadOfComplex(
          MakeAddrLValue(ReturnValue, ResultType), MD->getLocation()));
    ReturnValue = SavedReturnValue;
  } else {
    // Scalar direct return: store into a memory-typed temporary (handling
    // bool/_BitInt conversions cleanly) and reload any mutation.
    Address SavedReturnValue = ReturnValue;
    ReturnValue = CreateMemTemp(ResultType, "contract.retval");
    EmitStoreOfScalar(RV.getScalarVal(),
                      MakeAddrLValue(ReturnValue, ResultType),
                      /*isInit=*/true);
    EmitPostContractsWithRetvalCleanup(nullptr);
    if (HaveInsertPoint())
      RV = RValue::get(EmitLoadOfScalar(
          MakeAddrLValue(ReturnValue, ResultType), MD->getLocation()));
    ReturnValue = SavedReturnValue;
  }

  // Emit return via the thunk pattern.
  if (!ResultType->isVoidType() && Slot.isNull())
    CGM.getCXXABI().EmitReturnFromThunk(*this, RV, ResultType);

  // Disable tail call / autorelease.
  AutoreleaseResult = false;

  // Leave the noexcept scope, which FinishFunction, seeing no declaration,
  // would not.
  if (TerminateOnThrow) {
    PopCleanupBlocks(BodyDepth);
    EHStack.popTerminate();
  }

  // Clear thunk state and finish.
  CurCodeDecl = nullptr;
  CurFuncDecl = nullptr;
  FinishFunction();
}

/// Refinable bodies: note an evaluation of \p S in the function being
/// emitted.  Unless its semantic is settled, another translation unit's copy
/// of the function may evaluate it differently, so facts about this copy's
/// body may not reach callers that may run another copy (GenerateCode).
void CodeGenFunction::noteContractEvaluation(const ContractStmt &S) {
  CurFnHoldsUnsettledContract = true;
}
