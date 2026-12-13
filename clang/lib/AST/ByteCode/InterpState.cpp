//===--- InterpState.cpp - Interpreter for the constexpr VM -----*- C++ -*-===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//

#include "InterpState.h"
#include "EvalSettings.h"
#include "InterpFrame.h"
#include "InterpStack.h"
#include "MemberPointer.h"
#include "Record.h"
#include "Program.h"
#include "State.h"
#include "clang/AST/DeclCXX.h"
#include "clang/AST/DeclTemplate.h"

using namespace clang;
using namespace clang::interp;

InterpState::InterpState(const EvalSettings &Settings, Program &P,
                         InterpStack &Stk, FrameAllocator &FrameAlloc,
                         Context &Ctx, SourceMapper *M)
    : State(Ctx.getASTContext(), Settings.SProxy, Settings.EvalStatus), M(M),
      FrameAlloc(FrameAlloc), P(P), Stk(Stk), Ctx(Ctx), BottomFrame(*this),
      Current(&BottomFrame), StepsLeft(Ctx.getLangOpts().ConstexprStepLimit),
      InfiniteSteps(StepsLeft == 0), EvalID(Ctx.getEvalID()) {
  InConstantContext = Settings.InConstantContext;
  CheckingPotentialConstantExpression =
      Settings.CheckingPotentialConstantExpression;
  CheckingForUndefinedBehavior = Settings.CheckingForUndefinedBehavior;
  EvaluateContracts = EvaluateContracts && Settings.EvaluateContracts;
  EvalMode = Settings.EvalMode;
  ContractViolationSink = Settings.ContractViolations;
  SkippedContractSink = Settings.SkippedContract;
}

InterpState::InterpState(const EvalSettings &Settings, Program &P,
                         InterpStack &Stk, FrameAllocator &FrameAlloc,
                         Context &Ctx, const Function *Func)
    : State(Ctx.getASTContext(), Settings.SProxy, Settings.EvalStatus),
      M(nullptr), FrameAlloc(FrameAlloc), P(P), Stk(Stk), Ctx(Ctx),
      BottomFrame(*this), Current(&BottomFrame),
      StepsLeft(Ctx.getLangOpts().ConstexprStepLimit),
      InfiniteSteps(StepsLeft == 0), EvalID(Ctx.getEvalID()) {
  InConstantContext = Settings.InConstantContext;
  CheckingPotentialConstantExpression =
      Settings.CheckingPotentialConstantExpression;
  CheckingForUndefinedBehavior = Settings.CheckingForUndefinedBehavior;
  EvaluateContracts = EvaluateContracts && Settings.EvaluateContracts;
  EvalMode = Settings.EvalMode;
  ContractViolationSink = Settings.ContractViolations;
  SkippedContractSink = Settings.SkippedContract;
}

InterpState::InterpState(Expr::EvalStatus &Status, Program &P, InterpStack &Stk,
                         FrameAllocator &FrameAlloc, Context &Ctx,
                         SourceMapper *M)
    : State(Ctx.getASTContext(), /*SProxy=*/nullptr, Status), M(M),
      FrameAlloc(FrameAlloc), P(P), Stk(Stk), Ctx(Ctx), BottomFrame(*this),
      Current(&BottomFrame), StepsLeft(Ctx.getLangOpts().ConstexprStepLimit),
      InfiniteSteps(StepsLeft == 0), EvalID(Ctx.getEvalID()) {
  InConstantContext = true;
  CheckingPotentialConstantExpression = false;
  CheckingForUndefinedBehavior = true;
  EvalMode = EvaluationMode::ConstantExpression;
}

bool InterpState::inConstantContext() const {
  if (ConstantContextOverride)
    return *ConstantContextOverride;

  return InConstantContext;
}

InterpState::~InterpState() {
  assert(Current->isBottomFrame());

  // Hand the contract violations back for the caller to report.
  if (ContractViolationSink)
    for (RecordedContractViolation &P : ContractViolations)
      ContractViolationSink->push_back(std::move(P));
  if (SkippedContractSink)
    *SkippedContractSink |= SkippedContract;

  while (DeadBlocks) {
    DeadBlock *Next = DeadBlocks->Next;

    // There might be a pointer in a global structure pointing to the dead
    // block.
    for (Pointer *P = DeadBlocks->B.Pointers; P; P = P->asBlockPointer().Next)
      DeadBlocks->B.removePointer(P);

    std::free(DeadBlocks);
    DeadBlocks = Next;
  }
}

void InterpState::cleanup() {
  // As a last resort, make sure all pointers still pointing to a dead block
  // don't point to it anymore.
  if (Alloc)
    Alloc->cleanup();
}

const Frame *InterpState::getCurrentFrame() { return Current; }

void InterpState::deallocateWithPointers(Block *B) {
  assert(B);
  assert(B->hasPointers());
  assert(!B->isDynamic());
  assert(!B->isGlobal());
  assert(!B->isDead());
  assert(!B->isInitialized());

  size_t Size = B->getAllocSize();
  // Allocate a new block, transferring over pointers.
  char *Memory =
      reinterpret_cast<char *>(std::malloc(sizeof(DeadBlock) + Size));
  auto *D = new (Memory) DeadBlock(DeadBlocks, B);
  // Since the block doesn't hold any actual data anymore, we can just
  // memcpy() everything over.
  std::memcpy(D->rawData(), B->rawData(), Size);
  D->B.IsInitialized = false;
}

bool InterpState::maybeDiagnoseDanglingAllocations() {
  if (!Alloc)
    return true;

  bool NoAllocationsLeft = !Alloc->hasAllocations();

  if (!checkingPotentialConstantExpression()) {
    for (const auto &[Source, Site] : Alloc->allocation_sites()) {
      assert(!Site.empty());

      CCEDiag(Source->getExprLoc(), diag::note_constexpr_memory_leak)
          << (Site.size() - 1) << Source->getSourceRange();
    }
  }
  // Keep evaluating before C++20, since the CXXNewExpr wasn't valid there
  // in the first place.
  return NoAllocationsLeft || !getLangOpts().CPlusPlus20;
}

StdAllocatorCaller InterpState::getStdAllocatorCaller(StringRef Name) const {
  for (const InterpFrame *F = Current; F; F = F->Caller) {
    const Function *Func = F->getFunction();
    if (!Func)
      continue;
    const auto *MD = dyn_cast_if_present<CXXMethodDecl>(Func->getDecl());
    if (!MD)
      continue;
    const IdentifierInfo *FnII = MD->getIdentifier();
    if (!FnII || !FnII->isStr(Name))
      continue;

    const auto *CTSD =
        dyn_cast<ClassTemplateSpecializationDecl>(MD->getParent());
    if (!CTSD)
      continue;

    const IdentifierInfo *ClassII = CTSD->getIdentifier();
    const TemplateArgumentList &TAL = CTSD->getTemplateArgs();
    if (CTSD->isInStdNamespace() && ClassII && ClassII->isStr("allocator") &&
        TAL.size() >= 1 && TAL[0].getKind() == TemplateArgument::Type) {
      QualType ElemType = TAL[0].getAsType();
      const auto *NewCall = cast<CallExpr>(F->Caller->getExpr(F->getRetOpPC()));
      return {NewCall, ElemType};
    }
  }

  return {};
}

bool InterpState::diagnoseStepLimitExceeded(CodePtr OpPC) {
  FFDiag(Current->getSource(OpPC), diag::note_constexpr_step_limit_exceeded, 1)
      << getLangOpts().ConstexprStepLimit;
  Note(Current->getSource(OpPC), diag::note_constexpr_steps);
  return false;
}

void InterpState::noteModifiedInPredicate(Block *B) {
  for (PredicateRollback *R = Rollback; R; R = R->outer())
    R->save(B);
}

/// Calls \p OnPrim(Offset, T) for each Pointer or MemberPointer and
/// \p OnMap(Offset) for each InitMapPtr held in an object described by \p D
/// at \p Offset of a block's data: the parts of a block that a byte copy
/// cannot save and restore.  \p Complete says whether the object is a
/// complete object, which holds its virtual bases.
template <typename PrimFn, typename MapFn>
static void forEachNonTrivialSlot(const Descriptor *D, unsigned Offset,
                                  bool Complete, PrimFn &OnPrim,
                                  MapFn &OnMap) {
  if (D->isPrimitive()) {
    PrimType T = D->getPrimType();
    if (T == PT_Ptr || T == PT_MemberPtr)
      OnPrim(Offset, T);
    return;
  }
  if (D->isPrimitiveArray()) {
    OnMap(Offset);
    PrimType T = D->getPrimType();
    if (T == PT_Ptr || T == PT_MemberPtr)
      for (unsigned I = 0, N = D->getNumElems(); I != N; ++I)
        OnPrim(Offset + sizeof(InitMapPtr) + I * D->getElemSize(), T);
    return;
  }
  if (D->isCompositeArray()) {
    for (unsigned I = 0, N = D->getNumElems(); I != N; ++I)
      forEachNonTrivialSlot(D->ElemDesc,
                            Offset + I * D->getElemSize() +
                                sizeof(InlineDescriptor),
                            /*Complete=*/true, OnPrim, OnMap);
    return;
  }
  if (const Record *R = D->ElemRecord) {
    for (const Record::Base &B : R->bases())
      forEachNonTrivialSlot(B.Desc, Offset + B.Offset, /*Complete=*/false,
                            OnPrim, OnMap);
    for (const Record::Field &F : R->fields())
      forEachNonTrivialSlot(F.Desc, Offset + F.Offset, /*Complete=*/true,
                            OnPrim, OnMap);
    if (Complete)
      for (const Record::Base &V : R->virtual_bases())
        forEachNonTrivialSlot(V.Desc, Offset + V.Offset, /*Complete=*/false,
                              OnPrim, OnMap);
  }
}

/// A block's state when a predicate first modified it: its bytes (metadata
/// and data), and copies of the objects in it that a byte copy cannot hold.
struct PredicateRollback::SavedBlock {
  Block *B = nullptr;
  std::unique_ptr<std::byte[]> Bytes;
  llvm::SmallVector<std::pair<unsigned, Pointer>, 2> Ptrs;
  llvm::SmallVector<std::pair<unsigned, MemberPointer>, 0> MemberPtrs;
  /// Copies of the init maps, owned here.
  llvm::SmallVector<std::pair<unsigned, InitMapPtr>, 0> Maps;
  /// For a dynamic allocation: keeps the block from being freed if the
  /// predicate deallocates it, so that it can be revived.
  std::optional<Pointer> Keep;
  const Expr *AllocSource = nullptr;
  DynamicAllocator::Form AllocForm = DynamicAllocator::Form::NonArray;

  ~SavedBlock() {
    for (auto &[Offset, Map] : Maps)
      Map.deleteInitMap();
  }
};

PredicateRollback::PredicateRollback(InterpState &S)
    : S(S), Outer(S.Rollback), Frame(S.Current) {
  for (const auto &[Source, Site] : S.getAllocator().allocation_sites())
    for (const auto &Alloc : Site.Allocations)
      OldAllocations.insert(Alloc.block());
  S.Rollback = this;
}

bool PredicateRollback::createdInPredicate(const Block *B) const {
  if (B->isDynamic())
    return !OldAllocations.contains(B);
  const auto *Addr = reinterpret_cast<const std::byte *>(B);
  for (const InterpFrame *F = S.Current; F && F != Frame;
       F = static_cast<const InterpFrame *>(F->getCaller())) {
    if (F->isBottomFrame())
      break;
    const auto *Begin = reinterpret_cast<const std::byte *>(F);
    if (Addr >= Begin && Addr < Begin + InterpFrame::allocSize(F->getFunction()))
      return true;
  }
  return false;
}

void PredicateRollback::save(Block *B) {
  if (!B->isInitialized() || B->isDead() || createdInPredicate(B) ||
      !SavedBlocks.insert(B).second)
    return;
  auto SB = std::make_unique<SavedBlock>();
  SB->B = B;
  SB->Bytes = std::make_unique<std::byte[]>(B->getAllocSize());
  std::memcpy(SB->Bytes.get(), B->rawData(), B->getAllocSize());
  auto OnPrim = [&](unsigned Offset, PrimType T) {
    std::byte *P = B->data() + Offset;
    if (T == PT_Ptr)
      SB->Ptrs.emplace_back(Offset, *reinterpret_cast<Pointer *>(P));
    else
      SB->MemberPtrs.emplace_back(Offset,
                                  *reinterpret_cast<MemberPointer *>(P));
  };
  auto OnMap = [&](unsigned Offset) {
    InitMapPtr &IMP = *reinterpret_cast<InitMapPtr *>(B->data() + Offset);
    InitMapPtr Copy;
    if (IMP.hasInitMap())
      Copy.setInitMap(IMP->clone());
    else
      Copy.V = IMP.V;
    SB->Maps.emplace_back(Offset, Copy);
  };
  forEachNonTrivialSlot(B->getDescriptor(), 0, /*Complete=*/true, OnPrim,
                        OnMap);
  if (B->isDynamic()) {
    SB->Keep.emplace(B);
    SB->AllocSource = B->getDescriptor()->asExpr();
    if (std::optional<DynamicAllocator::Form> F =
            S.getAllocator().getAllocationForm(SB->AllocSource))
      SB->AllocForm = *F;
  }
  Saved.push_back(std::move(SB));
}

void PredicateRollback::restore(SavedBlock &SB) {
  Block *B = SB.B;
  if (B->isDynamic() && B->isDead() &&
      !S.getAllocator().revive(SB.AllocSource, SB.AllocForm, B))
    return;
  // A block whose lifetime ended during the predicate (a temporary of the
  // predicate itself) has nothing to restore.
  if (!B->isInitialized() || B->isDead())
    return;
  // Destroy the objects the block holds now, copy its bytes back, and then
  // copy the saved objects into place.
  auto Destroy = [&](unsigned Offset, PrimType T) {
    std::byte *P = B->data() + Offset;
    if (T == PT_Ptr)
      reinterpret_cast<Pointer *>(P)->~Pointer();
    else
      reinterpret_cast<MemberPointer *>(P)->~MemberPointer();
  };
  auto DeleteMap = [&](unsigned Offset) {
    reinterpret_cast<InitMapPtr *>(B->data() + Offset)->deleteInitMap();
  };
  forEachNonTrivialSlot(B->getDescriptor(), 0, /*Complete=*/true, Destroy,
                        DeleteMap);
  std::memcpy(B->rawData(), SB.Bytes.get(), B->getAllocSize());
  for (const auto &[Offset, P] : SB.Ptrs)
    new (B->data() + Offset) Pointer(P);
  for (const auto &[Offset, MP] : SB.MemberPtrs)
    new (B->data() + Offset) MemberPointer(MP);
  for (const auto &[Offset, Map] : SB.Maps) {
    InitMapPtr &IMP = *reinterpret_cast<InitMapPtr *>(B->data() + Offset);
    IMP.V = InitMapPtr::NoInitMapValue;
    if (Map.hasInitMap())
      IMP.setInitMap(const_cast<InitMapPtr &>(Map)->clone());
    else
      IMP.V = Map.V;
  }
}

unsigned PredicateRollback::discardNewAllocations(const Expr **First) {
  llvm::SmallVector<std::pair<const Expr *, Block *>, 2> New;
  for (const auto &[Source, Site] : S.getAllocator().allocation_sites())
    for (const auto &Alloc : Site.Allocations)
      if (!OldAllocations.contains(Alloc.block()))
        New.emplace_back(Source, Alloc.block());
  if (First && !New.empty())
    *First = New.front().first;
  for (auto &[Source, B] : New)
    S.getAllocator().deallocate(Source, B);
  return New.size();
}

PredicateRollback::~PredicateRollback() {
  S.Rollback = Outer;
  discardNewAllocations();
  for (auto &SB : llvm::reverse(Saved))
    restore(*SB);
}
