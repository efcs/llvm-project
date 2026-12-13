//===--- InterpState.h - Interpreter state for the constexpr VM -*- C++ -*-===//
//
// Part of the LLVM Project, under the Apache License v2.0 with LLVM Exceptions.
// See https://llvm.org/LICENSE.txt for license information.
// SPDX-License-Identifier: Apache-2.0 WITH LLVM-exception
//
//===----------------------------------------------------------------------===//
//
// Definition of the interpreter state and entry point.
//
//===----------------------------------------------------------------------===//

#ifndef LLVM_CLANG_AST_INTERP_INTERPSTATE_H
#define LLVM_CLANG_AST_INTERP_INTERPSTATE_H

#include "Context.h"
#include "DynamicAllocator.h"
#include "Floating.h"
#include "FrameAllocator.h"
#include "Function.h"
#include "InterpFrame.h"
#include "InterpStack.h"
#include "State.h"
#include <limits>

namespace clang {
namespace interp {
class Context;
class SourceMapper;
struct EvalSettings;
class PredicateRollback;

struct StdAllocatorCaller {

  const Expr *Call = nullptr;
  QualType AllocType;
  explicit operator bool() { return Call; }
};

// FIXME: Create one for the "checking potential constant expression"
// evaluation.
enum class EvaluationKind : uint8_t {
  None,
  Dtor, /// We're checking for constant destruction of a global variable.
};

/// Interpreter context.
class InterpState final : public State {
public:
  InterpState(const EvalSettings &Settings, Program &P, InterpStack &Stk,
              FrameAllocator &FrameAlloc, Context &Ctx,
              SourceMapper *M = nullptr);

  InterpState(const EvalSettings &Settings, Program &P, InterpStack &Stk,
              FrameAllocator &FA, Context &Ctx, const Function *Func);

  InterpState(Expr::EvalStatus &Status, Program &P, InterpStack &Stk,
              FrameAllocator &FA, Context &Ctx, SourceMapper *M);

  ~InterpState();

  void cleanup();

  InterpState(const InterpState &) = delete;
  InterpState &operator=(const InterpState &) = delete;

  bool diagnosing() const { return getEvalStatus().Diag != nullptr; }

  // Stack frame accessors.
  const Frame *getCurrentFrame() override;
  unsigned getCallStackDepth() override { return FrameDepth + 1; }
  bool stepsLeft() const override { return true; }
  bool inConstantContext() const;

  /// Deallocates a pointer.
  void deallocate(Block *B) {
    // The block might have a pointer saved in a field in its data
    // that points to the block itself. We call the dtor first,
    // which will destroy all the data but leave InlineDescriptors
    // intact. If the block THEN still has pointers, we create a
    // DeadBlock for it in deallocateWithPointers().
    if (B->IsInitialized)
      B->invokeDtor();

    if (LLVM_LIKELY(!B->hasPointers()))
      return;

    deallocateWithPointers(B);
  }

  /// Delegates source mapping to the mapper.
  SourceInfo getSource(CodePtr PC) const { return M->getSource(PC); }

  Context &getContext() const { return Ctx; }

  void setEvalLocation(SourceLocation SL) { this->EvalLocation = SL; }

  DynamicAllocator &getAllocator() {
    if (!Alloc) {
      if (!Allocator)
        Allocator.emplace();
      Alloc = std::make_unique<DynamicAllocator>(*Allocator);
    }

    return *Alloc;
  }

  /// Diagnose any dynamic allocations that haven't been freed yet.
  /// Will return \c false if there were any allocations to diagnose,
  /// \c true otherwise.
  bool maybeDiagnoseDanglingAllocations();

  StdAllocatorCaller getStdAllocatorCaller(StringRef Name) const;

  void *allocate(size_t Size, unsigned Align = 8) const {
    if (!Allocator)
      Allocator.emplace();
    return Allocator->Allocate(Size, Align);
  }
  template <typename T> T *allocate(size_t Num = 1) const {
    return static_cast<T *>(allocate(Num * sizeof(T), alignof(T)));
  }

  template <typename T> T allocAP(unsigned BitWidth) {
    unsigned NumWords = APInt::getNumWords(BitWidth);
    if (NumWords == 1)
      return T(BitWidth);
    uint64_t *Mem = (uint64_t *)this->allocate(NumWords * sizeof(uint64_t));
    // std::memset(Mem, 0, NumWords * sizeof(uint64_t)); // Debug
    return T(Mem, BitWidth);
  }

  Floating allocFloat(const llvm::fltSemantics &Sem) {
    if (Floating::singleWord(Sem))
      return Floating(llvm::APFloatBase::SemanticsToEnum(Sem));

    unsigned NumWords =
        APInt::getNumWords(llvm::APFloatBase::getSizeInBits(Sem));
    uint64_t *Mem = (uint64_t *)this->allocate(NumWords * sizeof(uint64_t));
    // std::memset(Mem, 0, NumWords * sizeof(uint64_t)); // Debug
    return Floating(Mem, llvm::APFloatBase::SemanticsToEnum(Sem));
  }
  const CXXRecordDecl **allocMemberPointerPath(unsigned Length) {
    return reinterpret_cast<const CXXRecordDecl **>(
        this->allocate(Length * sizeof(CXXRecordDecl *)));
  }
  PointerPathEntry *allocPointerPath(unsigned Length,
                                     const PointerPathEntry *OldPP) {
    assert(Length != 0);
    auto *PP = reinterpret_cast<PointerPathEntry *>(
        this->allocate(Length * sizeof(PointerPathEntry)));
    if (OldPP)
      std::memcpy(PP, OldPP, sizeof(PointerPathEntry) * Length);
    return PP;
  }
  /// Allocate a new pointer path of Length \c NewLength.
  /// NewLength - 1 elements are copied form \c OldPP.
  PointerPathEntry *extendPointerPath(unsigned NewLength,
                                      const PointerPathEntry *OldPP,
                                      PointerPathEntry NewEntry) {
    auto *PP = reinterpret_cast<PointerPathEntry *>(
        this->allocate(NewLength * sizeof(PointerPathEntry)));
    if (OldPP)
      std::memcpy(PP, OldPP, sizeof(PointerPathEntry) * (NewLength - 1));
    PP[NewLength - 1] = NewEntry;
    return PP;
  }

  /// Note that a step has been executed. If there are no more steps remaining,
  /// diagnoses and returns \c false.
  bool noteStep(CodePtr OpPC) {
    if (InfiniteSteps)
      return true;

    --StepsLeft;
    if (LLVM_LIKELY(StepsLeft != 0))
      return true;

    return diagnoseStepLimitExceeded(OpPC);
  }

  bool initializingBlock(const Block *B) const {
    for (PtrView V : InitializingPtrs)
      if (V.block() == B)
        return true;
    return false;
  }

  bool lifetimeStartedInEvaluation(const Block *B) const {
    if (EvalKind == EvaluationKind::None)
      return B->getEvalID() == EvalID;

    if (EvalKind == EvaluationKind::Dtor) {
      assert(EvaluatingDecl);
      if (B->getDescriptor()->asVarDecl() == EvaluatingDecl)
        return EvaluatingDecl->getType().isConstQualified();
    }
    return false;
  }

  /// Return if we're checking if a global variable has a constant destructor.
  bool checkingConstantDestruction() const {
    return EvalKind == EvaluationKind::Dtor;
  }
  /// Return if we're checking if a global variable has a constant destructor
  /// and the given pointer is pointing to the variable we're checking that for.
  bool checkingConstantDestruction(const Pointer &Ptr) const {
    return checkingConstantDestruction(Ptr.getRootVarDecl());
  }
  bool checkingConstantDestruction(const VarDecl *VD) const {
    return EvalKind == EvaluationKind::Dtor && VD == EvaluatingDecl;
  }

  unsigned newStringID() { return StringID++; }

  /// Allocate memory and create a new InterpFrame for the given function.
  template <typename... Ts>
  InterpFrame *allocFrame(const Function *F, Ts &&...Args) {
    size_t FrameSize = InterpFrame::allocSize(F);
    assert(FrameSize < std::numeric_limits<unsigned>::max());
    InterpFrame *NewFrame = new (FrameAlloc.reserve(FrameSize))
        InterpFrame(*this, F, std::forward<Ts>(Args)...);
    assert(NewFrame);
    return NewFrame;
  }

  /// Set the given frame as the current one.
  void enterFrame(InterpFrame *F) {
    Current = F;
    ++FrameDepth;
  }

  /// Free resources associated with the current frame and set the caller to be
  /// the new current frame.
  void exitFrame() {
    assert(Current);
    assert(FrameDepth > 0);
    unsigned CurrentSize = InterpFrame::allocSize(Current->getFunction());
    InterpFrame *Caller = Current->Caller;
    Current->~InterpFrame();
    FrameAlloc.pop(CurrentSize);
    Current = Caller;
    --FrameDepth;
  }

private:
  friend class EvaluationResult;
  friend class InterpStateCCOverride;
  /// Dead block chain.
  DeadBlock *DeadBlocks = nullptr;
  /// Reference to the offset-source mapping.
  SourceMapper *M;
  /// Allocator for everything else, e.g. floating-point values.
  mutable std::optional<llvm::BumpPtrAllocator> Allocator;
  /// Allocator used for dynamic allocations performed via the program.
  std::unique_ptr<DynamicAllocator> Alloc;
  /// Diagnose that we've reached the constexpr step limit.
  bool diagnoseStepLimitExceeded(CodePtr OpPC);

  FrameAllocator &FrameAlloc;

  /// Deallocate a block that still has pointers pointing to it.
  void deallocateWithPointers(Block *B);

public:
  CodePtr PC;
  /// Reference to the module containing all bytecode.
  Program &P;
  /// Temporary stack.
  InterpStack &Stk;
  /// Interpreter Context.
  Context &Ctx;
  /// Bottom function frame.
  InterpFrame BottomFrame;
  /// The current frame.
  InterpFrame *Current = nullptr;
  /// Source location of the evaluating expression
  SourceLocation EvalLocation;
  /// Declaration we're initializing/evaluting, if any.
  const VarDecl *EvaluatingDecl = nullptr;
  /// Steps left during evaluation.
  unsigned StepsLeft = 1;
  /// Whether infinite evaluation steps have been requested. If this is false,
  /// we use the StepsLeft value above.
  const bool InfiniteSteps = false;
  /// ID identifying this evaluation.
  const unsigned EvalID;
  unsigned FrameDepth = 0;

  unsigned StringID = 0;

  EvaluationKind EvalKind = EvaluationKind::None;

  /// Things needed to do speculative execution.
  SmallVectorImpl<PartialDiagnosticAt> *PrevDiags = nullptr;
  bool PrevDiagsEmitted = false;
#ifndef NDEBUG
  unsigned SpeculationDepth = 0;
#endif
  unsigned DiagIgnoreDepth = 0;
  std::optional<bool> ConstantContextOverride;

  llvm::SmallVector<
      std::pair<const Expr *, const LifetimeExtendedTemporaryDecl *>>
      SeenGlobalTemporaries;

  /// List of blocks we're currently running either constructors or destructors
  /// for.
  llvm::SmallVector<PtrView> InitializingPtrs;

  /// Where the contract violations and SkippedContract go when the evaluation
  /// ends (EvalSettings::ContractViolations, EvalSettings::SkippedContract).
  ContractViolationList *ContractViolationSink = nullptr;
  bool *SkippedContractSink = nullptr;

  /// The innermost contract predicate being evaluated, whose modifications
  /// are undone once its value is known (PredicateRollback).
  PredicateRollback *Rollback = nullptr;

  /// Notes that block \p B is about to be modified or deallocated, for every
  /// predicate being evaluated.
  void noteModifiedInPredicate(Block *B);
};

/// Undoes what a contract predicate modifies during constant evaluation, as
/// PredicateRollback in ExprConstant.cpp does for the tree evaluator
///: the predicate is evaluated for real, and each block of
/// the enclosing evaluation is saved the first time the predicate is about
/// to modify or deallocate it, and restored in place when the predicate's
/// evaluation ends.  Blocks created during the predicate -- the locals of the
/// frames it calls, the dynamic allocations it makes -- are not saved; a
/// dynamic allocation it makes and does not free is discarded
/// (discardNewAllocations), and one of the enclosing evaluation that it frees
/// is revived.  Instances nest, and each restores the state at its own start.
class PredicateRollback final {
public:
  explicit PredicateRollback(InterpState &S);
  PredicateRollback(const PredicateRollback &) = delete;
  PredicateRollback &operator=(const PredicateRollback &) = delete;
  ~PredicateRollback();

  PredicateRollback *outer() const { return Outer; }

  /// \p B is about to be modified or deallocated.
  void save(Block *B);

  /// Deallocates the dynamic allocations made during the predicate that are
  /// still live, and returns how many there were, with the first one's
  /// allocating expression in \p First: a predicate that leaks an
  /// allocation is not a core constant expression.
  unsigned discardNewAllocations(const Expr **First = nullptr);

private:
  struct SavedBlock;
  bool createdInPredicate(const Block *B) const;
  void restore(SavedBlock &SB);

  InterpState &S;
  PredicateRollback *Outer;
  /// The frame the predicate is evaluated in.
  const InterpFrame *Frame;
  llvm::SmallPtrSet<const Block *, 8> OldAllocations;
  llvm::SmallPtrSet<const Block *, 8> SavedBlocks;
  llvm::SmallVector<std::unique_ptr<SavedBlock>, 4> Saved;
};

class InterpStateCCOverride final {
public:
  InterpStateCCOverride(InterpState &Ctx, bool Value)
      : Ctx(Ctx), OldCC(Ctx.ConstantContextOverride) {
    // We only override this if the new value is true.
    Enabled = Value;
    if (Enabled)
      Ctx.ConstantContextOverride = Value;
  }
  ~InterpStateCCOverride() {
    if (Enabled)
      Ctx.ConstantContextOverride = OldCC;
  }

private:
  bool Enabled;
  InterpState &Ctx;
  std::optional<bool> OldCC;
};

} // namespace interp
} // namespace clang

#endif
