// vim: set sts=2 ts=8 sw=2 tw=99 et:
//
// SPDX-License-Identifier: BSD-3-Clause
//
// Copyright (c) 2006-2026 AlliedModders LLC
//
#pragma once

#include <sp_vm_types.h>
#include <functional>
#include <vector>

#include <amtl/am-fixedarray.h>
#include <smx/smx-v2-opcodes.h>
#include <sp_vm_types.h>
#include <utils/bitset.h>
#include "control-flow.h"
#include "type-desc.h"

namespace sp {
namespace v2 {

class Runtime;

class MethodVerifier final
{
  public:
    explicit MethodVerifier(Runtime* rt, uint32_t method_index);

    typedef std::function<void(uint32_t)> ExternalFuncRefCallback;
    void collectExternalFuncRefs(const ExternalFuncRefCallback& callback);

    ke::RefPtr<ControlFlowGraph> verify();

    int32_t max_stack() const { return max_stack_; }
    uint32_t max_eval_stack_depth() const { return max_eval_stack_depth_; }
    uint32_t max_eval_stack_bytes() const { return max_eval_stack_bytes_; }
    ke::FixedArray<const TypeDesc*>&& local_types() { return std::move(local_types_); }
    ke::FixedArray<const TypeDesc*>&& arg_types() { return std::move(arg_types_); }
    ke::FixedArray<const TypeDesc*>&& upvar_types() { return std::move(upvar_types_); }
    BitSet&& mutated_args() { return std::move(mutated_args_); }

    const TypeDesc* cell_type() const;
    const TypeDesc* any_type() const;
    const TypeDesc* int64_type() const;
    const TypeDesc* intptr_type() const;
    const TypeDesc* float32_type() const;
    const TypeDesc* double_type() const;
    const TypeDesc* null_type() const;

  private:
    bool more() const {
        return cip_ < stop_at_;
    }

    void markArgSlotWritten(cell_t offset) {
        if (offset < 0)
            mutated_args_.set(-offset - 1);
    }

  private:
    bool verifyOp(OPCODE op);
    const TypeDesc* verifyStackOffset(cell_t offset);
    bool verifyDatAddress(cell_t offset);
    bool verifyDatString(uint16_t index);
    bool verifyArrayType(const TypeDesc* type) {
        if (!type->IsArrayish())
            return false;
        if (type->array_elt()->element_size() > UINT16_MAX)
            return false;
        return true;
    }
    const TypeDesc* verifyGlobalIndex(uint16_t index);
    bool verifyJumpOffset(cell_t offset);
    bool verifyParamCount(uint32_t nparams);
    bool verifyDimensionCount(cell_t ndims);
    bool verifyCallArguments(const smx_rtti_method* method, const TypeDesc* sig,
                             uint32_t arg_count, OPCODE op);
    bool ValidateCallArg(const TypeDesc* formal, const TypeDesc* arg, bool to_native);
    bool ValidateCallArgs(const TypeDesc* sig, uint32_t argc, uint32_t first_formal,
                          uint32_t num_formals, bool callee_is_native);
    bool ValidateFlatArrayArg(const TypeDesc* formal, const TypeDesc* arg, bool to_native);
    bool ValidateReferenceArg(const TypeDesc* formal, const TypeDesc* arg);
    bool ValidateLegacyVarArg(const TypeDesc* arg);
    bool reportError(int err);

    cell_t readCell() {
        return read<cell_t>();
    }
    int16_t readInt16() {
        return read<int16_t>();
    }
    template <typename T> T read() {
        assert(cip_ + sizeof(T) <= stop_at_);
        T val = *reinterpret_cast<const T*>(cip_);
        cip_ += sizeof(T);
        return val;
    }

    struct VerifyData : public IBlockData {
        VerifyData()
         : stack_bytes(0)
        {}
        VerifyData(const VerifyData& other)
         : stack(other.stack),
           stack_bytes(other.stack_bytes)
        {}

        VerifyData& operator=(const VerifyData& other) {
            stack = other.stack;
            stack_bytes = other.stack_bytes;
            return *this;
        }

        std::vector<const TypeDesc*> stack;
        uint32_t stack_bytes;

        std::unique_ptr<VerifyData> entry;
    };

    bool handleJoins();
    const TypeDesc* ComputeJoinType(const TypeDesc* t1, const TypeDesc* t2);
    bool verifyJoin(VerifyData* first, VerifyData* other);
    bool verifyJoins(Block* block);
    bool pushStack(const TypeDesc* type);
    bool popStack(TypeKind kind);
    bool popStack(const TypeDesc** type);
    bool popCell();
    bool checkCell(const TypeDesc* td);
    bool popIntOrFloat();
    bool checkIntOrFloat(const TypeDesc* td);
    bool checkInt(const TypeDesc* td);
    bool popInt32();
    bool popStack(uint32_t num_operands);
    bool pushHeap(uint32_t num_cells);

    bool verifyLocalSlots();

    enum class StoreContext {
        Store,
        CallSite,
    };

    bool ValidateStore(const TypeDesc* dest, const TypeDesc* src, StoreContext ctx = StoreContext::Store);

  private:
    Runtime* rt_;
    SmxImage* smx_;
    ke::RefPtr<ControlFlowGraph> graph_;
    Block* block_;
    const smx_rtti_method* method_ = nullptr;
    ke::FixedArray<const TypeDesc*> local_types_;
    ke::FixedArray<const TypeDesc*> arg_types_;
    ke::FixedArray<const TypeDesc*> upvar_types_;
    BitSet mutated_args_;
    std::vector<Block*> verify_joins_;
    const TypeDesc* return_type_ = nullptr;
    uint32_t arg_count_ = 0;
    bool is_variadic_ = false;
    int code_version_;
    uint32_t code_features_;
    uint32_t method_index_;
    size_t datSize_;
    uint32_t max_stack_;
    uint32_t max_eval_stack_depth_ = 0;
    uint32_t max_eval_stack_bytes_ = 0;
    const uint8_t* code_;
    const uint8_t* insn_;
    const uint8_t* cip_;
    const uint8_t* prev_cip_;
    const uint8_t* stop_at_;
    ExternalFuncRefCallback collect_func_refs_;
};

} // namespace v2
} // namespace sp
