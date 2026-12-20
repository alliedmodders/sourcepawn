// vim: set ts=8 sw=4 tw=99 sts=4 et:
//
// SPDX-License-Identifier: BSD-3-Clause
//
// Copyright (c) 2026 AlliedModders LLC
//
#include "v2/lowering/lowering.h"

#include <assert.h>
#include <string.h>

#include <list>
#include <memory>
#include <span>
#include <vector>

#include <amtl/am-bits.h>
#include <amtl/am-vector.h>
#include "binary-reader.h"
#include "type-desc.h"
#include "v2/control-flow.h"
#include "v2/lowering/expr-node.h"
#include "v2/lowering/llcode.h"
#include "v2/lowering/ll-op.h"
#include "v2/lowering/lowering-assembler.h"
#include "v2/method-info.h"
#include "v2/opcodes.h"
#include "v2/runtime.h"
#include "utils/bitset.h"
#include "utils/pool-allocator.h"

namespace sp::v2 {

struct LoweringData : public IBlockData {
    LoweringData() : propagated(false) {}
    explicit LoweringData(const std::vector<ExprNode*>& stack)
     : stack(stack),
       propagated(true)
    {}
    std::vector<ExprNode*> stack;
    bool propagated;
};

static inline LLOp LowerJumpToCompareOp(OPCODE op) {
    switch (op) {
        case OP_JEQ:    return LL_EQ_I32;
        case OP_JNEQ:   return LL_NEQ_I32;
        case OP_JSLESS: return LL_SLESS_I32;
        case OP_JSLEQ:  return LL_SLEQ_I32;
        case OP_JSGRTR: return LL_SGRTR_I32;
        case OP_JSGEQ:  return LL_SGEQ_I32;
        default:        assert(false); return LL_NOP;
    }
}

class MethodLowerer
{
  public:
    MethodLowerer(ControlFlowGraph* graph, MethodInfo* method)
     : graph_(graph),
       method_(method),
       rt_(graph->rt()),
       image_(graph->rt()->image()),
       cell_type_(graph->rt()->GetPrimitiveType(TypeKind::Int32)),
       int64_type_(graph->rt()->GetPrimitiveType(TypeKind::Int64)),
       intptr_type_(graph->rt()->GetPrimitiveType(TypeKind::IntPtr)),
       float32_type_(graph->rt()->GetPrimitiveType(TypeKind::Float32)),
       float64_type_(graph->rt()->GetPrimitiveType(TypeKind::Float64)),
       null_type_(graph->rt()->GetPrimitiveType(TypeKind::Null)),
       reader_(nullptr, nullptr)
    {}

    std::unique_ptr<LLCode> Lower();

  private:
    void LowerBlock();
    void LowerInstruction(OPCODE op);
    void EmitJumpTarget(Block* target_block);
    void PatchJumps();

    void emitOp(LLOp op) {
        masm_.emit<uint16_t>((uint16_t)op);
    }

    template <typename T>
    void emitVal(T val) {
        masm_.emit<T>(val);
    }

    void emitVal(VReg val) {
        assert(vregs_overflowed_ || val.valid());
        masm_.emit<uint16_t>(val.index);
    }

    template <typename... Args>
    void emit(LLOp op, Args... args) {
        emitOp(op);
        (emitVal(args), ...);
    }

    void emit_load_const(cell_t value, VReg dest) {
        if (value == 0)
            emit(LL_LOAD_ZERO, dest);
        else
            emit(LL_LOAD_CONST, value, dest);
    }

    ExprNode* popStack() {
        return ke::PopBack(&stack_);
    }

    void pushStack(ExprNode* node) {
        stack_.push_back(node);
    }

    uint32_t GetMethodFromTableId(uint32_t table_id) {
        assert(GetTableIdSelector(table_id) == kTableId_RttiMethod);
        return GetTableIdIndex(table_id);
    }

    VReg AllocateTemp(const TypeDesc* type);
    VReg AllocateTempCells(uint16_t cells, bool is_gcobj = false);
    void FreeReg(VReg reg);
    void FreeReg(VReg* reg);

    ExprNode* CreateLocalNode(const TypeDesc* type, VReg reg) {
        ExprNode* node = pool_.make<ExprNode>(ExprNode::kReg, type);
        node->reg = reg;
        node->reg.owned = false;
        return node;
    }

    ExprNode* CreateConstNode(const TypeDesc* type, cell_t value) {
        return pool_.make<ConstExprNode>(type, value);
    }

    ExprNode* CreateConstNode64(const TypeDesc* type, int64_t value) {
        return pool_.make<ConstExprNode>(type, value);
    }

    ExprNode* CreateUnaryOpNode(const TypeDesc* type, LLOp op, ExprNode* operand) {
        return pool_.make<UnaryExprNode>(type, op, operand);
    }

    ExprNode* CreateBinaryOpNode(const TypeDesc* type, LLOp op, ExprNode* left, ExprNode* right) {
        return pool_.make<BinaryExprNode>(type, op, left, right);
    }

    ExprNode* CreateLoadElemNode(const TypeDesc* type, LLOp opcode, ExprNode* base, ExprNode* index) {
        return pool_.make<LoadElemExprNode>(type, opcode, base, index);
    }

    ExprNode* CreateSlotOpNode(const TypeDesc* type, LLOp opcode, VReg reg) {
        return pool_.make<SlotOpExprNode>(type, opcode, reg);
    }

    uint16_t GetCellCount(const TypeDesc* type) const {
        uint32_t cells = type->slot_size() / sizeof(cell_t);
        assert(cells <= UINT16_MAX);
        return cells;
    }

    ExprNode* CreateTempNode(const TypeDesc* type, VReg reg, bool owns_reg = true) {
        ExprNode* node = pool_.make<ExprNode>(ExprNode::kReg, type);
        node->reg = reg;
        node->reg.owned = owns_reg;
        return node;
    }

    ExprNode* CreateCallNode(const TypeDesc* type, uint32_t method_index, std::span<VReg>&& argv,
                             VReg spread_reg, std::span<VReg>&& args_to_free)
    {
        CallExprNode* node = pool_.make<CallExprNode>(type, std::move(argv), std::move(args_to_free));
        node->method_index = method_index;
        node->spread_reg = spread_reg;
        return node;
    }

    ExprNode* CreateLoadFnNode(const TypeDesc* type, uint32_t fn_id) {
        return pool_.make<LoadFnExprNode>(type, fn_id);
    }

    ExprNode* CreateCallINode(const TypeDesc* type, VReg fn_reg, std::span<VReg>&& argv,
                              std::span<VReg>&& args_to_free)
    {
        CallExprNode* node = pool_.make<CallExprNode>(type, std::move(argv), std::move(args_to_free));
        node->fn_reg = fn_reg;
        return node;
    }

    ExprNode* CreateLoadUpvarNode(const TypeDesc* type, uint32_t index) {
        return pool_.make<LoadUpvarExprNode>(type, index);
    }

    ExprNode* CreateLoadFieldNode(const TypeDesc* type, ExprNode* base, uint32_t offset) {
        return pool_.make<LoadFieldExprNode>(type, base, offset);
    }

    ExprNode* CreateNewObjNode(const TypeDesc* type) {
        return pool_.make<ExprNode>(ExprNode::kNewObj, type);
    }

    bool InitializeRegisters();

    VReg OffsetToVReg(int32_t offset) const {
        auto it = offset_to_vreg_.find(offset);
        assert(it != offset_to_vreg_.end());

        return it->second;
    }

    void FlushEmitStack();
    void FlushEmit(ExprNode* node);
    void ReconcileStack(Block* target);
    void EmitMove(VReg src, VReg dest, const TypeDesc* type);
    VReg EmitNode(ExprNode* node, VReg target_reg = VReg());
    void EmitCall(const smx_rtti_method* method, const TypeDesc* ret_type, VReg fn_reg,
                  VReg dest_reg, const std::span<VReg>& argv, VReg spread_reg = VReg());

    void LowerCall(uint32_t method_index, std::optional<uint8_t> argc,
                   const TypeDesc* sig = nullptr, VReg fn_reg = VReg(),
                   VReg spread_reg = VReg());
    void LowerBinary(LLOp op_i32,
                     const TypeDesc* force_result_type = nullptr);
    void LowerBitwise(LLOp op_i32, LLOp op_i64);
    void LowerUnary(LLOp op_i32, const TypeDesc* force_result_type = nullptr);
    void LowerUpvarCopy(const TypeDesc* closure_td, const TypeDesc* upvar_td,
                        const VReg& closure_reg, const VReg& val_reg, uint32_t offset);

  private:
    ControlFlowGraph* graph_;
    MethodInfo* method_;
    Runtime* rt_;
    SmxImage* image_;
    LoweringAssembler masm_;
    std::vector<Block*> blocks_by_id_;
    std::vector<size_t> jumps_to_patch_;
    std::vector<LLCode::OffsetMapping> mappings_;
    std::vector<uint16_t> addref_args_;
    const TypeDesc* cell_type_ = nullptr;
    const TypeDesc* int64_type_ = nullptr;
    const TypeDesc* intptr_type_ = nullptr;
    const TypeDesc* float32_type_ = nullptr;
    const TypeDesc* float64_type_ = nullptr;
    const TypeDesc* null_type_ = nullptr;
    BinaryReader reader_;

    Block* block_ = nullptr;
    std::vector<ExprNode*> stack_;
    uint32_t base_temp_reg_ = 0;
    uint32_t num_temp_regs_ = 0;
    uint32_t max_callee_args_ = 0;
    bool vregs_overflowed_ = false;
    PoolAllocator pool_;
    std::unordered_map<int32_t, VReg> offset_to_vreg_;
    BitSet temp_regs_used_;
    BitSet gcobj_regs_;
};

std::unique_ptr<LLCode> MethodLowerer::Lower() {
    if (!InitializeRegisters())
        return nullptr;

    AutoClearBlockData<LoweringData> clear_block_data(graph_);

    // :TODO: the last block has the max ID.
    uint32_t max_id = 0;
    for (auto iter = graph_->rpoBegin(); iter != graph_->rpoEnd(); iter++) {
        if ((*iter)->id() > max_id)
            max_id = (*iter)->id();
    }
    blocks_by_id_.resize(max_id + 1, nullptr);

    for (auto iter = graph_->rpoBegin(); iter != graph_->rpoEnd(); iter++)
        blocks_by_id_[(*iter)->id()] = *iter;

    std::vector<std::pair<size_t, size_t>> block_pcs;
    std::vector<std::vector<uint32_t>> block_successors;
    for (auto iter = graph_->rpoBegin(); iter != graph_->rpoEnd(); iter++) {
        block_ = *iter;

        size_t start_pc = masm_.pc();
        {
            LowerBlock();
        }
        size_t end_pc = masm_.pc();

        block_pcs.push_back({start_pc, end_pc});

        std::vector<uint32_t> succs;
        for (Block* succ : (*iter)->successors()) {
            assert(succ->id() >= 1);
            succs.push_back(succ->id() - 1);
        }
        block_successors.push_back(std::move(succs));
    }
    block_ = nullptr;

    PatchJumps();

    if (vregs_overflowed_) {
        rt_->ReportErrorNumber(SP_ERROR_STACKLOW);
        return nullptr;
    }

    auto bytes = std::make_unique<uint8_t[]>(masm_.code_size());
    memcpy(bytes.get(), masm_.bytes(), masm_.code_size());

    ke::FixedArray<LLBlock> blocks(block_pcs.size());
    for (size_t i = 0; i < block_pcs.size(); i++) {
        size_t start = block_pcs[i].first;
        size_t end = block_pcs[i].second;
        assert(start <= end);
        assert(end <= masm_.code_size());
        blocks[i] = LLBlock{std::span<const uint8_t>(bytes.get() + start, end - start),
                            ke::FixedArray<uint32_t>(std::move(block_successors[i]))};
    }

    return std::make_unique<LLCode>(std::move(bytes), masm_.code_size(), num_temp_regs_,
                                    max_callee_args_,
                                    std::move(mappings_), std::move(gcobj_regs_),
                                    std::move(blocks));
}

bool MethodLowerer::InitializeRegisters() {
    uint32_t current_reg = 0;

    const auto& arg_types = method_->arg_types();
    const BitSet& mutated_args = method_->mutated_args();

    for (size_t i = 0; i < arg_types.size(); i++) {
        int32_t offset = -(int32_t)(i + 1);
        offset_to_vreg_[offset] = VReg(current_reg, 1, false);

        if (mutated_args.test(i) && arg_types[i]->IsHeapItem()) {
            gcobj_regs_.set(current_reg);
            addref_args_.push_back(uint16_t(current_reg));
        }

        // Arguments are always passed in a single cell, for backward
        // compatibility with OP_SYSREQ_N natives.
        current_reg += 1;
    }

    const auto& local_types = method_->local_types();
    for (size_t i = 0; i < local_types.size(); i++) {
        uint16_t cells = GetCellCount(local_types[i]);
        assert(cells >= 1);

        if (local_types[i]->IsHeapItem())
            gcobj_regs_.set(current_reg);

        offset_to_vreg_[i] = VReg(current_reg, cells, false);
        current_reg += cells;
    }

    if (current_reg >= UINT16_MAX) {
        rt_->ReportErrorNumber(SP_ERROR_STACKLOW);
        return false;
    }

    base_temp_reg_ = current_reg;
    num_temp_regs_ = current_reg;
    return true;
}

void MethodLowerer::LowerBlock() {
    block_->label()->bind(masm_.pc());

    if (block_ == graph_->entry().get()) {
        // Arguments, from a callee's point of view, have borrowed references
        // from the caller. This causes a problem when the caller tries to
        // reassign the argument, since then we have no static way of knowing
        // who owns the reference during frame unwinding.
        //
        // For arguments that might be mutated, we insert an explicit AddRef
        // in the prologue. A companion Release is guaranteed because earlier
        // we added these arguments to the gcobjs set.
        assert(block_->predecessors().empty());
        for (uint16_t reg : addref_args_)
            emit(LL_ADDREF, VReg(reg, 1, false));
    }

    const uint8_t* stop_at = block_->end();
    reader_ = BinaryReader(block_->start(), stop_at);

    LoweringData* data = block_->data<LoweringData>();
    if (data)
        stack_ = data->stack;
    else
        stack_.clear();

    while (reader_.cursor() < stop_at) {
        uint32_t high_offset = (uint32_t)(reader_.cursor() - graph_->rt()->code().bytes);
        mappings_.push_back({(uint32_t)masm_.pc(), high_offset});

        OPCODE op = (OPCODE)reader_.read<uint8_t>();
        LowerInstruction(op);
    }

    FlushEmitStack();

    if (block_->endType() == BlockEnd::Jump) {
        Block* target = block_->successors()[0];
        ReconcileStack(target);
        if (target->id() != block_->id() + 1) {
            emitOp(LL_JUMP);
            EmitJumpTarget(target);
        }
    }

    // Propagate stack state.
    for (Block* succ : block_->successors()) {
        if (succ->id() > block_->id()) {
            LoweringData* succ_data = succ->data<LoweringData>();
            if (!succ_data || !succ_data->propagated)
                succ->setData(new LoweringData(stack_));
        }
    }
}

void MethodLowerer::LowerInstruction(OPCODE op) {
    switch (op) {
        case OP_NOP:
            emit(LL_NOP);
            break;

        case OP_LOAD_I_I32:
        case OP_LOAD_I_F32: {
            LowerUnary(LL_LOAD_I_X32,
                       op == OP_LOAD_I_I32 ? cell_type_ : float32_type_);
            break;
        }

        case OP_LOAD_I_I64: {
            LowerUnary(LL_LOAD_I_X64, int64_type_);
            break;
        }

        case OP_LOAD_I_F64: {
            LowerUnary(LL_LOAD_I_X64, float64_type_);
            break;
        }

        case OP_LOAD_I_INTPTR: {
            LLOp llop = intptr_type_->IsWideInt() ? LL_LOAD_I_X64 : LL_LOAD_I_X32;
            LowerUnary(llop, intptr_type_);
            break;
        }

        case OP_LOAD_I_U8:
            LowerUnary(LL_LOAD_I_U8, cell_type_);
            break;
        case OP_LOAD_I_I8:
            LowerUnary(LL_LOAD_I_I8, cell_type_);
            break;
        case OP_LOAD_I_I16:
            LowerUnary(LL_LOAD_I_I16, cell_type_);
            break;

        case OP_LOAD_ELEM_I32:
        case OP_LOAD_ELEM_F32:
        case OP_LOAD_ELEM_I64:
        case OP_LOAD_ELEM_F64:
        case OP_LOAD_ELEM_INTPTR:
        case OP_LOAD_ELEM_U8:
        case OP_LOAD_ELEM_I16:
        case OP_LOAD_ELEM_I8:
        case OP_LOAD_ELEM_A: {
            ExprNode* index = popStack();
            ExprNode* base_node = popStack();
            const TypeDesc* base = base_node->type;

            const TypeDesc* elt = base->array_elt();
            const TypeDesc* result_type = elt->element_size() < 4 ? cell_type_ : elt;

            LLOp llop = LL_NOP;
            if (base->IsFlatArray()) {
                assert(op != OP_LOAD_ELEM_A);
                switch (op) {
                    case OP_LOAD_ELEM_I32: llop = LL_LOAD_ELEM_FLAT_I32; break;
                    case OP_LOAD_ELEM_F32: llop = LL_LOAD_ELEM_FLAT_F32; break;
                    case OP_LOAD_ELEM_I64:
                    case OP_LOAD_ELEM_F64: llop = LL_LOAD_ELEM_FLAT_X64; break;
                    case OP_LOAD_ELEM_INTPTR:
                        llop = intptr_type_->IsWideInt() ?
                               LL_LOAD_ELEM_FLAT_X64 : LL_LOAD_ELEM_FLAT_I32;
                        break;
                    case OP_LOAD_ELEM_U8:  llop = LL_LOAD_ELEM_FLAT_U8; break;
                    case OP_LOAD_ELEM_I16: llop = LL_LOAD_ELEM_FLAT_I16; break;
                    case OP_LOAD_ELEM_I8:  llop = LL_LOAD_ELEM_FLAT_I8; break;
                    default: assert(false); break;
                }
            } else {
                switch (op) {
                    case OP_LOAD_ELEM_I32: llop = LL_LOAD_ELEM_I32; break;
                    case OP_LOAD_ELEM_F32: llop = LL_LOAD_ELEM_F32; break;
                    case OP_LOAD_ELEM_I64:
                    case OP_LOAD_ELEM_F64: llop = LL_LOAD_ELEM_X64; break;
                    case OP_LOAD_ELEM_INTPTR:
                        llop = intptr_type_->IsWideInt() ?
                               LL_LOAD_ELEM_X64 : LL_LOAD_ELEM_I32;
                        break;
                    case OP_LOAD_ELEM_U8:  llop = LL_LOAD_ELEM_U8; break;
                    case OP_LOAD_ELEM_I16: llop = LL_LOAD_ELEM_I16; break;
                    case OP_LOAD_ELEM_I8:  llop = LL_LOAD_ELEM_I8; break;
                    case OP_LOAD_ELEM_A:   llop = LL_LOAD_ELEM_A; break;
                    default: assert(false); break;
                }
            }

            pushStack(CreateLoadElemNode(result_type, llop, base_node, index));
            break;
        }

        case OP_STOR_I_I32:
        case OP_STOR_I_F32:
        case OP_STOR_I_I64:
        case OP_STOR_I_F64:
        case OP_STOR_I_INTPTR:
        case OP_STOR_I_I8:
        case OP_STOR_I_I16:
        case OP_STOR_I_A: {
            LLOp llop = LL_NOP;
            switch (op) {
                case OP_STOR_I_I32:
                case OP_STOR_I_F32: llop = LL_STOR_I_X32; break;
                case OP_STOR_I_I64: llop = LL_STOR_I_X64; break;
                case OP_STOR_I_F64: llop = LL_STOR_I_X64; break;
                case OP_STOR_I_INTPTR:
                    llop = intptr_type_->IsWideInt() ? LL_STOR_I_X64 : LL_STOR_I_X32;
                    break;
                case OP_STOR_I_I8:  llop = LL_STOR_I_I8; break;
                case OP_STOR_I_I16: llop = LL_STOR_I_I16; break;
                case OP_STOR_I_A:   llop = LL_STOR_I_A; break;
                default: assert(false); break;
            }
            ExprNode* val = popStack();
            ExprNode* addr = popStack();

            FlushEmitStack();

            VReg val_reg = EmitNode(val);
            VReg addr_reg = EmitNode(addr);

            emit(llop, addr_reg, val_reg);

            FreeReg(val_reg);
            FreeReg(addr_reg);
            break;
        }

        case OP_STOR_ELEM_I32:
        case OP_STOR_ELEM_F32:
        case OP_STOR_ELEM_I64:
        case OP_STOR_ELEM_F64:
        case OP_STOR_ELEM_INTPTR:
        case OP_STOR_ELEM_I8:
        case OP_STOR_ELEM_I16:
        case OP_STOR_ELEM_A: {
            ExprNode* val = popStack();
            ExprNode* index = popStack();
            ExprNode* base_node = popStack();
            const TypeDesc* base = base_node->type;

            FlushEmitStack();

            VReg val_reg = EmitNode(val);
            VReg index_reg = EmitNode(index);

            if (base->IsFlatArray()) {
                LLOp llop = LL_NOP;
                switch (op) {
                    case OP_STOR_ELEM_I32: llop = LL_STOR_ELEM_FLAT_I32; break;
                    case OP_STOR_ELEM_F32: llop = LL_STOR_ELEM_FLAT_F32; break;
                    case OP_STOR_ELEM_I64:
                    case OP_STOR_ELEM_F64: llop = LL_STOR_ELEM_FLAT_X64; break;
                    case OP_STOR_ELEM_INTPTR:
                        llop = intptr_type_->IsWideInt() ?
                               LL_STOR_ELEM_FLAT_X64 : LL_STOR_ELEM_FLAT_I32;
                        break;
                    case OP_STOR_ELEM_I8:  llop = LL_STOR_ELEM_FLAT_I8; break;
                    case OP_STOR_ELEM_I16: llop = LL_STOR_ELEM_FLAT_I16; break;
                    default: assert(false); break;
                }
                if (auto* slot = base_node->as<SlotOpExprNode>(); slot && slot->opcode == LL_ADDR_S)
                {
                    emit(llop, StorElemFlatArgs{
                        .array_size = (uint32_t)base->array_size(),
                        .base_reg = slot->reg.index,
                        .index_reg = index_reg.index,
                        .val_reg = val_reg.index
                    });
                } else {
                    VReg base_reg = EmitNode(base_node);
                    LLOp iop = LL_NOP;
                    switch (llop) {
                        case LL_STOR_ELEM_FLAT_I32: iop = LL_STOR_ELEM_FLAT_I_I32; break;
                        case LL_STOR_ELEM_FLAT_F32: iop = LL_STOR_ELEM_FLAT_I_F32; break;
                        case LL_STOR_ELEM_FLAT_X64: iop = LL_STOR_ELEM_FLAT_I_X64; break;
                        case LL_STOR_ELEM_FLAT_I8:  iop = LL_STOR_ELEM_FLAT_I_I8; break;
                        case LL_STOR_ELEM_FLAT_I16: iop = LL_STOR_ELEM_FLAT_I_I16; break;
                        default: assert(false); break;
                    }
                    emit(iop, StorElemFlatArgs{
                        .array_size = (uint32_t)base->array_size(),
                        .base_reg = base_reg.index,
                        .index_reg = index_reg.index,
                        .val_reg = val_reg.index
                    });
                    FreeReg(base_reg);
                }
            } else {
                VReg base_reg = EmitNode(base_node);
                LLOp llop = LL_NOP;
                switch (op) {
                    case OP_STOR_ELEM_I32: llop = LL_STOR_ELEM_I32; break;
                    case OP_STOR_ELEM_F32: llop = LL_STOR_ELEM_F32; break;
                    case OP_STOR_ELEM_I64:
                    case OP_STOR_ELEM_F64: llop = LL_STOR_ELEM_X64; break;
                    case OP_STOR_ELEM_INTPTR:
                        llop = intptr_type_->IsWideInt() ?
                               LL_STOR_ELEM_X64 : LL_STOR_ELEM_I32;
                        break;
                    case OP_STOR_ELEM_I8:  llop = LL_STOR_ELEM_I8; break;
                    case OP_STOR_ELEM_I16: llop = LL_STOR_ELEM_I16; break;
                    case OP_STOR_ELEM_A:
                        if (base->array_elt()->IsArrayish())
                            llop = LL_STOR_ELEM_A;
                        else
                            llop = LL_STOR_ELEM_O;
                        break;
                    default: assert(false); break;
                }
                emit(llop, base_reg, index_reg, val_reg);
                FreeReg(base_reg);
            }

            FreeReg(val_reg);
            FreeReg(index_reg);
            break;
        }

        case OP_POP: {
            ExprNode* val = stack_.back();
            if (!val->IsInvariant()) {
                VReg reg = EmitNode(val);
                if (reg.valid())
                    FreeReg(reg);
            } else if (val->kind == ExprNode::kReg) {
                FreeReg(val->reg);
            }
            popStack();
            break;
        }

        case OP_DUP: {
            FlushEmitStack();
            ExprNode* top = stack_.back();
            if (top->kind == ExprNode::kReg) {
                ExprNode* dup = CreateTempNode(top->type, top->reg, false);
                pushStack(dup);
            } else {
                assert(top->kind != ExprNode::kUnaryOp && top->kind != ExprNode::kBinaryOp &&
                       top->kind != ExprNode::kLoadElem);
                pushStack(top);
            }
            break;
        }

        case OP_SWAP: {
            FlushEmitStack();
            ExprNode* val1 = popStack();
            ExprNode* val2 = popStack();
            pushStack(val1);
            pushStack(val2);
            break;
        }

        case OP_RETN: {
            ExprNode* val = popStack();

            FlushEmitStack();

            VReg val_reg = EmitNode(val);
            if (val->type->IsHeapItem())
                emit(LL_RETN_A, val_reg);
            else
                emit(LL_RETN, val_reg);

            FreeReg(val_reg);
            break;
        }

        case OP_RETV: {
            FlushEmitStack();
            emit(LL_RETV);
            break;
        }

        case OP_SHL:
            LowerBitwise(LL_SHL_I32, LL_SHL_I64);
            break;
        case OP_SHR:
            LowerBitwise(LL_SHR_I32, LL_SHR_I64);
            break;
        case OP_SSHR:
            LowerBitwise(LL_SSHR_I32, LL_SSHR_I64);
            break;
        case OP_AND:
            LowerBitwise(LL_AND_I32, LL_AND_I64);
            break;
        case OP_OR:
            LowerBitwise(LL_OR_I32, LL_OR_I64);
            break;
        case OP_XOR:
            LowerBitwise(LL_XOR_I32, LL_XOR_I64);
            break;
        case OP_SUB:
            LowerBinary(LL_SUB_I32);
            break;
        case OP_SMUL:
            LowerBinary(LL_SMUL_I32);
            break;
        case OP_SDIV:
            LowerBinary(LL_SDIV_I32);
            break;
        case OP_SMOD:
            LowerBinary(LL_SMOD_I32);
            break;
        case OP_ADD:
            LowerBinary(LL_ADD_I32);
            break;
        case OP_NOT:
            LowerUnary(LL_NOT_I32, cell_type_);
            break;

        case OP_INC:
        case OP_DEC: {
            ExprNode* a = popStack();
            pushStack(a);
            if (a->type->kind() == TypeKind::Float32) {
                pushStack(CreateConstNode(float32_type_, sp_ftoc(op == OP_INC ? 1.0f : -1.0f)));
                LowerBinary(LL_ADD_I32, float32_type_);
            } else if (a->type->kind() == TypeKind::Float64) {
                double val = (op == OP_INC ? 1.0 : -1.0);
                pushStack(CreateConstNode64(float64_type_, ke::BitCast<int64_t>(val)));
                LowerBinary(LL_ADD_I32, float64_type_);
            } else if (a->type->IsWideInt()) {
                pushStack(CreateConstNode64(a->type, op == OP_INC ? 1 : -1));
                LowerBinary(LL_ADD_I32, a->type);
            } else {
                pushStack(CreateConstNode(cell_type_, op == OP_INC ? 1 : -1));
                LowerBinary(LL_ADD_I32, cell_type_);
            }
            break;
        }

        case OP_NEG:
            LowerUnary(LL_NEG_I32);
            break;
        case OP_INVERT: {
            ExprNode* a = popStack();
            if (a->type->IsWideInt())
                pushStack(CreateUnaryOpNode(int64_type_, LL_INVERT_I64, a));
            else
                pushStack(CreateUnaryOpNode(cell_type_, LL_INVERT_I32, a));
            break;
        }
        case OP_TEST:
            LowerUnary(LL_TEST_I32, cell_type_);
            break;
        case OP_CVT_F32:
            LowerUnary(LL_CVT_F32, float32_type_);
            break;
        case OP_CVT_F64: {
            if (stack_.back()->type->kind() == TypeKind::Float32) {
                ExprNode* val = popStack();
                pushStack(CreateUnaryOpNode(float64_type_, LL_CVT_F32_F64, val));
            } else {
                LowerUnary(LL_CVT_F64, float64_type_);
            }
            break;
        }

        case OP_COPYARRAY: {
            ExprNode* src_node = popStack();
            ExprNode* dest_node = popStack();

            FlushEmitStack();

            VReg src_reg = EmitNode(src_node);
            VReg dest_reg = EmitNode(dest_node);

            const TypeDesc* src = src_node->type;
            const TypeDesc* dest = dest_node->type;
            uint32_t bytes = src->array_size() * dest->array_elt()->element_size();

            if (dest->IsFlatArray() || src->IsFlatArray()) {
                VReg flat_src_reg = src_reg;
                VReg flat_dest_reg = dest_reg;

                if (!src->IsFlatArray()) {
                    flat_src_reg = AllocateTemp(cell_type_);
                    emit(LL_ARRAY_TO_FLAT, src_reg, flat_src_reg);
                } else if (!dest->IsFlatArray()) {
                    flat_dest_reg = AllocateTemp(cell_type_);
                    emit(LL_ARRAY_TO_FLAT, dest_reg, flat_dest_reg);
                }

                assert(!dest->array_elt()->IsHeapItem());
                emit(LL_COPYARRAY_FLAT, bytes, flat_src_reg, flat_dest_reg);

                if (!src->IsFlatArray())
                    FreeReg(flat_src_reg);
                if (!dest->IsFlatArray())
                    FreeReg(flat_dest_reg);
            } else if (dest->array_elt()->IsHeapItem()) {
                emit(LL_COPYARRAY_A, src_reg, dest_reg);
            } else {
                emit(LL_COPYARRAY, bytes, src_reg, dest_reg);
            }
            FreeReg(src_reg);
            FreeReg(dest_reg);
            break;
        }

        case OP_SLICE:
        case OP_SLICE_AS: {
            const TypeDesc* result_type;
            ExprNode* index_node;
            ExprNode* base_node;

            if (op == OP_SLICE_AS) {
                uint32_t type_id = reader_.read<uint32_t>();
                result_type = rt_->LoadTypeFromId(type_id);
                index_node = CreateConstNode(cell_type_, 0);
                base_node = popStack();
            } else {
                index_node = popStack();
                base_node = popStack();
                assert(base_node->type->IsArrayish());
                result_type = graph_->rt()->GetSliceType(base_node->type->array_elt());
            }

            const TypeDesc* base = base_node->type;
            FlushEmitStack();
            VReg index_reg = EmitNode(index_node);
            VReg base_reg = EmitNode(base_node);

            VReg dest = AllocateTemp(result_type);

            if (base->IsFlatArray()) {
                emit(LL_SLICE_FLAT, SliceFlatArgs{
                    .td = base,
                    .base_reg = base_reg.index,
                    .index_reg = index_reg.index,
                    .dest_reg = dest.index,
                    .holder_reg = LL_INVALID_REG
                });
            } else {
                emit(LL_SLICE, base_reg, index_reg, dest);
            }

            FreeReg(index_reg);
            FreeReg(base_reg);
            pushStack(CreateTempNode(result_type, dest));
            break;
        }

        case OP_CVT_I64: {
            ExprNode* val = popStack();
            if (val->type->IsWideInt())
                pushStack(val);
            else
                pushStack(CreateUnaryOpNode(int64_type_, LL_CVT_I64, val));
            break;
        }

        case OP_CVT_I32: {
            ExprNode* val = popStack();
            if (val->type->IsWideInt())
                pushStack(CreateUnaryOpNode(cell_type_, LL_TRUNCATE_I64, val));
            else
                pushStack(val);
            break;
        }

        case OP_CVT_INTPTR: {
            ExprNode* val = popStack();
            if (intptr_type_->IsWideInt()) {
                if (val->type->IsWideInt())
                    pushStack(val);
                else
                    pushStack(CreateUnaryOpNode(intptr_type_, LL_CVT_I64, val));
            } else {
                if (val->type->IsInt64())
                    pushStack(CreateUnaryOpNode(intptr_type_, LL_TRUNCATE_I64, val));
                else
                    pushStack(val);
            }
            break;
        }

        case OP_CVT_I16: {
            ExprNode* val = popStack();
            pushStack(CreateUnaryOpNode(cell_type_, LL_CVT_I16, val));
            break;
        }
        case OP_CVT_I8: {
            ExprNode* val = popStack();
            pushStack(CreateUnaryOpNode(cell_type_, LL_CVT_I8, val));
            break;
        }

        case OP_EQ:
            LowerBinary(LL_EQ_I32, cell_type_);
            break;
        case OP_NEQ:
            LowerBinary(LL_NEQ_I32, cell_type_);
            break;
        case OP_SLESS:
            LowerBinary(LL_SLESS_I32, cell_type_);
            break;
        case OP_SLEQ:
            LowerBinary(LL_SLEQ_I32, cell_type_);
            break;
        case OP_SGRTR:
            LowerBinary(LL_SGRTR_I32, cell_type_);
            break;
        case OP_SGEQ:
            LowerBinary(LL_SGEQ_I32, cell_type_);
            break;

        case OP_LOAD_GLB: {
            uint16_t index = reader_.read<uint16_t>();
            const TypeDesc* type = graph_->rt()->GetTypeOfGlobal(index);
            VReg dest = AllocateTemp(type);
            LLOp llop = LL_LOAD_GLB_X32;
            if (type->IsHeapItem())
                llop = LL_LOAD_GLB_A;
            else if (type->IsWideInt())
                llop = LL_LOAD_GLB_X64;
            else if (type->IsFloat64())
                llop = LL_LOAD_GLB_X64;
            emit(llop, index, dest);
            pushStack(CreateTempNode(type, dest));
            break;
        }

        case OP_STOR_GLB: {
            uint16_t index = reader_.read<uint16_t>();
            const TypeDesc* type = graph_->rt()->GetTypeOfGlobal(index);
            ExprNode* val = popStack();
            FlushEmitStack();
            VReg val_reg = EmitNode(val);

            LLOp llop = LL_STOR_GLB_X32;
            if (type->IsHeapItem())
                llop = LL_STOR_GLB_A;
            else if (type->IsWideInt())
                llop = LL_STOR_GLB_X64;
            else if (type->IsFloat64())
                llop = LL_STOR_GLB_X64;

            emit(llop, index, val_reg);
            FreeReg(val_reg);
            break;
        }

        case OP_ADDR_GLB: {
            uint16_t index = reader_.read<uint16_t>();
            const TypeDesc* td = graph_->rt()->GetTypeOfGlobal(index);
            const TypeDesc* ptr_type = td->IsCompositeValue() ? td : graph_->rt()->GetReferenceType(td);
            VReg dest = AllocateTemp(ptr_type);
            emit(LL_ADDR_GLB, index, dest);
            pushStack(CreateTempNode(ptr_type, dest));
            break;
        }

        case OP_LOAD_STR: {
            uint16_t index = reader_.read<uint16_t>();
            const TypeDesc* type = graph_->rt()->GetStringLitType(index);
            VReg dest = AllocateTemp(type);
            emit(LL_LOAD_STR, index, dest);
            pushStack(CreateTempNode(type, dest));
            break;
        }

        case OP_LOAD_S: {
            int16_t offset = reader_.read<int16_t>();
            const TypeDesc* type = method_->GetTypeOfLocal(offset);
            pushStack(CreateLocalNode(type, OffsetToVReg(offset)));
            break;
        }

        case OP_STOR_S: {
            int16_t offset = reader_.read<int16_t>();
            const TypeDesc* type = method_->GetTypeOfLocal(offset);
            ExprNode* val = popStack();

            FlushEmitStack();
            if (type->IsHeapItem()) {
                if (val->IsSafeForDirectGcObjStore()) {
                    VReg target = OffsetToVReg(offset);
                    emit(LL_RELEASE, target);
                    EmitNode(val, target);
                } else {
                    // We must evaluate the RHS into a temporary register first to prevent
                    // use-after-free bugs if the RHS expression references the target local itself.
                    VReg src = EmitNode(val);
                    // Only an arrayish slot can dynamically hold a slice, so other heap
                    // items use a variant without the escape check (see OP_STOR_ELEM_A).
                    LLOp llop = type->IsArrayish() ? LL_STOR_S_A : LL_STOR_S_O;
                    emit(llop, src, OffsetToVReg(offset));
                    FreeReg(src);
                }
            } else {
                VReg target = OffsetToVReg(offset);
                EmitNode(val, target);
            }
            break;
        }

        case OP_ADDR_S: {
            int16_t offset = reader_.read<int16_t>();
            const TypeDesc* td = method_->GetTypeOfLocal(offset);
            const TypeDesc* ptr_type = td->IsCompositeValue() ? td : graph_->rt()->GetReferenceType(td);
            pushStack(CreateSlotOpNode(ptr_type, LL_ADDR_S, OffsetToVReg(offset)));
            break;
        }

        case OP_ZEROFILL_S: {
            int16_t offset = reader_.read<int16_t>();

            // Technically this opcode is only used in initialization, so
            // (1) the stack should be empty and (2) nothing should be
            // reading the slot anyway. But we don't enforce this yet, so
            // flush for safety.
            FlushEmitStack();

            const TypeDesc* td = method_->GetTypeOfLocal(offset);
            emit(LL_ZEROFILL, (uint32_t)td->slot_size(), OffsetToVReg(offset));
            break;
        }

        case OP_STOR_S_C: {
            int16_t offset = reader_.read<int16_t>();
            cell_t value = reader_.read<cell_t>();
            FlushEmitStack();
            VReg dest = OffsetToVReg(offset);
            emit_load_const(value, dest);
            break;
        }

        case OP_IDXADDR: {
            ExprNode* index = popStack();
            ExprNode* base_node = popStack();
            const TypeDesc* base = base_node->type;
            FlushEmitStack();
            VReg index_reg = EmitNode(index);
            VReg base_reg = EmitNode(base_node);

            const TypeDesc* elt = base->array_elt();
            const TypeDesc* result_type;
            if (elt->IsCompositeValue())
                result_type = elt;
            else
                result_type = graph_->rt()->GetReferenceType(elt);

            VReg dest = AllocateTemp(result_type);

            if (base->IsFlatArray()) {
                emit(LL_IDXADDR_FLAT, IdxAddrFlatArgs{
                    .size = (uint32_t)base->array_size(),
                    .elt_size = (uint16_t)base->array_elt()->element_size(),
                    .base_reg = base_reg.index,
                    .index_reg = index_reg.index,
                    .dest_reg = dest.index
                });
            } else {
                emit(LL_IDXADDR, IdxAddrArgs{
                    .base_reg = base_reg.index,
                    .index_reg = index_reg.index,
                    .elt_size = (uint16_t)base->array_elt()->element_size(),
                    .dest_reg = dest.index,
                });
            }

            FreeReg(index_reg);
            FreeReg(base_reg);
            pushStack(CreateTempNode(result_type, dest));
            break;
        }

        case OP_PUSH_C: {
            cell_t value = reader_.read<cell_t>();
            pushStack(CreateConstNode(cell_type_, value));
            break;
        }

        case OP_PUSH_C_I8: {
            int8_t value = reader_.read<int8_t>();
            pushStack(CreateConstNode(cell_type_, (cell_t)value));
            break;
        }

        case OP_PUSH_C_I64: {
            int64_t value = reader_.read<int64_t>();
            pushStack(CreateConstNode64(int64_type_, value));
            break;
        }

        case OP_PUSH_C_F32: {
            float value = reader_.read<float>();
            pushStack(CreateConstNode(float32_type_, sp_ftoc(value)));
            break;
        }

        case OP_PUSH_C_F64: {
            int64_t value = reader_.read<int64_t>();
            pushStack(CreateConstNode64(float64_type_, value));
            break;
        }

        case OP_LOAD_NULL: {
            pushStack(CreateConstNode(null_type_, 0));
            break;
        }

        case OP_LOAD_FN: {
            uint32_t table_id = reader_.read<uint32_t>();
            assert(GetTableIdSelector(table_id) == kTableId_RttiMethod);
            uint32_t fn_id = GetTableIdIndex(table_id);
            const TypeDesc* td = rt_->LoadMethodSignature(fn_id);
            pushStack(CreateLoadFnNode(td, fn_id));
            break;
        }

        case OP_GETFUNCID: {
            ExprNode* fn_node = popStack();

            FlushEmitStack();

            VReg fn_reg = EmitNode(fn_node);
            VReg dest = AllocateTemp(cell_type_);
            emit(LL_GETFUNCID, fn_reg, dest);
            FreeReg(fn_reg);

            pushStack(CreateTempNode(cell_type_, dest));
            break;
        }

        case OP_GETFNOBJ: {
            uint32_t type_id = reader_.read<uint32_t>();
            const TypeDesc* td = rt_->LoadTypeFromId(type_id);
            ExprNode* fn_node = popStack();

            FlushEmitStack();

            VReg fn_reg = EmitNode(fn_node);
            VReg dest = AllocateTemp(td);
            emit(LL_GETFNOBJ, fn_reg, td, dest);
            FreeReg(fn_reg);

            pushStack(CreateTempNode(td, dest));
            break;
        }

        case OP_CALLI: {
            ExprNode* fn_node = popStack();

            FlushEmitStack();

            VReg fn_reg = EmitNode(fn_node);
            const TypeDesc* sig = fn_node->type;
            uint32_t arg_count = sig->expected_argc();
            LowerCall(0, {(uint8_t)arg_count}, sig, fn_reg);
            break;
        }

        case OP_LOAD_FLD: {
            auto fl = image_->ResolveFieldRef(reader_.read<uint32_t>());
            assert(fl);
            const TypeDesc* field_td = rt_->LoadTypeFromId(fl->field->type_id);
            const TypeDesc* class_td = rt_->GetClassdefType(fl->classdef);

            uint32_t relative_field_index = fl->field_index - fl->classdef->first_field;
            uint32_t offset = class_td->cls_offsets()[relative_field_index];

            ExprNode* base_node = popStack();
            FlushEmitStack();

            pushStack(CreateLoadFieldNode(field_td, base_node, offset));
            break;
        }

        case OP_ADDR_FLD: {
            auto fl = image_->ResolveFieldRef(reader_.read<uint32_t>());
            assert(fl);
            const TypeDesc* field_td = rt_->LoadTypeFromId(fl->field->type_id);
            const TypeDesc* class_td = rt_->GetClassdefType(fl->classdef);
            const TypeDesc* pushed_td = field_td->IsCompositeValue() ? field_td : rt_->GetReferenceType(field_td);

            uint32_t relative_field_index = fl->field_index - fl->classdef->first_field;
            uint32_t offset = class_td->cls_offsets()[relative_field_index];

            ExprNode* base_node = popStack();
            FlushEmitStack();
            VReg base_reg = EmitNode(base_node);

            VReg dest = AllocateTemp(pushed_td);

            emit(LL_ADDR_FLD, offset, base_reg, dest);

            FreeReg(base_reg);
            pushStack(CreateTempNode(pushed_td, dest));
            break;
        }

        case OP_STOR_FLD: {
            auto fl = image_->ResolveFieldRef(reader_.read<uint32_t>());
            assert(fl);
            const TypeDesc* field_td = rt_->LoadTypeFromId(fl->field->type_id);
            const TypeDesc* class_td = rt_->GetClassdefType(fl->classdef);

            uint32_t relative_field_index = fl->field_index - fl->classdef->first_field;
            uint32_t offset = class_td->cls_offsets()[relative_field_index];

            ExprNode* val_node = popStack();
            ExprNode* base_node = popStack();

            FlushEmitStack();

            VReg val_reg = EmitNode(val_node);
            VReg base_reg = EmitNode(base_node);

            LLOp llop = LL_STOR_FLD_X32;
            if (field_td->IsHeapItem())
                llop = LL_STOR_FLD_A;
            else if (field_td->IsWideInt())
                llop = LL_STOR_FLD_X64;
            else if (field_td->IsFloat64())
                llop = LL_STOR_FLD_X64;

            emit(llop, offset, base_reg, val_reg);

            FreeReg(val_reg);
            FreeReg(base_reg);
            break;
        }

        case OP_LOAD_FLD_OFFSET: {
            auto fl = image_->ResolveFieldRef(reader_.read<uint32_t>());
            assert(fl);
            const TypeDesc* class_td = rt_->GetClassdefType(fl->classdef);

            uint32_t relative_field_index = fl->field_index - fl->classdef->first_field;
            uint32_t offset = class_td->cls_offsets()[relative_field_index];
            uint32_t cell_offset = offset / sizeof(cell_t);

            pushStack(CreateConstNode(cell_type_, (cell_t)cell_offset));
            break;
        }

        case OP_LOAD_ES_SIZE: {
            uint32_t type_id = reader_.read<uint32_t>();
            const TypeDesc* td = rt_->LoadTypeFromId(type_id);
            uint32_t cell_size = td->slot_size() / sizeof(cell_t);

            pushStack(CreateConstNode(cell_type_, (cell_t)cell_size));
            break;
        }

        case OP_COPYOBJ: {
            uint32_t type_id = reader_.read<uint32_t>();
            const TypeDesc* td = rt_->LoadTypeFromId(type_id);

            ExprNode* src_node = popStack();
            ExprNode* dest_node = popStack();

            FlushEmitStack();

            VReg src_reg = EmitNode(src_node);
            VReg dest_reg = EmitNode(dest_node);

            emit(LL_COPYOBJ, (uint32_t)td->slot_size(), src_reg, dest_reg);

            FreeReg(src_reg);
            FreeReg(dest_reg);
            break;
        }

        case OP_SLICE_ES: {
            uint32_t type_id = reader_.read<uint32_t>();
            const TypeDesc* td = rt_->LoadTypeFromId(type_id);
            uint32_t cell_size = td->slot_size() / sizeof(cell_t);

            ExprNode* base_node = popStack();

            FlushEmitStack();

            const TypeDesc* any_type = graph_->rt()->GetPrimitiveType(TypeKind::Any);
            const TypeDesc* slice_type = graph_->rt()->GetSliceType(any_type);

            VReg base_reg = EmitNode(base_node);
            VReg dest = AllocateTemp(slice_type);

            emit(LL_SLICE_ES, cell_size, base_reg, dest, LL_INVALID_REG);

            FreeReg(base_reg);
            pushStack(CreateTempNode(slice_type, dest));
            break;
        }

        case OP_CALL: {
            uint32_t table_id = reader_.read<uint32_t>();
            uint32_t method_id = GetMethodFromTableId(table_id);
            LowerCall(method_id, {});
            break;
        }

        case OP_CALLN: {
            uint32_t table_id = reader_.read<uint32_t>();
            uint32_t method_id = GetMethodFromTableId(table_id);
            uint8_t nargs = reader_.read<uint8_t>();
            LowerCall(method_id, {nargs});
            break;
        }

        case OP_CALLVA: {
            uint32_t table_id = reader_.read<uint32_t>();
            uint32_t method_id = GetMethodFromTableId(table_id);
            uint8_t nargs = reader_.read<uint8_t>();
            int32_t offset = -(int32_t)(method_->FormalArgc() + 1);
            LowerCall(method_id, {nargs}, nullptr, VReg(), OffsetToVReg(offset));
            break;
        }

        case OP_NEWOBJ: {
            uint32_t table_id = reader_.read<uint32_t>();
            if (GetTableIdSelector(table_id) == kTableId_RttiClassDef) {
                auto smx_classdef_index = GetTableIdIndex(table_id);
                auto smx_classdef = image_->getClassdef(smx_classdef_index);
                auto td = rt_->GetClassdefType(smx_classdef);

                pushStack(CreateNewObjNode(td));
            } else {
                auto method_id = GetMethodFromTableId(table_id);
                LowerCall(method_id, {});
            }
            break;
        }

        case OP_NEWARRAY: {
            uint32_t type_id = reader_.read<uint32_t>();
            const TypeDesc* td = graph_->rt()->LoadTypeFromId(type_id);

            FlushEmitStack();

            VReg size_reg;
            ExprNode* size_node = nullptr;
            if (td->kind() == TypeKind::Array) {
                size_node = popStack();
                size_reg = EmitNode(size_node);
            }

            VReg dest = AllocateTemp(td);
            if (td->kind() == TypeKind::Array)
                emit(LL_NEWARRAY, td, size_reg, dest);
            else
                emit(LL_NEWFIXEDARRAY, td, dest);

            if (size_node)
                FreeReg(size_reg);
            pushStack(CreateTempNode(td, dest));
            break;
        }

        case OP_NEWCLOSURE: {
            uint32_t table_id = reader_.read<uint32_t>();
            assert(GetTableIdSelector(table_id) == kTableId_RttiMethod);

            uint32_t method_id = GetTableIdIndex(table_id);
            auto method = rt_->AcquireMethod(method_id);
            uint32_t num_upvars = (uint32_t)method->upvar_types().size();

            // Flush everything on the stack below the upvar values.
            FlushEmitStack();

            // Pop upvar values in reverse order.
            std::vector<VReg> upvar_regs(num_upvars);
            for (uint32_t i = num_upvars; i > 0; i--) {
                ExprNode* node = popStack();
                upvar_regs[i - 1] = EmitNode(node);
            }

            // Allocate the SpClosure.
            auto closure_td = method->signature();
            VReg closure_reg = AllocateTemp(closure_td);
            emit(LL_NEWCLOSURE, closure_td, method_id, closure_reg);

            // Store each upvar into its slot. For flat arrays and enum structs,
            // we have to perform a deep copy.
            for (uint32_t i = 0; i < num_upvars; i++) {
                const TypeDesc* upvar_td = method->upvar_type(i);
                VReg val_reg = upvar_regs[i];
                uint32_t offset = method->upvar_slot_offset(i);

                LowerUpvarCopy(closure_td, upvar_td, closure_reg, val_reg, offset);

                FreeReg(val_reg);
            }

            pushStack(CreateTempNode(closure_td, closure_reg));
            break;
        }

        case OP_LOAD_UPVAR: {
            uint16_t index = reader_.read<uint16_t>();
            uint32_t offset = method_->upvar_slot_offset(index);
            const TypeDesc* upvar_td = method_->upvar_type(index);

            pushStack(CreateLoadUpvarNode(upvar_td, offset));
            break;
        }

        case OP_STOR_UPVAR: {
            uint16_t index = reader_.read<uint16_t>();
            uint32_t offset = method_->upvar_slot_offset(index);
            const TypeDesc* upvar_td = method_->upvar_type(index);
            ExprNode* val = popStack();

            FlushEmitStack();

            VReg val_reg = EmitNode(val);
            VReg callee_reg = AllocateTempCells(1, false);
            emit(LL_CALLEE, callee_reg);

            LLOp llop;
            if (upvar_td->IsHeapItem())
                llop = LL_STOR_UPVAR_A;
            else if (upvar_td->IsWideInt())
                llop = LL_STOR_UPVAR_X64;
            else if (upvar_td->IsFloat64())
                llop = LL_STOR_UPVAR_X64;
            else
                llop = LL_STOR_UPVAR_X32;
            emit(llop, UpvarArgs{offset, callee_reg.index, val_reg.index});
            FreeReg(val_reg);
            break;
        }

        case OP_ADDR_UPVAR: {
            uint16_t index = reader_.read<uint16_t>();
            uint32_t offset = method_->upvar_slot_offset(index);
            const TypeDesc* upvar_td = method_->upvar_type(index);
            const TypeDesc* ptr_type = upvar_td->IsCompositeValue() ? upvar_td : rt_->GetReferenceType(upvar_td);

            VReg callee_reg = AllocateTempCells(1, false);
            VReg dest = AllocateTemp(ptr_type);

            emit(LL_CALLEE, callee_reg);
            emit(LL_ADDR_UPVAR, UpvarArgs{offset, callee_reg.index, dest.index});

            pushStack(CreateTempNode(ptr_type, dest));
            break;
        }

        case OP_NEWBULKARRAY: {
            uint8_t ndims = reader_.read<uint8_t>();
            uint32_t type_id = reader_.read<uint32_t>();
            const TypeDesc* td = graph_->rt()->LoadTypeFromId(type_id);

            FlushEmitStack();

            VReg base_dim_reg = AllocateTempCells(ndims);
            for (uint8_t i = 0; i < ndims; i++) {
                ExprNode* dim = popStack();
                VReg target_reg(base_dim_reg.index + i, 1, false);
                EmitNode(dim, target_reg);
            }

            VReg dest = AllocateTemp(td);
            emit(LL_NEWBULKARRAY, ndims, td, base_dim_reg, dest);

            FreeReg(base_dim_reg);

            pushStack(CreateTempNode(td, dest));
            break;
        }

        case OP_FILLARRAY: {
            ExprNode* base_node = popStack();
            uint32_t data_offs = reader_.read<uint32_t>();

            FlushEmitStack();

            VReg base_reg = EmitNode(base_node);

            const TypeDesc* td = base_node->type;
            BinaryReader br = image_->GetDataReader(data_offs);
            auto data_bytes = br.readCompactUint32();
            assert(data_bytes);

            uint32_t array_bytes = td->array_size() * td->array_elt()->element_size();
            uint32_t pad_bytes = array_bytes - *data_bytes;

            if (td->IsFlatArray())
                emit(LL_FILLARRAY_FLAT, data_offs, pad_bytes, base_reg);
            else
                emit(LL_FILLARRAY, data_offs, pad_bytes, base_reg);
            FreeReg(base_reg);
            break;
        }

        case OP_JUMP: {
            FlushEmitStack();

            // Skip past jump target.
            reader_.read<cell_t>();

            Block* target = block_->successors()[0];
            ReconcileStack(target);

            // Don't emit JUMP if it's the next block.
            if (target->id() != block_->id() + 1) {
                emit(LL_JUMP);
                EmitJumpTarget(target);
            }
            break;
        }

        case OP_JZER:
        case OP_JNZ: {
            ExprNode* val = popStack();

            FlushEmitStack();

            // Skip past jump target.
            reader_.read<cell_t>();

            VReg val_reg = EmitNode(val);

            // If the register will need an LL_RELEASE instruction, we can't
            // fuse it into the LL_JZER/LL_JNZ. We'd have to propagate the
            // release into both blocks which is too complicated. Instead,
            // we force the heap value to a boolean value by an additional
            // TEST instruction, which allows us to eagerly release the
            // original value.
            VReg test_reg = val_reg;
            if (val->type->IsHeapItem() && val_reg.owned) {
                test_reg = AllocateTemp(cell_type_);
                emit(LL_TEST_I32, val_reg, test_reg);
                FreeReg(&val_reg);
            }

            emit(op == OP_JZER ? LL_JZER : LL_JNZ, test_reg);

            Block* target_block = block_->successors()[1];
            EmitJumpTarget(target_block);

            Block* fallthrough_block = block_->successors()[0];
            ReconcileStack(fallthrough_block);
            if (fallthrough_block->id() != block_->id() + 1) {
                emit(LL_JUMP);
                EmitJumpTarget(fallthrough_block);
            }

            FreeReg(val_reg);
            if (test_reg != val_reg)
                FreeReg(test_reg);
            break;
        }

        case OP_JEQ:
        case OP_JNEQ:
        case OP_JSLESS:
        case OP_JSGRTR:
        case OP_JSGEQ:
        case OP_JSLEQ: {
            LLOp llop = LL_NOP;
            switch (op) {
                case OP_JEQ:    llop = LL_JEQ; break;
                case OP_JNEQ:   llop = LL_JNEQ; break;
                case OP_JSLESS: llop = LL_JSLESS; break;
                case OP_JSGRTR: llop = LL_JSGRTR; break;
                case OP_JSGEQ:  llop = LL_JSGEQ; break;
                case OP_JSLEQ:  llop = LL_JSLEQ; break;
                default: assert(false); break;
            }
            // Skip past jump target.
            reader_.read<cell_t>();

            ExprNode* right = popStack();
            ExprNode* left = popStack();

            FlushEmitStack();

            VReg cmp_reg;
            VReg left_reg = EmitNode(left);
            VReg right_reg = EmitNode(right);

            if ((left->type->IsHeapItem() && left_reg.owned) ||
                (right->type->IsHeapItem() && right_reg.owned))
            {
                // See JZER/JNZ for why this is necessary.
                cmp_reg = AllocateTemp(cell_type_);
                emit(LowerJumpToCompareOp(op), left_reg, right_reg, cmp_reg);

                FreeReg(&left_reg);
                FreeReg(&right_reg);

                emit(LL_JNZ, cmp_reg);
            } else {
                emit(llop, left_reg, right_reg);
            }

            EmitJumpTarget(block_->successors()[1]);

            Block* fallthrough_block = block_->successors()[0];
            ReconcileStack(fallthrough_block);
            if (fallthrough_block->id() != block_->id() + 1) {
                emit(LL_JUMP);
                EmitJumpTarget(fallthrough_block);
            }

            FreeReg(left_reg);
            FreeReg(right_reg);
            FreeReg(cmp_reg);
            break;
        }

        case OP_SWITCH: {
            ExprNode* val = popStack();

            FlushEmitStack();

            VReg val_reg = EmitNode(val);

            emit(LL_SWITCH, val_reg);

            cell_t ncases = reader_.read<cell_t>();
            // Skip default value.
            reader_.read<cell_t>();

            emitVal<cell_t>(ncases);

            Block* default_block = block_->successors()[0];
            EmitJumpTarget(default_block);

            for (cell_t i = 0; i < ncases; i++) {
                cell_t case_value = reader_.read<cell_t>();
                reader_.read<cell_t>();
                emitVal<cell_t>(case_value);
                Block* target_block = block_->successors()[1 + i];
                EmitJumpTarget(target_block);
            }
            FreeReg(val_reg);
            break;
        }

        case OP_SIZEOF: {
            ExprNode* val = popStack();
            assert(val->type->IsArrayish() && !val->type->array_has_fixed_size());
            pushStack(CreateUnaryOpNode(cell_type_, LL_SIZEOF_ARRAY, val));
            break;
        }

        default:
            assert(false);
            break;
    }
}

void MethodLowerer::FlushEmitStack() {
    for (ExprNode* node : stack_)
        FlushEmit(node);
}

void MethodLowerer::FlushEmit(ExprNode* node) {
    // Only skip flushing if the register is owned by the stack. Otherwise, a
    // LOAD_S later followed by DUP would result in an aliasing problem, where
    // an assignment to the local would affect both the local and the value on
    // the expression stack.
    if (node->kind == ExprNode::kReg && node->reg.owned)
        return;

    VReg temp = AllocateTemp(node->type);
    EmitNode(node, temp);

    node->kind = ExprNode::kReg;
    node->reg = temp;
    node->reg.owned = true;
}

void MethodLowerer::EmitMove(VReg src, VReg dest, const TypeDesc* type) {
    // Although we can allocate sequential runs for large local variables, we
    // never move those around on the stack.
    assert(src.cells == dest.cells);
    assert(src.cells == 1 || src.cells == 2);

    if (src == dest)
        return;

    if (type->IsHeapItem()) {
        if (gcobj_regs_.test(dest.index)) {
            emit(LL_RELEASE, dest);
            emit(LL_ADDREF, src);
        }
        emit(LL_MOVE, src, dest);
    } else {
        if (type->IsWideInt() || type->IsFloat64())
            emit(LL_MOVE64, src, dest);
        else
            emit(LL_MOVE, src, dest);
    }
}

void MethodLowerer::ReconcileStack(Block* target) {
    LoweringData* data = target->data<LoweringData>();
    if (!data || !data->propagated)
        return;

    // Assert only one successor (combined with the earlier checks, this is
    // also asserting there is no critical edge). Otherwise, we couldn't be
    // guaranteed that we own any HeapItem registers we're about to free.
    assert(block_->successors().size() == 1 && block_->successors()[0] == target);

    const auto& target_stack = data->stack;
    assert(stack_.size() == target_stack.size());

    struct Move {
        VReg src;
        VReg dest;
        const TypeDesc* type;
    };

    std::list<Move> moves;
    std::vector<VReg> gcregs_to_free;
    for (size_t i = 0; i < stack_.size(); i++) {
        assert(stack_[i]->kind == ExprNode::kReg);
        assert(target_stack[i]->kind == ExprNode::kReg);

        VReg src = stack_[i]->reg;
        VReg dest = target_stack[i]->reg;
        if (src != dest) {
            moves.push_back({src, dest, stack_[i]->type});
            gcregs_to_free.push_back(src);
        }
    }

    std::vector<VReg> temps_to_free;

    while (!moves.empty()) {
        size_t size_before = moves.size();

        auto it = moves.begin();
        while (it != moves.end()) {
            bool blocked = false;
            for (const auto& other : moves) {
                if (&other != &*it && other.src == it->dest) {
                    blocked = true;
                    break;
                }
            }

            if (!blocked) {
                EmitMove(it->src, it->dest, it->type);
                it = moves.erase(it);
                continue;
            }
            it++;
        }

        if (moves.size() < size_before)
            continue;

        auto cycle_it = moves.begin();
        VReg temp = AllocateTemp(cycle_it->type);
        temps_to_free.push_back(temp);

        EmitMove(cycle_it->src, temp, cycle_it->type);

        VReg old_src = cycle_it->src;
        for (auto& m : moves) {
            if (m.src == old_src)
                m.src = temp;
        }
    }

    for (VReg temp : temps_to_free)
        FreeReg(temp);

    // Any registers that used to contain heap items need to have an
    // LL_RELEASE emitted. As an optimization we could avoid the
    // unnecessary Release/AddRef given that ownership is being
    // transferred, but for now keep it simple.
    for (VReg reg : gcregs_to_free)
        FreeReg(reg);
}

void MethodLowerer::EmitJumpTarget(Block* target_block) {
    if (target_block->label()->bound()) {
        emitVal<cell_t>(target_block->label()->offset());
    } else {
        jumps_to_patch_.push_back(masm_.pc());
        emitVal<cell_t>(target_block->id());
    }
}

void MethodLowerer::PatchJumps() {
    for (size_t patch_offset : jumps_to_patch_) {
        cell_t* patch_ptr = reinterpret_cast<cell_t*>(masm_.bytes() + patch_offset);
        cell_t target_block_id = *patch_ptr;
        Block* target_block = blocks_by_id_[target_block_id];
        assert(target_block != nullptr);
        *patch_ptr = (cell_t)target_block->label()->offset();
    }
}

void MethodLowerer::LowerBinary(LLOp op_i32, const TypeDesc* force_result_type) {
    ExprNode* right = popStack();
    ExprNode* left = popStack();
    LLOp llop;
    const TypeDesc* type;

    if (left->type->kind() == TypeKind::Float32 && right->type->kind() == TypeKind::Float32) {
        llop = (LLOp)(op_i32 + LL_ADD_F32 - LL_ADD_I32);
        type = force_result_type ? force_result_type : float32_type_;
    } else if (left->type->kind() == TypeKind::Float64 && right->type->kind() == TypeKind::Float64) {
        llop = (LLOp)(op_i32 + LL_ADD_F64 - LL_ADD_I32);
        type = force_result_type ? force_result_type : float64_type_;
    } else if (left->type->IsWideInt() && right->type->IsWideInt()) {
        llop = (LLOp)(op_i32 + LL_ADD_I64 - LL_ADD_I32);
        if (force_result_type)
            type = force_result_type;
        else if (left->type->IsIntPtr() || right->type->IsIntPtr())
            type = intptr_type_;
        else
            type = int64_type_;
    } else {
        llop = op_i32;
        type = force_result_type ? force_result_type : cell_type_;
    }
    pushStack(CreateBinaryOpNode(type, llop, left, right));
}

void MethodLowerer::LowerBitwise(LLOp op_i32, LLOp op_i64) {
    ExprNode* right = popStack();
    ExprNode* left = popStack();
    LLOp llop;
    const TypeDesc* type;
    if (left->type->IsWideInt() && right->type->IsWideInt()) {
        llop = op_i64;
        type = int64_type_;
    } else {
        llop = op_i32;
        type = cell_type_;
    }
    pushStack(CreateBinaryOpNode(type, llop, left, right));
}

void MethodLowerer::LowerUnary(LLOp op_i32, const TypeDesc* force_result_type) {
    ExprNode* val = popStack();
    LLOp op = LL_NOP;
    const TypeDesc* type;
    if (val->type->kind() == TypeKind::Float32) {
        op = (LLOp)(op_i32 + LL_NEG_F32 - LL_NEG_I32);
        type = force_result_type ? force_result_type : float32_type_;
    } else if (val->type->kind() == TypeKind::Float64) {
        op = (LLOp)(op_i32 + LL_NEG_F64 - LL_NEG_I32);
        type = force_result_type ? force_result_type : float64_type_;
    } else if (val->type->IsWideInt()) {
        op = (LLOp)(op_i32 + LL_NEG_I64 - LL_NEG_I32);
        type = force_result_type ? force_result_type : val->type;
    } else {
        op = op_i32;
        type = force_result_type ? force_result_type : val->type;
    }
    pushStack(CreateUnaryOpNode(type, op, val));
}

void MethodLowerer::LowerCall(uint32_t method_index, std::optional<uint8_t> argc,
                              const TypeDesc* sig, VReg fn_reg, VReg spread_reg)
{
    const TypeDesc* ctor_type = nullptr;
    const smx_rtti_method* method = nullptr;
    if (!fn_reg.valid()) {
        method = rt_->image()->GetMethod(method_index);
        if (method->flags & kRttiMethod_Ctor) {
            auto smx_classdef = rt_->image()->FindClassdefForMethod(method_index);
            ctor_type = rt_->GetClassdefType(smx_classdef);
            assert(ctor_type);
        }

        RefPtr<MethodInfo> callee = rt_->AcquireMethod(method_index);
        sig = callee->signature();
    }

    bool is_variadic = sig->is_variadic();
    uint32_t expected_argc = sig->expected_argc();

    uint32_t arg_count;
    if (argc)
        arg_count = *argc;
    else
        arg_count = expected_argc;

    uint32_t explicit_args = arg_count;
    if (ctor_type)
        explicit_args--;

    for (uint32_t i = 0; i < stack_.size() - explicit_args; i++)
        FlushEmit(stack_[i]);

    std::vector<VReg> argv(explicit_args);
    std::vector<VReg> args_to_free;

    bool is_native = method && (method->flags & kRttiMethod_Native);
    bool package_varargs = !is_native && is_variadic;

    // Constructors encode the implicit |this| as the first formal, but the
    // operand stack only carries explicit arguments, so formal and explicit
    // argument indices are off by one.
    uint32_t formal_offset = ctor_type ? 1 : 0;
    uint32_t explicit_formal_argc = expected_argc - formal_offset;

    for (uint32_t i = 0; i < explicit_args; i++) {
        ExprNode* node = popStack();
        VReg arg_reg = EmitNode(node);

        // Packaged varargs are ultimately forwarded to a native, so arrays in
        // the package must be retrofit for natives, even if we're not lowering
        // directly to a native call.
        uint32_t formal_idx = i + formal_offset;
        bool formal_is_flat = formal_idx < sig->args().size() &&
                              sig->args()[formal_idx]->IsFlatArray();
        if (node->type->IsNonFlatArray() &&
            (is_native || formal_is_flat || (package_varargs && i >= explicit_formal_argc)))
        {
            VReg dest = AllocateTempCells(1, false);
            emit(LL_ARRAY_TO_FLAT, arg_reg, dest);
            args_to_free.push_back(arg_reg);
            argv[i] = dest;
        } else {
            argv[i] = arg_reg;
        }
    }

    if (package_varargs) {
        uint32_t variadic_count = arg_count - expected_argc;

        VReg array_reg = AllocateTempCells(variadic_count + 1);
        emit_load_const((cell_t)variadic_count, array_reg);
        for (uint32_t i = 0; i < variadic_count; i++) {
            VReg array_slot(array_reg.index + 1 + i, 1, false);
            emit(LL_MOVE, argv[explicit_formal_argc + i], array_slot);
            FreeReg(argv[explicit_formal_argc + i]);
        }

        VReg addr_reg = AllocateTemp(rt_->GetPrimitiveType(TypeKind::Int32));
        emit(LL_ADDR_S, array_reg, addr_reg);

        // Drop all of the extra arguments and replace them with the address
        // to our argument array.
        argv.resize(explicit_formal_argc + 1);
        argv[explicit_formal_argc] = addr_reg;

        args_to_free.push_back(array_reg);
    }

    const TypeDesc* return_td = ctor_type ? ctor_type : sig->return_type();
    bool is_void = (return_td->kind() == TypeKind::Void);

    if (is_void) {
        EmitCall(method, return_td, fn_reg, VReg(), std::span<VReg>(argv), spread_reg);
        FreeReg(fn_reg);
        for (VReg reg : args_to_free)
            FreeReg(reg);
        return;
    }

    std::span<VReg> call_argv;
    std::span<VReg> call_args_to_free;

    if (argv.size() > 0) {
        std::span<VReg> arr = pool_.make_n<VReg>(argv.size());
        for (size_t i = 0; i < argv.size(); i++)
            arr[i] = argv[i];
        call_argv = arr;
    }

    if (args_to_free.size() > 0) {
        std::span<VReg> arr = pool_.make_n<VReg>(args_to_free.size());
        for (size_t i = 0; i < args_to_free.size(); i++)
            arr[i] = args_to_free[i];
        call_args_to_free = arr;
    }

    if (fn_reg.valid()) {
        pushStack(CreateCallINode(return_td, fn_reg, std::move(call_argv),
                                  std::move(call_args_to_free)));
    } else {
        pushStack(CreateCallNode(return_td, method_index, std::move(call_argv), spread_reg,
                                 std::move(call_args_to_free)));
    }
}

void MethodLowerer::EmitCall(const smx_rtti_method* method, const TypeDesc* ret_type,
                             VReg fn_reg, VReg dest_reg, const std::span<VReg>& argv,
                             VReg spread_reg)
{
    // Natives have one extra argument, the argument count. Constructors have
    // one extra argument too: the implicit |this| we just allocated.
    uint32_t callee_args = (uint32_t)argv.size();
    if (method && (method->flags & (kRttiMethod_Native | kRttiMethod_Ctor)))
        callee_args += 1;
    max_callee_args_ = std::max(max_callee_args_, callee_args);

    if (fn_reg.valid()) {
        emit(LL_CALLI, fn_reg, (uint8_t)argv.size(), (uint16_t)dest_reg.index);
    } else if (method->flags & kRttiMethod_Native) {
        uint32_t method_index = image_->GetIndexOfMethod(method);
        uint32_t native_index;
        rt_->GetNativeIndex(method_index, &native_index);
        if (spread_reg.valid())
            emit(LL_NTVCALL_VA, native_index, (uint8_t)argv.size(), spread_reg, (uint16_t)dest_reg.index);
        else
            emit(LL_NTVCALL, native_index, (uint8_t)argv.size(), (uint16_t)dest_reg.index);
    } else {
        if (method->flags & kRttiMethod_Ctor) {
            // Newly constructed object is the implicit first argument.
            emit(LL_NEWOBJ, ret_type, dest_reg);
            emit(LL_CALL, method, (uint8_t)(argv.size() + 1), VReg::kInvalidReg);

            // Encode the new object as an implicit first argument.
            emitVal(dest_reg);
        } else {
            emit(LL_CALL, method, (uint8_t)argv.size(), (uint16_t)dest_reg.index);
        }
    }

    for (uint32_t i = 0; i < argv.size(); i++)
        emitVal(argv[i]);
    for (uint32_t i = 0; i < argv.size(); i++)
        FreeReg(argv[i]);
}

VReg MethodLowerer::EmitNode(ExprNode* node, VReg target_reg) {
    switch (node->kind) {
        case ExprNode::kReg: {
            if (target_reg.valid() && target_reg != node->reg) {
                EmitMove(node->reg, target_reg, node->type);
                return target_reg;
            }
            return node->reg;
        }

        case ExprNode::kCall: {
            auto* call = node->to<CallExprNode>();
            VReg temp, call_dest;
            if (target_reg.valid() && node->type->IsHeapItem()) {
                // We cannot emit an LL_RELEASE(target_reg) before EmitCall because
                // doing so could destroy an old object before returning a new one,
                // causing a crash with self-assignment, like:
                //
                //     x = get_array(x))
                //
                // This is a consequence of us dropping addrefs on pushed arguments
                // for performance.
                temp = AllocateTemp(node->type);
                call_dest = temp;
            } else {
                if (!target_reg.valid())
                    target_reg = AllocateTemp(node->type);
                call_dest = target_reg;
            }

            auto* method = call->fn_reg.valid() ? nullptr : image_->GetMethod(call->method_index);
            EmitCall(method, node->type, call->fn_reg, call_dest, call->argv,
                     call->spread_reg);

            FreeReg(call->fn_reg);
            for (VReg reg : call->args_to_free)
                FreeReg(reg);

            if (temp.valid()) {
                emit(LL_RELEASE, target_reg);
                EmitMove(temp, target_reg, node->type);
                FreeReg(temp);
            }
            return target_reg;
        }

        case ExprNode::kConstant: {
            auto* cn = node->to<ConstExprNode>();
            VReg dest = target_reg.valid() ? target_reg : AllocateTemp(node->type);
            if (node->type->IsFloat64() || node->type->IsWideInt())
                emit(LL_LOAD_CONST64, cn->value64, dest);
            else
                emit_load_const(cn->value, dest);
            return dest;
        }

        case ExprNode::kLoadFn: {
            auto* fn = node->to<LoadFnExprNode>();
            VReg dest = target_reg.valid() ? target_reg : AllocateTemp(node->type);
            emit(LL_LOAD_FN, fn->fn_id, dest);
            return dest;
        }

        case ExprNode::kUnaryOp: {
            auto* unary = node->to<UnaryExprNode>();
            VReg operand_reg = EmitNode(unary->operand);
            VReg dest = target_reg.valid() ? target_reg : AllocateTemp(node->type);
            emitOp(unary->opcode);
            emitVal(operand_reg);
            emitVal(dest);
            FreeReg(operand_reg);
            return dest;
        }

        case ExprNode::kBinaryOp: {
            auto* binary = node->to<BinaryExprNode>();
            VReg left_reg = EmitNode(binary->left);
            VReg right_reg = EmitNode(binary->right);
            VReg dest = target_reg.valid() ? target_reg : AllocateTemp(node->type);
            emitOp(binary->opcode);
            emitVal(left_reg);
            emitVal(right_reg);
            emitVal(dest);
            FreeReg(left_reg);
            FreeReg(right_reg);
            return dest;
        }

        case ExprNode::kSlotOp: {
            auto* slot = node->to<SlotOpExprNode>();
            VReg dest = target_reg.valid() ? target_reg : AllocateTemp(node->type);
            emit(slot->opcode, slot->reg, dest);
            return dest;
        }

        case ExprNode::kLoadUpvar: {
            auto* up = node->to<LoadUpvarExprNode>();
            VReg dest = target_reg.valid() ? target_reg : AllocateTemp(node->type);
            VReg callee_reg = AllocateTempCells(1, false);

            LLOp llop;
            if (node->type->IsHeapItem())
                llop = LL_LOAD_UPVAR_A;
            else if (node->type->IsWideInt())
                llop = LL_LOAD_UPVAR_X64;
            else if (node->type->IsFloat64())
                llop = LL_LOAD_UPVAR_X64;
            else
                llop = LL_LOAD_UPVAR_X32;
            emit(LL_CALLEE, callee_reg);
            emit(llop, UpvarArgs{up->index, callee_reg.index, dest.index});

            FreeReg(callee_reg);
            return dest;
        }

        case ExprNode::kLoadField: {
            auto* lf = node->to<LoadFieldExprNode>();
            VReg dest = target_reg.valid() ? target_reg : AllocateTemp(node->type);
            VReg base_reg = EmitNode(lf->base);

            LLOp llop;
            if (node->type->IsHeapItem())
                llop = LL_LOAD_FLD_A;
            else if (node->type->IsWideInt())
                llop = LL_LOAD_FLD_X64;
            else if (node->type->IsFloat64())
                llop = LL_LOAD_FLD_X64;
            else
                llop = LL_LOAD_FLD_X32;
            emit(llop, lf->offset, base_reg, dest);

            FreeReg(base_reg);
            return dest;
        }

        case ExprNode::kLoadElem: {
            auto* le = node->to<LoadElemExprNode>();
            VReg index_reg = EmitNode(le->index);

            if (target_reg.valid() && node->type->IsHeapItem())
                emit(LL_RELEASE, target_reg);

            VReg dest = target_reg.valid() ? target_reg : AllocateTemp(node->type);
            ExprNode* base_expr = le->base;
            const TypeDesc* base = base_expr->type;
            LLOp op = le->opcode;

            if (base->IsFlatArray()) {
                if (auto* slot = base_expr->as<SlotOpExprNode>(); slot && slot->opcode == LL_ADDR_S)
                {
                    emit(op, LoadElemFlatArgs{
                        .array_size = (uint32_t)base->array_size(),
                        .base_reg = slot->reg.index,
                        .index_reg = index_reg.index,
                        .dest_reg = dest.index
                    });
                } else {
                    VReg base_reg = EmitNode(base_expr);
                    LLOp iop = LL_NOP;
                    switch (op) {
                        case LL_LOAD_ELEM_FLAT_I32: iop = LL_LOAD_ELEM_FLAT_I_I32; break;
                        case LL_LOAD_ELEM_FLAT_F32: iop = LL_LOAD_ELEM_FLAT_I_F32; break;
                        case LL_LOAD_ELEM_FLAT_X64: iop = LL_LOAD_ELEM_FLAT_I_X64; break;
                        case LL_LOAD_ELEM_FLAT_U8:  iop = LL_LOAD_ELEM_FLAT_I_U8; break;
                        case LL_LOAD_ELEM_FLAT_I16: iop = LL_LOAD_ELEM_FLAT_I_I16; break;
                        case LL_LOAD_ELEM_FLAT_I8:  iop = LL_LOAD_ELEM_FLAT_I_I8; break;
                        default: assert(false); break;
                    }
                    emit(iop, LoadElemFlatArgs{
                        .array_size = (uint32_t)base->array_size(),
                        .base_reg = base_reg.index,
                        .index_reg = index_reg.index,
                        .dest_reg = dest.index
                    });
                    FreeReg(base_reg);
                }
            } else {
                VReg base_reg = EmitNode(base_expr);
                emit(op, base_reg, index_reg, dest);
                FreeReg(base_reg);
            }

            FreeReg(index_reg);
            return dest;
        }

        case ExprNode::kNewObj: {
            VReg dest = target_reg.valid() ? target_reg : AllocateTemp(node->type);
            emit(LL_NEWOBJ, node->type, dest);
            return dest;
        }

        default:
            assert(false);
            return target_reg;
    }
}

void MethodLowerer::LowerUpvarCopy(const TypeDesc* closure_td, const TypeDesc* upvar_td,
                                   const VReg& closure_reg, const VReg& val_reg, uint32_t offset)
{
    if (upvar_td->IsCompositeValue()) {
        VReg slot_addr_reg = AllocateTemp(upvar_td);
        emit(LL_ADDR_UPVAR, UpvarArgs{offset, closure_reg.index, slot_addr_reg.index});
        if (upvar_td->kind() == TypeKind::FlatArray) {
            // A flat array can never hold heap items (see GetFlatArrayType).
            assert(!upvar_td->array_elt()->IsHeapItem());
            uint32_t bytes = upvar_td->array_size() * upvar_td->array_elt()->element_size();
            emit(LL_COPYARRAY_FLAT, bytes, val_reg, slot_addr_reg);
        } else if (upvar_td->kind() == TypeKind::EnumStruct) {
            emit(LL_COPYOBJ, upvar_td->cls_size(), val_reg, slot_addr_reg);
        } else {
            assert(false);
        }
        FreeReg(slot_addr_reg);
    } else {
        LLOp llop;
        if (upvar_td->IsHeapItem())
            llop = LL_STOR_UPVAR_A;
        else if (upvar_td->IsWideInt())
            llop = LL_STOR_UPVAR_X64;
        else if (upvar_td->IsFloat64())
            llop = LL_STOR_UPVAR_X64;
        else
            llop = LL_STOR_UPVAR_X32;
        emit(llop, UpvarArgs{offset, closure_reg.index, val_reg.index});
    }
}

VReg MethodLowerer::AllocateTemp(const TypeDesc* type) {
    // Temporaries are used for the operand stack, and the operand stack only
    // ever has cells, addresses (also cells), or int64s/doubles.
    //
    // Enum structs and flat arrays are only ever pushed to the stack as
    // addresses as well.
    uint32_t cells = 1;
    if (type->IsWideInt() || type->IsFloat64())
        cells = 2;

    return AllocateTempCells(cells, type->IsHeapItem());
}

VReg MethodLowerer::AllocateTempCells(uint16_t cells, bool is_gcobj) {
    uint32_t search_start = base_temp_reg_;
    if (num_temp_regs_ >= search_start + cells) {
        for (uint32_t i = search_start; i <= num_temp_regs_ - cells; i++) {
            if (gcobj_regs_.test(i) != is_gcobj)
                continue;

            bool fits = true;
            for (uint32_t j = 0; j < cells; j++) {
                if (temp_regs_used_.test(i + j) || gcobj_regs_.test(i + j) != is_gcobj) {
                    fits = false;
                    break;
                }
            }
            if (fits) {
                for (uint32_t j = 0; j < cells; j++)
                    temp_regs_used_.set(i + j);
                return VReg(i, cells, true);
            }
        }
    }

    if (num_temp_regs_ + cells > UINT16_MAX) {
        vregs_overflowed_ = true;
        return VReg();
    }

    uint32_t reg = num_temp_regs_;
    for (uint32_t j = 0; j < cells; j++) {
        temp_regs_used_.set(reg + j);
        if (is_gcobj)
            gcobj_regs_.set(reg + j);
    }

    num_temp_regs_ += cells;
    return VReg(reg, cells, true);
}

void MethodLowerer::FreeReg(VReg* reg) {
    FreeReg(*reg);
    *reg = {};
}

void MethodLowerer::FreeReg(VReg reg) {
    if (!reg.valid() || !reg.owned)
        return;

    if (gcobj_regs_.test(reg.index))
        emit(LL_RELEASE, reg);

    assert(reg.index >= base_temp_reg_);
    for (uint32_t i = 0; i < reg.cells; i++) {
        assert(temp_regs_used_.test(reg.index + i));
        temp_regs_used_.unset(reg.index + i);
    }
}

std::unique_ptr<LLCode> LowerMethod(ControlFlowGraph* graph, MethodInfo* method) {
    MethodLowerer lowerer(graph, method);
    return lowerer.Lower();
}

} // namespace sp::v2
