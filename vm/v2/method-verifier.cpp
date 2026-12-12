// vim: set sts=4 ts=8 sw=4 tw=99 et:
//
// SPDX-License-Identifier: BSD-3-Clause
//
// Copyright (c) 2006-2026 AlliedModders LLC
//
#include "v2/method-verifier.h"

#include <assert.h>
#include <limits.h>

#include <amtl/am-vector.h>
#include "binary-reader.h"
#include "environment.h"
#include "graph-builder.h"
#include "v2/method-info.h"
#include "v2/opcodes.h"
#include "v2/runtime.h"

namespace sp::v2 {

using namespace ke;

MethodVerifier::MethodVerifier(Runtime* rt, uint32_t method_index)
 : rt_(rt),
   smx_(rt->image()),
   block_(nullptr),
   method_index_(method_index),
   datSize_(rt_->image()->DescribeData().length),
   max_stack_(0),
   code_(nullptr),
   cip_(nullptr),
   prev_cip_(nullptr),
   stop_at_(nullptr)
{
    code_version_ = rt_->image()->DescribeCode().version;
    code_features_ = rt_->image()->DescribeCode().features;
}

const TypeDesc* MethodVerifier::cell_type() const {
    return rt_->GetPrimitiveType(TypeKind::Int32);
}

const TypeDesc* MethodVerifier::any_type() const {
    return rt_->GetPrimitiveType(TypeKind::Any);
}

const TypeDesc* MethodVerifier::int64_type() const {
    return rt_->GetPrimitiveType(TypeKind::Int64);
}

const TypeDesc* MethodVerifier::intptr_type() const {
    return rt_->GetPrimitiveType(TypeKind::IntPtr);
}

const TypeDesc* MethodVerifier::float32_type() const {
    return rt_->GetPrimitiveType(TypeKind::Float32);
}

const TypeDesc* MethodVerifier::double_type() const {
    return rt_->GetPrimitiveType(TypeKind::Float64);
}

const TypeDesc* MethodVerifier::null_type() const {
    return rt_->GetPrimitiveType(TypeKind::Null);
}

ke::RefPtr<ControlFlowGraph>
MethodVerifier::verify() {
    method_ = smx_->GetMethod(method_index_);
    assert(method_);
    assert(!(method_->flags & kRttiMethod_Native));

    auto& code = rt_->code();
    code_ = code.bytes + method_->pcode_start;
    stop_at_ = code.bytes + method_->pcode_end;

    if (!verifySignature())
        return nullptr;

    GraphBuilder gb(rt_, method_);
    graph_ = gb.build();
    if (!graph_)
        return nullptr;

    AutoClearBlockData<VerifyData> acbd(graph_);

    for (auto iter = graph_->rpoBegin(); iter != graph_->rpoEnd(); iter++) {
        block_ = *iter;
        if (!handleJoins())
            return nullptr;

        prev_cip_ = nullptr;

        cip_ = block_->start();
        while (cip_ < block_->end()) {
            insn_ = cip_;
            OPCODE op = (OPCODE)*cip_++;
            if (!verifyOp(op))
                return nullptr;
            prev_cip_ = insn_;
        }
    }

    // Verify loop headers.
    for (const auto& block : verify_joins_) {
        if (!verifyJoins(block))
            return nullptr;
    }

    if (max_stack_ > INT_MAX / 4) {
        reportError(SP_ERROR_STACKLOW);
        return nullptr;
    }

    return graph_;
}

static bool IsCellPod(const TypeDesc* td) {
    switch (td->kind()) {
        case TypeKind::Bool:
        case TypeKind::Int32:
        case TypeKind::Float32:
        case TypeKind::Any:
            return true;
        default:
            return false;
    }
}

static bool IsByteSized(const TypeDesc* td) {
    return td->kind() == TypeKind::Char8 || td->IsInt8();
}

static bool CanAliasArraysOf(const TypeDesc* formal_elt, const TypeDesc* arg_elt) {
    if (formal_elt == arg_elt)
        return true;
    return IsCellPod(formal_elt) && IsCellPod(arg_elt);
}

static bool AreCompatiblePodArrayElts(const TypeDesc* a, const TypeDesc* b) {
    if (a == b)
        return true;
    if (IsCellPod(a) && IsCellPod(b))
        return true;
    if (IsByteSized(a) && IsByteSized(b))
        return true;
    return false;
}

static constexpr int kLoadFnIncompatMethodFlags =
    kRttiMethod_Closure |
    kRttiMethod_HasUpvars |
    kRttiMethod_Native |
    kRttiMethod_Ctor;

bool
MethodVerifier::verifyOp(OPCODE op) {
    VerifyData* v = block_->data<VerifyData>();
    switch (op) {
        case OP_NOP:
            return true;

        case OP_LOAD_I_I32: {
            const TypeDesc* addr;
            if (!popStack(&addr))
                return false;
            if (!addr->IsReference() || !IsCellPod(addr->ref_type()))
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(cell_type());
        }

        case OP_LOAD_I_F32: {
            const TypeDesc* addr;
            if (!popStack(&addr))
                return false;
            if (!addr->IsReference() || !IsCellPod(addr->ref_type()))
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(float32_type());
        }

        case OP_LOAD_I_I64: {
            const TypeDesc* addr;
            if (!popStack(&addr))
                return false;
            if (!addr->IsReference() || !addr->ref_type()->IsInt64())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(int64_type());
        }

        case OP_LOAD_I_F64: {
            const TypeDesc* addr;
            if (!popStack(&addr))
                return false;
            if (!addr->IsReference() || !addr->ref_type()->IsFloat64())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(double_type());
        }

        case OP_LOAD_I_INTPTR: {
            const TypeDesc* addr;
            if (!popStack(&addr))
                return false;
            if (!addr->IsReference() || !addr->ref_type()->IsIntPtr())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(intptr_type());
        }

        case OP_LOAD_ELEM_I32:
        case OP_LOAD_ELEM_F32:
        case OP_LOAD_ELEM_I64:
        case OP_LOAD_ELEM_F64:
        case OP_LOAD_ELEM_INTPTR:
        case OP_LOAD_ELEM_U8:
        case OP_LOAD_ELEM_I16:
        case OP_LOAD_ELEM_I8:
        case OP_LOAD_ELEM_A: {
            if (!popInt32())
                return false;
            const TypeDesc* base;
            if (!popStack(&base))
                return false;
            if (!verifyArrayType(base))
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            const TypeDesc* elt = base->array_elt();
            switch (op) {
                case OP_LOAD_ELEM_I32:
                    if (!IsCellPod(elt))
                        return reportError(SP_ERROR_INSTRUCTION_PARAM);
                    return pushStack(cell_type());
                case OP_LOAD_ELEM_F32:
                    if (!IsCellPod(elt))
                        return reportError(SP_ERROR_INSTRUCTION_PARAM);
                    return pushStack(float32_type());
                case OP_LOAD_ELEM_I64:
                    if (!elt->IsInt64())
                        return reportError(SP_ERROR_INSTRUCTION_PARAM);
                    return pushStack(int64_type());
                case OP_LOAD_ELEM_F64:
                    if (!elt->IsFloat64())
                        return reportError(SP_ERROR_INSTRUCTION_PARAM);
                    return pushStack(double_type());
                case OP_LOAD_ELEM_INTPTR:
                    if (!elt->IsIntPtr())
                        return reportError(SP_ERROR_INSTRUCTION_PARAM);
                    return pushStack(intptr_type());
                case OP_LOAD_ELEM_U8:
                case OP_LOAD_ELEM_I8:
                    if (!IsByteSized(elt))
                        return reportError(SP_ERROR_INSTRUCTION_PARAM);
                    return pushStack(cell_type());
                case OP_LOAD_ELEM_I16:
                    if (!elt->IsInt16())
                        return reportError(SP_ERROR_INSTRUCTION_PARAM);
                    return pushStack(cell_type());
                default:
                    assert(op == OP_LOAD_ELEM_A);
                    if (!elt->IsHeapItem() || base->IsFlatArray())
                        return reportError(SP_ERROR_INSTRUCTION_PARAM);
                    return pushStack(elt);
            }
        }

        case OP_STOR_ELEM_I32:
        case OP_STOR_ELEM_F32:
        case OP_STOR_ELEM_I64:
        case OP_STOR_ELEM_F64:
        case OP_STOR_ELEM_INTPTR:
        case OP_STOR_ELEM_I8:
        case OP_STOR_ELEM_I16:
        case OP_STOR_ELEM_A: {
            const TypeDesc* val;
            if (!popStack(&val))
                return false;
            if (!popInt32())
                return false;
            const TypeDesc* base;
            if (!popStack(&base))
                return false;
            if (!verifyArrayType(base))
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            const TypeDesc* elt = base->array_elt();
            switch (op) {
                case OP_STOR_ELEM_I32:
                case OP_STOR_ELEM_F32:
                    if (!IsCellPod(elt))
                        return reportError(SP_ERROR_INSTRUCTION_PARAM);
                    break;
                case OP_STOR_ELEM_I8:
                    if (!IsByteSized(elt))
                        return reportError(SP_ERROR_INSTRUCTION_PARAM);
                    break;
                case OP_STOR_ELEM_I16:
                    if (!elt->IsInt16())
                        return reportError(SP_ERROR_INSTRUCTION_PARAM);
                    break;
                case OP_STOR_ELEM_I64:
                    if (!elt->IsInt64())
                        return reportError(SP_ERROR_INSTRUCTION_PARAM);
                    break;
                case OP_STOR_ELEM_F64:
                    if (!elt->IsFloat64())
                        return reportError(SP_ERROR_INSTRUCTION_PARAM);
                    break;
                case OP_STOR_ELEM_INTPTR:
                    if (!elt->IsIntPtr())
                        return reportError(SP_ERROR_INSTRUCTION_PARAM);
                    break;
                default:
                    assert(op == OP_STOR_ELEM_A);
                    if (!elt->IsHeapItem() || base->IsFlatArray())
                        return reportError(SP_ERROR_INSTRUCTION_PARAM);
                    break;
            }
            return ValidateStore(elt, val);
        }

        case OP_STOR_I_I32:
        case OP_STOR_I_F32:
        case OP_STOR_I_A: {
            const TypeDesc* val;
            if (!popStack(&val))
                return false;
            const TypeDesc* addr;
            if (!popStack(&addr))
                return false;
            if (!addr->IsReference())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            if ((op == OP_STOR_I_A) != addr->ref_type()->IsHeapItem())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            if (op != OP_STOR_I_A && !IsCellPod(addr->ref_type()))
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return ValidateStore(addr->ref_type(), val);
        }

        case OP_STOR_I_I64: {
            const TypeDesc* val;
            if (!popStack(&val))
                return false;
            const TypeDesc* addr;
            if (!popStack(&addr))
                return false;
            if (!addr->IsReference() || !addr->ref_type()->IsInt64())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return ValidateStore(addr->ref_type(), val);
        }

        case OP_STOR_I_INTPTR: {
            const TypeDesc* val;
            if (!popStack(&val))
                return false;
            const TypeDesc* addr;
            if (!popStack(&addr))
                return false;
            if (!addr->IsReference() || !addr->ref_type()->IsIntPtr())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return ValidateStore(addr->ref_type(), val);
        }

        case OP_STOR_I_F64: {
            const TypeDesc* val;
            if (!popStack(&val))
                return false;
            const TypeDesc* addr;
            if (!popStack(&addr))
                return false;
            if (!addr->IsReference() || !addr->ref_type()->IsFloat64())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return ValidateStore(addr->ref_type(), val);
        }

        case OP_IDXADDR:
        case OP_SLICE: {
            // Pops index, pops base address, pushes result.
            if (!popInt32())
                return false;

            const TypeDesc* base;
            if (!popStack(&base))
                return false;

            if (!verifyArrayType(base))
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            if (op == OP_SLICE) {
                if (base->array_elt()->IsArrayish())
                    return reportError(SP_ERROR_INVALID_INSTRUCTION);

                return pushStack(rt_->GetSliceType(base->array_elt()));
            }

            // We don't allow computing an address into a non-flat array. This,
            // when combined with STOR_I_A, could allow bypassing covariant
            // assignment checks.
            if (base->array_elt()->IsNonFlatArray())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            if (base->array_elt()->IsCompositeValue())
                return pushStack(base->array_elt());
            return pushStack(rt_->GetReferenceType(base->array_elt()));
        }

        case OP_SHL:
        case OP_SHR:
        case OP_SSHR:
        case OP_AND:
        case OP_OR:
        case OP_XOR: {
            const TypeDesc *b, *a;
            if (!popStack(&b) || !popStack(&a))
                return false;
            if (a->IsInt64() && b->IsInt64())
                return pushStack(int64_type());
            if (a->IsIntPtr() && b->IsIntPtr())
                return pushStack(intptr_type());
            if (checkIntOrFloat(a) && checkIntOrFloat(b))
                return pushStack(cell_type());
            return reportError(SP_ERROR_INSTRUCTION_PARAM);
        }

        case OP_SMUL:
        case OP_ADD:
        case OP_SUB:
        case OP_SDIV:
        case OP_SMOD: {
            const TypeDesc *b, *a;
            if (!popStack(&b) || !popStack(&a))
                return false;
            if (a->kind() == TypeKind::Float32 && b->kind() == TypeKind::Float32)
                return pushStack(float32_type());
            if (a->kind() == TypeKind::Float64 && b->kind() == TypeKind::Float64)
                return pushStack(double_type());
            if (a->IsInt64() && b->IsInt64())
                return pushStack(int64_type());
            if (a->IsIntPtr() && b->IsIntPtr())
                return pushStack(intptr_type());
            if (checkIntOrFloat(a) && checkIntOrFloat(b))
                return pushStack(cell_type());
            return reportError(SP_ERROR_INSTRUCTION_PARAM);
        }

        case OP_EQ:
        case OP_NEQ:
        case OP_SLESS:
        case OP_SLEQ:
        case OP_SGRTR:
        case OP_SGEQ: {
            const TypeDesc *b, *a;
            if (!popStack(&b) || !popStack(&a))
                return false;
            if (a->kind() == TypeKind::Float32 && b->kind() == TypeKind::Float32)
                return pushStack(cell_type());
            if (a->kind() == TypeKind::Float64 && b->kind() == TypeKind::Float64)
                return pushStack(cell_type());
            if ((a->IsInt64() && b->IsInt64()) || (a->IsIntPtr() && b->IsIntPtr()))
                return pushStack(cell_type());
            if (checkCell(a) && checkCell(b))
                return pushStack(cell_type());
            return reportError(SP_ERROR_INSTRUCTION_PARAM);
        }

        case OP_NOT: {
            const TypeDesc* a;
            if (!popStack(&a))
                return false;
            if (a->IsInt64() || a->IsIntPtr() || a->IsFloat64())
                return pushStack(cell_type());
            if (checkIntOrFloat(a))
                return pushStack(cell_type());
            return reportError(SP_ERROR_INSTRUCTION_PARAM);
        }

        case OP_INC:
        case OP_DEC: {
            const TypeDesc* a;
            if (!popStack(&a))
                return false;
            if (a->IsInt64() || a->IsIntPtr() || a->IsFloat64())
                return pushStack(a);
            else if (checkIntOrFloat(a))
                return pushStack(a);
            else
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
        }

        case OP_NEG: {
            const TypeDesc* a;
            if (!popStack(&a))
                return false;
            if (a->IsInt64() || a->IsIntPtr() || a->IsFloat64())
                return pushStack(a);
            if (checkIntOrFloat(a))
                return pushStack(a);
            return reportError(SP_ERROR_INSTRUCTION_PARAM);
        }

        case OP_INVERT: {
            const TypeDesc* a;
            if (!popStack(&a))
                return false;
            if (a->IsInt64() || a->IsIntPtr())
                return pushStack(a);
            if (checkIntOrFloat(a))
                return pushStack(a);
            return reportError(SP_ERROR_INSTRUCTION_PARAM);
        }

        case OP_CVT_F32:
            return popIntOrFloat() && pushStack(float32_type());

        case OP_CVT_F64: {
            const TypeDesc* a;
            if (!popStack(&a))
                return false;
            if (!checkIntOrFloat(a))
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(double_type());
        }

        case OP_TEST: {
            const TypeDesc* a;
            if (!popStack(&a))
                return false;
            if (a->IsInt64() || a->IsIntPtr() || a->IsFloat64())
                return pushStack(cell_type());
            if (checkIntOrFloat(a))
                return pushStack(cell_type());
            return reportError(SP_ERROR_INSTRUCTION_PARAM);
        }

        case OP_CVT_I32: {
            const TypeDesc* td;
            if (!popStack(&td))
                return false;
            if (!td->IsInt64() && !td->IsIntPtr())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(cell_type());
        }

        case OP_CVT_I16: {
            const TypeDesc* td;
            if (!popStack(&td))
                return false;
            if (!checkInt(td) && !td->IsInt64() && !td->IsIntPtr())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(cell_type());
        }

        case OP_CVT_I8: {
            const TypeDesc* td;
            if (!popStack(&td))
                return false;
            if (!checkInt(td) && !td->IsInt64() && !td->IsIntPtr())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(cell_type());
        }

        case OP_DUP:
            if (v->stack.empty())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(v->stack.back());

        case OP_SWAP: {
            const TypeDesc *t1, *t2;
            if (!popStack(&t1) || !popStack(&t2))
                return false;
            return pushStack(t1) && pushStack(t2);
        }

        case OP_POP:
            return popStack(1);

        case OP_ADDR_S:
        {
            cell_t offset = readInt16();
            const TypeDesc* td = verifyStackOffset(offset);
            if (!td)
                return false;
            // Composite arguments are passed as a pointer. Taking the address
            // of the pointer is not supported.
            if (offset < 0 && td->IsCompositeValue())
                return reportError(SP_ERROR_PARAM);
            markArgSlotWritten(offset);
            if (td->IsCompositeValue())
                return pushStack(td);
            if (td->IsReference())
                return reportError(SP_ERROR_PARAM);
            return pushStack(rt_->GetReferenceType(td));
        }

        case OP_LOAD_S:
        {
            cell_t offset = readInt16();
            auto td = verifyStackOffset(offset);
            if (!td)
                return false;
            if (offset >= 0 && td->IsCompositeValue())
                return reportError(SP_ERROR_PARAM);
            return pushStack(td);
        }

        case OP_STOR_S:
        {
            cell_t offset = readInt16();
            auto local = verifyStackOffset(offset);
            if (!local)
                return false;
            markArgSlotWritten(offset);
            const TypeDesc* td;
            if (!popStack(&td))
                return false;
            return ValidateStore(local, td);
        }

        case OP_STOR_S_C: {
            cell_t offset = readInt16();
            readCell();
            auto local = verifyStackOffset(offset);
            if (!local)
                return false;
            markArgSlotWritten(offset);
            return ValidateStore(local, cell_type());
        }

        case OP_ZEROFILL_S: {
            cell_t offset = readInt16();
            auto td = verifyStackOffset(offset);
            if (!td)
                return false;
            // Do not allow zero-filling argument space.
            if (offset < 0)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            if (td->kind() != TypeKind::FlatArray && td->kind() != TypeKind::EnumStruct)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return true;
        }

        case OP_CVT_I64: {
            const TypeDesc* td;
            if (!popStack(&td))
                return false;
            if (!checkInt(td) && !td->IsInt64() && !td->IsIntPtr())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(int64_type());
        }

        case OP_CVT_INTPTR: {
            const TypeDesc* td;
            if (!popStack(&td))
                return false;
            if (!checkInt(td) && !td->IsInt64() && !td->IsIntPtr())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(intptr_type());
        }

        case OP_LOAD_GLB:
        {
            uint16_t index = read<uint16_t>();
            auto td = verifyGlobalIndex(index);
            if (!td)
                return false;
            // Composite values must use ADDR_GLB.
            if (td->IsCompositeValue())
                return reportError(SP_ERROR_PARAM);
            return pushStack(td);
        }

        case OP_STOR_GLB:
        {
            uint16_t index = read<uint16_t>();
            auto global = verifyGlobalIndex(index);
            if (!global)
                return false;
            const TypeDesc* val;
            if (!popStack(&val))
                return false;
            return ValidateStore(global, val);
        }

        case OP_ADDR_GLB:
        {
            uint16_t index = read<uint16_t>();
            auto td = verifyGlobalIndex(index);
            if (!td)
                return false;
            if (td->IsCompositeValue())
                return pushStack(td);
            return pushStack(rt_->GetReferenceType(td));
        }

        case OP_LOAD_I_U8: {
            const TypeDesc* addr;
            if (!popStack(&addr))
                return false;
            if (!addr->IsReference() || !IsByteSized(addr->ref_type()))
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(cell_type());
        }

        case OP_LOAD_I_I16: {
            const TypeDesc* addr;
            if (!popStack(&addr))
                return false;
            if (!addr->IsReference() || !addr->ref_type()->IsInt16())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(cell_type());
        }

        case OP_LOAD_I_I8: {
            const TypeDesc* addr;
            if (!popStack(&addr))
                return false;
            if (!addr->IsReference() || !IsByteSized(addr->ref_type()))
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(cell_type());
        }

        case OP_STOR_I_I8: {
            const TypeDesc* val;
            if (!popStack(&val))
                return false;
            const TypeDesc* addr;
            if (!popStack(&addr))
                return false;
            if (!addr->IsReference() || !IsByteSized(addr->ref_type()))
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return ValidateStore(addr->ref_type(), val);
        }

        case OP_STOR_I_I16: {
            const TypeDesc* val;
            if (!popStack(&val))
                return false;
            const TypeDesc* addr;
            if (!popStack(&addr))
                return false;
            if (!addr->IsReference() || !addr->ref_type()->IsInt16())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return ValidateStore(addr->ref_type(), val);
        }

        case OP_PUSH_C: {
            readCell();
            return pushStack(cell_type());
        }

        case OP_PUSH_C_I8: {
            read<int8_t>();
            return pushStack(cell_type());
        }

        case OP_PUSH_C_I64: {
            read<int64_t>();
            return pushStack(int64_type());
        }

        case OP_PUSH_C_F32: {
            read<float>();
            return pushStack(float32_type());
        }

        case OP_PUSH_C_F64: {
            read<double>();
            return pushStack(double_type());
        }

        case OP_LOAD_NULL: {
            return pushStack(null_type());
        }

        case OP_NEWOBJ:
        case OP_CALL:
        case OP_CALLN:
        case OP_CALLVA: {
            uint32_t table_id = (uint32_t)readCell();
            uint32_t selector = GetTableIdSelector(table_id);
            if (op == OP_NEWOBJ && selector == kTableId_RttiClassDef) {
                uint32_t classdef_index = GetTableIdIndex(table_id);
                auto classdef = smx_->getClassdef(classdef_index);
                if (!classdef || (classdef->flags & kClassType_Mask) != kClassType_Class)
                    return reportError(SP_ERROR_INSTRUCTION_PARAM);
                auto td = rt_->env()->types()->GetClassdef(rt_, classdef, TypeKind::Object);
                if (!td)
                    return reportError(SP_ERROR_INSTRUCTION_PARAM);
                return pushStack(td);
            }

            if (selector != kTableId_RttiMethod)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            uint32_t method_index = GetTableIdIndex(table_id);
            auto method = rt_->AcquireMethod(method_index);
            if (!method)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            auto raw_method = smx_->GetMethod(method_index);
            if (raw_method->flags & (kRttiMethod_HasUpvars | kRttiMethod_Closure))
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            auto sig = method->signature();
            if (op == OP_CALLVA) {
                if (!(raw_method->flags & kRttiMethod_Native)) {
                    fprintf(stderr, "OP_CALLVA failure: callee not native\n");
                    return reportError(SP_ERROR_INVALID_INSTRUCTION);
                }
                if (sig->args().empty()) {
                    fprintf(stderr, "OP_CALLVA failure: sig args empty\n");
                    return reportError(SP_ERROR_INVALID_INSTRUCTION);
                }
                if (!sig->args().back()->IsLegacyVarArgs()) {
                    fprintf(stderr, "OP_CALLVA failure: callee not legacy variadic\n");
                    return reportError(SP_ERROR_INVALID_INSTRUCTION);
                }
                if (!is_variadic_) {
                    fprintf(stderr, "OP_CALLVA failure: caller not variadic\n");
                    return reportError(SP_ERROR_INVALID_INSTRUCTION);
                }
            }

            uint32_t arg_count;
            if (op == OP_CALLN || op == OP_CALLVA)
                arg_count = (uint8_t)read<uint8_t>();
            else
                arg_count = sig->expected_argc();

            bool is_ctor = (raw_method->flags & kRttiMethod_Ctor) == kRttiMethod_Ctor;
            if (is_ctor != (op == OP_NEWOBJ))
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            if (is_ctor) {
                if (raw_method->flags & kRttiMethod_Native)
                    return reportError(SP_ERROR_INSTRUCTION_PARAM);
                if (arg_count == 0)
                    return reportError(SP_ERROR_INSTRUCTION_PARAM);
            }

            // For NEWOBJ the VM supplies |this|, so the operand stack only
            // carries the explicit constructor arguments.
            if (is_ctor)
                arg_count--;

            if (!verifyParamCount(arg_count))
                return false;

            if (!verifyCallArguments(raw_method, sig, arg_count, op))
                return false;

            // The interpreter pushes the argument count onto the stack before
            // resolving the call.
            if (!pushStack(cell_type()))
                return false;
            if (!popStack(arg_count + 1))
                return false;

            const TypeDesc* return_td;
            if (is_ctor) {
                auto classdef = smx_->FindClassdefForMethod(method_index);
                if (!classdef || (classdef->flags & kClassType_Mask) != kClassType_Class)
                    return reportError(SP_ERROR_INSTRUCTION_PARAM);
                auto this_td = rt_->GetClassdefType(classdef);
                if (!this_td)
                    return false;
                // newobj constructors return void, and take |this| as an
                // implicit first argument.
                if (sig->return_type()->kind() != TypeKind::Void ||
                    sig->args().empty() || sig->args()[0] != this_td)
                {
                    return reportError(SP_ERROR_INSTRUCTION_PARAM);
                }
                return_td = this_td;
            } else {
                return_td = sig->return_type();
            }

            if (return_td->kind() != TypeKind::Void && !pushStack(return_td))
                return false;

            if (collect_func_refs_)
                collect_func_refs_(method_index);
            return true;
        }

        case OP_JUMP:
            readCell();
            return true;

        case OP_JZER:
        case OP_JNZ:
            readCell();
            return popCell();

        case OP_JEQ:
        case OP_JNEQ:
        case OP_JSLESS:
        case OP_JSLEQ:
        case OP_JSGRTR:
        case OP_JSGEQ:
            readCell();
            return popCell() && popCell();


        case OP_SWITCH:
            cip_ = insn_ + GetSwitchOpcodeSize(insn_);
            return popCell();

        case OP_COPYARRAY: {
            const TypeDesc *src, *dest;
            if (!popStack(&src) || !popStack(&dest))
                return false;
            if (!verifyArrayType(src) || !verifyArrayType(dest))
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            if (dest->array_elt()->kind() == TypeKind::Array)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            if (dest->kind() != TypeKind::FixedArray && dest->kind() != TypeKind::FlatArray)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            if (src->kind() != TypeKind::FixedArray && src->kind() != TypeKind::FlatArray)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            if (src->array_size() > dest->array_size())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            if (src->array_elt()->IsHeapItem() != dest->array_elt()->IsHeapItem())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            if (src->array_elt()->element_size() != dest->array_elt()->element_size())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            // Element types must be memory layout compatible. Note: if we ever
            // add inheritance, double check this logic.
            if (dest->array_elt()->IsHeapItem())
                return ValidateStore(dest->array_elt(), src->array_elt());
            return true;
        }

        case OP_NEWARRAY: {
            uint32_t type_id = read<uint32_t>();
            auto td = rt_->LoadTypeFromId(type_id);
            if (!td)
                return false;
            if (td->kind() == TypeKind::Array) {
                if (!popInt32())
                    return false;
            } else if (td->kind() != TypeKind::FixedArray) {
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            }
            return pushStack(td);
        }

        case OP_NEWBULKARRAY: {
            uint8_t count = read<uint8_t>();
            if (count < 1)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            uint32_t type_id = read<uint32_t>();
            auto td = rt_->LoadTypeFromId(type_id);
            if (!td)
                return false;

            uint32_t dynamic_rank = 0;
            for (auto iter = td; iter->kind() == TypeKind::Array; iter = iter->array_elt())
                dynamic_rank++;

            if (count > dynamic_rank)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            for (uint32_t i = 0; i < count; i++) {
                if (!popInt32())
                    return false;
            }
            return pushStack(td);
        }

        case OP_FILLARRAY: {
            const TypeDesc* td;
            if (!popStack(&td))
                return false;
            if (!verifyArrayType(td))
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            if (td->kind() != TypeKind::FixedArray && td->kind() != TypeKind::FlatArray)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            uint32_t data_offs = read<uint32_t>();
            if (!smx_->IsValidDataOffset(data_offs))
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            BinaryReader reader = smx_->GetDataReader(data_offs);
            auto bytes = reader.readCompactUint32();
            if (!bytes || !reader.canRead(*bytes))
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            if (!td->array_elt()->can_use_data_fill())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            auto elt_size = td->array_elt()->element_size();
            if (*bytes % elt_size != 0 || *bytes / elt_size > td->array_size())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            return true;
        }

        case OP_RETN: {
            if (return_type_->kind() == TypeKind::Void)
                return reportError(SP_ERROR_INVALID_INSTRUCTION);
            const TypeDesc* td;
            if (!popStack(&td))
                return false;
            if (!ValidateStore(return_type_, td))
                return false;
            return true;
        }

        case OP_RETV:
            if (return_type_->kind() != TypeKind::Void)
                return reportError(SP_ERROR_INVALID_INSTRUCTION);
            return true;

        case OP_LOAD_FN: {
            uint32_t table_id = readCell();
            if (GetTableIdSelector(table_id) != kTableId_RttiMethod)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            uint32_t method_index = GetTableIdIndex(table_id);
            const smx_rtti_method* target = smx_->GetMethod(method_index);
            if (!target)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            if (target->flags & kLoadFnIncompatMethodFlags)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            const TypeDesc* td = rt_->LoadMethodSignature(method_index);
            if (!td)
                return false;
            return pushStack(td);
        }

        case OP_GETFNOBJ: {
            // Pops a raw method ID (cell from OP_LOADFN), validates the type_id
            // encodes a function type, and pushes the typed function object.
            uint32_t type_id = read<uint32_t>();
            auto td = rt_->LoadTypeFromId(type_id);
            if (!td)
                return false;
            if (td->kind() != TypeKind::Function)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            if (!popInt32())
                return false;
            return pushStack(td);
        }

        case OP_GETFUNCID: {
            const TypeDesc* td;
            if (!popStack(&td))
                return false;
            if (td->kind() != TypeKind::Function)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(cell_type());
        }

        case OP_CALLI: {
            // Indirect call: pops a typed function object (from OP_GETFNOBJ),
            // verifies arguments against its signature, and pushes the return value.
            const TypeDesc* sig;
            if (!popStack(&sig))
                return false;
            if (sig->kind() != TypeKind::Function)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            // CALLI does not support legacy varargs or natives.
            if (sig->is_variadic() || sig->is_native())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            uint32_t expected_argc = sig->expected_argc();
            if (!verifyParamCount(expected_argc))
                return false;

            if (!ValidateCallArgs(sig, expected_argc, 0, expected_argc, false))
                return false;

            if (!popStack(expected_argc))
                return false;
            if (sig->return_type()->kind() != TypeKind::Void)
                return pushStack(sig->return_type());
            return true;
        }

        case OP_LOAD_STR: {
            uint32_t offset = read<uint16_t>();
            if (!verifyDatString(offset))
                return false;
            return pushStack(rt_->GetStringLitType(offset));
        }
        case OP_LOAD_FLD: {
            auto fl = smx_->ResolveFieldRef(read<uint32_t>());
            if (!fl)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            const TypeDesc* obj;
            if (!popStack(&obj))
                return false;
            if (!obj->HasClassdef() || obj->cls() != fl->classdef)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            auto td = rt_->LoadTypeFromId(fl->field->type_id);
            if (!td)
                return false;
            if (td->IsCompositeValue())
                return reportError(SP_ERROR_PARAM);
            return pushStack(td);
        }
        case OP_ADDR_FLD: {
            auto fl = smx_->ResolveFieldRef(read<uint32_t>());
            if (!fl)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            const TypeDesc* obj;
            if (!popStack(&obj))
                return false;
            if (!obj->HasClassdef() || obj->cls() != fl->classdef)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            auto td = rt_->LoadTypeFromId(fl->field->type_id);
            if (!td)
                return false;
            if (td->IsCompositeValue())
                return pushStack(td);
            return pushStack(rt_->GetReferenceType(td));
        }
        case OP_STOR_FLD: {
            auto fl = smx_->ResolveFieldRef(read<uint32_t>());
            if (!fl)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            const TypeDesc* val_type;
            if (!popStack(&val_type))
                return false;
            const TypeDesc* obj;
            if (!popStack(&obj))
                return false;
            if (!obj->HasClassdef() || obj->cls() != fl->classdef)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            auto td = rt_->LoadTypeFromId(fl->field->type_id);
            if (!td)
                return false;
            if (!ValidateStore(td, val_type))
                return false;
            return true;
        }
        case OP_LOAD_FLD_OFFSET: {
            auto fl = smx_->ResolveFieldRef(read<uint32_t>());
            if (!fl)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            if (!rt_->GetClassdefType(fl->classdef))
                return false;
            return pushStack(cell_type());
        }
        case OP_LOAD_ES_SIZE: {
            uint32_t type_id = read<uint32_t>();
            auto td = rt_->LoadTypeFromId(type_id);
            if (!td || td->kind() != TypeKind::EnumStruct)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(cell_type());
        }
        case OP_COPYOBJ: {
            uint32_t type_id = read<uint32_t>();
            auto td = rt_->LoadTypeFromId(type_id);
            if (!td || td->kind() != TypeKind::EnumStruct)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            const TypeDesc *src, *dest;
            if (!popStack(&src) || !popStack(&dest))
                return false;
            if (src != td || dest != td)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return true;
        }

        case OP_SLICE_ES: {
            uint32_t type_id = read<uint32_t>();
            auto td = rt_->LoadTypeFromId(type_id);
            if (!td || td->kind() != TypeKind::EnumStruct)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            const TypeDesc* base;
            if (!popStack(&base))
                return false;
            if (base != td)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(rt_->GetSliceType(any_type()));
        }

        case OP_SLICE_AS: {
            uint32_t type_id = read<uint32_t>();
            auto td = rt_->LoadTypeFromId(type_id);
            if (!td)
                return false;
            if (!td->IsNonFlatArray())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            const TypeDesc* base;
            if (!popStack(&base))
                return false;
            if (!verifyArrayType(base))
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            if (td->kind() == TypeKind::FixedArray) {
                if (base->kind() != TypeKind::FixedArray && base->kind() != TypeKind::FlatArray)
                    return reportError(SP_ERROR_INSTRUCTION_PARAM);
                if (base->array_size() != td->array_size())
                    return reportError(SP_ERROR_INSTRUCTION_PARAM);
            }

            if (base->array_elt()->IsArrayish() || td->array_elt()->IsArrayish())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            const TypeDesc* base_elt = base->array_elt();
            const TypeDesc* td_elt = td->array_elt();

            if (base_elt->IsHeapItem() != td_elt->IsHeapItem())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            if (base_elt->IsHeapItem()) {
                if (base_elt != td_elt)
                    return reportError(SP_ERROR_INSTRUCTION_PARAM);
            } else {
                if (!AreCompatiblePodArrayElts(base_elt, td_elt))
                    return reportError(SP_ERROR_INSTRUCTION_PARAM);
            }

            return pushStack(td);
        }

        case OP_NEWCLOSURE: {
            uint32_t table_id = readCell();
            if (GetTableIdSelector(table_id) != kTableId_RttiMethod)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            uint32_t method_index = GetTableIdIndex(table_id);
            const smx_rtti_method* target = smx_->GetMethod(method_index);
            if (!target)
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            if (target->flags & (kRttiMethod_Native | kRttiMethod_Ctor))
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            auto method = rt_->AcquireMethod(method_index);
            if (!method)
                return false;

            if (!method->IsClosure())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);

            const auto& upvar_types = method->upvar_types();
            for (uint32_t i = upvar_types.size() - 1; i < upvar_types.size(); i--) {
                const TypeDesc* val;
                if (!popStack(&val))
                    return false;
                if (!ValidateStore(upvar_types[i], val, StoreContext::CallSite))
                    return false;
            }

            return pushStack(method->signature());
        }

        case OP_LOAD_UPVAR: {
            uint16_t index = read<uint16_t>();
            const auto& upvars = self_->upvar_types();
            if (index >= upvars.size())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            const TypeDesc* td = upvars[index];
            if (td->IsCompositeValue())
                return reportError(SP_ERROR_PARAM);
            return pushStack(td);
        }

        case OP_STOR_UPVAR: {
            uint16_t index = read<uint16_t>();
            const auto& upvars = self_->upvar_types();
            if (index >= upvars.size())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            const TypeDesc* val;
            if (!popStack(&val))
                return false;
            return ValidateStore(upvars[index], val);
        }

        case OP_ADDR_UPVAR: {
            uint16_t index = read<uint16_t>();
            const auto& upvars = self_->upvar_types();
            if (index >= upvars.size())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            const TypeDesc* upvar_td = upvars[index];
            const TypeDesc* ptr_type = upvar_td->IsCompositeValue() ? upvar_td : rt_->GetReferenceType(upvar_td);
            return pushStack(ptr_type);
        }

        case OP_SIZEOF: {
            const TypeDesc* td;
            if (!popStack(&td))
                return false;
            if (!td->IsArrayish() || td->array_has_fixed_size())
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
            return pushStack(cell_type());
        }

        default:
            // Should have been caught earlier.
            return reportError(SP_ERROR_INVALID_INSTRUCTION);
    }
}

static inline bool IsPodType(const TypeDesc* type) {
    switch (type->kind()) {
        case TypeKind::Bool:
        case TypeKind::Int32:
        case TypeKind::Int64:
        case TypeKind::IntPtr:
        case TypeKind::Float32:
        case TypeKind::Float64:
        case TypeKind::Char8:
        case TypeKind::Int8:
        case TypeKind::Int16:
        case TypeKind::Any:
            return true;
        default:
            return false;
    }
}

const TypeDesc* MethodVerifier::ComputeJoinType(const TypeDesc* t1, const TypeDesc* t2) {
    if (t1 == t2)
        return t1;

    if (t1->kind() == TypeKind::Null || t2->kind() == TypeKind::Null) {
        const TypeDesc* other_t = (t1->kind() == TypeKind::Null) ? t2 : t1;
        if (other_t->kind() == TypeKind::Null)
            return t1;
        // Don't propagate a fixed array type if it might be null.
        if (other_t->kind() == TypeKind::FixedArray)
            return rt_->GetArrayType(other_t->array_elt());
        if (other_t->IsHeapItem())
            return other_t;
        return nullptr;
    }

    if (IsPodType(t1) && IsPodType(t2)) {
        if (t1->slot_size() != sizeof(cell_t) || t2->slot_size() != sizeof(cell_t))
            return nullptr;
        return any_type();
    }

    if (t1->IsCompositeValue() || t2->IsCompositeValue())
        return nullptr;

    if (t1->IsArrayish() && t2->IsArrayish() && t1->array_elt() == t2->array_elt())
        return rt_->GetArrayType(t1->array_elt());

    return nullptr;
}

bool MethodVerifier::verifyJoin(VerifyData* first, VerifyData* other) {
    if (first->stack.size() != other->stack.size()) {
        return reportError(SP_ERROR_INSTRUCTION_PARAM);
    }

    for (size_t i = 0; i < first->stack.size(); i++) {
        const TypeDesc* joined = ComputeJoinType(first->stack[i], other->stack[i]);
        if (!joined)
            return reportError(SP_ERROR_INSTRUCTION_PARAM);
        first->stack[i] = joined;
    }

    return true;
}

bool MethodVerifier::handleJoins() {
    if (block_->predecessors().empty())
        return true;

    bool verify_later = false;

    bool found_pred = false;
    for (size_t i = 0; i < block_->predecessors().size(); i++) {
        Block* pred = block_->predecessors()[i];

        // Backedges won't have been visited yet, so we'll have to verify this
        // block again later. However, we keep going to get at least one
        // predecessor to use for our initial stack balance.
        if (pred->id() >= block_->id()) {
            verify_later = true;
            continue;
        }

        VerifyData* pred_data = pred->data<VerifyData>();
        if (!found_pred) {
            // Inherit everything from the first already-visited preceding block.
            VerifyData* data = block_->data<VerifyData>();
            *data = *pred_data;

            found_pred = true;
            continue;
        }

        VerifyData* join = block_->data<VerifyData>();
        if (!verifyJoin(join, pred_data))
            return false;
    }

    if (verify_later)
        verify_joins_.push_back(block_);

    VerifyData* data = block_->data<VerifyData>();

    // If the block had no incoming edges other than backedges, then this would
    // be a backedge to the entry block, which we allow in V2 as we don't have
    // entry opcodes anymore (PROC and BREAK are gone).  In this case, we have
    // to ensure that initial verify data is present.
    if (!found_pred) {
        assert(verify_later);

        if (!data->entry) {
            assert(block_ == graph_->entry());
            data->entry = std::make_unique<VerifyData>(*data);
        }
        return true;
    }

    // Capture the entry stack after computing joins, since verifyJoint() can
    // mutate the simulated stack to widen types.
    data->entry = std::make_unique<VerifyData>(*data);
    return true;
}

bool MethodVerifier::verifyJoins(Block* block) {
    VerifyData* join_data = block->data<VerifyData>();
    VerifyData* entry = join_data->entry.get();

    for (size_t i = 0; i < block->predecessors().size(); i++) {
        Block* other_pred = block->predecessors()[i];
        VerifyData* other_edge = other_pred->data<VerifyData>();

        if (entry->stack.size() != other_edge->stack.size())
            return reportError(SP_ERROR_INSTRUCTION_PARAM);

        for (size_t j = 0; j < entry->stack.size(); j++) {
            const TypeDesc* joined = ComputeJoinType(entry->stack[j], other_edge->stack[j]);
            if (joined != entry->stack[j])
                return reportError(SP_ERROR_INSTRUCTION_PARAM);
        }
    }
    return true;
}

bool
MethodVerifier::pushStack(const TypeDesc* type) {
    VerifyData* v = block_->data<VerifyData>();
    v->stack.push_back(type);

    if (v->stack.size() > max_eval_stack_depth_)
        max_eval_stack_depth_ = (uint32_t)v->stack.size();

    v->stack_bytes += type->slot_size();
    if (v->stack_bytes > max_eval_stack_bytes_)
        max_eval_stack_bytes_ = v->stack_bytes;

    if (v->stack.size() > max_stack_)
        max_stack_ = (uint32_t)v->stack.size();
    return true;
}

bool
MethodVerifier::popStack(TypeKind kind) {
    const TypeDesc* other;
    if (!popStack(&other))
        return false;
    if (other->kind() != kind) {
        return reportError(SP_ERROR_INSTRUCTION_PARAM);
    }
    return true;
}

bool
MethodVerifier::popStack(const TypeDesc** type) {
    VerifyData* v = block_->data<VerifyData>();
    if (v->stack.empty()) {
        return reportError(SP_ERROR_INSTRUCTION_PARAM);
    }
    *type = v->stack.back();
    v->stack_bytes -= (*type)->slot_size();
    v->stack.pop_back();
    return true;
}

bool MethodVerifier::checkCell(const TypeDesc* td) {
    switch (td->kind()) {
        case TypeKind::Void:
        case TypeKind::Int64:
        case TypeKind::Float64:
        case TypeKind::IntPtr:
        case TypeKind::Reference:
            return false;
        default:
            return true;
    }
}

bool MethodVerifier::checkIntOrFloat(const TypeDesc* td) {
    switch (td->kind()) {
        case TypeKind::Bool:
        case TypeKind::Int32:
        case TypeKind::Float32:
        case TypeKind::Char8:
        case TypeKind::Int8:
        case TypeKind::Int16:
        case TypeKind::Any:
            return true;
        default:
            return false;
    }
}

bool MethodVerifier::checkInt(const TypeDesc* td) {
    switch (td->kind()) {
        case TypeKind::Bool:
        case TypeKind::Int32:
        case TypeKind::Char8:
        case TypeKind::Int8:
        case TypeKind::Int16:
        case TypeKind::Any:
            return true;
        default:
            return false;
    }
}

bool MethodVerifier::popCell() {
    const TypeDesc* td;
    if (!popStack(&td))
        return false;
    if (!checkCell(td))
        return reportError(SP_ERROR_INSTRUCTION_PARAM);
    return true;
}

bool MethodVerifier::popIntOrFloat() {
    const TypeDesc* td;
    if (!popStack(&td))
        return false;
    if (!checkIntOrFloat(td))
        return reportError(SP_ERROR_INSTRUCTION_PARAM);
    return true;
}

bool MethodVerifier::popInt32() {
    const TypeDesc* td;
    if (!popStack(&td))
        return false;
    switch (td->kind()) {
        case TypeKind::Bool:
        case TypeKind::Int32:
        case TypeKind::Char8:
        case TypeKind::Any:
            return true;
        default:
            return reportError(SP_ERROR_INSTRUCTION_PARAM);
    }
}

bool
MethodVerifier::popStack(uint32_t num_operands) {
    VerifyData* v = block_->data<VerifyData>();
    if (v->stack.size() < num_operands) {
        return reportError(SP_ERROR_INSTRUCTION_PARAM);
    }
    for (uint32_t i = 0; i < num_operands; i++) {
        const TypeDesc* type = v->stack.back();
        v->stack_bytes -= type->slot_size();
        v->stack.pop_back();
    }
    return true;
}

const TypeDesc* MethodVerifier::verifyStackOffset(cell_t offset) {
    // Modern stack is typed.
    if (offset < 0) {
        uint32_t arg_slot = -offset - 1;
        if (arg_slot >= arg_count_) {
            reportError(SP_ERROR_INSTRUCTION_PARAM);
            return nullptr;
        }
        // The hidden varargs slot at -(formal_argc + 1) is reserved for OP_CALLVA.
        if (arg_types_[arg_slot]->IsLegacyVarArgs()) {
            reportError(SP_ERROR_INSTRUCTION_PARAM);
            return nullptr;
        }
        return arg_types_[arg_slot];
    } else {
        const auto& local_types = self_->local_types();
        if (offset >= (cell_t)local_types.size()) {
            reportError(SP_ERROR_INSTRUCTION_PARAM);
            return nullptr;
        }
        return local_types[offset];
    }
}

bool MethodVerifier::verifyDatAddress(cell_t offset) {
    if (offset < 0 || size_t(offset) >= datSize_) {
        return reportError(SP_ERROR_INSTRUCTION_PARAM);
    }
    return true;
}

bool MethodVerifier::verifyDatString(uint16_t index) {
    const smx_rtti_table_header* table = smx_->rtti_stringpool();
    if (!table || index >= table->row_count)
        return reportError(SP_ERROR_INSTRUCTION_PARAM);

    return true;
}

const TypeDesc* MethodVerifier::verifyGlobalIndex(uint16_t index) {
    const smx_rtti_table_header* globals = smx_->rtti_globals();
    if (!globals || index >= globals->row_count) {
        reportError(SP_ERROR_INSTRUCTION_PARAM);
        return nullptr;
    }

    const smx_rtti_global* global = smx_->getRttiRow<smx_rtti_global>(globals, index);
    return rt_->LoadTypeFromId(global->type_id);
}

bool
MethodVerifier::verifyDimensionCount(cell_t ndims) {
    if (ndims <= 0) {
        return reportError(SP_ERROR_INSTRUCTION_PARAM);
    }
    return true;
}

bool
MethodVerifier::verifyParamCount(uint32_t nparams) {
    if (nparams > SP_MAX_CALL_ARGUMENTS)
        return reportError(SP_ERROR_INSTRUCTION_PARAM);
    return true;
}

bool MethodVerifier::ValidateFlatArrayArg(const TypeDesc* formal, const TypeDesc* arg,
                                          bool to_native)
{
    if (!arg->IsArrayish())
        return reportError(SP_ERROR_INSTRUCTION_PARAM);

    const TypeDesc* formal_elt = formal->array_elt();
    const TypeDesc* arg_elt = arg->array_elt();
    if (!CanAliasArraysOf(formal_elt, arg_elt))
        return reportError(SP_ERROR_INSTRUCTION_PARAM);

    if (!to_native) {
        if (arg->kind() != TypeKind::FlatArray && arg->kind() != TypeKind::FixedArray)
            return reportError(SP_ERROR_INSTRUCTION_PARAM);
        if (arg->array_size() != formal->array_size())
            return reportError(SP_ERROR_INSTRUCTION_PARAM);
    }
    return true;
}

bool MethodVerifier::ValidateReferenceArg(const TypeDesc* formal, const TypeDesc* arg) {
    if (!arg->IsReference())
        return reportError(SP_ERROR_INSTRUCTION_PARAM);

    const TypeDesc* formal_ref = formal->ref_type();
    const TypeDesc* arg_ref = arg->ref_type();
    if (formal_ref == arg_ref)
        return true;
    if (IsCellPod(formal_ref) && IsCellPod(arg_ref))
        return true;
    if (IsByteSized(formal_ref) && IsByteSized(arg_ref))
        return true;
    return reportError(SP_ERROR_INSTRUCTION_PARAM);
}

bool MethodVerifier::ValidateLegacyVarArg(const TypeDesc* arg) {
    if (!arg->IsReference() && !arg->IsCompositeValue() && !arg->IsNonFlatArray())
        return reportError(SP_ERROR_INSTRUCTION_PARAM);
    if (!IsAllowedInNativeCall(arg))
        return reportError(SP_ERROR_INSTRUCTION_PARAM);
    return true;
}

bool MethodVerifier::ValidateCallArg(const TypeDesc* formal, const TypeDesc* arg,
                                     bool to_native)
{
    if (formal->IsHeapItem())
        return ValidateStore(formal, arg, StoreContext::CallSite);
    if (formal->IsFlatArray())
        return ValidateFlatArrayArg(formal, arg, to_native);
    if (formal->IsReference())
        return ValidateReferenceArg(formal, arg);
    return ValidateStore(formal, arg, StoreContext::CallSite);
}

bool MethodVerifier::ValidateCallArgs(const TypeDesc* sig, uint32_t argc, uint32_t first_formal,
                                      uint32_t num_formals, bool callee_is_native)
{
    VerifyData* v = block_->data<VerifyData>();
    if (v->stack.size() < argc)
        return reportError(SP_ERROR_INSTRUCTION_PARAM);

    for (uint32_t i = 0; i < argc; i++) {
        const TypeDesc* arg_td = v->stack[v->stack.size() - 1 - i];
        if (i < num_formals) {
            const TypeDesc* formal_td = sig->args()[i + first_formal];
            if (!ValidateCallArg(formal_td, arg_td, callee_is_native))
                return false;
        } else if (!ValidateLegacyVarArg(arg_td)) {
            return false;
        }
    }
    return true;
}

bool MethodVerifier::verifyCallArguments(const smx_rtti_method* method, const TypeDesc* sig,
                                         uint32_t arg_count, OPCODE op)
{
    bool is_ctor = (method->flags & kRttiMethod_Ctor) == kRttiMethod_Ctor;
    uint32_t expected_argc = sig->expected_argc();
    uint32_t first_arg = 0;
    if (is_ctor) {
        if (expected_argc == 0)
            return reportError(SP_ERROR_INSTRUCTION_PARAM);
        expected_argc--;
        first_arg = 1;
    }

    // Only variadic functions use CALLN.
    if (op == OP_CALLN && !sig->is_variadic())
        return reportError(SP_ERROR_INVALID_INSTRUCTION);

    if (sig->is_variadic()) {
        if (arg_count < expected_argc)
            return reportError(SP_ERROR_INSTRUCTION_PARAM);
    } else if (arg_count != expected_argc) {
        return reportError(SP_ERROR_INSTRUCTION_PARAM);
    }

    bool is_native = (method->flags & kRttiMethod_Native) == kRttiMethod_Native;
    return ValidateCallArgs(sig, arg_count, first_arg, expected_argc, is_native);
}

void
MethodVerifier::collectExternalFuncRefs(const ExternalFuncRefCallback& callback) {
    collect_func_refs_ = callback;
}

bool
MethodVerifier::reportError(int err) {
    // Break here to find why verification failed.
    rt_->ReportErrorNumber(err);
    return false;
}

bool MethodVerifier::verifySignature() {
    if (!method_)
        return reportError(SP_ERROR_FILE_FORMAT);

    // Parse the signature through the shared loader used by all OP_CALL*,
    // OP_CALLI, and cb::kFunctionPtr sites, so argument/return shapes are
    // validated identically everywhere.
    const TypeDesc* sig = rt_->LoadMethodSignature(method_index_);
    if (!sig)
        return false;

    return_type_ = sig->return_type();
    is_variadic_ = sig->is_variadic();
    arg_count_ = static_cast<uint32_t>(sig->args().size());
    arg_types_ = ke::FixedArray<const TypeDesc*>(arg_count_);
    for (uint32_t i = 0; i < arg_count_; i++)
        arg_types_[i] = sig->args()[i];

    // This populates the local and upvar type tables.
    self_ = rt_->AcquireMethod(method_index_);
    return !!self_;
}

static bool ArrayStoreShapesMatch(const TypeDesc* dest, const TypeDesc* src) {
    for (;;) {
        const TypeDesc* dest_elt = dest->array_elt();
        const TypeDesc* src_elt = src->array_elt();
        if (dest_elt == src_elt)
            return true;
        if (!dest_elt->IsArrayish() || !src_elt->IsArrayish()) {
            if (dest_elt->IsArrayish() != src_elt->IsArrayish())
                return false;
            return CanAliasArraysOf(dest_elt, src_elt);
        }
        if (src_elt->kind() != TypeKind::Array && src_elt->kind() != TypeKind::FixedArray)
            return false;
        if (dest_elt->kind() == TypeKind::FixedArray) {
            if (src_elt->kind() != TypeKind::FixedArray ||
                dest_elt->array_size() != src_elt->array_size())
            {
                return false;
            }
        }
        dest = dest_elt;
        src = src_elt;
    }
}

bool MethodVerifier::ValidateStore(const TypeDesc* dest, const TypeDesc* src, StoreContext ctx) {
    if ((dest->IsCompositeValue() || dest->IsReference()) && ctx == StoreContext::Store)
        return reportError(SP_ERROR_INVALID_INSTRUCTION);

    if (src->kind() == TypeKind::Null) {
        if (dest->IsHeapItem())
            return true;
        return reportError(SP_ERROR_INVALID_INSTRUCTION);
    }

    if (IsPodType(dest)) {
        if (!IsPodType(src) || dest->slot_size() != src->slot_size())
            return reportError(SP_ERROR_INVALID_INSTRUCTION);
        return true;
    }

    switch (dest->kind()) {
        case TypeKind::Array: {
            if (src->kind() == TypeKind::ArraySlice) {
                if (ctx != StoreContext::CallSite)
                    return reportError(SP_ERROR_INVALID_INSTRUCTION);
            } else {
                if (src->kind() != TypeKind::Array && src->kind() != TypeKind::FixedArray)
                    return reportError(SP_ERROR_INVALID_INSTRUCTION);
            }
            if (!ArrayStoreShapesMatch(dest, src))
                return reportError(SP_ERROR_INVALID_INSTRUCTION);
            return true;
        }
        case TypeKind::FixedArray: {
            if (src->kind() != TypeKind::FixedArray || dest->array_size() != src->array_size())
                return reportError(SP_ERROR_INVALID_INSTRUCTION);
            if (!ArrayStoreShapesMatch(dest, src))
                return reportError(SP_ERROR_INVALID_INSTRUCTION);
            return true;
        }
        case TypeKind::FlatArray:
        case TypeKind::ArraySlice:
        case TypeKind::Reference:
            if (dest != src)
                return reportError(SP_ERROR_INVALID_INSTRUCTION);
            return true;
        case TypeKind::Function:
            if (dest != src)
                return reportError(SP_ERROR_INVALID_INSTRUCTION);
            return true;
        case TypeKind::TopObject:
            if (src->kind() == TypeKind::Object || src->kind() == TypeKind::TopObject)
                return true;
            return reportError(SP_ERROR_INVALID_INSTRUCTION);
        case TypeKind::EnumStruct:
        case TypeKind::Object:
            if (dest != src)
                return reportError(SP_ERROR_INVALID_INSTRUCTION);
            return true;
        default:
            assert(false);
            return false;
    }
}

} // namespace sp::v2
