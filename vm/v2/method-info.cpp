// vim: set sts=4 ts=8 sw=4 tw=99 et:
//
// SPDX-License-Identifier: BSD-3-Clause
//
// Copyright (c) 2006-2026 AlliedModders LLC
//
#include "v2/method-info.h"

#include <limits.h>
#include <string.h>

#include <vector>

#include "compiled-function.h"
#include "environment.h"
#include "graph-builder.h"
#include "v2/lowering/llcode.h"
#include "v2/method-verifier.h"
#include "v2/runtime.h"


namespace sp::v2 {

MethodInfo::MethodInfo(uint32_t method_index, const TypeDesc* signature)
 : method_index_(method_index),
   max_stack_(0),
   max_eval_stack_depth_(0),
   max_eval_stack_bytes_(0),
   signature_(signature)
 {}

uint32_t MethodInfo::pcode_offset(Runtime* rt) const {
    return rt->image()->GetMethod(method_index_)->pcode_start;
}

MethodInfo::~MethodInfo() {
    if (fn_obj_) {
        // Since fn_obj_ might be holding HeapItems in its upvars, we have to
        // release those before the SpFunction loses its reference back here
        // (which is the only thing that knows the type of each upvar slot).
        FinalizeClosure(fn_obj_.get());
        fn_obj_->method = nullptr;
    }
    if (jit_)
        delete jit_;
}

void MethodInfo::setCompiledFunction(CompiledFunction* fun) {
    std::lock_guard<ke::Mutex> lock(Environment::get()->lock());
    if (jit_)
        delete jit_;
    jit_ = fun;
}

void MethodInfo::set_llcode(std::unique_ptr<LLCode> code) {
    std::lock_guard<ke::Mutex> lock(Environment::get()->lock());
    llcode_ = std::move(code);
}

const Handle<SpFunction>& MethodInfo::GetFunction(Runtime* rt) {
    if (!fn_obj_) {
        fn_obj_ = rt->heap().New<SpFunction>(signature(), upvar_table_size());
        if (fn_obj_) {
            fn_obj_->method = this;
            memset(fn_obj_->upvars(), 0, upvar_table_size());
        }
    }
    return fn_obj_;
}

void
MethodInfo::InternalValidate(Runtime* rt) {
    if (checked_.has_value())
        return;

    MethodVerifier verifier(rt, method_index_);
    graph_ = verifier.verify();
    if (!graph_) {
        checked_ = {false};
        return;
    }

    checked_ = {true};
    max_stack_ = verifier.max_stack();
    max_eval_stack_depth_ = verifier.max_eval_stack_depth();
    max_eval_stack_bytes_ = verifier.max_eval_stack_bytes();
    arg_types_ = std::move(verifier.arg_types());
    mutated_args_ = std::move(verifier.mutated_args());
}

bool MethodInfo::ParseMetadata(Runtime* rt) {
    if (parsed_metadata_)
        return *parsed_metadata_;

    parsed_metadata_ = {false};

    const smx_rtti_method* method = rt->image()->GetMethod(method_index_);
    if (!method)
        return false;

    if (!method->locals) {
        if (method->flags & kRttiMethod_HasUpvars) {
            rt->ReportError("closure has no locals");
            return false;
        }
        parsed_metadata_ = {true};
        return true;
    }

    auto parser = rt->image()->GetTypeParser(method->locals);

    uint8_t b;
    if (!parser.GetByte(&b))
        return false;

    if (b == cb::kClosureSlots) {
        parser.NextByte();

        if (!(method->flags & kRttiMethod_HasUpvars)) {
            rt->ReportErrorNumber(SP_ERROR_RTTI);
            return false;
        }

        uint16_t count;
        if (!parser.ReadUint16(&count)) {
            rt->ReportError("invalid upvar count in closure method");
            return false;
        }

        upvar_types_ = ke::FixedArray<const TypeDesc*>(count);
        upvar_offsets_ = ke::FixedArray<uint32_t>(count);

        for (uint16_t i = 0; i < count; i++) {
            const TypeDesc* td = rt->LoadType(parser);
            if (!td)
                return false;
            if (!td->slot_size()) {
                rt->ReportErrorNumber(SP_ERROR_RTTI);
                return false;
            }

            upvar_types_[i] = td;
            upvar_offsets_[i] = upvar_table_size_;

            if (!ke::IsUintAddSafe(upvar_table_size_, td->slot_size())) {
                rt->ReportError("overflow in captured variables");
                return false;
            }
            upvar_table_size_ += td->slot_size();
        }
        if (upvar_table_size_ > INT_MAX / 2) {
            rt->ReportError("overflow in captured variables");
            return false;
        }
    }

    uint16_t num_locals;
    if (!parser.ReadLocalSlotCount(&num_locals)) {
        rt->ReportErrorNumber(SP_ERROR_FILE_FORMAT);
        return false;
    }

    local_types_ = ke::FixedArray<const TypeDesc*>(num_locals);
    for (uint16_t i = 0; i < num_locals; i++) {
        const TypeDesc* td = rt->LoadType(parser);
        if (!td)
            return false;
        if (td->slot_size() / sizeof(cell_t) > UINT16_MAX) {
            rt->ReportErrorNumber(SP_ERROR_ARRAY_TOO_BIG);
            return false;
        }
        if (td->IsReference()) {
            rt->ReportErrorNumber(SP_ERROR_FILE_FORMAT);
            return false;
        }
        local_types_[i] = td;
    }

    parsed_metadata_ = {true};
    return true;
}

void MethodInfo::FinalizeClosure(SpFunction* fn) const {
    assert(parsed_metadata_.value_or(false));

    if (!upvar_table_size_)
        return;

    auto& vm = Environment::get()->virt_mem();
    uint8_t* upvars = fn->upvars();
    for (size_t i = 0; i < upvar_types_.size(); i++) {
        if (!upvar_types_[i]->IsHeapItem())
            continue;

        cell_t* slot = reinterpret_cast<cell_t*>(upvars + upvar_offsets_[i]);
        auto child = vm.ToPhysAddr<HeapItem*>(*slot);
        if (!child)
            continue;

        child->Release();
    }
}

const TypeDesc* MethodInfo::GetTypeOfLocal(cell_t offset) const {
    if (offset < 0) {
        uint32_t arg_slot = -offset - 1;
        assert(arg_slot < arg_types_.size());
        return arg_types_[arg_slot];
    }
    assert((uint32_t)offset < local_types_.size());
    return local_types_[offset];
}

uint32_t MethodInfo::TranslateInterpCip(const uint8_t* cip) const {
    assert(llcode());
    const uint8_t* ll_bytes = llcode()->bytes();
    assert(cip >= ll_bytes && cip < ll_bytes + llcode()->size());
    uint32_t ll_offset = (uint32_t)(cip - ll_bytes);
    return llcode()->LookupHighOffset(ll_offset);
}

uint32_t MethodInfo::TranslateJitCip(uint32_t cip) const {
    assert(llcode());
    return llcode()->LookupHighOffset(cip);
}

const char* MethodInfo::GetName(BaseRuntime* rt) const {
    auto method = rt->image()->GetMethod(method_index_);
    if (!method)
        return nullptr;
    return rt->image()->names() + method->name;
}

const char* MethodInfo::GetFilePath(BaseRuntime* rt) const {
    return rt->image()->LookupFile(rt->image()->GetMethod(method_index_)->pcode_start);
}

} // namespace sp::v2
