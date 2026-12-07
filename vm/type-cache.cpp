// vim: set sts=4 ts=8 sw=4 tw=99 et:
//
// SPDX-License-Identifier: BSD-3-Clause
//
// Copyright (c) 2026 AlliedModders LLC
//
#include "type-cache.h"
#include "v2/runtime.h"
#include "smx-image.h"
#include "objects.h"

#include <utility>

#include <amtl/am-bits.h>
#include <amtl/am-raii.h>

namespace sp {

using namespace ke;

TypeCache::TypeCache()
  : pool_(4 * kKB)
{
    cache_.init(64);
}

template <typename... Args>
static inline TypeDesc* NewTypeDesc(PoolAllocator& pool, Args&&... args) {
    auto td = pool.alloc<TypeDesc>();
    new (td) TypeDesc(std::forward<Args>(args)...);
    return td;
}

const TypeDesc* TypeCache::GetPrimitive(TypeKind kind) {
    assert(kind < TypeKind::Array);

    size_t index = (uint8_t)kind;
    if (index >= primitives_.size())
        primitives_.resize(index + 1);

    if (!primitives_[index])
        primitives_[index] = NewTypeDesc(pool_, kind);

    return primitives_[index];
}

const TypeDesc* TypeCache::CreateFunction(const TypeDesc* return_type,
                                          const std::vector<const TypeDesc*>& args,
                                          bool is_native)
{
    FunctionLookupKey key(return_type, std::span<const TypeDesc* const>(args.data(), args.size()), is_native);
    auto p = cache_.findForAdd(key);
    if (p.found())
        return *p;

    const TypeDesc** args_copy = nullptr;
    if (!args.empty()) {
        args_copy = pool_.alloc<const TypeDesc*>(args.size());
        for (size_t i = 0; i < args.size(); i++)
            args_copy[i] = args[i];
    }
    std::span<const TypeDesc*> args_span(args_copy, args.size());
    TypeDesc* td = NewTypeDesc(pool_, return_type, args_span, is_native);

    cache_.add(p, td);
    return td;
}

const TypeDesc* TypeCache::GetClosure(const TypeDesc* signature,
                                      std::span<const TypeDesc* const> upvar_types)
{
    ClosureLookupKey key(signature, upvar_types);
    auto p = cache_.findForAdd(key);
    if (p.found())
        return *p;

    const TypeDesc** upvars_copy = nullptr;
    if (!upvar_types.empty()) {
        upvars_copy = pool_.alloc<const TypeDesc*>(upvar_types.size());
        for (size_t i = 0; i < upvar_types.size(); i++)
            upvars_copy[i] = upvar_types[i];
    }

    // Compute slot offsets (in bytes).
    uint32_t offset = 0;
    std::vector<uint32_t> slot_offsets;
    for (const TypeDesc* td : upvar_types) {
        slot_offsets.push_back(offset);
        offset += td->slot_size();
    }

    uint32_t* slot_offsets_copy = nullptr;
    if (!slot_offsets.empty()) {
        slot_offsets_copy = pool_.alloc<uint32_t>(slot_offsets.size());
        for (size_t i = 0; i < slot_offsets.size(); i++)
            slot_offsets_copy[i] = slot_offsets[i];
    }

    std::span<const TypeDesc*> upvar_span(upvars_copy, upvar_types.size());
    std::span<uint32_t> offset_span(slot_offsets_copy, slot_offsets.size());

    TypeDesc* td = NewTypeDesc(pool_, signature, upvar_span, offset_span);
    td->set_finalizer(SpFunction::NestedFinalizer);

    cache_.add(p, td);
    return td;
}

const TypeDesc* TypeCache::GetSlice(const TypeDesc* elt) {
    TypeCacheKey key(TypeKind::ArraySlice, elt, 0);

    auto p = cache_.findForAdd(key);
    if (p.found())
        return *p;

    TypeDesc* td = NewTypeDesc(pool_, TypeKind::ArraySlice, elt);
    td->set_finalizer(SpSlice::NestedFinalizer);

    cache_.add(p, td);
    return td;
}

const TypeDesc* TypeCache::GetArray(const TypeDesc* elt) {
    TypeCacheKey key(TypeKind::Array, elt);

    auto p = cache_.findForAdd(key);
    if (p.found())
        return *p;

    TypeDesc* td = NewTypeDesc(pool_, TypeKind::Array, elt);
    if (elt->IsHeapItem())
        td->set_finalizer(SpArray::NestedFinalizer);

    cache_.add(p, td);
    return td;
}

const TypeDesc* TypeCache::GetFixedArray(const TypeDesc* elt, uint32_t size) {
    TypeCacheKey key(TypeKind::FixedArray, elt, size);

    auto p = cache_.findForAdd(key);
    if (p.found())
        return *p;

    TypeDesc* td = NewTypeDesc(pool_, elt, size);
    if (elt->IsHeapItem())
        td->set_finalizer(SpArray::NestedFinalizer);

    cache_.add(p, td);
    return td;
}

const TypeDesc* TypeCache::GetFlatArray(const TypeDesc* elt, uint32_t size) {
    assert(elt->kind() != TypeKind::FlatArray);
    TypeCacheKey key(TypeKind::FlatArray, elt, size);

    auto p = cache_.findForAdd(key);
    if (p.found())
        return *p;

    TypeDesc* td = NewTypeDesc(pool_, TypeKind::FlatArray, elt, size);
    cache_.add(p, td);
    return td;
}

const TypeDesc* TypeCache::GetReference(const TypeDesc* elt) {
    assert(!elt->IsReference());
    TypeCacheKey key(TypeKind::Reference, elt);

    auto p = cache_.findForAdd(key);
    if (p.found())
        return *p;

    TypeDesc* td = NewTypeDesc(pool_, TypeKind::Reference, elt);
    cache_.add(p, td);
    return td;
}

const TypeDesc* TypeCache::GetClassdef(v2::Runtime* rt, const smx_rtti_classdef* classdef, TypeKind kind) {
    TypeCacheKey key(kind, classdef);

    auto p = cache_.find(key);
    if (p.found())
        return *p;

    bool is_class = (kind == TypeKind::Object);
    uint32_t type_flags = classdef->flags & kClassType_Mask;
    bool flags_ok = false;
    if (is_class)
        flags_ok = (type_flags == kClassType_Class);
    else
        flags_ok = (type_flags == kClassType_EnumStruct || type_flags == kClassType_Struct);

    if (!flags_ok) {
        rt->ReportErrorNumber(SP_ERROR_RTTI);
        return nullptr;
    }

    auto image = rt->image();
    images_.insert(image->shared_from_this());

    const smx_rtti_classdef* first = image->getClassdef(0);
    uint32_t cls_index = (uint32_t)(classdef - first);
    uint32_t stopat = image->getClassdefFieldsEnd(cls_index);
    uint32_t num_fields = stopat - classdef->first_field;

    // An empty enum struct has no inline storage at all (spcomp rejects one
    // with error 119), and every slot/register computation assumes at least
    // one cell.
    if (!is_class && !num_fields) {
        rt->ReportErrorNumber(SP_ERROR_RTTI);
        return nullptr;
    }

    TypeDesc* td = NewTypeDesc(pool_, classdef);
    td->kind_ = kind;
    td->clsdef.image = image;
    if (is_class)
        td->set_finalizer(SpObject::NestedFinalizer);

    auto where = cache_.findForAdd(key);
    assert(!where.found());
    cache_.add(where, td);

    bool complete = false;
    auto guard = ke::MakeScopeGuard([&]() {
        if (!complete)
            cache_.removeIfExists(key);
    });

    uint32_t* offsets = pool_.alloc<uint32_t>(num_fields);
    std::span<uint32_t> field_offsets(offsets, num_fields);

    // Enum structs are bare, so there's no header. Objects on the other hand
    // have an SpObject header.
    uint32_t header_offset = is_class ? sizeof(SpObject) : 0;

    std::vector<uint32_t> heap_item_list;
    uint32_t current_offset = 0;

    bool fillable = !is_class;
    for (uint32_t i = 0; i < num_fields; i++) {
        field_offsets[i] = current_offset + header_offset;

        auto field = image->getField(classdef->first_field + i);
        auto field_td = rt->LoadTypeFromId(field->type_id);
        if (!field_td)
            return nullptr;

        if (field_td->IsHeapItem()) {
            if (!is_class) {
                rt->ReportErrorNumber(SP_ERROR_RTTI);
                return nullptr;
            }

            assert(is_class || (!field_td->IsArrayish() || field_td->IsFlatArray()));

            heap_item_list.push_back(field_offsets[i]);
        }

        // Zero-size field indicates an illegal cyclic reference.
        uint32_t field_size = field_td->field_size();
        if (!field_size) {
            rt->ReportErrorNumber(SP_ERROR_RTTI);
            return nullptr;
        }

        // Lowered opcodes can only encode 16-bit offsets.
        if (field_size > UINT16_MAX) {
            rt->ReportErrorNumber(SP_ERROR_RTTI);
            return nullptr;
        }

        current_offset += field_size;
        current_offset = ke::Align(current_offset, sizeof(cell_t));
        if (current_offset + header_offset > UINT16_MAX) {
            rt->ReportErrorNumber(SP_ERROR_RTTI);
            return nullptr;
        }

        fillable &= field_td->can_use_data_fill();
    }

    // Allocate heap_item_offsets buffer.
    uint32_t* heap_offsets = nullptr;
    if (!heap_item_list.empty()) {
        heap_offsets = pool_.alloc<uint32_t>(heap_item_list.size());
        for (size_t i = 0; i < heap_item_list.size(); i++)
            heap_offsets[i] = heap_item_list[i];
    }

    std::span<uint32_t> heap_item_offsets(heap_offsets, heap_item_list.size());

    // Update placeholder with computed offsets.
    td->init_clsdef(current_offset, field_offsets, heap_item_offsets, fillable);

    complete = true;
    return td;
}

} // namespace sp
