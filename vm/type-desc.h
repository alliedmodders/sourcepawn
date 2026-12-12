// vim: set sts=4 ts=8 sw=4 tw=99 et:
//
// SPDX-License-Identifier: BSD-3-Clause
//
// Copyright (c) 2026 AlliedModders LLC
//
#pragma once

#include <stdint.h>

#include <span>

namespace sp {

class SmxImage;
struct smx_rtti_classdef;

enum class TypeKind : uint8_t {
    Void,
    Bool,
    Int32,
    Int64,
    IntPtr,
    Float32,
    Float64,
    Char8,
    Int8,
    Int16,
    Any,
    TopObject,
    Function,
    LegacyVarArgs,
    Null,
    Array,
    FixedArray,
    FlatArray,
    ArraySlice,
    Reference,
    EnumStruct,
    Object,
};

struct HeapItem;

class TypeDesc final {
    friend class TypeCache;

  public:
    explicit TypeDesc(TypeKind kind)
      : kind_(kind),
        can_global_cache_(true),
        can_use_data_fill_(IsDataFillableKind(kind))
    {
        assert(kind < TypeKind::Array);
    }

    TypeDesc(TypeKind kind, const TypeDesc* elt)
      : kind_(kind),
        can_global_cache_(elt->can_global_cache())
    {
        assert(kind == TypeKind::Array || kind == TypeKind::ArraySlice ||
               kind == TypeKind::Reference);
        if (kind == TypeKind::Reference) {
            ref = elt;
        } else {
            array.elt = elt;
            array.rank = elt->IsArrayish() ? elt->array_rank() + 1 : 1;
            array.has_fixed_array_elt = (elt->kind() == TypeKind::FixedArray);
        }
    }

    TypeDesc(TypeKind kind, const TypeDesc* elt, uint32_t array_size)
      : kind_(kind),
        can_global_cache_(elt->can_global_cache())
    {
        assert(kind == TypeKind::FixedArray || kind == TypeKind::FlatArray);
        array.elt = elt;
        array.size = array_size;
        array.rank = elt->IsArrayish() ? elt->array_rank() + 1 : 1;
        array.has_fixed_array_elt = (elt->kind() == TypeKind::FixedArray);
    }

    TypeDesc(const TypeDesc* elt, uint32_t array_size)
      : TypeDesc(TypeKind::FixedArray, elt, array_size)
    {}

    explicit TypeDesc(const smx_rtti_classdef* classdef)
      : kind_(TypeKind::EnumStruct),
        can_global_cache_(false)
    {
        clsdef.classdef = classdef;
        clsdef.image = nullptr;
        clsdef.total_size = 0;
        clsdef.field_offsets = {};
        clsdef.heap_item_offsets = {};
    }

    TypeDesc(const smx_rtti_classdef* classdef, uint32_t total_size,
             std::span<uint32_t> field_offsets, std::span<uint32_t> heap_item_offsets)
      : kind_(heap_item_offsets.empty() ? TypeKind::EnumStruct : TypeKind::Object),
        can_global_cache_(false)
    {
        clsdef.classdef = classdef;
        clsdef.image = nullptr;
        clsdef.total_size = total_size;
        clsdef.field_offsets = field_offsets;
        clsdef.heap_item_offsets = heap_item_offsets;
    }

    TypeDesc(const TypeDesc* return_type, std::span<const TypeDesc*> args, bool is_native)
      : kind_(TypeKind::Function),
        can_global_cache_(false)
    {
        func.return_type = return_type;
        func.args = args;
        func.is_native = is_native;
    }

    // Size needed to store a value of this type into a variable slot.
    uint32_t slot_size() const {
        assert(kind_ != TypeKind::Void);
        switch (kind_) {
            case TypeKind::Int64:
                return sizeof(int64_t);
            case TypeKind::IntPtr:
                return sizeof(intptr_t);
            case TypeKind::Float64:
                return sizeof(double);
            case TypeKind::FlatArray:
                return (array.size * array.elt->element_size() + 3) & ~3;
            case TypeKind::EnumStruct:
                return clsdef.total_size;
            case TypeKind::Object:
                return sizeof(int32_t);
            case TypeKind::LegacyVarArgs:
                assert(false);
                return 0;
            default:
                return sizeof(int32_t);
        }
    }

    // Size needed to store a value of this type into an element of an array.
    uint32_t element_size() const {
        switch (kind_) {
            // plain old data
            case TypeKind::Bool:
            case TypeKind::Int32:
            case TypeKind::Float32:
            case TypeKind::Any:
                return sizeof(int32_t);

            case TypeKind::Int64:
                return sizeof(int64_t);

            case TypeKind::Float64:
                return sizeof(double);

            case TypeKind::IntPtr:
                return sizeof(intptr_t);

            case TypeKind::Char8:
                return sizeof(char);

            case TypeKind::Int8:
                return sizeof(int8_t);

            case TypeKind::Int16:
                return sizeof(int16_t);

            // Pointer types.
            case TypeKind::Function:
            case TypeKind::Array:
            case TypeKind::FixedArray:
            case TypeKind::Object:
            case TypeKind::TopObject:
                return sizeof(uint32_t);

            case TypeKind::EnumStruct:
                return clsdef.total_size;

            default:
                assert(false);
                return 0;
        }
    }

    uint32_t field_size() const { return slot_size(); }

    bool IsInt64() const { return kind_ == TypeKind::Int64; }
    bool IsIntPtr() const { return kind_ == TypeKind::IntPtr; }
    bool IsFloat64() const { return kind_ == TypeKind::Float64; }
    bool IsInt16() const { return kind_ == TypeKind::Int16; }
    bool IsInt8() const { return kind_ == TypeKind::Int8; }

    bool IsWideInt() const {
        return IsInt64() || (IsIntPtr() && sizeof(void*) == 8);
    }

    TypeKind kind() const { return kind_; }
    bool can_global_cache() const { return can_global_cache_; }

    bool can_use_data_fill() const { return can_use_data_fill_; }

    // For fixed arrays, length of arrays of this type.
    bool array_has_fixed_size() const {
        return kind_ == TypeKind::FixedArray || kind_ == TypeKind::FlatArray;
    }
    uint32_t array_size() const {
        assert(kind_ == TypeKind::FixedArray || kind_ == TypeKind::FlatArray);
        return array.size;
    }
    const TypeDesc* array_elt() const {
        assert(IsArrayish());
        return array.elt;
    }
    uint32_t array_rank() const {
        assert(IsArrayish());
        return array.rank;
    }
    bool has_fixed_array_elt() const {
        assert(IsArrayish());
        return array.has_fixed_array_elt;
    }
    bool IsArrayish() const {
        return kind_ == TypeKind::Array || kind_ == TypeKind::FixedArray ||
               kind_ == TypeKind::FlatArray || kind_ == TypeKind::ArraySlice;
    }
    bool IsNonFlatArray() const {
        return kind_ == TypeKind::Array || kind_ == TypeKind::FixedArray ||
               kind_ == TypeKind::ArraySlice;
    }
    bool IsFlatArray() const {
        return kind_ == TypeKind::FlatArray;
    }
    bool IsCompositeValue() const {
        return kind_ == TypeKind::FlatArray || kind_ == TypeKind::EnumStruct;
    }
    bool IsReference() const {
        return kind_ == TypeKind::Reference;
    }
    const TypeDesc* ref_type() const {
        assert(IsReference());
        return ref;
    }

    bool IsFunction() const { return kind_ == TypeKind::Function; }
    bool IsObject() const { return kind_ == TypeKind::Object; }
    const TypeDesc* return_type() const {
        assert(IsFunction());
        return func.return_type;
    }
    std::span<const TypeDesc*> args() const {
        assert(IsFunction());
        return func.args;
    }
    bool is_native() const {
        assert(IsFunction());
        return func.is_native;
    }
    bool is_variadic() const {
        assert(IsFunction());
        return func.args.size() > 0 && func.args.back()->IsLegacyVarArgs();
    }
    uint32_t expected_argc() const {
        assert(IsFunction());
        return func.args.size() - (is_variadic() ? 1 : 0);
    }

    bool IsLegacyVarArgs() const { return kind_ == TypeKind::LegacyVarArgs; }

    bool IsHeapItem() const {
        switch (kind_) {
            case TypeKind::ArraySlice:
            case TypeKind::FixedArray:
            case TypeKind::Array:
            case TypeKind::Function:
            case TypeKind::Object:
            case TypeKind::TopObject:
            case TypeKind::Null:
                return true;
            default:
                return false;
        }
    }

    bool HasClassdef() const {
        return kind_ == TypeKind::EnumStruct || kind_ == TypeKind::Object;
    }
    const smx_rtti_classdef* cls() const {
        assert(HasClassdef());
        return clsdef.classdef;
    }
    SmxImage* image() const {
        assert(HasClassdef());
        return clsdef.image;
    }
    uint32_t cls_size() const {
        assert(HasClassdef());
        return clsdef.total_size;
    }
    std::span<uint32_t> cls_offsets() const {
        assert(HasClassdef());
        return clsdef.field_offsets;
    }
    std::span<uint32_t> heap_item_offsets() const {
        assert(kind_ == TypeKind::Object);
        return clsdef.heap_item_offsets;
    }

    typedef void (*Finalizer)(HeapItem* item);
    Finalizer finalizer() const { return finalizer_; }

    static size_t OffsetOfKind() { return offsetof(TypeDesc, kind_); }
    static size_t OffsetOfHasFixedArrayElt() { return offsetof(TypeDesc, array.has_fixed_array_elt); }

#ifndef NDEBUG
  public:
    static constexpr uint32_t kMagic = 0x54595045;
    uint32_t magic() const { return magic_; }
#endif

  private:
    void set_finalizer(Finalizer finalizer) { finalizer_ = finalizer; }
    void init_clsdef(uint32_t total_size,
                     std::span<uint32_t> field_offsets,
                     std::span<uint32_t> heap_item_offsets,
                     bool can_use_data_fill) {
        clsdef.total_size = total_size;
        clsdef.field_offsets = field_offsets;
        clsdef.heap_item_offsets = heap_item_offsets;
        can_use_data_fill_ = can_use_data_fill;
    }

    // True for plain-old-data where the native size is equal to the on-disk
    // size. This is false for pointer types like intptr.
    static bool IsDataFillableKind(TypeKind kind) {
        switch (kind) {
            case TypeKind::Bool:
            case TypeKind::Int32:
            case TypeKind::Int64:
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

  private:
#ifndef NDEBUG
    uint32_t magic_ = kMagic;
#endif
    TypeKind kind_;
    bool can_global_cache_ = false;
    bool can_use_data_fill_ = false;
    Finalizer finalizer_ = nullptr;
    union {
        struct {
            const TypeDesc* elt;
            uint8_t rank;
            uint32_t size;
            bool has_fixed_array_elt;
        } array;
        const TypeDesc* ref;
        struct {
            const smx_rtti_classdef* classdef;
            SmxImage* image;
            uint32_t total_size;
            std::span<uint32_t> field_offsets;
            std::span<uint32_t> heap_item_offsets;
        } clsdef;
        struct {
            const TypeDesc* return_type;
            std::span<const TypeDesc*> args;
            bool is_native;
        } func;
    };
};

} // namespace sp
