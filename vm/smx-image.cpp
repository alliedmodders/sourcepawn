// vim: set sts=4 ts=8 sw=4 tw=99 et:
//
// SPDX-License-Identifier: BSD-3-Clause
//
// Copyright (c) 2004-2026 AlliedModders LLC
//
#include <utility>

#include <amtl/am-string.h>
#include <zlib/zlib.h>
#include "environment.h"
#include "smx-image.h"
#include "utils/compact-encoding.h"

using namespace ke;
using namespace sp;

SmxImage::SmxImage(FILE* fp)
 : FileReader(fp) {
}

SmxImage::SmxImage(uint8_t* addr, size_t length)
 : FileReader(addr, length) {
}

SmxImage::SmxImage(uint8_t* addr, size_t length, void (*dtor)(uint8_t*))
 : FileReader(addr, length, dtor) {
}

bool SmxImage::error(const char* msg) const {
    Environment::get()->ReportError(SP_ERROR_FILE_FORMAT, msg);
    return false;
}

bool SmxImage::error(const std::string& msg) const {
    Environment::get()->ReportError(SP_ERROR_FILE_FORMAT, msg.c_str());
    return false;
}

bool SmxImage::errorf(const char* fmt, ...) const {
    va_list ap;
    va_start(ap, fmt);
    Environment::get()->ReportErrorVA(SP_ERROR_FILE_FORMAT, fmt, ap);
    va_end(ap);
    return false;
}

// Validating SMX v1 scripts is fairly expensive. We reserve real validation
// for v2.
bool
SmxImage::validate() {
    if (length_ < sizeof(sp_file_hdr_t))
        return error("bad header");

    hdr_ = (sp_file_hdr_t*)buffer();
    if (hdr_->magic != SmxConsts::FILE_MAGIC)
        return error("bad header");

    switch (hdr_->version) {
        case SmxConsts::SP_VERSION_1_0:
        case SmxConsts::SP_VERSION_1_1:
        case SmxConsts::SP_VERSION_1_7:
        case SmxConsts::SP_VERSION_1_13:
        case SmxConsts::SP_VERSION_2:
            break;
        default:
            return error("unsupported version");
    }

    switch (hdr_->compression) {
        case SmxConsts::FILE_COMPRESSION_GZ: {
            if (hdr_->version >= SmxConsts::SP_VERSION_2)
                return error("v2 code does not support compression");

            // We don't support junk in binaries, check that disksize matches the actual file size.
            // (this is to avoid a known crash in inflate() if told that data is bigger than it is)
            if (hdr_->disksize > length_)
                return error("illegal disk size");

            // The start of the compression cannot be larger than the file.
            if (hdr_->dataoffs > length_)
                return error("illegal compressed region");

            // The compressed region must start after the header.
            if (hdr_->dataoffs < sizeof(sp_file_hdr_t))
                return error("illegal compressed region");

            // The full size of the image must be at least as large as the start
            // of the compressed region.
            if (hdr_->imagesize < hdr_->dataoffs)
                return error("illegal image size");

            // Allocate the uncompressed image buffer.
            uint32_t compressedSize = hdr_->disksize - hdr_->dataoffs;
            std::unique_ptr<uint8_t, decltype(&DefaultFree)> uncompressed(
                static_cast<uint8_t*>(malloc(hdr_->imagesize)), DefaultFree);
            if (!uncompressed)
                return error("out of memory");

            // Decompress.
            const uint8_t* src = buffer() + hdr_->dataoffs;
            uint8_t* dest = uncompressed.get() + hdr_->dataoffs;
            uLongf destlen = hdr_->imagesize - hdr_->dataoffs;
            int rv = uncompress((Bytef*)dest, &destlen, src, compressedSize);
            if (rv != Z_OK)
                return error("could not decode compressed region");

            // Copy the initial uncompressed region back in.
            memcpy(uncompressed.get(), buffer(), hdr_->dataoffs);

            // Replace the original buffer.
            length_ = hdr_->imagesize;
            buffer_ = std::move(uncompressed);
            hdr_ = (sp_file_hdr_t*)buffer();
            break;
        }

        case SmxConsts::FILE_COMPRESSION_NONE:
            break;

        default:
            return error("unknown compression type");
    }

    // Validate the string table.
    if (hdr_->stringtab >= length_)
        return error("invalid string table");
    header_strings_ = reinterpret_cast<const char*>(buffer() + hdr_->stringtab);

    // Validate sections header.
    if ((sizeof(sp_file_hdr_t) + hdr_->sections * sizeof(sp_file_section_t)) > length_)
        return error("invalid section table");

    size_t last_header_string = 0;
    const sp_file_section_t* sections =
        reinterpret_cast<const sp_file_section_t*>(buffer() + sizeof(sp_file_hdr_t));
    for (size_t i = 0; i < hdr_->sections; i++) {
        if (sections[i].nameoffs >= (hdr_->dataoffs - hdr_->stringtab))
            return error("invalid section name");

        if (sections[i].nameoffs > last_header_string)
            last_header_string = sections[i].nameoffs;

        sections_.push_back(Section());
        sections_.back().dataoffs = sections[i].dataoffs;
        sections_.back().size = sections[i].size;
        sections_.back().name = header_strings_ + sections[i].nameoffs;
    }

    // Validate sanity of section header strings.
    bool found_terminator = false;
    for (const char* iter = header_strings_ + last_header_string;
         iter < reinterpret_cast<const char*>(buffer() + hdr_->dataoffs); iter++) {
        if (*iter == '\0') {
            found_terminator = true;
            break;
        }
    }
    if (!found_terminator)
        return error("malformed section names header");

    names_section_ = findSection(".names");
    if (!names_section_)
        return error("could not find .names section");
    if (!validateSection(names_section_))
        return error("invalid names section");
    names_ = reinterpret_cast<const char*>(buffer() + names_section_->dataoffs);

    // The names section must be 0-length or be null-terminated.
    if (names_section_->size != 0 && *(names_ + names_section_->size - 1) != '\0') {
        return error("malformed names section");
    }

    if (!validateCode())
        return false;
    if (!validateData())
        return false;
    if (!validatePublics())
        return false;
    if (!validatePubvars())
        return false;
    if (!validateNatives())
        return false;
    if (!validateRtti())
        return false;
    if (!validateDebugInfo())
        return false;
    if (!validateTags())
        return false;

    return true;
}

const SmxImage::Section*
SmxImage::findSection(const char* name) const {
    for (size_t i = 0; i < sections_.size(); i++) {
        if (strcmp(sections_[i].name, name) == 0)
            return &sections_[i];
    }
    return nullptr;
}

bool
SmxImage::validateSection(const Section* section) const {
    if (section->dataoffs >= length_)
        return false;
    if (section->size > length_ - section->dataoffs)
        return false;
    return true;
}

bool
SmxImage::validateRttiHeader(const Section* section) const {
    if (!validateSection(section))
        return false;

    const smx_rtti_table_header* header =
        reinterpret_cast<const smx_rtti_table_header*>(buffer() + section->dataoffs);
    if (section->size < sizeof(smx_rtti_table_header))
        return false;
    if (section->size < header->header_size)
        return false;
    if (!IsUint32MultiplySafe(header->row_size, header->row_count))
        return false;

    uint32_t table_size = header->row_size * header->row_count;
    if (!IsUint32AddSafe(table_size, header->header_size))
        return false;
    if (section->size != header->header_size + table_size)
        return false;
    return true;
}

bool
SmxImage::validateData() {
    // .data is required.
    const Section* section = findSection(".data");
    if (!section)
        return error("could not find data");
    if (!validateSection(section))
        return error("invalid data section");

    const sp_file_data_t* data =
        reinterpret_cast<const sp_file_data_t*>(buffer() + section->dataoffs);
    if (data->data > section->size)
        return error("invalid data blob");
    if (data->datasize > (section->size - data->data))
        return error("invalid data blob");

    const uint8_t* blob = reinterpret_cast<const uint8_t*>(data) + data->data;
    data_ = Blob<sp_file_data_t>(section, data, blob, data->datasize, 0);
    return true;
}

bool
SmxImage::validateCode() {
    // .code is required.
    const Section* section = findSection(".code");
    if (!section)
        return error("could not find code");
    if (!validateSection(section))
        return error("invalid code section");

    const sp_file_code_t* code =
        reinterpret_cast<const sp_file_code_t*>(buffer() + section->dataoffs);
    if (code->codeversion < SmxConsts::CODE_VERSION_MINIMUM)
        return error("code version is too old, no longer supported");
    if (code->codeversion > SmxConsts::CODE_VERSION_CURRENT)
        return error("code version is too new, not supported");
    if (code->cellsize != 4)
        return error("unsupported cellsize");
    if (code->flags & ~CODEFLAG_DEBUG)
        return error("unsupported code settings");
    if (code->code > section->size)
        return error("invalid code blob");
    if (code->codesize > (section->size - code->code))
        return error("invalid code blob");

    uint32_t features = 0;
    if (code->codeversion >= SmxConsts::CODE_VERSION_FEATURE_MASK)
        features = code->features;

    uint32_t supported_features =
        SmxConsts::kCodeFeatureDirectArrays |
        SmxConsts::kCodeFeatureHeapScopes |
        SmxConsts::kCodeFeatureNullFunctions |
        SmxConsts::kCodeFeatureTypedOps;
    if (features & ~supported_features)
        return error("unsupported feature set; code is too new");

    if (code->codeversion >= SmxConsts::CODE_VERSION_TYPED_STACK) {
        uint32_t required_features =
            SmxConsts::kCodeFeatureDirectArrays |
            SmxConsts::kCodeFeatureHeapScopes |
            SmxConsts::kCodeFeatureNullFunctions |
            SmxConsts::kCodeFeatureTypedOps;
        if ((features & required_features) != required_features)
            return error("invalid feature set");
    }

    const uint8_t* blob = reinterpret_cast<const uint8_t*>(code) + code->code;
    code_ = Blob<sp_file_code_t>(section, code, blob, code->codesize, features);
    return true;
}

bool
SmxImage::validatePublics() {
    const Section* section = findSection(".publics");
    if (!section)
        return true;

    if (hdr_->version >= SmxConsts::SP_VERSION_2)
        return error("publics table no longer implemented");

    if (!validateSection(section))
        return error("invalid .publics section");
    if ((section->size % sizeof(sp_file_publics_t)) != 0)
        return error("invalid .publics section");

    const sp_file_publics_t* publics =
        reinterpret_cast<const sp_file_publics_t*>(buffer() + section->dataoffs);
    size_t length = section->size / sizeof(sp_file_publics_t);

    for (size_t i = 0; i < length; i++) {
        if (!validateName(publics[i].name))
            return error("invalid public name");
    }

    publics_ = List<sp_file_publics_t>(publics, length);
    return true;
}

bool
SmxImage::validatePubvars() {
    const Section* section = findSection(".pubvars");
    if (!section)
        return true;
    if (!validateSection(section))
        return error("invalid .pubvars section");
    if ((section->size % sizeof(sp_file_pubvars_t)) != 0)
        return error("invalid .pubvars section");

    const sp_file_pubvars_t* pubvars =
        reinterpret_cast<const sp_file_pubvars_t*>(buffer() + section->dataoffs);
    size_t length = section->size / sizeof(sp_file_pubvars_t);

    for (size_t i = 0; i < length; i++) {
        if (!validateName(pubvars[i].name))
            return error("invalid pubvar name");
    }

    pubvars_ = List<sp_file_pubvars_t>(pubvars, length);
    return true;
}

bool
SmxImage::validateNatives() {
    const Section* section = findSection(".natives");
    if (!section)
        return true;
    if (!validateSection(section))
        return error("invalid .natives section");
    if ((section->size % sizeof(sp_file_natives_t)) != 0)
        return error("invalid .natives section");

    const sp_file_natives_t* natives =
        reinterpret_cast<const sp_file_natives_t*>(buffer() + section->dataoffs);
    size_t length = section->size / sizeof(sp_file_natives_t);

    for (size_t i = 0; i < length; i++) {
        if (!validateName(natives[i].name))
            return error("invalid native name");
    }

    natives_ = List<sp_file_natives_t>(natives, length);
    return true;
}

bool
SmxImage::validateName(size_t offset) const {
    return offset < names_section_->size;
}

bool
SmxImage::validateRtti() {
    const Section* rtti_data = findSection("rtti.data");
    if (!rtti_data)
        return true;
    if (!validateSection(rtti_data))
        return error("invalid rtti.data section");

    const uint8_t* blob = reinterpret_cast<const uint8_t*>(buffer() + rtti_data->dataoffs);
    rtti_data_ = std::make_unique<const RttiData>(blob, rtti_data->size);

    const char* mandatory_tables[] = {
        "rtti.methods",
    };
    for (size_t i = 0; i < sizeof(mandatory_tables) / sizeof(mandatory_tables[0]); i++) {
        const char* table_name = mandatory_tables[i];
        const Section* section = findSection(table_name);
        if (!section) {
            return errorf("missing %s section", table_name);
        }
        if (!validateRttiHeader(section)) {
            return errorf("could not validate %s section", table_name);
        }
    }

    rtti_methods_ = findRttiSection("rtti.methods");
    if (!validateRttiMethods())
        return false;

    const char* optional_tables[] = {
        "rtti.classdefs", "rtti.enums",    "rtti.enumstructs", "rtti.enumstruct_fields",
        "rtti.fields",    "rtti.typedefs", "rtti.typesets", "rtti.globals",
    };
    for (size_t i = 0; i < sizeof(optional_tables) / sizeof(optional_tables[0]); i++) {
        const char* table_name = optional_tables[i];
        const Section* section = findSection(table_name);
        if (!section)
            continue;
        if (!validateRttiHeader(section)) {
            return errorf("could not validate %s section", table_name);
        }
    }

    rtti_enums_ = findRttiSection("rtti.enums");
    if (rtti_enums_ && !validateRttiEnums())
        return false;

    rtti_fields_ = findRttiSection("rtti.fields");
    rtti_classdefs_ = findRttiSection("rtti.classdefs");
    if (rtti_classdefs_ && !validateRttiClassdefs())
        return false;

    rtti_typesets_ = findRttiSection("rtti.typesets");
    if (rtti_typesets_ && !validateRttiTypesets())
        return false;

    rtti_globals_ = findRttiSection("rtti.globals");
    if (rtti_globals_ && !validateRttiGlobals())
        return false;

    rtti_stringpool_ = findRttiSection("rtti.stringpool");

    if (!validatePstructValues() || !validatePstructGlobals())
        return false;

    return true;
}

bool
SmxImage::validateRttiEnums() {
    for (uint32_t i = 0; i < rtti_enums_->row_count; i++) {
        const smx_rtti_enum* enumType = getRttiRow<smx_rtti_enum>(rtti_enums_, i);
        if (!validateName(enumType->name))
            return error("invalid enum name");
    }
    return true;
}

bool SmxImage::validateRttiClassdefs() {
    for (uint32_t i = 0; i < rtti_classdefs_->row_count; i++) {
        const smx_rtti_classdef* classdef = getClassdef(i);
        if (!classdef)
            return error("invalid classdef");
        // TODO: Validate flags.
        if (!validateName(classdef->name))
            return error("invalid classdef name");

        // Calculate how many fields this class has.
        uint32_t stopat = getClassdefFieldsEnd(i);
        if (classdef->first_field > stopat)
            return error("invalid classdef fields boundary");

        for (uint32_t j = classdef->first_field; j < stopat; j++) {
            if (!validateRttiField(j))
                return false;
        }
    }
    return true;
}

uint32_t SmxImage::getClassdefFieldsEnd(uint32_t i) const {
    if (i == rtti_classdefs_->row_count - 1)
        return rtti_fields_ ? rtti_fields_->row_count : 0;
    const smx_rtti_classdef* next_classdef = getRttiRow<smx_rtti_classdef>(rtti_classdefs_, i + 1);
    return next_classdef->first_field;
}

uint32_t SmxImage::getClassdefMethodsEnd(uint32_t i) const {
    if (i == rtti_classdefs_->row_count - 1)
        return rtti_methods_->row_count;
    const smx_rtti_classdef* next_classdef = getRttiRow<smx_rtti_classdef>(rtti_classdefs_, i + 1);
    return next_classdef->first_method;
}

const smx_rtti_classdef* SmxImage::FindClassdefForField(uint32_t field_index) const {
    if (!rtti_classdefs_ || !rtti_classdefs_->row_count)
        return nullptr;

    uint32_t lo = 0, hi = rtti_classdefs_->row_count - 1;
    while (lo < hi) {
        uint32_t mid = lo + (hi - lo + 1) / 2;
        if (getClassdef(mid)->first_field <= field_index)
            lo = mid;
        else
            hi = mid - 1;
    }
    const auto* cd = getClassdef(lo);
    if (field_index >= cd->first_field && field_index < getClassdefFieldsEnd(lo))
        return cd;
    return nullptr;
}

const smx_rtti_classdef* SmxImage::FindClassdefForMethod(uint32_t method_index) const {
    if (!rtti_classdefs_ || !rtti_classdefs_->row_count)
        return nullptr;

    uint32_t lo = 0, hi = rtti_classdefs_->row_count - 1;
    while (lo < hi) {
        uint32_t mid = lo + (hi - lo + 1) / 2;
        if (getClassdef(mid)->first_method <= method_index)
            lo = mid;
        else
            hi = mid - 1;
    }
    const auto* cd = getClassdef(lo);
    if (method_index >= cd->first_method && method_index < getClassdefMethodsEnd(lo))
        return cd;
    return nullptr;
}

auto SmxImage::ResolveFieldRef(uint32_t table_id) const -> std::optional<FieldLookup> {
    if (GetTableIdSelector(table_id) != kTableId_RttiField)
        return {};
    uint32_t field_index = GetTableIdIndex(table_id);
    auto field = getField(field_index);
    if (!field)
        return {};
    auto classdef = FindClassdefForField(field_index);
    if (!classdef)
        return {};
    return FieldLookup{field_index, classdef, field};
}

bool
SmxImage::validateRttiField(uint32_t index) {
    // TODO: Validate flags.
    const smx_rtti_field* field = getField(index);
    if (!field)
        return error("invalid classdef field index");
    if (!validateName(field->name))
        return error("invalid classdef field name");
    if (!rtti_data_->validateType(field->type_id))
        return error("invalid classdef field type");
    return true;
}

bool
SmxImage::validateRttiMethods() {
    if (rtti_methods_->row_size >= 20) {
        if (code_->codeversion < SmxConsts::CODE_VERSION_TYPED_STACK)
            return error("invalid method row size");
    } else {
        if (code_->codeversion >= SmxConsts::CODE_VERSION_TYPED_STACK)
            return error("invalid method row size");
    }
    if (rtti_methods_->row_size >= 24) {
        if (hdr_->version < SmxConsts::SP_VERSION_2)
            return error("invalid method row size");
    } else {
        if (hdr_->version >= SmxConsts::SP_VERSION_2)
            return error("invalid method row size");
    }

    for (uint32_t i = 0; i < rtti_methods_->row_count; i++) {
        const smx_rtti_method* method = getRttiRow<smx_rtti_method>(rtti_methods_, i);
        if (!validateName(method->name))
            return error("invalid method name");
        if (!rtti_data_->validateFunctionOffset(method->signature))
            return error("invalid method signature type offset");
        if (method->pcode_start > method->pcode_end)
            return error("invalid method code range");
        if (method->pcode_start >= code_.header()->size)
            return error("invalid method code start");
        if (method->pcode_end > code_.header()->size)
            return error("invalid method code end");
        if (rtti_methods_->row_size >= 20) {
            if (hdr_->version >= SmxConsts::SP_VERSION_2) {
                // Lazy validation.
                if (method->locals >= rtti_data_->size())
                    return error("invalid local signature offset");
            } else {
                if (!rtti_data_->validateLocalSlots(method->locals))
                    return error("invalid local signature");
            }
        }
        if (rtti_methods_->row_size >= 24) {
            uint32_t supported_flags = kRttiMethodVisibilityMask |
                                       kRttiMethod_Native |
                                       kRttiMethod_Closure |
                                       kRttiMethod_HasUpvars |
                                       kRttiMethod_Ctor;
            uint32_t unknown_flags = method->flags & ~supported_flags;
            if (unknown_flags)
                return error("invalid method flags");
            uint8_t visibility = method->flags & kRttiMethodVisibilityMask;
            if (visibility != kRttiMethodVisibility_Private &&
                visibility != kRttiMethodVisibility_Public)
            {
                return error("invalid method visibility");
            }
            if (method->flags & kRttiMethod_Native) {
                if (visibility)
                    return error("invalid native method flags");
                if (method->pcode_start != 0 || method->pcode_end != 0 || method->locals != 0)
                    return error("invalid native method attributes");
                if (method->flags & ~kRttiMethod_Native)
                    return error("invalid native method flags");
            }
            if ((method->flags & kRttiMethod_HasUpvars) && !(method->flags & kRttiMethod_Closure))
                return error("inconsistent closure flags");
        }
    }
    return true;
}

bool SmxImage::validateRttiGlobals() {
    for (uint32_t i = 0; i < rtti_globals_->row_count; i++) {
        const smx_rtti_global* global = getRttiRow<smx_rtti_global>(rtti_globals_, i);
        if (!validateName(global->name))
            return error("invalid global name");
        if (!rtti_data_->validateType(global->type_id))
            return error("invalid type id");
        uint32_t supported_flags = kRttiGlobal_VisibilityMask;
        uint32_t unknown_flags = global->flags & ~supported_flags;
        if (unknown_flags)
            return error("invalid global flags");
        uint8_t visibility = global ->flags & kRttiGlobal_VisibilityMask;
        if (visibility != kRttiGlobal_Private && visibility != kRttiGlobal_Public)
            return error("invalid global visibility");
    }
    return true;
}

bool SmxImage::validatePstructGlobals() {
    const Section* section = findSection("pstruct_glb");
    if (!section)
        return true;
    if (!validateSection(section))
        return error("invalid pstruct_glb section");
    if (section->size % sizeof(smx_pstruct_global) != 0)
        return error("invalid pstruct_glb section size");
    pstruct_globals_ =
        reinterpret_cast<const smx_pstruct_global*>(buffer() + section->dataoffs);
    pstruct_global_count_ = (uint32_t)(section->size / sizeof(smx_pstruct_global));

    for (uint32_t i = 0; i < pstruct_global_count_; i++) {
        const smx_pstruct_global* entry = pstruct_globals_ + i;
        if (!validateName(entry->name))
            return error("invalid pstruct global name");
        if (entry->first_value > pstruct_value_count_)
            return error("invalid pstruct global value range");
        if (i > 0 && entry->first_value < pstruct_globals_[i - 1].first_value)
            return error("pstruct globals out of order");
    }
    return true;
}

bool SmxImage::validatePstructValues() {
    const Section* section = findSection("pstruct_glb.values");
    if (!section)
        return true;
    if (!validateSection(section))
        return error("invalid pstruct_glb.values section");
    if (section->size % sizeof(smx_pstruct_value) != 0)
        return error("invalid pstruct_glb.values section size");
    pstruct_values_ =
        reinterpret_cast<const smx_pstruct_value*>(buffer() + section->dataoffs);
    pstruct_value_count_ = (uint32_t)(section->size / sizeof(smx_pstruct_value));

    for (uint32_t i = 0; i < pstruct_value_count_; i++) {
        const smx_pstruct_value* value = pstruct_values_ + i;
        if (!validateName(value->field_name))
            return error("invalid pstruct value name");
    }
    return true;
}

const smx_pstruct_global* SmxImage::FindPstructGlobal(const char* name) const {
    if (!pstruct_globals_)
        return nullptr;
    for (uint32_t i = 0; i < pstruct_global_count_; i++) {
        if (strcmp(names_ + pstruct_globals_[i].name, name) == 0)
            return &pstruct_globals_[i];
    }
    return nullptr;
}

uint32_t SmxImage::GetPstructFieldCount(const smx_pstruct_global* entry) const {
    assert(pstruct_globals_);
    assert(entry >= pstruct_globals_);
    assert(entry < pstruct_globals_ + pstruct_global_count_);

    uint32_t index = uint32_t(entry - pstruct_globals_);
    uint32_t end = pstruct_value_count_;
    if (index + 1 < pstruct_global_count_ && pstruct_globals_[index + 1].first_value < end)
        end = pstruct_globals_[index + 1].first_value;
    if (entry->first_value >= end)
        return 0;
    return end - entry->first_value;
}

const smx_pstruct_value* SmxImage::GetPstructValue(const smx_pstruct_global* entry,
                                                   const char* field) const
{
    uint32_t count = GetPstructFieldCount(entry);
    for (uint32_t i = 0; i < count; i++) {
        auto candidate = pstruct_value(entry->first_value + i);
        if (candidate && strcmp(names_ + candidate->field_name, field) == 0)
            return candidate;
    }
    return nullptr;
}

int SmxImage::GetPstructValue(const smx_pstruct_global* entry, const char* field,
                              std::variant<std::string, cell_t>* out)
{
    const smx_pstruct_value* value = GetPstructValue(entry, field);
    if (!value)
        return SP_ERROR_NOT_FOUND;

    FastRtti rtti = GetTypeIdParser(value->type_id);
    uint8_t b;
    if (!rtti.GetNextByte(&b))
        return SP_ERROR_RTTI;
    if (b == cb::kConst && !rtti.GetNextByte(&b))
        return SP_ERROR_RTTI;

    switch (b) {
        case cb::kArray: {
            if (!rtti.GetNextByte(&b) || b != cb::kChar8)
                return SP_ERROR_RTTI;

            auto blob = ReadDataBlob(value->fill_data);
            if (!blob)
                return SP_ERROR_RTTI;

            out->emplace<std::string>(blob->data(), blob->size());
            return SP_ERROR_NONE;
        }
        case cb::kBool:
        case cb::kInt32:
        case cb::kAny:
        case cb::kEnum:
            out->emplace<cell_t>(static_cast<cell_t>(value->fill_data));
            return SP_ERROR_NONE;
        default:
            return SP_ERROR_RTTI;
    }
}

bool SmxImage::validateRttiTypesets() {
    for (uint32_t i = 0; i < rtti_typesets_->row_count; i++) {
        const smx_rtti_typeset* typesetType = getRttiRow<smx_rtti_typeset>(rtti_typesets_, i);
        if (!validateName(typesetType->name))
            return error("invalid typeset name");
        if (!rtti_data_->validateTypesetOffset(typesetType->signature))
            return error("invalid typeset signatures");
    }
    return true;
}

bool SmxImage::validateDebugInfo() {
    const Section* dbginfo = findSection(".dbg.info");
    if (!dbginfo)
        return true;
    if (!validateSection(dbginfo))
        return error("invalid .dbg.info section");

    debug_info_ = reinterpret_cast<const sp_fdbg_info_t*>(buffer() + dbginfo->dataoffs);

    // Pre-RTTI, the debug tables used a separate string table. That is no longer
    // the case, but we support both scenarios.
    debug_names_section_ = findSection(".dbg.strings");
    if (debug_names_section_) {
        if (!validateSection(debug_names_section_))
            return error("invalid .dbg.strings section");
        debug_names_ = reinterpret_cast<const char*>(buffer() + debug_names_section_->dataoffs);

        // Name tables must be null-terminated.
        if (debug_names_section_->size != 0 &&
            *(debug_names_ + debug_names_section_->size - 1) != '\0') {
            return error("invalid .dbg.strings section");
        }
    } else {
        debug_names_section_ = names_section_;
        debug_names_ = names_;
    }

    const Section* files = findSection(".dbg.files");
    if (!files)
        return error("no debug file table");
    if (!validateSection(files))
        return error("invalid debug file table");
    if (files->size < sizeof(sp_fdbg_file_t) * debug_info_->num_files)
        return error("invalid debug file table size");
    debug_files_ =
        List<sp_fdbg_file_t>(reinterpret_cast<const sp_fdbg_file_t*>(buffer() + files->dataoffs),
                             debug_info_->num_files);

    if (hdr_->version != SmxConsts::SP_VERSION_2) {
        const Section* lines = findSection(".dbg.lines");
        if (!lines)
            return error("no debug lines table");
        if (!validateSection(lines))
            return error("invalid debug lines table");
        if (lines->size < sizeof(sp_fdbg_line_t) * debug_info_->num_lines)
            return error("invalid debug lines table size");
        debug_lines_ =
            List<sp_fdbg_line_t>(reinterpret_cast<const sp_fdbg_line_t*>(buffer() + lines->dataoffs),
                                 debug_info_->num_lines);
    }

    debug_symbols_section_ = findSection(".dbg.symbols");
    if (debug_symbols_section_) {
        if (!validateSection(debug_symbols_section_))
            return error("invalid debug symbol table");
    } else {
        // New debug symbol tables are optional, but if present, they need to be
        // coherent.
        if (const Section* globals = findSection(".dbg.globals")) {
            if (!validateRttiHeader(globals))
                return error("invalid debug globals table");
            rtti_dbg_globals_ = toRttiTable(globals);
            if (Environment::get()->IsDebugBreakEnabled() &&
                !validateDebugVariables(rtti_dbg_globals_))
                return false;
        }
        if (const Section* locals = findSection(".dbg.locals")) {
            if (!validateRttiHeader(locals))
                return error("invalid debug locals table");
            rtti_dbg_locals_ = toRttiTable(locals);
            if (Environment::get()->IsDebugBreakEnabled() &&
                !validateDebugVariables(rtti_dbg_locals_))
                return false;
        }
        if (const Section* methods = findSection(".dbg.methods")) {
            if (!validateRttiHeader(methods))
                return error("invalid debug methods table");
            rtti_dbg_methods_ = toRttiTable(methods);

            if (const Section* method_lines = findSection(".dbg.method_lines")) {
                if (!validateRttiHeader(method_lines))
                    return error("invalid debug method lines table");
                rtti_dbg_method_lines_ = toRttiTable(method_lines);
            }

            if (Environment::get()->IsDebugBreakEnabled() && !validateDebugMethods())
                return false;
        }
    }

    if (debug_symbols_section_) {
        // See the note about unpacked debug sections in smx-headers.h.
        if (hdr_->version == SmxConsts::SP_VERSION_1_0 && !findSection(".dbg.natives")) {
            debug_syms_unpacked_ = reinterpret_cast<const sp_u_fdbg_symbol_t*>(
                buffer() + debug_symbols_section_->dataoffs);
        } else {
            debug_syms_ = reinterpret_cast<const sp_fdbg_symbol_t*>(
                buffer() + debug_symbols_section_->dataoffs);
        }
    }

    return true;
}

bool
SmxImage::validateDebugVariables(const smx_rtti_table_header* rtti_table) {
    for (uint32_t i = 0; i < rtti_table->row_count; i++) {
        const smx_rtti_debug_var* debug_var = getRttiRow<smx_rtti_debug_var>(rtti_table, i);
        if (debug_var->vclass > kVarClass_Max)
            return error("invalid debug variable class");
        if (!validateName(debug_var->name))
            return error("invalid debug variable name");
        if (debug_var->code_start > debug_var->code_end)
            return error("invalid debug variable code range");
        if (debug_var->code_start >= code_.header()->size)
            return error("invalid debug variable code start");
        if (debug_var->code_end > code_.header()->size)
            return error("invalid debug variable code end");
        if (!rtti_data_->validateType(debug_var->type_id))
            return error("invalid debug variable type");
        std::shared_ptr<const sp::debug::Rtti> rtti_type =
            std::shared_ptr<const sp::debug::Rtti>(rtti_data_->typeFromTypeId(debug_var->type_id));
        if (!rtti_type)
            return error("invalid debug variable type");
        if (!rtti_type->isConst() && !validateSymbolAddress(debug_var->address, debug_var->vclass))
            return error("invalid debug variable address");
    }
    return true;
}

bool
SmxImage::validateSymbolAddress(int32_t address, uint8_t vclass) {
    switch (vclass) {
        case kVarClass_Global:
        case kVarClass_Static:
            if ((uint32_t)address >= HeapSize())
                return error("invalid global variable address");
            break;
        case kVarClass_Local:
            if (code()->codeversion >= SmxConsts::CODE_VERSION_TYPED_STACK) {
                if (address < 0)
                    return error("invalid local variable address");
            } else {
                if (address >= 0)
                    return error("invalid local variable address");
            }
            break;
        case kVarClass_Arg:
            if (code()->codeversion >= SmxConsts::CODE_VERSION_TYPED_STACK) {
                if (address > 0)
                    return error("invalid argument address");
            } else {
                if (address <= 0)
                    return error("invalid argument address");
            }
    }
    return true;
}

bool
SmxImage::validateDebugMethods() {
    for (uint32_t i = 0; i < rtti_dbg_methods_->row_count; i++) {
        const smx_rtti_debug_method* debug_method =
            getRttiRow<smx_rtti_debug_method>(rtti_dbg_methods_, i);
        if (debug_method->method_index >= rtti_methods_->row_count)
            return error("invalid debug method index");
        if (rtti_dbg_locals_ && debug_method->first_local > rtti_dbg_locals_->row_count)
            return error("invalid first local index");
        if (rtti_dbg_method_lines_ && debug_method->first_line > rtti_dbg_method_lines_->row_count)
            return error("invalid first line index");
    }
    return true;
}

bool
SmxImage::validateTags() {
    const Section* section = findSection(".tags");
    if (!section)
        return true;
    if (!validateSection(section))
        return error("invalid .tags section");
    if ((section->size % sizeof(sp_file_tag_t)) != 0)
        return error("invalid .tags section");

    const sp_file_tag_t* tags =
        reinterpret_cast<const sp_file_tag_t*>(buffer() + section->dataoffs);
    size_t length = section->size / sizeof(sp_file_tag_t);

    for (size_t i = 0; i < length; i++) {
        if (!validateName(tags[i].name))
            return error("invalid tag name");
    }

    tags_ = List<sp_file_tag_t>(tags, length);
    return true;
}

auto
SmxImage::DescribeCode() const -> Code {
    Code code;
    code.bytes = code_.blob();
    code.length = code_.length();
    code.version = code_->codeversion;
    code.features = code_.features();
    return code;
}

auto
SmxImage::DescribeData() const -> Data {
    Data data;
    data.bytes = data_.blob();
    data.length = data_.length();
    return data;
}

std::optional<std::string_view> SmxImage::ReadDataBlob(uint32_t offset) const {
    if (offset >= data_.length()) {
        error("invalid data offset");
        return {};
    }

    const uint8_t* cursor = data_.blob() + offset;
    const uint8_t* end = data_.blob() + data_.length();

    auto len = DecodeCompact(cursor, end);
    if (!len || *len > static_cast<uint32_t>(end - cursor)) {
        error("invalid length for data blob");
        return {};
    }

    return {std::string_view(reinterpret_cast<const char*>(cursor), *len)};
}

size_t
SmxImage::NumNatives() const {
    return natives_.length();
}

const char*
SmxImage::GetNative(size_t index) const {
    assert(index < natives_.length());
    return names_ + natives_[index].name;
}

bool
SmxImage::FindNative(const char* name, size_t* indexp) const {
    for (size_t i = 0; i < natives_.length(); i++) {
        const char* candidate = names_ + natives_[i].name;
        if (strcmp(candidate, name) == 0) {
            if (indexp)
                *indexp = i;
            return true;
        }
    }
    return false;
}

size_t
SmxImage::NumPublics() const {
    return publics_.length();
}

void
SmxImage::GetPublic(size_t index, uint32_t* offsetp, const char** namep) const {
    assert(index < publics_.length());
    if (offsetp)
        *offsetp = publics_[index].address;
    if (namep)
        *namep = names_ + publics_[index].name;
}

bool
SmxImage::FindPublic(const char* name, size_t* indexp) const {
    if (publics_cache_.empty()) {
        for (size_t i = 0; i < publics_.length(); i++) {
            std::string_view key(names_ + publics_[i].name);
            publics_cache_[key] = i;
        }
    }

    std::string_view key(name);
    auto iter = publics_cache_.find(key);
    if (iter == publics_cache_.end())
        return false;

    *indexp = iter->second;
    return true;
}

size_t
SmxImage::NumPubvars() const {
    return pubvars_.length();
}

void
SmxImage::GetPubvar(size_t index, uint32_t* offsetp, const char** namep) const {
    assert(index < pubvars_.length());
    if (offsetp)
        *offsetp = pubvars_[index].address;
    if (namep)
        *namep = names_ + pubvars_[index].name;
}

bool
SmxImage::FindPubvar(const char* name, size_t* indexp) const {
    if (pubvars_cache_.empty()) {
        for (size_t i = 0; i < pubvars_.length(); i++) {
            std::string_view key(names_ + pubvars_[i].name);
            pubvars_cache_[key] = i;
        }
    }

    std::string_view key(name);
    auto iter = pubvars_cache_.find(key);
    if (iter == pubvars_cache_.end())
        return false;

    *indexp = iter->second;
    return true;
}

size_t
SmxImage::HeapSize() const {
    return data_->memsize;
}

size_t
SmxImage::ImageSize() const {
    return length_;
}

const char* SmxImage::LookupFile(uint32_t addr) const {
    int high = debug_files_.length();
    int low = -1;

    while (high - low > 1) {
        int mid = (low + high) / 2;
        if (debug_files_[mid].addr <= addr)
            low = mid;
        else
            high = mid;
    }

    if (low == -1)
        return nullptr;
    if (debug_files_[low].name >= debug_names_section_->size)
        return nullptr;

    return debug_names_ + debug_files_[low].name;
}

template <typename SymbolType, typename DimType>
const char*
SmxImage::lookupFunction(const SymbolType* syms, uint32_t addr) const {
    const uint8_t* cursor = reinterpret_cast<const uint8_t*>(syms);
    const uint8_t* cursor_end = cursor + debug_symbols_section_->size;
    for (uint32_t i = 0; i < debug_info_->num_syms; i++) {
        if (cursor + sizeof(SymbolType) > cursor_end)
            break;

        const SymbolType* sym = reinterpret_cast<const SymbolType*>(cursor);
        if (sym->ident == sp::IDENT_FUNCTION && sym->codestart <= addr && sym->codeend > addr) {
            if (sym->name >= debug_names_section_->size)
                return nullptr;
            return debug_names_ + sym->name;
        }

        if (sym->dimcount > 0)
            cursor += sizeof(DimType) * sym->dimcount;
        cursor += sizeof(SymbolType);
    }
    return nullptr;
}

const char*
SmxImage::LookupFunction(uint32_t code_offset) const {
    if (auto method = GetMethodRttiByOffset(code_offset))
        return names_ + method->name;

    if (debug_syms_) {
        auto name = lookupFunction<sp_fdbg_symbol_t, sp_fdbg_arraydim_t>(debug_syms_, code_offset);
        if (name)
            return name;
    }
    if (debug_syms_unpacked_) {
        auto name = lookupFunction<sp_u_fdbg_symbol_t, sp_u_fdbg_arraydim_t>(debug_syms_unpacked_,
                                                                             code_offset);
        if (name)
            return name;
    }

    for (size_t i = 0; i < publics_.length(); i++) {
        if (code_offset == publics_[i].address)
            return names_ + publics_[i].name;
    }

    return nullptr;
}

bool SmxImage::HasRtti() const {
    return rtti_data_ != nullptr;
}

std::optional<uint32_t> SmxImage::FindRttiMethod(const char* name) const {
    if (!rtti_methods_)
        return {};

    for (uint32_t i = 0; i < rtti_methods_->row_count; i++) {
        const smx_rtti_method* method = getRttiRow<smx_rtti_method>(rtti_methods_, i);
        if (strcmp(names_ + method->name, name) == 0)
            return i;
    }
    return {};
}

const smx_rtti_method*
SmxImage::GetMethodRttiByOffset(uint32_t pcode_offset) const {
    if (!rtti_methods_)
        return nullptr;

    for (uint32_t i = 0; i < rtti_methods_->row_count; i++) {
        auto method = getRttiRow<smx_rtti_method>(rtti_methods_, i);
        if (method->pcode_start <= pcode_offset && method->pcode_end > pcode_offset)
            return method;
    }
    return nullptr;
}

std::optional<uint32_t> SmxImage::GetDebugMethodRow(uint32_t pcode_offset) const {
    if (!rtti_dbg_methods_)
        return {};

    int low = 0;
    int high = (int)rtti_dbg_methods_->row_count - 1;
    while (low <= high) {
        int mid = (low + high) / 2;
        const smx_rtti_debug_method* dm = getRttiRow<smx_rtti_debug_method>(rtti_dbg_methods_, mid);
        const smx_rtti_method* m = getRttiRow<smx_rtti_method>(rtti_methods_, dm->method_index);

        if (pcode_offset >= m->pcode_start && pcode_offset < m->pcode_end)
            return {uint32_t(mid)};

        if (pcode_offset < m->pcode_start)
            high = mid - 1;
        else
            low = mid + 1;
    }
    return {};
}

std::optional<uint32_t> SmxImage::GetDebugMethodLineRow(uint32_t dbg_method_row, uint32_t rel_addr) const {
    if (!rtti_dbg_method_lines_)
        return {};

    auto dbg_method = getRttiRow<smx_rtti_debug_method>(rtti_dbg_methods_, dbg_method_row);
    uint32_t stopat = rtti_dbg_method_lines_->row_count;
    if (dbg_method_row + 1 < rtti_dbg_methods_->row_count)
        stopat = getRttiRow<smx_rtti_debug_method>(rtti_dbg_methods_, dbg_method_row + 1)->first_line;

    int low = (int)dbg_method->first_line - 1;
    int high = (int)stopat;

    while (high - low > 1) {
        int mid = (low + high) / 2;
        auto row = getRttiRow<smx_rtti_debug_line>(rtti_dbg_method_lines_, mid);
        if (row->addr <= rel_addr)
            low = mid;
        else
            high = mid;
    }

    if (low < (int)dbg_method->first_line)
        return {};
    return (uint32_t)low;
}

bool SmxImage::LookupLineV2(uint32_t addr, uint32_t* line) const {
    auto dbg_method_row = GetDebugMethodRow(addr);
    if (!dbg_method_row)
        return false;

    auto dbg_method = getRttiRow<smx_rtti_debug_method>(rtti_dbg_methods_, *dbg_method_row);
    auto method = getRttiRow<smx_rtti_method>(rtti_methods_, dbg_method->method_index);

    auto line_row = GetDebugMethodLineRow(*dbg_method_row, addr - method->pcode_start);
    if (!line_row)
        return false;

    auto row = getRttiRow<smx_rtti_debug_line>(rtti_dbg_method_lines_, *line_row);
    *line = dbg_method->line_start + row->line;
    return true;
}

bool SmxImage::LookupLine(uint32_t addr, uint32_t* line) const {
    if (rtti_dbg_method_lines_)
        return LookupLineV2(addr, line);
    if (!debug_lines_.exists())
        return false;

    int high = debug_lines_.length();
    int low = -1;

    while (high - low > 1) {
        int mid = (low + high) / 2;
        if (debug_lines_[mid].addr <= addr)
            low = mid;
        else
            high = mid;
    }

    if (low == -1)
        return false;

    // Lines are zero-indexed for some reason.
    *line = debug_lines_[low].line + 1;
    return true;
}

bool SmxImage::IsLineBoundary(uint32_t addr) const {
    if (!rtti_dbg_method_lines_)
        return false;

    auto dbg_method_row = GetDebugMethodRow(addr);
    if (!dbg_method_row)
        return false;

    auto dbg_method = getRttiRow<smx_rtti_debug_method>(rtti_dbg_methods_, *dbg_method_row);
    auto method = getRttiRow<smx_rtti_method>(rtti_methods_, dbg_method->method_index);

    auto line_row = GetDebugMethodLineRow(*dbg_method_row, addr - method->pcode_start);
    if (!line_row)
        return false;

    auto row = getRttiRow<smx_rtti_debug_line>(rtti_dbg_method_lines_, *line_row);
    return row->addr == (addr - method->pcode_start);
}

size_t
SmxImage::NumFiles() const {
    return debug_files_.length();
}

const char*
SmxImage::GetFileName(size_t index) const {
    if (index >= debug_files_.length())
        return nullptr;

    if (debug_files_[index].name >= debug_names_section_->size)
        return nullptr;

    return debug_names_ + debug_files_[index].name;
}

template <typename SymbolType, typename DimType>
uint32_t
SmxImage::getFunctionCount(const SymbolType* syms) const {
    const uint8_t* cursor = reinterpret_cast<const uint8_t*>(syms);
    const uint8_t* cursor_end = cursor + debug_symbols_section_->size;
    uint32_t func_count = 0;
    for (uint32_t i = 0; i < debug_info_->num_syms; i++) {
        if (cursor + sizeof(SymbolType) > cursor_end)
            break;

        const SymbolType* sym = reinterpret_cast<const SymbolType*>(cursor);
        if (sym->ident == sp::IDENT_FUNCTION)
            func_count++;

        if (sym->dimcount > 0)
            cursor += sizeof(DimType) * sym->dimcount;
        cursor += sizeof(SymbolType);
    }
    return func_count;
}

size_t
SmxImage::NumFunctions() const {
    if (rtti_methods_) {
        return rtti_methods_->row_count;
    }

    // Count function symbols once.
    static uint32_t num_debug_functions = 0;
    if (num_debug_functions == 0) {
        if (debug_syms_)
            num_debug_functions =
                getFunctionCount<sp_fdbg_symbol_t, sp_fdbg_arraydim_t>(debug_syms_);
        else
            num_debug_functions =
                getFunctionCount<sp_u_fdbg_symbol_t, sp_u_fdbg_arraydim_t>(debug_syms_unpacked_);
    }
    return num_debug_functions;
}

template <typename SymbolType, typename DimType>
const char*
SmxImage::getFunctionName(const SymbolType* syms, const char** filename, uint32_t index) const {
    const uint8_t* cursor = reinterpret_cast<const uint8_t*>(syms);
    const uint8_t* cursor_end = cursor + debug_symbols_section_->size;
    uint32_t func_count = 0;
    for (uint32_t i = 0; i < debug_info_->num_syms; i++) {
        if (cursor + sizeof(SymbolType) > cursor_end)
            break;

        const SymbolType* sym = reinterpret_cast<const SymbolType*>(cursor);
        if (sym->ident == sp::IDENT_FUNCTION) {
            if (func_count == index) {
                if (filename)
                    *filename = LookupFile(sym->addr);
                if (sym->name < debug_names_section_->size)
                    return debug_names_ + sym->name;
                return nullptr;
            }
            func_count++;
        }

        if (sym->dimcount > 0)
            cursor += sizeof(DimType) * sym->dimcount;
        cursor += sizeof(SymbolType);
    }
    return nullptr;
}

const char*
SmxImage::GetFunctionName(size_t index, const char** filename) const {
    if (rtti_methods_) {
        if (index >= rtti_methods_->row_count)
            return nullptr;

        const smx_rtti_method* method = getRttiRow<smx_rtti_method>(rtti_methods_, index);
        if (filename)
            *filename = LookupFile(method->pcode_start);
        return names_ + method->name;
    }

    if (debug_syms_) {
        return getFunctionName<sp_fdbg_symbol_t, sp_fdbg_arraydim_t>(debug_syms_, filename, index);
    } else {
        return getFunctionName<sp_u_fdbg_symbol_t, sp_u_fdbg_arraydim_t>(debug_syms_unpacked_,
                                                                         filename, index);
    }
}

template <typename SymbolType, typename DimType>
bool
SmxImage::getFunctionAddress(const SymbolType* syms, const char* function, ucell_t* funcaddr,
                               uint32_t& index) const {
    const uint8_t* cursor = reinterpret_cast<const uint8_t*>(syms);
    const uint8_t* cursor_end = cursor + debug_symbols_section_->size;
    for (uint32_t i = index; i < debug_info_->num_syms; i++) {
        if (cursor + sizeof(SymbolType) > cursor_end)
            break;

        const SymbolType* sym = reinterpret_cast<const SymbolType*>(cursor);
        if (sym->ident == sp::IDENT_FUNCTION && sym->name < debug_names_section_->size &&
            !strcmp(debug_names_ + sym->name, function)) {
            *funcaddr = sym->addr;
            return true;
        }

        if (sym->dimcount > 0)
            cursor += sizeof(DimType) * sym->dimcount;
        cursor += sizeof(SymbolType);
    }
    return false;
}

FastRtti SmxImage::GetTypeParser(uint32_t offset) {
    return FastRtti(rtti_data_->blob(), rtti_data_->size(), offset);
}

FastRtti SmxImage::GetTypeIdParser(uint32_t type_id) {
    uint8_t kind = type_id & kMaxTypeIdKind;
    uint32_t payload = (type_id >> 4) & kMaxTypeIdPayload;
    if (kind == kTypeId_Inline)
        return FastRtti(type_id);
    return FastRtti(rtti_data_->blob(), rtti_data_->size(), payload);
}
