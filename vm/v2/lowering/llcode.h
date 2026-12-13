// vim: set ts=8 sw=4 tw=99 sts=4 et:
//
// SPDX-License-Identifier: BSD-3-Clause
//
// Copyright (c) 2026 AlliedModders LLC
//
#pragma once

#include <stddef.h>
#include <stdint.h>

#include <algorithm>
#include <memory>
#include <span>
#include <vector>

#include <amtl/am-fixedarray.h>
#include <utils/bitset.h>

namespace sp::v2 {

struct LLBlock {
    std::span<const uint8_t> bytes;
    ke::FixedArray<uint32_t> successors;
};

static constexpr uint16_t LL_INVALID_REG = 0xFFFF;

class LLCode
{
  public:
    struct OffsetMapping {
        uint32_t low;
        uint32_t high;
    };

    LLCode(std::unique_ptr<uint8_t[]> bytes, size_t size, uint32_t num_regs,
           uint32_t max_callee_args,
           std::vector<OffsetMapping>&& mappings, BitSet&& gcobj_regs,
           ke::FixedArray<LLBlock>&& blocks)
     : bytes_(std::move(bytes)),
       size_(size),
       num_regs_(num_regs),
       max_callee_args_(max_callee_args),
       mappings_(std::move(mappings)),
       gcobj_regs_(std::move(gcobj_regs)),
       blocks_(std::move(blocks))
    {
        mappings_.shrink_to_fit();
        gcobj_regs_.shrink_to_fit();
    }

    const uint8_t* bytes() const { return bytes_.get(); }
    size_t size() const { return size_; }
    uint32_t num_regs() const { return num_regs_; }
    uint32_t max_callee_args() const { return max_callee_args_; }
    const BitSet& gcobj_regs() const { return gcobj_regs_; }
    const ke::FixedArray<LLBlock>& blocks() const { return blocks_; }

    // Returns the pcode offset of the instruction that emitted the lowered code
    // at |low_offset|. Several pcode instructions can share a low offset, because
    // some of them lower to zero bytes, and the last one is the instruction that
    // actually emitted code here.
    uint32_t LookupHighOffset(uint32_t low_offset) const {
        if (mappings_.empty())
            return 0;
        auto it = std::ranges::upper_bound(mappings_, low_offset, {}, &OffsetMapping::low);
        if (it != mappings_.begin())
            return (it - 1)->high;
        // |low_offset| is below the first mapped instruction, so it is part of
        // the shadow-argument prologue, which is emitted before any pcode
        // instruction is lowered. Report the first instruction's offset.
        return mappings_[0].high;
    }

    // Returns every mapping whose low offset is exactly |low_offset|. There is
    // usually just one, but when a pcode instruction lowers to zero bytes it
    // shares its low offset with the next instruction that emits code, so this
    // also finds source lines that begin at |low_offset| without emitting code.
    // The result is empty unless a pcode instruction starts exactly here, so
    // the argument prologue and the middle of a lowered instruction return
    // nothing.
    std::span<const OffsetMapping> LookupExactHighOffsets(uint32_t low_offset) const {
        return std::ranges::equal_range(mappings_, low_offset, {}, &OffsetMapping::low);
    }

  private:
    std::unique_ptr<uint8_t[]> bytes_;
    size_t size_;
    uint32_t num_regs_;
    uint32_t max_callee_args_;
    std::vector<OffsetMapping> mappings_;
    BitSet gcobj_regs_;
    ke::FixedArray<LLBlock> blocks_;
};

} // namespace sp::v2
