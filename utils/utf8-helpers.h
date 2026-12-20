// vim: set sts=4 ts=8 sw=4 tw=99 et:
//
// SPDX-License-Identifier: BSD-3-Clause
//
// Copyright (c) 2026 AlliedModders LLC
//
#pragma once

#include <stddef.h>

namespace sp {

// Same as strncopy(), but avoids truncating valid UTF-8 characters if the
// string can't fit in the buffer.
size_t CopyUTF8String(char* dest, size_t maxbytes, const char* source);

} // namespace sp
