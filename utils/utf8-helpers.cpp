// vim: set sts=4 ts=8 sw=4 tw=99 et:
//
// SPDX-License-Identifier: BSD-3-Clause
//
// Copyright (c) 2026 AlliedModders LLC
//
#include "utf8-helpers.h"

#include <string.h>

namespace sp {

static int CheckValidUTF8Char(const char* start, const char* c) {
    size_t count = 1;

    // Find the first character that is not a utf-8 continuation byte.
    while (c >= start && (*c & 0xC0) == 0x80) {
        c--;
        count++;
    }

    if (c < start)
        return count - 1;

    size_t bytecount = 0;
    if ((*c & 0x80) == 0)
        bytecount = 1;
    else if ((*c & 0xE0) == 0xC0)
        bytecount = 2;
    else if ((*c & 0xF0) == 0xE0)
        bytecount = 3;
    else if ((*c & 0xF8) == 0xF0)
        bytecount = 4;

    // The character is incomplete, eg E2 82 is two bytes (count=2) but expects
    // more (bytecount=3). Truncate the start of the sequence and on.
    if (count < bytecount)
        return count;

    // There are extra continuation bytes, or the beginning of the sequence is
    // an ASCII character. This will truncate the extra bytes (which in the ASCII
    // case is everything after the ASCII character).
    if (count > bytecount)
        return count - bytecount;

    return 0;
}

size_t CopyUTF8String(char* dest, size_t maxbytes, const char* source) {
    if (maxbytes == 0)
        return 0;

    size_t len = strlen(source);
    bool truncated = false;
    if (len >= maxbytes) {
        len = maxbytes - 1;
        truncated = true;
    }

    memmove(dest, source, len);
    if (truncated && len > 0 && (dest[len - 1] & 0x80))
        len -= CheckValidUTF8Char(dest, dest + len - 1);
    dest[len] = '\0';
    return len;
}

} // namespace sp
