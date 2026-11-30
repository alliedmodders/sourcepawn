#include <shell>

// Companion to fail-view-as-ref-width.sp: the width changes that ARE allowed
// by the scalar view_as rules must keep compiling when applied through a
// reference. Reading a wide reference as a cell (or a cell reference as a
// wide type, or an int64<->double bitcast) is legal; the disallowed crossings
// are pinned by the fail test.

void sink_int(int x) {}
void sink_int64(int64 x) {}
void sink_double(double x) {}
void sink_char(char x) {}

void read_int64_ref_as_int(int64& r) { sink_int(view_as<int>(r)); }       // low half
void read_int_ref_as_int64(int& r)   { sink_int64(view_as<int64>(r)); }
void bitcast_int64_ref(int64& r)     { sink_double(view_as<double>(r)); }
void identity_int64_ref(int64& r)    { sink_int64(view_as<int64>(r)); }
void read_int_ref_as_char(int& r)    { sink_char(view_as<char>(r)); }

public main() {}
