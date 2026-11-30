#include <shell>

// view_as through a reference reinterprets the value at the referenced
// address, so it obeys the same width rules as a scalar view_as: only
// freely-aliasable width changes are allowed. These cross into a width the
// rule forbids, so each is rejected (previously the compiler emitted bad
// bytecode and crashed the verifier instead).

void g_int_to_double(int& r)    { float f = view_as<double>(r); }  // 4-byte cell as double
void g_int64_to_float(int64& r) { float f = view_as<float>(r); }    // 8-byte cell as float
void g_double_to_int(double& r) { int x = view_as<int>(r); }        // double as int

public main() {}
