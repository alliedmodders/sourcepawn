#include <shell>

class Box {
    int value;
}

enum Color { Red, Green }

typedef ModernFn = () -> int;
typedef LegacyFn = function void ();

// A typeset creates a legacy funcenum type.
typeset MyCallback {
    function void (int param);
    function void (int param, int param2);
};

// References to plain cells are fine.
void ok_int(int& x) { }
void ok_float(float& x) { }
void ok_enum(Color& x) { }

// References to heap items are not: there is no indirect heap-item load, and
// these types are already references.
void bad_class(Box& x) { }
void bad_const_class(const Box& x) { }
void bad_typed_fn(ModernFn& x) { }
void bad_legacy_fn(LegacyFn& x) { }
void bad_typeset(MyCallback& x) { }

public main()
{
}
