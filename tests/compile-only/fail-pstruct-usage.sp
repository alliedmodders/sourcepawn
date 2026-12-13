#include <shell>

struct Plugin {
    public const char[] name;
    public int games;
}

// A pstruct is a metadata record for the host, not a value: it has no storage
// and no readable fields, so it cannot be passed, returned, or held in a
// local. Global shapes are covered by fail-pstruct-decl.sp, which is diagnosed
// in an earlier pass.
void pstruct_param(Plugin p) { }

void pstruct_ref_param(Plugin& p) { }

Plugin pstruct_return() { }

native void native_pstruct_param(Plugin p);

public main()
{
    Plugin local = {
        name = "y",
        games = 1,
    };
}
