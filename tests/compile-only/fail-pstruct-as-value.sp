#include <shell>

struct Plugin {
    public const char[] name;
    public int games;
}

// Legal: this is what a pstruct is for.
public Plugin myinfo = {
    name = "x",
    games = 7,
};

native void varargs_native(any...);

// A pstruct variable has no value to read. The read is rejected before
// coercion, so every shape reports one clear error rather than a confusing
// conversion failure.
public main()
{
    any x = myinfo;
    printnum(x);
    varargs_native(myinfo);
}
