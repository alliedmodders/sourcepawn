#include <shell>

struct Plugin {
    public const char[] name;
    public int games;
}

// The type is allowed here, but a pstruct variable has no storage to default
// initialize, so it needs a struct literal.
Plugin pstruct_no_init;

public main()
{
}
