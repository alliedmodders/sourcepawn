#include <shell>

struct Plugin {
    public const char[] name;
    public int games;
}

// A pstruct variable is not stored anywhere: it becomes a record in the RTTI
// pstruct table. An array of them has no representation, so only a plain
// file-scope variable is allowed.
Plugin pstruct_array[2];

public main()
{
}
