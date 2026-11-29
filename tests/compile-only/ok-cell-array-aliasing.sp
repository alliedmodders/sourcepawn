#include <shell>

// Companion to the fail-intptr-* tests: the legal array-aliasing shapes must
// keep compiling. Element stride is what matters — an array may be viewed as
// (or bound to) another when the element widths match (cell<->cell, or
// char<->int8), regardless of the specific scalar type.

void TakeAny(any[] a)
{
    printnum(a[0]);
}

void TakeInts(int[] a)
{
    printnum(a[0]);
}

void TakeBytes(int8[] a)
{
    printnum(a[0]);
}

void TakeChars(char[] a)
{
    print(a);
}

public main()
{
    float f[8];
    char c[8];
    int8 b[8];

    TakeAny(f);                    // float[] -> any[]  (cell element)
    TakeInts(view_as<int>(f));     // float[] viewed as int[]   (cell <-> cell)
    TakeAny(view_as<any>(f));      // float[] viewed as any[]   (cell)
    TakeChars(view_as<char>(b));   // int8[]  viewed as char[]  (byte <-> byte)
    TakeBytes(view_as<int8>(c));   // char[]  viewed as int8[]  (byte <-> byte)
}
