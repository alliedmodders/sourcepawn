#include <shell>

// An intptr[] element is 8 bytes (see CanUseFlatArray), so it must not bind
// to a 4-byte-cell any[] formal: the callee would stride the buffer 2x.
// (int[]/float[]/bool[] -> any[] still work; those elements are one cell.)

void TakeAny(any[] a)
{
    printnum(a[0]);
}

public main()
{
    intptr buf[8];
    TakeAny(buf);
}
