#include <shell>

// view_as reinterprets the array's element type. An intptr[] (8-byte
// elements) viewed as int[] (4-byte cells) would stride the buffer 2x, so it
// is rejected, matching the intptr[] -> any[] argument rule. Legal aliasing
// (cell<->cell, char<->int8) is exercised by ok-cell-array-aliasing.sp.

void TakeInts(int[] a)
{
    printnum(a[0]);
}

public main()
{
    intptr buf[8];
    TakeInts(view_as<int>(buf));
}
