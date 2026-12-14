#include <shell>

// Same prologue as mutated-arg-object, but for a dynamic array argument. The
// fault shows up as a null dereference when indexing the argument before it is
// overwritten, because the JIT had left the argument register zeroed.
void ShowThenReplace(int[] arr) {
    printnum(arr[0]);
    arr = new int[2];
    arr[0] = 4242;
    printnum(arr[0]);
}

public main()
{
    int data[2] = { 5, 6 };
    ShowThenReplace(data);
    printnum(data[0]);
    return 0;
}
