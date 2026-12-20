#include <shell>

// A CFG join between a null branch and a fixed array must decay the fixed
// array to a dynamic array type; the verifier's Null/FixedArray join result
// must remain executable.
public main() {
    int a[2][3];
    a[0][0] = 5;
    bool c = true;
    int[][] x = c ? a : null;
    printnum(x == null ? 0 : 1);
    printnum(x[0][0]);
}
