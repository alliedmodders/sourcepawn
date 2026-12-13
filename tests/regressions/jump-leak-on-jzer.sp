// Testing an owned heap item with JZER/JNZ emitted the LL_RELEASE at the end
// of the test block. When the block ends with an unconditional jump to the
// fallthrough block, that release is dead code, and the register gets
// overwritten on the next iteration, leaking the object. A single test does
// not reproduce it because the frame exit releases whatever is left in GC
// registers, so this has to loop. Run spshell with --leak-check to see the
// LEAK DETECTED report.
#include <shell>

class Box {
    int v;
}

public void main() {
    for (int i = 0; i < 1000; i++) {
        if (new Box()) {}
    }
    printnum(1);
}
