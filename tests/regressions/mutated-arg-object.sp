#include <shell>

class Thing {
    int value;

    Thing(int v) {
        this.value = v;
    }

    void Show() {
        printnum(this.value);
    }
}

// A mutated object argument starts out as a borrowed reference, so lowering
// takes a reference of its own in the argument register, in the entry
// prologue. That prologue used to sit outside of every basic block, and the
// JIT only compiles blocks, so it was skipped entirely: the argument read as
// null until it was overwritten. Reading the argument before the write is what
// makes this fail loudly.
void ShowThenReplace(Thing t) {
    t.Show();
    t = new Thing(99);
    t.Show();
}

public main()
{
    Thing a = new Thing(7);
    ShowThenReplace(a);
    printnum(a.value);
    return 0;
}
