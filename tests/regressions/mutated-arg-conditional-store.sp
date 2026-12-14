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

// A mutated HeapItem argument is referenced in the entry block and released by
// whichever exit the method takes, and both are unconditional: the pairing
// comes from the register being in the frame's ownership set, never from the
// store. The legs below keep that honest. Here the verifier marks argument 0 as
// mutated, so the reference is taken, but the store is behind a test and never
// executes at all on the flag == 0 leg.
void ConditionalStore(Thing t, int flag) {
    t.Show();
    if (flag != 0) {
        t = new Thing(5);
        t.Show();
    }
}

// Returns before reaching the store, so the release has to come from the
// normal-return path with the original borrowed-but-now-owned object still in
// the argument register.
void ReturnBeforeStore(Thing t, int flag) {
    t.Show();
    if (flag == 0)
        return;
    t = new Thing(6);
    t.Show();
}

public main()
{
    Thing a = new Thing(7);

    // Store never executes, then store does.
    ConditionalStore(a, 0);
    ConditionalStore(a, 1);

    // Returns before the store, then runs past it.
    ReturnBeforeStore(a, 0);
    ReturnBeforeStore(a, 1);

    // The caller's object must have survived every leg above.
    printnum(a.value);
    return 0;
}
