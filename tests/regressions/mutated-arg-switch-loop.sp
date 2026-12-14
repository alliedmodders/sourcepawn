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

// The entry prologue occupies its own block, which shifts the index of every
// other block by one. Switch lowering is the consumer that indexes successor
// lists directly (successors[i + 1] for each case, plus the default), and a
// jump table only forms for a dense run of cases, so this combines a mutated
// object argument, a loop header as the entry block, and a three-case table.
void LoopSwitch(Thing t, int n) {
    do {
        t.Show();
        switch (n) {
            case 1: { t = new Thing(101); }
            case 2: { t = new Thing(102); }
            case 3: { t = new Thing(103); }
            default: { t = new Thing(100); }
        }
        t.Show();
        n--;
    } while (n > 0);
}

public main()
{
    Thing a = new Thing(7);
    LoopSwitch(a, 4);
    printnum(a.value);
    return 0;
}
