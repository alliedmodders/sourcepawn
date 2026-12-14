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

// A do-while loop that begins at the first instruction of the method makes the
// entry block a loop header, so the argument prologue must run once per call
// and not once per iteration. Taking the reference inside the loop leaks one
// reference per trip; the argument is also read before every write so a
// misplaced prologue cannot silently produce the right values.
void Loop(Thing t, int n) {
    do {
        t.Show();
        t = new Thing(n);
        n--;
    } while (n > 0);
    t.Show();
}

public main()
{
    Thing a = new Thing(7);
    Loop(a, 3);
    printnum(a.value);
    return 0;
}
