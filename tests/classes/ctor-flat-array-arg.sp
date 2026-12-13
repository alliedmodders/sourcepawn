// vim: set ts=2 sw=2 tw=99 et:
#include <shell>

// Regression test: a constructor must retrofit non-flat array arguments to
// its flat formals, just like a normal call does. The implicit `this` occupies
// formal 0, so explicit argument i maps to formal i + 1.

class Box {
    char buf[6];

    Box(int before, char t[6], int after) {
        printnum(before);
        print(t);
        print("\n");
        printnum(after);
        t[1] = 'Z';
        print(t);
        print("\n");
        this.buf = t;
    }

    void Show() {
        print(this.buf);
        print("\n");
    }
}

void Poke(int before, char t[6], int after) {
    printnum(before);
    print(t);
    print("\n");
    printnum(after);
    t[1] = 'Z';
    print(t);
    print("\n");
}

char[] GetHello() {
    return "hello";
}

public void main() {
    Poke(1, GetHello(), 2);

    Box b = new Box(3, GetHello(), 4);
    b.Show();

    // The interned literal that GetHello() copies from must be untouched.
    print("hello");
    print("\n");
}
