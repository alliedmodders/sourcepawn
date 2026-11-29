#include <shell>

// Companion to fail-undersized-char-arg.sp: the legal shapes must keep
// compiling. String literals are padded to the formal's size; assignments
// deep-copy into the larger buffer; equal-size and unsized buffers bind by
// reference as before.

void TakeBuf(char buf[32])
{
    print(buf);
}

void TakeUnsized(const char[] s)
{
    print(s);
}

public main()
{
    // Literal: padded to 32 bytes by the compiler.
    TakeBuf("hello");

    // Exact-size buffer binds by reference.
    char exact[32] = "x";
    TakeBuf(exact);

    // Assignment copies into the larger buffer.
    char small[6] = "abc";
    char big[32];
    big = small;
    TakeBuf(big);

    // Sized buffers bind to unsized parameters by reference.
    TakeUnsized(small);
    TakeUnsized("literal");
}
