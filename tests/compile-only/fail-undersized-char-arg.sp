#include <shell>

// A char[M] buffer must not bind by reference to a larger fixed-size
// char[N] parameter: the callee trusts the formal's declared size for both
// bounds checks and raw writes, so it would write past the caller's M-byte
// buffer. (Copy contexts — assignments and returns — remain legal, and
// string literals are padded to the formal's size.)

void TakeBuf(char buf[32])
{
}

public main()
{
    char small[6] = "abc";  // a 6-byte buffer
    TakeBuf(small);         // callee writes up to 32 bytes: overflow
}
