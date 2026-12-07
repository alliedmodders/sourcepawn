// The "..." spread may only appear in a variadic call's tail, where it binds to
// no named parameter. Sink's named parameters are (a, b); only one explicit
// argument precedes "...", so the spread would bind the named parameter `b`.
// The spread therefore must be rejected.

native void Sink(int a, int b, ...);

void caller(...) {
    Sink(1, ...);
}

public void main() {
    caller();
}
