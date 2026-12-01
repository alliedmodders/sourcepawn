// These reference-argument bindings are all safe -- identity, the untyped `any`
// cell, bool -> int, or a methodmap up-cast to a base handle -- so they must
// keep compiling after the tightening of reference-argument coercion.

enum E {
    E_A
};

methodmap MBase {
    public native MBase();
};
methodmap MDerived < MBase {
    public native MDerived();
};

void TakesIntRef(int& x) {}
void TakesAnyRef(any& x) {}
void TakesCharRef(char& x) {}
void TakesFloatRef(float& x) {}
void TakesInt64Ref(int64& x) {}
void TakesIntPtrRef(intptr& x) {}
void TakesBaseRef(MBase& x) {}

public void main() {
    int i;
    any a;
    bool b;
    float f;
    int64 w;
    intptr p;
    E e;
    Function legacy_fn;
    int8 narrow;
    MDerived derived;

    TakesIntRef(i);                       // int&    <- int      (identity)
    TakesAnyRef(a);                       // any&    <- any      (identity)
    TakesAnyRef(i);                       // any&    <- int      (via any)
    TakesIntRef(a);                       // int&    <- any      (via any)
    TakesAnyRef(b);                       // any&    <- bool     (via any)
    TakesIntRef(b);                       // int&    <- bool     (bool -> int)
    TakesFloatRef(f);                     // float&  <- float    (identity)
    TakesAnyRef(f);                       // any&    <- float    (via any, 4-byte cell)
    TakesInt64Ref(w);                     // int64&  <- int64    (identity)
    TakesIntPtrRef(p);                    // intptr& <- intptr   (identity)
    TakesAnyRef(e);                       // any&    <- enum     (via any)
    TakesAnyRef(legacy_fn);               // any&    <- legacy Function (via any)
    TakesCharRef(view_as<char>(narrow));  // char&   <- char     (identity via view_as)
    TakesBaseRef(derived);                // MBase&  <- MDerived (methodmap up-cast)
}
