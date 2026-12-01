// A reference (T&) argument aliases the caller's storage cell in place. Only a
// narrow set of cross-type bindings is allowed (the `any` cell, bool -> int, and
// a methodmap up-cast). Each call below violates that -- a width change, a
// numeric or function-pointer conversion, an enum tag coercion, a methodmap
// down-cast, or binding a raw int through a handle reference -- and is rejected.

typedef UnaryFn = (int x) -> void;

enum MyE {
    MyE_A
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
void TakesInt16Ref(int16& x) {}
void TakesFloatRef(float& x) {}
void TakesDoubleRef(double& x) {}
void TakesInt64Ref(int64& x) {}
void TakesDerivedRef(MDerived& x) {}
void TakesBaseRef(MBase& x) {}

void typed_cb(int x) {}

public void main() {
    char c;
    int8 b;
    int16 h;
    int i;
    intptr p;
    MyE e;
    Function fn;
    MBase base;
    UnaryFn fp = typed_cb;

    // Width mismatches (a reference is a single cell):
    TakesIntRef(c);        // char   -> int&
    TakesIntRef(b);        // int8   -> int&
    TakesIntRef(h);        // int16  -> int&
    TakesAnyRef(c);        // char   -> any&
    TakesCharRef(i);       // int    -> char&
    TakesInt16Ref(i);      // int    -> int16&
    TakesFloatRef(i);      // int    -> float&   (numeric)
    TakesDoubleRef(i);     // int    -> double&  (numeric, 8 bytes)
    TakesInt64Ref(p);      // intptr -> int64&   (8-byte access on 4-byte slot)
    TakesAnyRef(fp);       // typed function -> any& (FuncToLegacy)

    // Cross-type bindings outside the allow-list:
    TakesIntRef(e);        // enum          -> int&      (tag coercion)
    TakesIntRef(fn);       // function      -> int&
    TakesDerivedRef(base); // MBase         -> MDerived& (down-cast)
    TakesBaseRef(i);       // int           -> MBase&    (raw int through handle ref)
}
