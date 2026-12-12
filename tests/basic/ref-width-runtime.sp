#include <shell>

// Runtime companion to compile-only/ok-view-as-ref-width.sp. That test pins the
// compiler's output; this one actually runs the same kinds of accesses, so the
// hardened method verifier must accept every legal LOAD_I_*/STOR_I_* and
// LOAD_ELEM_*/STOR_ELEM_* width/kind shape it exercises, on both the JIT and
// the interpreter. The specific opcodes covered are noted beside each helper.

void bump(int& r)        { r += 1; }                    // LOAD_I_I32 / STOR_I_I32
void as_float(int& r)    { printfloat(view_as<float>(r)); }   // LOAD_I_F32 on Ref(Int32)
void store_float(int& r) { view_as<float>(r) = 1.0; }         // STOR_I_F32 on Ref(Int32)

void show_i64(int64& r)  { printnum64(r); }             // LOAD_I_I64 on Ref(Int64)
void bump_i64(int64& r)  { r += 1; }                    // LOAD_I_I64 / STOR_I_I64

void store_byte(int8& r) { r = 65; }                    // STOR_I_I8 on Ref(Int8)
void show_byte(int8& r)  { printnum(r); }               // LOAD_I_I8 on Ref(Int8)
void store_char(char& c) { c = 'B'; }                   // STOR_I_I8 on Ref(Char8)
void show_char(char& c)  { printnum(c); }               // LOAD_I_U8 on Ref(Char8)

public main() {
  int i = 5;
  bump(i);
  printnum(i);                          // 6

  i = 0x3f800000;                       // bit pattern of float 1.0
  as_float(i);                          // 1.000000

  i = 0;
  store_float(i);
  printnum(i);                          // 1065353216 (0x3f800000)

  int64 w = 4294967303;                 // 0x1_0000_0007
  show_i64(w);                          // 4294967303
  bump_i64(w);
  show_i64(w);                          // 4294967304

  int8 b = 0;
  store_byte(b);
  show_byte(b);                         // 65

  char c = 'A';
  store_char(c);
  show_char(c);                         // 66

  // Element load/store widths.
  float[] f = new float[2];
  f[0] = 1.5;                           // STOR_ELEM_F32 on element Float32
  f[1] = 2.5;
  printfloat(f[0] + f[1]);              // LOAD_ELEM_F32, 4.000000

  bool[] bl = new bool[2];
  bl[0] = true;                         // STOR_ELEM_I32 on element Bool
  bl[1] = false;
  printnum(bl[0]);                      // LOAD_ELEM_I32, 1
  printnum(bl[1]);                      // 0
}
