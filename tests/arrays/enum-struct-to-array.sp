// Tests the implicit slice created when an enum struct is passed
// as an array (the slice.es path).
#include <shell>

enum struct Info
{
  int a;
  float b;
}

void Show(any[] data)
{
  printnum(data.size);
  printnum(view_as<int>(data[0]));
  printnum(view_as<int>(data[1]));
}

public main()
{
  Info i;
  i.a = 42;
  i.b = view_as<float>(1.5);
  Show(i);
}
