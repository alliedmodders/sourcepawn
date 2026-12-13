#include <shell>

enum struct Sample {
  int x;
  int y;
}

void Take(Sample s) {
  printnum(s.y);
}

Sample g[4];

public main() {
  g[2].x = 42;
  g[2].y = 7;
  Take(g[2]);
  donothing_varargs(g[2]);

  Sample[] d = new Sample[4];
  d[1].x = 11;
  d[1].y = 13;
  Take(d[1]);
  donothing_varargs(d[1]);

  printnum(d[1].x);
  printnum(g[2].x);
}
