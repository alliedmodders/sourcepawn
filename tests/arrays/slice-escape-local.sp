// returnCode: 1
#include <shell>

void f(int[] x) {
  int[] y = x;
  printnum(y[0]);
}

public main() {
  int buf[10];
  f(buf);
}
