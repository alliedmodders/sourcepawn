// returnCode: 1
#include <shell>

void steal_row(int[][] a, int rows[2][5])
{
  a[0] = rows[0];
}

public main()
{
  int g[3][4];
  int rows[2][5];
  steal_row(g, rows);
}
