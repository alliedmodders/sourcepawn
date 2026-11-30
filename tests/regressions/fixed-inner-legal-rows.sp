#include <shell>

void give_row(int[][] a, int rows[2][4])
{
  a[0] = rows[0];
  a[0][3] = 42;
}

void swap_rows(int[][] a)
{
  int[] t = a[0];
  a[0] = a[1];
  a[1] = t;
}

void swap3d(int[][][] a)
{
  int[][] t = a[0];
  a[0] = a[1];
  a[1] = t;
}

void fill_dynamic(int[][] a)
{
  a[0] = new int[7];
  int[] r = new int[9];
  a[1] = r;
  printnum(a[0][6] + a[1][8]);
}

public main()
{
  int g[3][4];
  int rows[2][4];
  rows[1][0] = 7;
  give_row(g, rows);
  printnum(g[0][3]);

  g[0][0] = 10;
  g[1][0] = 20;
  swap_rows(g);
  printnum(g[0][0]);
  printnum(g[1][0]);

  int g3[2][3][4];
  g3[0][0][0] = 5;
  g3[1][0][0] = 7;
  swap3d(g3);
  printnum(g3[0][0][0]);
  printnum(g3[1][0][0]);

  int[][] d = new int[2][];
  fill_dynamic(d);
  printnum(1);
}
