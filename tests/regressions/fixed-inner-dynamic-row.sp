// returnCode: 1
#include <shell>

void alias_store(int[][] arr)
{
  int[] r = new int[4];
  arr[0] = r;
}

public main()
{
  int g[2][4];
  alias_store(g);
}
