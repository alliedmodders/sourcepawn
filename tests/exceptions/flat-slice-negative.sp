// returnCode: 1
#include <shell>

char g_str[10] = "abcdefgh";

void Take(char[] s)
{
  printnum(s[0]);
}

public main()
{
  int n = -1;
  Take(g_str[n]);
}
