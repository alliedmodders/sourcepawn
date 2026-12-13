#include <shell>

char g_str[20] = "abcdefghijklmnop";

void Take(char[] s)
{
  printnum(s.size);
  printf("%s\n", s);
}

public main()
{
  int n = 4;
  Take(g_str[n]);

  n = 15;
  Take(g_str[n]);
}
