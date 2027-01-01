// returnCode: 0
#include <shell>

typedef Int64Callback = function void (int64 val);
native void call_with_int64(Int64Callback callback, int64 val);

void callback_int64(int64 val) {
  printnum64(val);
}

public void main() {
  int64 big_val = 0x1122334455667788;
  call_with_int64(callback_int64, big_val);
}
