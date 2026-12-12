// returnCode: 1
#include <shell>

int gCalls = 0;

// The function expression compiles to a private method at index 3, so its
// function id is 7. A closure cannot be named by a function id: the legacy API
// has no callee object to hold captured variables, so entering the method would
// read garbage as soon as it touched an upvar.
#define CLOSURE_FUNCID 7

public void main() {
    int[] arr = new int[4];
    let cb = function () {
        arr = new int[8];
        gCalls++;
    };
    cb();
    printnum(gCalls);
    printnum(arr[0]);  // The capture is a copy, so |arr| is untouched.
    // Warning 237: assembling a function id out of an integer is the point.
    printnum(execute(view_as<InvokeCallback>(CLOSURE_FUNCID), 1));
}
