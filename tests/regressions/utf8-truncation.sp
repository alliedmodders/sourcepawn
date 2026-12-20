#include <shell>

void check_continuation(char[] buffer, int length) {
    printnum(length);
    printnum(buffer[0]);
}

void check_ascii_then_continuation(char[] buffer, int length) {
    printnum(buffer[0]);
    printnum(buffer[1]);
}

void check_one_byte(char[] buffer, int length) {
    printnum(length);
    printnum(buffer[0]);
}

void check_valid_truncated(char[] buffer, int length) {
    printnum(buffer[0]);
    printnum(buffer[1]);
}

void check_valid_fit(char[] buffer, int length) {
    printnum(buffer[0]);
    printnum(buffer[1]);
    printnum(buffer[2]);
    printnum(buffer[3]);
}

public main() {
    // Truncating a malformed string made entirely of continuation bytes must
    // not scan before the destination buffer start.
    char continuation[] = "\x80\x80";
    call_with_string(check_continuation, continuation, 2,
                     SM_PARAM_STRING_UTF8 | SM_PARAM_STRING_COPY, 0);

    // A normal ASCII character before stray continuation bytes is preserved.
    char ascii_continuation[] = "A\x80\x80";
    call_with_string(check_ascii_then_continuation, ascii_continuation, 3,
                     SM_PARAM_STRING_UTF8 | SM_PARAM_STRING_COPY, 0);

    // A one-byte buffer truncates to an empty string.
    char one[] = "A";
    call_with_string(check_one_byte, one, 1,
                     SM_PARAM_STRING_UTF8 | SM_PARAM_STRING_COPY, 0);

    // Truncating a valid multi-byte character drops the partial character.
    char accent[] = "A\xC3\xA9";
    call_with_string(check_valid_truncated, accent, 3,
                     SM_PARAM_STRING_UTF8 | SM_PARAM_STRING_COPY, 0);

    // A string that fits is copied unchanged.
    call_with_string(check_valid_fit, accent, 4,
                     SM_PARAM_STRING_UTF8 | SM_PARAM_STRING_COPY, 0);
    return 0;
}
