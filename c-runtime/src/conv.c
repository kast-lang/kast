#include <Kast/conv.h>
#include <ctype.h>

String Float32_to_String(Float32 x) {
    return Kast_asprintf("%g", x);
}

String Float64_to_String(Float64 x) {
    return Kast_asprintf("%g", x);
}

String Int32_to_String(Int32 x) {
    return Kast_asprintf("%d", x);
}

String Int64_to_String(Int64 x) {
    return Kast_asprintf("%ld", x);
}

String Byte_to_String(Byte x) {
    return Kast_asprintf("%hhu", x);
}

Int32 Int32_from_String(StringView s) {
    return Int64_from_String(s);
}

Int64 Int64_from_String(StringView s) {
    Int64 result = 0;
    size_t i = 0;
    bool neg = false;
    if (i == s.length) {
        exit_with_error("failed to parse int64: can not be empty");
    }
    if (s.buf[i] == '-') {
        neg = true;
        i++;
    }
    if (i == s.length) {
        exit_with_error("failed to parse int64: expected a digit after -");
    }
    if (!isdigit(s.buf[i])) {
        exit_with_error("failed to parse int64: must start with digit");
    }
    Int64 base = 10;
    if (i + 1 < s.length && s.buf[i] == '0' && s.buf[i + 1] == 'x') {
        base = 16;
        i += 2;
    }
    if (i + 1 < s.length && s.buf[i] == '0' && s.buf[i + 1] == 'o') {
        base = 8;
        i += 2;
    }
    if (i + 1 < s.length && s.buf[i] == '0' && s.buf[i + 1] == 'b') {
        base = 2;
        i += 2;
    }
    for (; i < s.length; i++) {
        char c = s.buf[i];
        Int64 digit;
        if ('0' <= c && c <= '9') {
            digit = c - '0';
        } else if ('a' <= c && c <= 'z') {
            digit = 10 + (c - 'a');
        } else if ('A' <= c && c <= 'Z') {
            digit = 10 + (c - 'A');
        } else {
            exit_with_error("expected %lld-base digit, got %c", base, c);
        }
        if (digit >= base) {
            exit_with_error("expected %lld-base digit, %c is too big", base, c);
        }
        result = result * base + digit;
    }
    if (neg) {
        result = -result;
    }
    return result;
}

Float64 Float64_from_String(StringView s) {
    char* cs = StringView_to_C_String(s);
    Float64 result = atof(cs);
    Kast_free(cs);
    return result;
}

Byte Byte_from_String(StringView s) {
    Byte result = 0;
    for (size_t i = 0; i < s.length; i++) {
        result = result * 10 + s.buf[i] - '0';
    }
    return result;
}

UInt64 Float64_to_bits(Float64 self) {
    UInt64 uint;
    memcpy(&uint, &self, sizeof(uint));
    return uint;
}
