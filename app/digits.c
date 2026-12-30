/* The functions with which the bytestring library writes numbers, defined for RepoConductor and its test suite. The
 * linker takes them from here and leaves the library's own object file for them out of the program. Names and types are
 * those of the foreign imports in Data.ByteString.Internal.Type. test/DigitsTests.hs has the expected results. */
#include <stddef.h>
#include <string.h>

/* Writes the digits and returns the position behind them. A 64-bit number has at most 20. */
static char *plain(unsigned long long value, unsigned base, char *to)
{
    char digits[20];
    size_t start = sizeof digits;

    digits[--start] = "0123456789abcdef"[value % base];
    while (value >= base) {
        value /= base;
        digits[--start] = "0123456789abcdef"[value % base];
    }
    return (char *) memcpy(to, digits + start, sizeof digits - start) + (sizeof digits - start);
}

static char *with_sign(long long value, char *to)
{
    if (value >= 0)
        return plain((unsigned long long) value, 10, to);
    *to = '-';
    return plain(0 - (unsigned long long) value, 10, to + 1);  /* also right for the smallest number */
}

/* Fills the whole width, with zeros in front. */
static void padded(long long value, size_t width, char *to)
{
    while (width-- > 0) {
        to[width] = (char) ('0' + value % 10);
        value /= 10;
    }
}

char *_hs_bytestring_int_dec(int value, char *to) { return with_sign(value, to); }
char *_hs_bytestring_long_long_int_dec(long long value, char *to) { return with_sign(value, to); }
char *_hs_bytestring_uint_dec(unsigned value, char *to) { return plain(value, 10, to); }
char *_hs_bytestring_long_long_uint_dec(unsigned long long value, char *to) { return plain(value, 10, to); }
char *_hs_bytestring_uint_hex(unsigned value, char *to) { return plain(value, 16, to); }
char *_hs_bytestring_long_long_uint_hex(unsigned long long value, char *to) { return plain(value, 16, to); }
void _hs_bytestring_int_dec_padded9(int value, char *to) { padded(value, 9, to); }
void _hs_bytestring_long_long_int_dec_padded18(long long value, char *to) { padded(value, 18, to); }
