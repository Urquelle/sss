#ifndef SSS_128_H
#define SSS_128_H
#include <stdint.h>
#include <string.h>

// Portable 128-Bit-Arithmetik für VM und native Laufzeit (ohne __int128 und compiler-rt).
typedef struct sss_u128 { uint64_t lo, hi; } sss_u128;

#define SSS_128_ADD 0
#define SSS_128_SUB 1
#define SSS_128_MUL 2
#define SSS_128_DIV 3
#define SSS_128_MOD 4
#define SSS_128_SCHIEBEN_LINKS 5
#define SSS_128_SCHIEBEN_RECHTS 6

// Ergebnis von sss_128_rechnen; die Werte entsprechen den Gründen von sss_rt_panik_grund
#define SSS_128_OK 0
#define SSS_128_ÜBERLAUF 1
#define SSS_128_DIVISION_NULL 2
#define SSS_128_MODULO_NULL 3

static inline sss_u128 sss_128_neu(uint64_t lo, uint64_t hi) { sss_u128 r; r.lo = lo; r.hi = hi; return r; }
static inline int sss_128_negativ(sss_u128 a) { return (int)(a.hi >> 63); }
static inline int sss_128_null(sss_u128 a) { return a.lo == 0 && a.hi == 0; }
static inline int sss_128_gleich(sss_u128 a, sss_u128 b) { return a.lo == b.lo && a.hi == b.hi; }

static inline sss_u128 sss_128_add(sss_u128 a, sss_u128 b)
{
    sss_u128 r = sss_128_neu(a.lo + b.lo, a.hi + b.hi);
    r.hi += r.lo < a.lo;
    return r;
}

static inline sss_u128 sss_128_sub(sss_u128 a, sss_u128 b)
{
    return sss_128_neu(a.lo - b.lo, a.hi - b.hi - (a.lo < b.lo));
}

static inline sss_u128 sss_128_neg(sss_u128 a) { return sss_128_sub(sss_128_neu(0, 0), a); }

// -1, 0 oder 1
static inline int sss_128_vergleich(sss_u128 a, sss_u128 b, int vorzeichen)
{
    if (vorzeichen && sss_128_negativ(a) != sss_128_negativ(b)) return sss_128_negativ(a) ? -1 : 1;
    if (a.hi != b.hi) return a.hi < b.hi ? -1 : 1;
    if (a.lo != b.lo) return a.lo < b.lo ? -1 : 1;
    return 0;
}

static inline sss_u128 sss_128_links(sss_u128 a, unsigned n)
{
    n &= 127;
    if (n == 0) return a;
    if (n >= 64) return sss_128_neu(0, a.lo << (n - 64));
    return sss_128_neu(a.lo << n, (a.hi << n) | (a.lo >> (64 - n)));
}

static inline sss_u128 sss_128_rechts(sss_u128 a, unsigned n, int vorzeichen)
{
    uint64_t fülle = vorzeichen && sss_128_negativ(a) ? ~0ULL : 0;
    n &= 127;
    if (n == 0) return a;
    if (n == 64) return sss_128_neu(a.hi, fülle);
    if (n > 64) return sss_128_neu((a.hi >> (n - 64)) | (fülle << (128 - n)), fülle);
    return sss_128_neu((a.lo >> n) | (a.hi << (64 - n)), (a.hi >> n) | (fülle << (64 - n)));
}

// Volles Produkt zweier 64-Bit-Werte
static inline sss_u128 sss_128_mul64(uint64_t a, uint64_t b)
{
    uint64_t a0 = a & 0xFFFFFFFFULL, a1 = a >> 32, b0 = b & 0xFFFFFFFFULL, b1 = b >> 32;
    uint64_t p00 = a0 * b0, p01 = a0 * b1, p10 = a1 * b0, p11 = a1 * b1;
    uint64_t mitte = (p00 >> 32) + (p01 & 0xFFFFFFFFULL) + (p10 & 0xFFFFFFFFULL);
    return sss_128_neu((p00 & 0xFFFFFFFFULL) | (mitte << 32), p11 + (p01 >> 32) + (p10 >> 32) + (mitte >> 32));
}

// Vorzeichenlose Multiplikation; *überlauf wird 1, wenn das Produkt nicht in 128 Bit passt
static inline sss_u128 sss_128_mul(sss_u128 a, sss_u128 b, int* überlauf)
{
    sss_u128 r = sss_128_mul64(a.lo, b.lo);
    sss_u128 k1 = sss_128_mul64(a.hi, b.lo);
    sss_u128 k2 = sss_128_mul64(a.lo, b.hi);
    uint64_t h1 = r.hi + k1.lo;
    uint64_t h2 = h1 + k2.lo;
    *überlauf = (a.hi != 0 && b.hi != 0) || k1.hi != 0 || k2.hi != 0 || h1 < r.hi || h2 < h1;
    r.hi = h2;
    return r;
}

// Vorzeichenlose Division mit Rest (b != 0)
static inline void sss_128_teilen(sss_u128 a, sss_u128 b, sss_u128* quotient, sss_u128* rest)
{
    sss_u128 q = sss_128_neu(0, 0), r = sss_128_neu(0, 0);
    for (int i = 127; i >= 0; --i)
    {
        int übertrag = sss_128_negativ(r);
        r = sss_128_links(r, 1);
        r.lo |= (i >= 64 ? a.hi >> (i - 64) : a.lo >> i) & 1;
        if (übertrag || sss_128_vergleich(r, b, 0) >= 0)
        {
            r = sss_128_sub(r, b);
            if (i >= 64) q.hi |= 1ULL << (i - 64);
            else q.lo |= 1ULL << i;
        }
    }
    *quotient = q;
    *rest = r;
}

// Rechenoperation mit Prüfung. Bei 'prüfen == 0' bricht das Ergebnis um.
static inline int sss_128_rechnen(int op, sss_u128* ziel, sss_u128 a, sss_u128 b, int vorzeichen, int prüfen)
{
    sss_u128 r = sss_128_neu(0, 0);
    int überlauf = 0;
    switch (op)
    {
        case SSS_128_ADD:
            r = sss_128_add(a, b);
            überlauf = vorzeichen
                ? sss_128_negativ(a) == sss_128_negativ(b) && sss_128_negativ(r) != sss_128_negativ(a)
                : sss_128_vergleich(r, a, 0) < 0;
            break;
        case SSS_128_SUB:
            r = sss_128_sub(a, b);
            überlauf = vorzeichen
                ? sss_128_negativ(a) != sss_128_negativ(b) && sss_128_negativ(r) != sss_128_negativ(a)
                : sss_128_vergleich(a, b, 0) < 0;
            break;
        case SSS_128_MUL:
        {
            if (!vorzeichen)
            {
                r = sss_128_mul(a, b, &überlauf);
                break;
            }
            int negativ = sss_128_negativ(a) != sss_128_negativ(b);
            r = sss_128_mul(sss_128_negativ(a) ? sss_128_neg(a) : a, sss_128_negativ(b) ? sss_128_neg(b) : b, &überlauf);
            // Betrag höchstens 2^127 (negativ) bzw. 2^127 - 1
            if (sss_128_negativ(r) && !(negativ && r.lo == 0 && r.hi == (1ULL << 63))) überlauf = 1;
            if (negativ) r = sss_128_neg(r);
        } break;
        case SSS_128_DIV:
        case SSS_128_MOD:
        {
            if (sss_128_null(b)) return op == SSS_128_DIV ? SSS_128_DIVISION_NULL : SSS_128_MODULO_NULL;
            int na = vorzeichen && sss_128_negativ(a);
            int nb = vorzeichen && sss_128_negativ(b);
            sss_u128 q, rest;
            sss_128_teilen(na ? sss_128_neg(a) : a, nb ? sss_128_neg(b) : b, &q, &rest);
            if (op == SSS_128_DIV)
            {
                überlauf = vorzeichen && na == nb && sss_128_negativ(q);
                r = na != nb ? sss_128_neg(q) : q;
            }
            else
            {
                r = na ? sss_128_neg(rest) : rest;
            }
        } break;
        case SSS_128_SCHIEBEN_LINKS: r = sss_128_links(a, (unsigned)b.lo); break;
        case SSS_128_SCHIEBEN_RECHTS: r = sss_128_rechts(a, (unsigned)b.lo, vorzeichen); break;
        default: break;
    }
    if (prüfen && überlauf) return SSS_128_ÜBERLAUF;
    *ziel = r;
    return SSS_128_OK;
}

static inline double sss_128_nach_double(sss_u128 a, int vorzeichen)
{
    int negativ = vorzeichen && sss_128_negativ(a);
    if (negativ) a = sss_128_neg(a);
    double r = (double)a.hi * 18446744073709551616.0 + (double)a.lo;
    return negativ ? -r : r;
}

// Rundet Richtung Null; außerhalb des Bereichs (und für NaN) ergibt sich der Grenzwert bzw. 0
static inline sss_u128 sss_128_von_double(double d, int vorzeichen)
{
    if (d != d) return sss_128_neu(0, 0);
    int negativ = d < 0;
    if (negativ) d = -d;
    if (negativ && !vorzeichen) return sss_128_neu(0, 0);
    double grenze = vorzeichen ? 170141183460469231731687303715884105728.0 : 340282366920938463463374607431768211456.0;
    if (d >= grenze)
    {
        if (!vorzeichen) return sss_128_neu(~0ULL, ~0ULL);
        return negativ ? sss_128_neu(0, 1ULL << 63) : sss_128_neu(~0ULL, ~0ULL >> 1);
    }
    uint64_t hi = (uint64_t)(d / 18446744073709551616.0);
    uint64_t lo = (uint64_t)(d - (double)hi * 18446744073709551616.0);
    sss_u128 r = sss_128_neu(lo, hi);
    return negativ ? sss_128_neg(r) : r;
}

// Dezimaldarstellung; 'puffer' braucht mindestens 41 Bytes
static inline void sss_128_text(char* puffer, sss_u128 a, int vorzeichen)
{
    char ziffern[40];
    int n = 0, m = 0;
    if (vorzeichen && sss_128_negativ(a))
    {
        a = sss_128_neg(a);
        puffer[m++] = '-';
    }
    do
    {
        sss_u128 q, rest;
        sss_128_teilen(a, sss_128_neu(10, 0), &q, &rest);
        ziffern[n++] = (char)('0' + rest.lo);
        a = q;
    } while (!sss_128_null(a));
    while (n > 0) puffer[m++] = ziffern[--n];
    puffer[m] = '\0';
}

#endif
