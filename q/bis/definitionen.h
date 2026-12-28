#ifndef __BSS_DEFINITIONEN_H__
#define __BSS_DEFINITIONEN_H__

#if !defined(_WIN32) && !defined(_XOPEN_SOURCE)
#define _XOPEN_SOURCE 700
#endif

#if !defined(_WIN32) && !defined(_DEFAULT_SOURCE)
#define _DEFAULT_SOURCE
#endif

#include <stdint.h>
#include <stdbool.h>
#include <assert.h>

// INFO: natürliche zahlen 0 bis "unendlich"
#define n8     uint8_t
#define n16    uint16_t
#define n32    uint32_t
#define n64    uint64_t

// INFO: ganze zahlen
#define g8     int8_t
#define g16    int16_t
#define g32    int32_t
#define g64    int64_t

// INFO: dezimalzahlen
#define d32    float
#define d64    double

// INFO: wahrheitswerte
#define w32    bool

#define Annahme(Ausdruck) assert(Ausdruck)

// Schneidet die Nachkommastellen ab. In C ist (g64)d undefiniert, wenn d nicht passt (auch NaN und unendlich);
// hier kommt dann -2^63 heraus, wie bei CVTTSD2SI im nativen Backend und im JIT
static inline g64
bis_dezimal_nach_ganz(d64 d)
{
    return d >= -9223372036854775808.0 && d < 9223372036854775808.0 ? (g64)d : INT64_MIN;
}

#endif

