// Rechnen mit Bündeln (k/bündel.md; Teil von spf/ir.c). Was hier herauskommt, ist richtig: Interpreter und Optimierer
// rufen spf_ir_bündel_rechnen, das native Backend muss dieselben Bits liefern.

#include <math.h>

w32
spf_ir_typ_ist_bündel(SPF_ir_typ_e typ)
{
    return typ >= SPF_IR_TYP_G8X16 && typ <= SPF_IR_TYP_D64X4;
}

w32
spf_ir_typ_ist_breites_bündel(SPF_ir_typ_e typ)
{
    return typ >= SPF_IR_TYP_G8X32 && typ <= SPF_IR_TYP_D64X4;
}

SPF_ir_typ_e
spf_ir_typ_hälfte(SPF_ir_typ_e typ)
{
    return spf_ir_typ_ist_breites_bündel(typ) ? (SPF_ir_typ_e)(typ - SPF_IR_TYP_G8X32 + SPF_IR_TYP_G8X16) : typ;
}

SPF_ir_typ_e
spf_ir_typ_bahn(SPF_ir_typ_e typ)
{
    // Die zehn Formen stehen in der Reihenfolge der Zahlentypen G8 bis D64
    return spf_ir_typ_ist_bündel(typ) ? (SPF_ir_typ_e)(SPF_IR_TYP_G8 + (spf_ir_typ_hälfte(typ) - SPF_IR_TYP_G8X16)) : typ;
}

SPF_ir_typ_e
spf_ir_typ_bündel_von(SPF_ir_typ_e bahn, g64 bytes)
{
    return bahn >= SPF_IR_TYP_G8 && bahn <= SPF_IR_TYP_D64
        ? (SPF_ir_typ_e)((bytes > 16 ? SPF_IR_TYP_G8X32 : SPF_IR_TYP_G8X16) + (bahn - SPF_IR_TYP_G8)) : bahn;
}

g32
spf_ir_typ_bahnen(SPF_ir_typ_e typ)
{
    return spf_ir_typ_ist_bündel(typ) ? (g32)(spf_ir_typ_byte_größe(typ) / spf_ir_typ_byte_größe(spf_ir_typ_bahn(typ))) : 1;
}

SPF_ir_typ_e
spf_ir_typ_maske(SPF_ir_typ_e typ)
{
    SPF_ir_typ_e bahn = SPF_IR_TYP_N64;
    switch (spf_ir_typ_byte_größe(spf_ir_typ_bahn(typ)))
    {
        case 1:  bahn = SPF_IR_TYP_N8; break;
        case 2:  bahn = SPF_IR_TYP_N16; break;
        case 4:  bahn = SPF_IR_TYP_N32; break;
        default: break;
    }
    return spf_ir_typ_bündel_von(bahn, spf_ir_typ_byte_größe(typ));
}

g64
spf_ir_bündel_bahn_ganz(const SPF_ir_bündel_t* b, SPF_ir_typ_e bahn, g32 i)
{
    n64 roh = 0;
    g64 größe = spf_ir_typ_byte_größe(bahn);
    memcpy(&roh, b->bytes + (g64)i * größe, (size_t)größe);
    return spf_ir_ganz_kürzen((g64)roh, bahn);
}

void
spf_ir_bündel_bahn_ganz_setzen(SPF_ir_bündel_t* b, SPF_ir_typ_e bahn, g32 i, g64 zahl)
{
    g64 größe = spf_ir_typ_byte_größe(bahn);
    memcpy(b->bytes + (g64)i * größe, &zahl, (size_t)größe);
}

d64
spf_ir_bündel_bahn_dezimal(const SPF_ir_bündel_t* b, SPF_ir_typ_e bahn, g32 i)
{
    if (bahn == SPF_IR_TYP_D32)
    {
        d32 x = 0;
        memcpy(&x, b->bytes + (g64)i * 4, 4);
        return (d64)x;
    }
    d64 x = 0;
    memcpy(&x, b->bytes + (g64)i * 8, 8);
    return x;
}

void
spf_ir_bündel_bahn_dezimal_setzen(SPF_ir_bündel_t* b, SPF_ir_typ_e bahn, g32 i, d64 zahl)
{
    if (bahn == SPF_IR_TYP_D32)
    {
        d32 x = (d32)zahl;
        memcpy(b->bytes + (g64)i * 4, &x, 4);
        return;
    }
    memcpy(b->bytes + (g64)i * 8, &zahl, 8);
}

n32
spf_ir_bündel_bits(const SPF_ir_bündel_t* maske, SPF_ir_typ_e typ)
{
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(typ);
    n32 bits = 0;
    for (g32 i = 0; i < spf_ir_typ_bahnen(typ); ++i)
    {
        // Wie `pmovmskb` und `movmskps`: das oberste Bit der Bahn
        n8 oben = maske->bytes[(g64)(i + 1) * spf_ir_typ_byte_größe(bahn) - 1];
        bits |= (n32)(oben >> 7) << i;
    }
    return bits;
}

n64
spf_ir_bündel_bits_auswerten(const SPF_ir_bündel_t* maske, SPF_ir_typ_e typ, g64 frage)
{
    n32 bits = spf_ir_bündel_bits(maske, typ);
    g32 bahnen = spf_ir_typ_bahnen(typ);
    n64 erg = 0;
    switch (frage)
    {
        case SPF_BÜNDEL_ANZAHL:
            for (g32 i = 0; i < bahnen; ++i)
            {
                erg += (bits >> i) & 1U;
            }
            return erg;
        case SPF_BÜNDEL_ERSTE:
            while (erg < (n64)bahnen && ((bits >> erg) & 1U) == 0)
            {
                ++erg;
            }
            return erg;
        default:
            return bits;
    }
}

// Kürzt auf den Zahlenbereich von `bahn`
static g64
ir_bündel_sättigen(g64 zahl, SPF_ir_typ_e bahn)
{
    g64 bits = spf_ir_typ_byte_größe(bahn) * 8;
    w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(bahn);
    g64 oben = (g64)(((n64)1 << (vorzeichenlos ? bits : bits - 1)) - 1);
    g64 unten = vorzeichenlos ? 0 : -oben - 1;
    return zahl < unten ? unten : zahl > oben ? oben : zahl;
}

static w32
ir_bündel_vergleichen(SPF_ir_op_e op, SPF_ir_typ_e bahn, const SPF_ir_bündel_t* a, const SPF_ir_bündel_t* b, g32 i)
{
    w32 kleiner = false;
    w32 gleich = false;
    w32 größer = false; // eigens, weil bei NaN keiner der drei Fälle gilt
    if (spf_ir_typ_ist_dezimal(bahn))
    {
        d64 x = spf_ir_bündel_bahn_dezimal(a, bahn, i);
        d64 y = spf_ir_bündel_bahn_dezimal(b, bahn, i);
        kleiner = x < y;
        gleich = x == y;
        größer = x > y;
    }
    else
    {
        g64 x = spf_ir_bündel_bahn_ganz(a, bahn, i);
        g64 y = spf_ir_bündel_bahn_ganz(b, bahn, i);
        kleiner = spf_ir_typ_ist_vorzeichenlos(bahn) ? (n64)x < (n64)y : x < y;
        gleich = x == y;
        größer = !kleiner && !gleich;
    }
    switch (op)
    {
        case SPF_IR_OP_GLEICH:         return gleich;
        case SPF_IR_OP_UNGLEICH:       return !gleich;
        case SPF_IR_OP_KLEINER:        return kleiner;
        case SPF_IR_OP_KLEINER_GLEICH: return kleiner || gleich;
        case SPF_IR_OP_GRÖSSER:        return größer;
        default:                       return größer || gleich;
    }
}

static d64
ir_bündel_mathe(g64 rechnung, d64 x)
{
    switch (rechnung)
    {
        case SPF_MATHE_WURZEL: return sqrt(x);
        case SPF_MATHE_BODEN:  return floor(x);
        case SPF_MATHE_DECKE:  return ceil(x);
        case SPF_MATHE_RUNDE:  return round(x);
        default:               return fabs(x);
    }
}

// Eine Bahn Ganzzahl; `überlauf` wird gesetzt, wenn eine geprüfte Rechnung nicht in die Bahn passt
static g64
ir_bündel_bahn_rechnen(SPF_ir_op_e op, SPF_ir_typ_e bahn, g64 x, g64 y, w32* überlauf)
{
    w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(bahn);
    g64 g = 0;
    n64 n = 0;
    w32 über = false;
    switch (op)
    {
        case SPF_IR_OP_ADD:
            über = vorzeichenlos ? __builtin_add_overflow((n64)x, (n64)y, &n) : __builtin_add_overflow(x, y, &g);
            break;
        case SPF_IR_OP_SUB:
            über = vorzeichenlos ? __builtin_sub_overflow((n64)x, (n64)y, &n) : __builtin_sub_overflow(x, y, &g);
            break;
        case SPF_IR_OP_MUL:
            über = vorzeichenlos ? __builtin_mul_overflow((n64)x, (n64)y, &n) : __builtin_mul_overflow(x, y, &g);
            break;
        case SPF_IR_OP_ADD_UMBRUCH: return spf_ir_ganz_kürzen((g64)((n64)x + (n64)y), bahn);
        case SPF_IR_OP_SUB_UMBRUCH: return spf_ir_ganz_kürzen((g64)((n64)x - (n64)y), bahn);
        default:                    return spf_ir_ganz_kürzen((g64)((n64)x * (n64)y), bahn);
    }
    g64 voll = vorzeichenlos ? (g64)n : g;
    g64 erg = spf_ir_ganz_kürzen(voll, bahn);
    *überlauf = *überlauf || über || erg != voll;
    return erg;
}

static d64
ir_bündel_dezimal_rechnen(SPF_ir_op_e op, SPF_ir_typ_e bahn, d64 x, d64 y)
{
    // In der Genauigkeit der Bahn: einmal runden, nicht erst als D64 und dann als D32
    d32 a = (d32)x;
    d32 b = (d32)y;
    w32 kurz = bahn == SPF_IR_TYP_D32;
    switch (op)
    {
        case SPF_IR_OP_ADD: return kurz ? (d64)(a + b) : x + y;
        case SPF_IR_OP_SUB: return kurz ? (d64)(a - b) : x - y;
        case SPF_IR_OP_MUL: return kurz ? (d64)(a * b) : x * y;
        default:            return kurz ? (d64)(a / b) : x / y;
    }
}

// SPF_IR_OP_BÜNDEL_RECHNEN
static void
ir_bündel_rechnung(
    SPF_bündel_rechnung_e rechnung,
    SPF_ir_typ_e typ,
    SPF_ir_typ_e quelle,
    const SPF_ir_bündel_t* a,
    const SPF_ir_bündel_t* b,
    SPF_ir_bündel_t* erg)
{
    SPF_ir_typ_e nach = spf_ir_typ_bahn(typ);
    SPF_ir_typ_e von = spf_ir_typ_bahn(quelle);
    g32 bahnen = spf_ir_typ_bahnen(typ);
    w32 dezimal = spf_ir_typ_ist_dezimal(von);
    if (rechnung == SPF_BÜNDEL_UMDEUTEN)
    {
        *erg = *a;
        return;
    }
    for (g32 i = 0; i < bahnen; ++i)
    {
        switch (rechnung)
        {
            case SPF_BÜNDEL_MIN:
            case SPF_BÜNDEL_MAX:
            {
                w32 erstes = ir_bündel_vergleichen(
                    rechnung == SPF_BÜNDEL_MIN ? SPF_IR_OP_KLEINER : SPF_IR_OP_GRÖSSER, von, a, b, i);
                g64 größe = spf_ir_typ_byte_größe(von);
                memcpy(erg->bytes + i * größe, (erstes ? a : b)->bytes + i * größe, (size_t)größe);
            } break;
            case SPF_BÜNDEL_BETRAG:
            {
                g64 x = spf_ir_bündel_bahn_ganz(a, von, i);
                spf_ir_bündel_bahn_ganz_setzen(erg, nach, i, x < 0 ? (g64)(0 - (n64)x) : x);
            } break;
            case SPF_BÜNDEL_ADDIERE_GESÄTTIGT:
                spf_ir_bündel_bahn_ganz_setzen(erg, nach, i, ir_bündel_sättigen(
                    spf_ir_bündel_bahn_ganz(a, von, i) + spf_ir_bündel_bahn_ganz(b, von, i), nach));
                break;
            case SPF_BÜNDEL_SUBTRAHIERE_GESÄTTIGT:
                spf_ir_bündel_bahn_ganz_setzen(erg, nach, i, ir_bündel_sättigen(
                    spf_ir_bündel_bahn_ganz(a, von, i) - spf_ir_bündel_bahn_ganz(b, von, i), nach));
                break;
            case SPF_BÜNDEL_MITTEL:
                spf_ir_bündel_bahn_ganz_setzen(erg, nach, i,
                    (spf_ir_bündel_bahn_ganz(a, von, i) + spf_ir_bündel_bahn_ganz(b, von, i) + 1) >> 1);
                break;
            case SPF_BÜNDEL_MAL_HOCH:
                spf_ir_bündel_bahn_ganz_setzen(erg, nach, i,
                    (spf_ir_bündel_bahn_ganz(a, von, i) * spf_ir_bündel_bahn_ganz(b, von, i)) >> 16);
                break;
            case SPF_BÜNDEL_MAL_PAARE:
                spf_ir_bündel_bahn_ganz_setzen(erg, nach, i,
                    spf_ir_bündel_bahn_ganz(a, von, 2 * i) * spf_ir_bündel_bahn_ganz(b, von, 2 * i) +
                    spf_ir_bündel_bahn_ganz(a, von, 2 * i + 1) * spf_ir_bündel_bahn_ganz(b, von, 2 * i + 1));
                break;
            case SPF_BÜNDEL_VERZAHNEN_UNTEN:
            case SPF_BÜNDEL_VERZAHNEN_OBEN:
            {
                g64 größe = spf_ir_typ_byte_größe(von);
                g32 quelle_bahn = i / 2 + (rechnung == SPF_BÜNDEL_VERZAHNEN_OBEN ? bahnen / 2 : 0);
                memcpy(erg->bytes + i * größe, (i % 2 == 0 ? a : b)->bytes + quelle_bahn * größe, (size_t)größe);
            } break;
            case SPF_BÜNDEL_TAFEL:
                erg->bytes[i] = b->bytes[i] > 15 ? 0 : a->bytes[b->bytes[i]];
                break;
            case SPF_BÜNDEL_VERENGEN:
            {
                const SPF_ir_bündel_t* aus = i < bahnen / 2 ? a : b;
                g32 k = i % (bahnen / 2);
                if (dezimal)
                {
                    spf_ir_bündel_bahn_dezimal_setzen(erg, nach, i, spf_ir_bündel_bahn_dezimal(aus, von, k));
                    break;
                }
                g64 x = spf_ir_bündel_bahn_ganz(aus, von, k);
                if (von == SPF_IR_TYP_N64 && x < 0)
                {
                    x = INT64_MAX; // größer als jede schmalere Zahl
                }
                spf_ir_bündel_bahn_ganz_setzen(erg, nach, i, ir_bündel_sättigen(x, nach));
            } break;
            case SPF_BÜNDEL_ERWEITERN_UNTEN:
            case SPF_BÜNDEL_ERWEITERN_OBEN:
            {
                g32 k = i + (rechnung == SPF_BÜNDEL_ERWEITERN_OBEN ? bahnen : 0);
                if (dezimal)
                {
                    spf_ir_bündel_bahn_dezimal_setzen(erg, nach, i, spf_ir_bündel_bahn_dezimal(a, von, k));
                    break;
                }
                spf_ir_bündel_bahn_ganz_setzen(erg, nach, i, spf_ir_bündel_bahn_ganz(a, von, k));
            } break;
            default:
                break;
        }
    }
}

w32
spf_ir_bündel_rechnen(
    SPF_ir_op_e op,
    SPF_ir_typ_e typ,
    SPF_ir_typ_e quelle,
    g64 zahl,
    const SPF_ir_bündel_t* a,
    const SPF_ir_bündel_t* b,
    const SPF_ir_bündel_t* c,
    SPF_ir_bündel_t* erg)
{
    SPF_ir_typ_e bahn = spf_ir_typ_bahn(typ);
    SPF_ir_typ_e von = spf_ir_typ_bahn(quelle);
    g32 bahnen = spf_ir_typ_bahnen(typ);
    w32 gescheitert = false;
    SPF_ir_bündel_t neu = { .teil = { 0, 0 } };
    switch (op)
    {
        case SPF_IR_OP_ADD:
        case SPF_IR_OP_SUB:
        case SPF_IR_OP_MUL:
        case SPF_IR_OP_DIV:
        case SPF_IR_OP_ADD_UMBRUCH:
        case SPF_IR_OP_SUB_UMBRUCH:
        case SPF_IR_OP_MUL_UMBRUCH:
            for (g32 i = 0; i < bahnen; ++i)
            {
                if (spf_ir_typ_ist_dezimal(bahn))
                {
                    d64 y = spf_ir_bündel_bahn_dezimal(b, bahn, i);
                    gescheitert = gescheitert || (op == SPF_IR_OP_DIV && y == 0.0);
                    spf_ir_bündel_bahn_dezimal_setzen(&neu, bahn, i,
                        ir_bündel_dezimal_rechnen(op, bahn, spf_ir_bündel_bahn_dezimal(a, bahn, i), y));
                    continue;
                }
                spf_ir_bündel_bahn_ganz_setzen(&neu, bahn, i, ir_bündel_bahn_rechnen(op, bahn,
                    spf_ir_bündel_bahn_ganz(a, bahn, i), spf_ir_bündel_bahn_ganz(b, bahn, i), &gescheitert));
            }
            break;

        case SPF_IR_OP_NEG:
            for (g32 i = 0; i < bahnen; ++i)
            {
                if (spf_ir_typ_ist_dezimal(bahn))
                {
                    spf_ir_bündel_bahn_dezimal_setzen(&neu, bahn, i, -spf_ir_bündel_bahn_dezimal(a, bahn, i));
                    continue;
                }
                spf_ir_bündel_bahn_ganz_setzen(&neu, bahn, i, (g64)(0 - (n64)spf_ir_bündel_bahn_ganz(a, bahn, i)));
            }
            break;

        case SPF_IR_OP_GLEICH:
        case SPF_IR_OP_UNGLEICH:
        case SPF_IR_OP_KLEINER:
        case SPF_IR_OP_KLEINER_GLEICH:
        case SPF_IR_OP_GRÖSSER:
        case SPF_IR_OP_GRÖSSER_GLEICH:
            for (g32 i = 0; i < bahnen; ++i)
            {
                spf_ir_bündel_bahn_ganz_setzen(&neu, bahn, i, ir_bündel_vergleichen(op, von, a, b, i) ? -1 : 0);
            }
            break;

        case SPF_IR_OP_BIT_NICHT:
            neu.teil[0] = ~a->teil[0];
            neu.teil[1] = ~a->teil[1];
            break;
        case SPF_IR_OP_BIT_UND:
            neu.teil[0] = a->teil[0] & b->teil[0];
            neu.teil[1] = a->teil[1] & b->teil[1];
            break;
        case SPF_IR_OP_BIT_ODER:
            neu.teil[0] = a->teil[0] | b->teil[0];
            neu.teil[1] = a->teil[1] | b->teil[1];
            break;
        case SPF_IR_OP_BIT_XOR:
            neu.teil[0] = a->teil[0] ^ b->teil[0];
            neu.teil[1] = a->teil[1] ^ b->teil[1];
            break;

        // Wie bei einzelnen Zahlen zählt die Weite modulo 64
        case SPF_IR_OP_SCHIEBEN_LINKS:
            for (g32 i = 0; i < bahnen; ++i)
            {
                spf_ir_bündel_bahn_ganz_setzen(&neu, bahn, i,
                    (g64)((n64)spf_ir_bündel_bahn_ganz(a, bahn, i) << ((n64)zahl & 63U)));
            }
            break;
        case SPF_IR_OP_SCHIEBEN_RECHTS:
            for (g32 i = 0; i < bahnen; ++i)
            {
                g64 x = spf_ir_bündel_bahn_ganz(a, bahn, i);
                spf_ir_bündel_bahn_ganz_setzen(&neu, bahn, i, spf_ir_typ_ist_vorzeichenlos(bahn)
                    ? (g64)((n64)x >> ((n64)zahl & 63U)) : x >> ((n64)zahl & 63U));
            }
            break;

        case SPF_IR_OP_WANDELN:
            // Nur G32X4 <-> D32X4; alles andere zerlegt der Senker in einzelne Bahnen
            for (g32 i = 0; i < bahnen; ++i)
            {
                if (spf_ir_typ_ist_dezimal(bahn))
                {
                    spf_ir_bündel_bahn_dezimal_setzen(&neu, bahn, i, (d64)spf_ir_bündel_bahn_ganz(a, von, i));
                }
                else
                {
                    spf_ir_bündel_bahn_ganz_setzen(
                        &neu, bahn, i, bis_dezimal_nach_ganz(spf_ir_bündel_bahn_dezimal(a, von, i)));
                }
            }
            break;

        case SPF_IR_OP_MATHE:
            for (g32 i = 0; i < bahnen; ++i)
            {
                spf_ir_bündel_bahn_dezimal_setzen(
                    &neu, bahn, i, ir_bündel_mathe(zahl, spf_ir_bündel_bahn_dezimal(a, bahn, i)));
            }
            break;

        case SPF_IR_OP_BÜNDEL_WÄHLEN:
            for (g32 i = 0; i < 2; ++i)
            {
                neu.teil[i] = (a->teil[i] & b->teil[i]) | (~a->teil[i] & c->teil[i]);
            }
            break;

        case SPF_IR_OP_BÜNDEL_ORDNEN:
            for (g32 i = 0; i < 16; ++i)
            {
                neu.bytes[i] = b->bytes[i] > 15 ? 0 : a->bytes[b->bytes[i]];
            }
            break;

        case SPF_IR_OP_BÜNDEL_RECHNEN:
            ir_bündel_rechnung((SPF_bündel_rechnung_e)zahl, typ, quelle, a, b, &neu);
            break;

        default:
            break;
    }
    *erg = neu;
    return !gescheitert;
}
