// Zuweisung vor dem Lesen (sss-fja): Eine lokale Variable darf ohne Wert dastehen, wenn null für ihren
// Typ kein gültiger Wert ist (`*T`, `*dyn`, Routinenwert, …), aber auf jedem Weg zugewiesen wird, bevor
// sie gelesen wird. Die Analyse läuft über den AST einer Routine, nachdem die Semantik ihn beschriftet hat.
//
// - Verfolgt wird je Schablonenfeld (auch verschachtelt); Elemente eines Felds `[n]T` zählen nur als Ganzes.
// - `&x` und Methodenaufrufe auf `x` vor der Zuweisung sind eine Warnung; danach gilt `x` als zugewiesen.
// - Schleifen: Was im Rumpf zugewiesen wird, gilt danach nicht; `raus` und Zweige vereinigen die Zustände.
// - Enthält die Routine Sprungmarken, ist keine Flussanalyse möglich: Dann braucht eine solche Variable
//   gleich einen Wert.

#define SEM_ZW_BITS 1024

typedef struct SEM_zw_zustand_t
{
    n8 bits[SEM_ZW_BITS];
    w32 tot; // unerreichbar: vereinigt sich mit allem, ohne es zu verändern
} SEM_zw_zustand_t;

typedef struct SEM_zw_variable_t
{
    SEM_symbol_t* symbol;
    SEM_datentyp_t* datentyp;
    BIS_text_t name;
    g32 basis;
    g32 anzahl;
} SEM_zw_variable_t;

typedef struct SEM_zw_schleife_t SEM_zw_schleife_t;
struct SEM_zw_schleife_t
{
    SEM_zw_zustand_t raus; // vereinigter Zustand an allen `raus`
    SEM_zw_schleife_t* außen;
};

typedef struct SEM_zw_t
{
    BIS_speicher_t* speicher;
    SEM_t* semantik;
    BIS_Feld(SEM_zw_variable_t*) variablen;
    g32 bits;
    w32 sprungmarken;
    SEM_zw_schleife_t* schleife;
} SEM_zw_t;

typedef struct SEM_zw_pfad_t
{
    SEM_zw_variable_t* variable;
    g32 von;
    g32 anzahl;
    SEM_datentyp_t* datentyp;
    w32 rest;        // der Ausdruck geht über den verfolgten Teil hinaus (Zeiger, Methode, …)
    char name[128];
} SEM_zw_pfad_t;

static void zw_ausdruck(SEM_zw_t* zw, SEM_zw_zustand_t* z, SYN_knoten_t* k);
static void zw_anweisung(SEM_zw_t* zw, SEM_zw_zustand_t* z, SYN_knoten_t* k);

// Anzahl der Teile eines Werts von `dt`, die ohne Zuweisung nicht gültig sind
static g32
zw_blätter(SEM_datentyp_t* dt)
{
    dt = sem_datentyp_voll(dt);
    if (!Datentyp_Gültig(dt) || sem_datentyp_nullbar(dt, true))
    {
        return 0;
    }
    if (dt->art == SPF_DATENTYP_ART_SCHABLONE && !dt->ist_umgebung)
    {
        g32 summe = 0;
        for (g32 i = 0; i < bis_feld_anzahl(dt->schablone.eigenschaften); ++i)
        {
            SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
            summe += e->standard != NULL ? 0 : zw_blätter(e->datentyp);
        }
        return summe;
    }
    return 1;
}

static void
zw_vereinigen(SEM_zw_zustand_t* a, const SEM_zw_zustand_t* b)
{
    if (b->tot)
    {
        return;
    }
    if (a->tot)
    {
        *a = *b;
        return;
    }
    for (g32 i = 0; i < SEM_ZW_BITS; ++i)
    {
        a->bits[i] &= b->bits[i];
    }
}

static void
zw_setzen(SEM_zw_zustand_t* z, g32 von, g32 anzahl)
{
    for (g32 i = von; i < von + anzahl && i < SEM_ZW_BITS; ++i)
    {
        z->bits[i] = 1;
    }
}

static w32
zw_alle_gesetzt(const SEM_zw_zustand_t* z, g32 von, g32 anzahl)
{
    for (g32 i = von; i < von + anzahl && i < SEM_ZW_BITS; ++i)
    {
        if (!z->bits[i])
        {
            return false;
        }
    }
    return true;
}

static SEM_zw_variable_t*
zw_variable_suchen(SEM_zw_t* zw, SEM_symbol_t* symbol)
{
    for (g32 i = 0; symbol != NULL && i < bis_feld_anzahl(zw->variablen); ++i)
    {
        SEM_zw_variable_t* v = *(SEM_zw_variable_t**)bis_feld_zgr_element(zw->variablen, i);
        if (v->symbol == symbol)
        {
            return v;
        }
    }
    return NULL;
}

// Ausdruck als Pfad `x`, `x/a/b` zu einer verfolgten Variable; false, wenn er woanders anfängt
static w32
zw_pfad(SEM_zw_t* zw, SYN_knoten_t* k, SEM_zw_pfad_t* p)
{
    if (k == NULL)
    {
        return false;
    }
    if (k->art == AST_KNOTEN_AUSDRUCK_KLAMMER)
    {
        return zw_pfad(zw, k->ausdruck->klammer.ausdruck, p);
    }
    if (k->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        SEM_zw_variable_t* v = zw_variable_suchen(zw, k->symbol);
        if (v == NULL)
        {
            return false;
        }
        p->variable = v;
        p->von = v->basis;
        p->anzahl = v->anzahl;
        p->datentyp = v->datentyp;
        p->rest = false;
        snprintf(p->name, sizeof(p->name), "%.*s", (int)v->name.größe, v->name.daten);
        return true;
    }
    if (k->art != AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
    {
        return false;
    }
    if (!zw_pfad(zw, k->ausdruck->eigenschaft.basis, p))
    {
        return false;
    }
    if (p->rest)
    {
        return true;
    }
    SEM_datentyp_t* dt = sem_datentyp_voll(p->datentyp);
    SYN_knoten_t* name_knoten = k->ausdruck->eigenschaft.eigenschaft;
    if (!Datentyp_Gültig(dt) ||
        (dt->art != SPF_DATENTYP_ART_SCHABLONE && dt->art != SPF_DATENTYP_ART_VEREINIGUNG) ||
        dt->ist_umgebung || name_knoten == NULL ||
        name_knoten->art != AST_KNOTEN_AUSDRUCK_BEZEICHNER)
    {
        p->rest = true;
        return true;
    }
    BIS_text_t name = name_knoten->ausdruck->bezeichner.wert;
    if (dt->art == SPF_DATENTYP_ART_VEREINIGUNG)
    {
        for (g32 i = 0; i < bis_feld_anzahl(dt->schablone.eigenschaften); ++i)
        {
            SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
            if (bis_text_ist_gleich(e->name, name))
            {
                // Jedes direkte Feld belegt die gesamte Vereinigung; tiefere Zugriffe zaehlen nicht als Vollzuweisung
                p->datentyp = NULL;
                return true;
            }
        }
        p->rest = true;
        return true;
    }
    g32 versatz = 0;
    for (g32 i = 0; i < bis_feld_anzahl(dt->schablone.eigenschaften); ++i)
    {
        SEM_datentyp_schablone_eigenschaft_t* e = bis_feld_zgr_element(dt->schablone.eigenschaften, i);
        g32 n = e->standard != NULL ? 0 : zw_blätter(e->datentyp);
        if (bis_text_ist_gleich(e->name, name))
        {
            p->von += versatz;
            p->anzahl = n;
            p->datentyp = e->datentyp;
            size_t l = strlen(p->name);
            snprintf(p->name + l, sizeof(p->name) - l, "/%.*s", (int)name.größe, name.daten);
            return true;
        }
        versatz += n;
    }
    p->rest = true; // eingebettetes Feld oder Methode
    return true;
}

static void
zw_text_melden(SEM_zw_t* zw, SPF_spanne_t spanne, const char* text, w32 fehler)
{
    char* kopie = zw->speicher->Anfordern(zw->speicher, (g64)strlen(text) + 1);
    memcpy(kopie, text, strlen(text) + 1);
    if (fehler)
    {
        spf_diagnostik_melden_fehler_generik(zw->speicher, zw->semantik->diagnostik, spanne, bis_text(kopie));
    }
    else
    {
        spf_diagnostik_melden_warnung(zw->speicher, zw->semantik->diagnostik, spanne, bis_text(kopie),
            SPF_FEHLER_KENNUNG_ADRESSE_VOR_WERT);
    }
}

// Der Pfad wird gelesen: Alle verfolgten Teile müssen einen Wert haben
static void
zw_lesen(SEM_zw_t* zw, SEM_zw_zustand_t* z, const SEM_zw_pfad_t* p, SPF_spanne_t spanne)
{
    if (z->tot || zw_alle_gesetzt(z, p->von, p->anzahl))
    {
        return;
    }
    char text[320];
    snprintf(text, sizeof(text),
        "»%s« hat hier noch keinen Wert, aber null ist für ihren Typ kein gültiger Wert. "
        "Weise sie auf jedem Weg vor dem Lesen zu oder gib ihr einen Anfangswert.", p->name);
    zw_text_melden(zw, spanne, text, true);
    zw_setzen(z, p->von, p->anzahl); // eine Meldung genügt
}

// `&x` oder ein Methodenaufruf: Ob die Routine schreibt, steht nicht in ihrer Signatur. Nur eine Warnung.
static void
zw_adresse(SEM_zw_t* zw, SEM_zw_zustand_t* z, const SEM_zw_pfad_t* p, SPF_spanne_t spanne)
{
    if (z->tot)
    {
        return;
    }
    if (!zw_alle_gesetzt(z, p->von, p->anzahl))
    {
        char text[320];
        snprintf(text, sizeof(text),
            "Die Adresse von »%s« wird genommen, bevor sie einen Wert hat. Null ist für ihren Typ kein gültiger "
            "Wert; »%s« gilt ab hier als zugewiesen.", p->name, p->name);
        zw_text_melden(zw, spanne, text, false);
        zw_setzen(z, p->von, p->anzahl);
    }
}

// Ziel einer Zuweisung `ziel = …`
static void
zw_ziel(SEM_zw_t* zw, SEM_zw_zustand_t* z, SYN_knoten_t* ziel, w32 nur_schreiben)
{
    if (ziel == NULL)
    {
        return;
    }
    if (ziel->art == AST_KNOTEN_AUSDRUCK_KLAMMER)
    {
        zw_ziel(zw, z, ziel->ausdruck->klammer.ausdruck, nur_schreiben);
        return;
    }
    if (ziel->art == AST_KNOTEN_AUSDRUCK_INDEX)
    {
        // Ein Element zu schreiben macht ein Feld nicht gültig, liest es aber auch nicht
        zw_ausdruck(zw, z, ziel->ausdruck->index.index);
        SEM_zw_pfad_t p = {0};
        if (!zw_pfad(zw, ziel->ausdruck->index.basis, &p))
        {
            zw_ausdruck(zw, z, ziel->ausdruck->index.basis);
        }
        return;
    }
    SEM_zw_pfad_t p = {0};
    if (zw_pfad(zw, ziel, &p))
    {
        if (nur_schreiben && !p.rest)
        {
            zw_setzen(z, p.von, p.anzahl);
        }
        else
        {
            zw_lesen(zw, z, &p, ziel->spanne);
        }
        return;
    }
    zw_ausdruck(zw, z, ziel);
}

// `p/x; f[i]; y = F().` Die Orte stehen vor dem Aufruf fest: Was sie lesen, muss vorher einen Wert haben, und
// kein Ziel hilft dem anderen. Geschrieben wird nach dem Aufruf.
static void
zw_mehrfach_bindung(SEM_zw_t* zw, SEM_zw_zustand_t* z, SYN_anweisung_t* a)
{
    SEM_zw_zustand_t vorher = *z;
    zw_ausdruck(zw, z, a->mehrfach_bindung.ausdruck);
    for (g32 i = 0; i < bis_feld_anzahl(a->mehrfach_bindung.ziele); ++i)
    {
        SYN_bindung_ziel_t* ziel = bis_feld_zgr_element(a->mehrfach_bindung.ziele, i);
        if (ziel->ist_platzhalter || ziel->ist_deklaration)
        {
            continue;
        }
        if (ziel->ort != NULL)
        {
            SEM_zw_zustand_t ort = vorher;
            zw_ziel(zw, &ort, ziel->ort, true);
            for (g32 b = 0; b < SEM_ZW_BITS; ++b)
            {
                z->bits[b] |= ort.bits[b];
            }
            continue;
        }
        SEM_zw_variable_t* v = zw_variable_suchen(zw, ziel->symbol);
        if (v != NULL)
        {
            zw_setzen(z, v->basis, v->anzahl);
        }
    }
}

static void
zw_arm(SEM_zw_t* zw, SEM_zw_zustand_t* z, SYN_knoten_t* k)
{
    if (k == NULL)
    {
        return;
    }
    if (k->kategorie == AST_KNOTEN_KATEGORIE_ANWEISUNG)
    {
        zw_anweisung(zw, z, k);
    }
    else
    {
        zw_ausdruck(zw, z, k);
    }
}

// Die Arme einer `weiche`: jeder beginnt beim Zustand nach dem Ausdruck, danach gilt ihre Vereinigung
static void
zw_weiche(SEM_zw_t* zw, SEM_zw_zustand_t* z, BIS_feld_t muster)
{
    g32 anzahl = bis_feld_anzahl(muster);
    if (anzahl == 0)
    {
        return;
    }
    SEM_zw_zustand_t* ende = zw->speicher->Anfordern(zw->speicher, sizeof(SEM_zw_zustand_t));
    SEM_zw_zustand_t* arm = zw->speicher->Anfordern(zw->speicher, sizeof(SEM_zw_zustand_t));
    memset(ende, 0, sizeof(*ende));
    ende->tot = true;
    for (g32 i = 0; i < anzahl; ++i)
    {
        SYN_muster_t* m = bis_feld_zgr_element(muster, i);
        *arm = *z;
        zw_ausdruck(zw, arm, m->wächter);
        zw_arm(zw, arm, m->anweisung);
        zw_vereinigen(ende, arm);
    }
    *z = *ende;
}

static void
zw_aufruf(SEM_zw_t* zw, SEM_zw_zustand_t* z, SYN_knoten_t* k)
{
    SYN_ausdruck_t* a = k->ausdruck;
    SYN_knoten_t* basis = a->aufruf.basis;
    if (basis != NULL && basis->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT && a->aufruf.ist_methoden_aufruf)
    {
        // `x/Methode()` nimmt `x` oft als Adresse
        SYN_knoten_t* empfänger = basis->ausdruck->eigenschaft.basis;
        SEM_zw_pfad_t p = {0};
        if (zw_pfad(zw, empfänger, &p))
        {
            zw_adresse(zw, z, &p, empfänger->spanne);
        }
        else
        {
            zw_ausdruck(zw, z, empfänger);
        }
    }
    else if (basis != NULL && !(basis->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER && basis->ist_aufruf_ziel))
    {
        zw_ausdruck(zw, z, basis);
    }
    for (g32 i = 0; i < bis_feld_anzahl(a->aufruf.argumente); ++i)
    {
        zw_ausdruck(zw, z, bis_feld_zgr_element(a->aufruf.argumente, i));
    }
}

static void
zw_ausdruck(SEM_zw_t* zw, SEM_zw_zustand_t* z, SYN_knoten_t* k)
{
    if (k == NULL || z->tot)
    {
        return;
    }
    SYN_ausdruck_t* a = k->ausdruck;
    switch (k->art)
    {
        case AST_KNOTEN_AUSDRUCK_BEZEICHNER:
        case AST_KNOTEN_AUSDRUCK_EIGENSCHAFT:
        {
            SEM_zw_pfad_t p = {0};
            if (zw_pfad(zw, k, &p))
            {
                zw_lesen(zw, z, &p, k->spanne);
            }
            else if (k->art == AST_KNOTEN_AUSDRUCK_EIGENSCHAFT)
            {
                zw_ausdruck(zw, z, a->eigenschaft.basis);
            }
        } break;
        case AST_KNOTEN_AUSDRUCK_KLAMMER: zw_ausdruck(zw, z, a->klammer.ausdruck); break;
        case AST_KNOTEN_AUSDRUCK_BINÄR:
            zw_ausdruck(zw, z, a->binär.links);
            zw_ausdruck(zw, z, a->binär.rechts);
            break;
        case AST_KNOTEN_AUSDRUCK_UNÄR:
        {
            SEM_zw_pfad_t p = {0};
            SYN_knoten_t* operand = a->unär.ausdruck;
            // `&x[i]` nimmt die Adresse in `x`: Indizes darunter werden gelesen, `x` selbst nur als Adresse
            while (a->unär.op == AST_AUSDRUCK_UNÄR_ADRESSE && operand != NULL && operand->art == AST_KNOTEN_AUSDRUCK_INDEX)
            {
                zw_ausdruck(zw, z, operand->ausdruck->index.index);
                operand = operand->ausdruck->index.basis;
            }
            if (a->unär.op == AST_AUSDRUCK_UNÄR_ADRESSE && zw_pfad(zw, operand, &p))
            {
                zw_adresse(zw, z, &p, k->spanne);
            }
            else
            {
                zw_ausdruck(zw, z, operand);
            }
        } break;
        case AST_KNOTEN_AUSDRUCK_INDEX:
            zw_ausdruck(zw, z, a->index.basis);
            zw_ausdruck(zw, z, a->index.index);
            break;
        case AST_KNOTEN_AUSDRUCK_AUFRUF: zw_aufruf(zw, z, k); break;
        case AST_KNOTEN_AUSDRUCK_VARIADISCH:
            for (g32 i = 0; i < bis_feld_anzahl(a->variadisch.elemente); ++i)
            {
                zw_ausdruck(zw, z, (SYN_knoten_t*)bis_feld_zgr_element(a->variadisch.elemente, i));
            }
            break;
        case AST_KNOTEN_AUSDRUCK_CODE:
            for (g32 i = 0; i < bis_feld_anzahl(a->code->lücken); ++i)
            {
                zw_ausdruck(zw, z, ((SYN_code_lücke_t*)bis_feld_zgr_element(a->code->lücken, i))->ausdruck);
            }
            break;
        case AST_KNOTEN_AUSDRUCK_KOMPOSITUM:
            for (g32 i = 0; i < bis_feld_anzahl(a->kompositum.eigenschaften); ++i)
            {
                SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(a->kompositum.eigenschaften, i);
                zw_ausdruck(zw, z, e->ausdruck);
            }
            break;
        case AST_KNOTEN_AUSDRUCK_ROUTINE: zw_ausdruck(zw, z, a->routine.einfang); break; // eigener Rumpf
        case AST_KNOTEN_AUSDRUCK_VARIANTE_KONSTRUKT: zw_ausdruck(zw, z, a->variante_konstrukt.kompositum); break;
        case AST_KNOTEN_AUSDRUCK_REIHE:
            zw_ausdruck(zw, z, a->reihe.min);
            zw_ausdruck(zw, z, a->reihe.max);
            break;
        case AST_KNOTEN_AUSDRUCK_ODER_ERGO: zw_ausdruck(zw, z, a->oder_ergo.ausdruck); break;
        case AST_KNOTEN_AUSDRUCK_WEICHE:
            zw_ausdruck(zw, z, a->weiche.ausdruck);
            zw_weiche(zw, z, a->weiche.muster);
            break;
        default:
            break; // Literale, Typen, `#!` (Erstellungszeit)
    }
}

static void
zw_deklaration(SEM_zw_t* zw, SEM_zw_zustand_t* z, SYN_knoten_t* dekl)
{
    SYN_deklaration_t* d = dekl->deklaration;
    if (dekl->art != AST_KNOTEN_DEKLARATION_VARIABLE)
    {
        return;
    }
    if (Ausdruck_Gültig(d->initialisierung))
    {
        zw_ausdruck(zw, z, d->initialisierung);
        return; // mit Wert (auch `undefiniert`)
    }
    g32 blätter = zw_blätter(dekl->datentyp);
    if (blätter == 0)
    {
        return;
    }
    for (g32 n = 0; n < bis_feld_anzahl(d->namen); ++n)
    {
        SYN_knoten_t* nk = bis_feld_zgr_element(d->namen, n);
        BIS_text_t name = nk->ausdruck->bezeichner.wert;
        if (zw->sprungmarken)
        {
            char text[256];
            snprintf(text, sizeof(text),
                "»%.*s« braucht einen Wert: Null ist für ihren Typ kein gültiger Wert, und diese Routine hat "
                "Sprungmarken, sodass nicht zu verfolgen ist, wann sie zugewiesen wird.",
                (int)name.größe, name.daten);
            zw_text_melden(zw, dekl->spanne, text, true);
            continue;
        }
        if (zw->bits + blätter > SEM_ZW_BITS)
        {
            zw_text_melden(zw, dekl->spanne,
                "Zu viele Variablen ohne Wert in einer Routine; gib ihnen einen Anfangswert.", true);
            continue;
        }
        SEM_zw_variable_t* v = zw->speicher->Anfordern(zw->speicher, sizeof(SEM_zw_variable_t));
        v->symbol = nk->symbol != NULL ? nk->symbol : dekl->symbol;
        v->datentyp = dekl->datentyp;
        v->name = name;
        v->basis = zw->bits;
        v->anzahl = blätter;
        zw->bits += blätter;
        bis_feld_zgr_hinzufügen(zw->speicher, &zw->variablen, &v);
        for (g32 i = v->basis; i < v->basis + blätter; ++i)
        {
            z->bits[i] = 0;
        }
    }
}

static void
zw_anweisung(SEM_zw_t* zw, SEM_zw_zustand_t* z, SYN_knoten_t* k)
{
    if (k == NULL)
    {
        return;
    }
    if (k->kategorie == AST_KNOTEN_KATEGORIE_AUSDRUCK)
    {
        zw_ausdruck(zw, z, k);
        return;
    }
    SYN_anweisung_t* a = k->anweisung;
    switch (k->art)
    {
        case AST_KNOTEN_ANWEISUNG_BLOCK:
            for (g32 i = 0; i < bis_feld_anzahl(a->block.anweisungen); ++i)
            {
                zw_anweisung(zw, z, (SYN_knoten_t*)bis_feld_zgr_element(a->block.anweisungen, i));
            }
            break;
        case AST_KNOTEN_ANWEISUNG_DEKLARATION: zw_deklaration(zw, z, a->deklaration.deklaration); break;
        case AST_KNOTEN_ANWEISUNG_AUSDRUCK: zw_ausdruck(zw, z, a->ausdruck.ausdruck); break;
        case AST_KNOTEN_ANWEISUNG_ZUWEISUNG:
        {
            zw_ausdruck(zw, z, a->zuweisung.rechts);
            w32 einfach = a->zuweisung.op != NULL && a->zuweisung.op->art == SPF_GLIED_ZUWEISUNG;
            zw_ziel(zw, z, a->zuweisung.links, einfach);
        } break;
        case AST_KNOTEN_ANWEISUNG_MEHRFACH_BINDUNG: zw_mehrfach_bindung(zw, z, a); break;
        case AST_KNOTEN_ANWEISUNG_WENN:
        {
            zw_ausdruck(zw, z, a->wenn.bedingung);
            SYN_knoten_t* b = a->wenn.bedingung;
            w32 immer = b != NULL && b->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER && b->symbol != NULL &&
                b->symbol == zw->semantik->typen.symbol_wahr; // `sonst` steht als `wenn wahr`
            w32 nie = b != NULL && b->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER && b->symbol != NULL &&
                b->symbol == zw->semantik->typen.symbol_unwahr;
            SEM_zw_zustand_t dann = *z;
            zw_arm(zw, &dann, a->wenn.rumpf);
            SEM_zw_zustand_t sonst = *z;
            zw_arm(zw, &sonst, a->wenn.alternative);
            if (immer)
            {
                sonst.tot = true;
            }
            if (nie)
            {
                dann.tot = true;
            }
            zw_vereinigen(&dann, &sonst);
            *z = dann;
        } break;
        case AST_KNOTEN_ANWEISUNG_BEDINGT:
        {
            BIS_feld_t zweig = !a->bedingt.entschieden || a->bedingt.wahr ? a->bedingt.dann : a->bedingt.sonst;
            for (g32 i = 0; !a->bedingt.varianten && i < bis_feld_anzahl(zweig); ++i)
            {
                zw_anweisung(zw, z, (SYN_knoten_t*)bis_feld_zgr_element(zweig, i));
            }
        } break;
        case AST_KNOTEN_ANWEISUNG_SOLANGE:
        case AST_KNOTEN_ANWEISUNG_FÜR:
        {
            w32 ist_solange = k->art == AST_KNOTEN_ANWEISUNG_SOLANGE;
            SYN_knoten_t* bedingung = ist_solange ? a->solange.bedingung : a->für.bedingung;
            SYN_knoten_t* rumpf = ist_solange ? a->solange.rumpf : a->für.rumpf;
            zw_ausdruck(zw, z, bedingung);
            w32 endlos = ist_solange && bedingung != NULL && bedingung->art == AST_KNOTEN_AUSDRUCK_BEZEICHNER &&
                bedingung->symbol != NULL && bedingung->symbol == zw->semantik->typen.symbol_wahr;

            SEM_zw_schleife_t schleife = { .außen = zw->schleife };
            schleife.raus.tot = true;
            zw->schleife = &schleife;
            SEM_zw_zustand_t körper = *z;
            zw_arm(zw, &körper, rumpf);
            zw->schleife = schleife.außen;

            // Der Rumpf läuft vielleicht nie: danach gilt, was vor der Schleife galt (und an jedem `raus`)
            if (endlos)
            {
                *z = schleife.raus;
            }
            else
            {
                zw_vereinigen(z, &schleife.raus);
            }
        } break;
        case AST_KNOTEN_ANWEISUNG_RAUS:
            if (zw->schleife != NULL)
            {
                zw_vereinigen(&zw->schleife->raus, z);
            }
            z->tot = true;
            break;
        case AST_KNOTEN_ANWEISUNG_WEITER:
        case AST_KNOTEN_ANWEISUNG_UNERREICHBAR:
            z->tot = true;
            break;
        case AST_KNOTEN_ANWEISUNG_RES:
        {
            zw_ausdruck(zw, z, a->res.ausdruck);
            for (g32 i = 0; i < bis_feld_anzahl(a->res.einträge); ++i)
            {
                SYN_ergo_eintrag_t* e = bis_feld_zgr_element(a->res.einträge, i);
                if (e != NULL && e->ausdruck != a->res.ausdruck)
                {
                    zw_ausdruck(zw, z, e->ausdruck);
                }
            }
            z->tot = true;
        } break;
        case AST_KNOTEN_ANWEISUNG_WEICHE:
            zw_ausdruck(zw, z, a->weiche.ausdruck);
            zw_weiche(zw, z, a->weiche.muster);
            break;
        case AST_KNOTEN_ANWEISUNG_FINAL:
        {
            // Läuft beim Verlassen: Was dort gelesen wird, muss schon hier einen Wert haben
            SEM_zw_zustand_t kopie = *z;
            zw_arm(zw, &kopie, a->final.anweisung);
        } break;
        case AST_KNOTEN_ANWEISUNG_ANNAHME: zw_ausdruck(zw, z, a->annahme.bedingung); break;
        case AST_KNOTEN_ANWEISUNG_AUSGABE: zw_ausdruck(zw, z, a->ausgabe.ausdruck); break;
        case AST_KNOTEN_ANWEISUNG_WERT: zw_ausdruck(zw, z, a->wert.ausdruck); break;
        case AST_KNOTEN_ANWEISUNG_MIT: zw_ausdruck(zw, z, a->mit.ziel); break;
        case AST_KNOTEN_ANWEISUNG_SCHIEBE_UMGEBUNG:
            zw_ausdruck(zw, z, a->schiebe_umgebung.ausdruck);
            zw_arm(zw, z, a->schiebe_umgebung.rumpf);
            break;
        case AST_KNOTEN_ANWEISUNG_MIT_RAHMEN:
            zw_ausdruck(zw, z, a->mit_rahmen.ausdruck);
            if (a->mit_rahmen.ist_option)
            {
                SEM_zw_zustand_t körper = *z;
                zw_arm(zw, &körper, a->mit_rahmen.rumpf);
                zw_vereinigen(z, &körper);
            }
            else
            {
                zw_arm(zw, z, a->mit_rahmen.rumpf);
            }
            break;
        default:
            break;
    }
}

// Prüft den Rumpf einer Routine; `sprungmarken`: Er enthält `<name>.` oder einen Sprung
static void
sem_zuweisung_prüfen(BIS_speicher_t* speicher, SEM_t* semantik, SYN_knoten_t* rumpf, w32 sprungmarken)
{
    if (rumpf == NULL || !Anweisung_Gültig(rumpf))
    {
        return;
    }
    SEM_zw_t zw = { .speicher = speicher, .semantik = semantik, .sprungmarken = sprungmarken };
    zw.variablen = bis_feld_zgr(speicher, sizeof(SEM_zw_variable_t*));
    SEM_zw_zustand_t* z = speicher->Anfordern(speicher, sizeof(SEM_zw_zustand_t));
    memset(z, 0, sizeof(*z));
    zw_anweisung(&zw, z, rumpf);
}
