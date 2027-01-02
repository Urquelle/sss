// Zerlegt lokale Verbunde in einzelne Plätze (SROA). Teil von opt.c.
//
// Ein Platz (ALLOKA außerhalb von Schleifen), dessen Adresse die Routine nicht aus der Hand gibt, bekommt für jedes Feld, das sie
// einzeln liest oder schreibt, eine eigene ALLOKA; danach macht mem2reg daraus Werte in Registern. KOPIEREN und NULLEN
// zerfallen in dieselben Stücke. Damit beide Seiten einer Kopie dieselben Stücke haben, wandern die Grenzen über
// Kopien von Platz zu Platz, bis sich nichts mehr ändert.
//
// Was sich nicht trennen lässt, bleibt als »rohes« Stück im Speicher, etwa die Nutzdaten einer Variante, die je nach
// Fall verschiedene Typen haben.

enum
{
    ZL_MAX_BYTES = 256,     // größere Plätze brächten mehr Werte hervor, als es Register gibt
    ZL_MAX_STÜCKE = 32,
};

#define ZL_ROH SPF_IR_TYP_EINHEIT

// Die Bytes [von, bis) eines Platzes
typedef struct OPT_stück_t
{
    g32 von;
    g32 bis;
    SPF_ir_typ_e typ;   // ZL_ROH: kein einheitlicher Typ
    w32 gelesen;
    g32 alloka;         // der neue Platz
} OPT_stück_t;

typedef struct OPT_platz_t
{
    g32 größe;
    w32 raus;           // bleibt, wie er ist
    w32 kopiert;        // kommt in einem KOPIEREN vor
    w32 im_einstieg;
    g32 anzahl;
    OPT_stück_t stücke[ZL_MAX_STÜCKE]; // nach `von` sortiert, ohne Überschneidung
} OPT_platz_t;

typedef struct OPT_zerlegen_t
{
    BIS_speicher_t* speicher;
    BIS_speicher_t* arbeit;
    SPF_ir_routine_t* r;
    g32 wert_anz;
    OPT_platz_t* plätze;
    g32 platz_anz;
    g32* platz_von;     // [wert_anz] Platz, in den die Adresse zeigt, oder -1
    g64* versatz;       // [wert_anz] ihr Abstand vom Anfang
    w32 geändert;       // ein Stück kam dazu oder wurde größer
} OPT_zerlegen_t;

static OPT_platz_t*
zl_platz(const OPT_zerlegen_t* z, g32 wert)
{
    if (wert < 0 || wert >= z->wert_anz || z->platz_von[wert] < 0)
    {
        return NULL;
    }
    OPT_platz_t* p = &z->plätze[z->platz_von[wert]];
    return p->raus ? NULL : p;
}

static void
zl_raus(OPT_zerlegen_t* z, g32 wert)
{
    OPT_platz_t* p = zl_platz(z, wert);
    if (p != NULL)
    {
        p->raus = true;
        z->geändert = true;
    }
}

// Merkt ein Stück vor. Überschneidet es andere, die nicht genau gleich sind, werden alle zusammen zu einem rohen
static void
zl_stück_merken(OPT_zerlegen_t* z, OPT_platz_t* p, g32 von, g32 bis, SPF_ir_typ_e typ)
{
    if (p->raus || von >= bis)
    {
        return;
    }
    g32 erstes = 0;
    while (erstes < p->anzahl && p->stücke[erstes].bis <= von)
    {
        erstes += 1;
    }
    g32 hinter = erstes;
    while (hinter < p->anzahl && p->stücke[hinter].von < bis)
    {
        hinter += 1;
    }
    if (hinter == erstes + 1)
    {
        const OPT_stück_t* s = &p->stücke[erstes];
        w32 gleich = s->von == von && s->bis == bis && s->typ == typ;
        if (gleich || (s->typ == ZL_ROH && s->von <= von && s->bis >= bis))
        {
            return;
        }
    }
    if (hinter > erstes)
    {
        typ = ZL_ROH;
        von = p->stücke[erstes].von < von ? p->stücke[erstes].von : von;
        bis = p->stücke[hinter - 1].bis > bis ? p->stücke[hinter - 1].bis : bis;
    }
    else if (p->anzahl == ZL_MAX_STÜCKE)
    {
        p->raus = true;
        z->geändert = true;
        return;
    }
    memmove(&p->stücke[erstes + 1], &p->stücke[hinter], (size_t)(p->anzahl - hinter) * sizeof(OPT_stück_t));
    p->anzahl += 1 - (hinter - erstes);
    p->stücke[erstes] = (OPT_stück_t){ .von = von, .bis = bis, .typ = typ, .alloka = SPF_IR_WERT_UNGÜLTIG };
    z->geändert = true;
}

// Stücke, die [von, bis) nur zum Teil trifft, lassen sich dort nicht als ein Wert behandeln
static void
zl_angeschnittene_roh(OPT_zerlegen_t* z, OPT_platz_t* p, g32 von, g32 bis)
{
    for (g32 i = 0; i < p->anzahl; ++i)
    {
        OPT_stück_t* s = &p->stücke[i];
        if (s->typ != ZL_ROH && s->von < bis && s->bis > von && (s->von < von || s->bis > bis))
        {
            s->typ = ZL_ROH;
            z->geändert = true;
        }
    }
}

// Überträgt die Stücke von `aus` in [von, von + bytes) auf `nach` ab `ziel`
static void
zl_stücke_übertragen(OPT_zerlegen_t* z, const OPT_platz_t* aus, g32 von, OPT_platz_t* nach, g32 ziel, g32 bytes)
{
    for (g32 i = 0; i < aus->anzahl && !nach->raus; ++i)
    {
        const OPT_stück_t* s = &aus->stücke[i]; // `aus` kann auch `nach` sein
        g32 a = s->von > von ? s->von : von;
        g32 e = s->bis < von + bytes ? s->bis : von + bytes;
        if (a < e)
        {
            zl_stück_merken(z, nach, a - von + ziel, e - von + ziel, s->typ);
        }
    }
}

// Auch Bytes, die niemand einzeln anfasst, müssen beim Kopieren mit. Sie bleiben roh: Nach dem Einbetten eines weiteren
// Aufrufs kann sich noch zeigen, welche Felder dort liegen
static void
zl_lücken_füllen(OPT_zerlegen_t* z, OPT_platz_t* p, g32 von, g32 bis)
{
    g32 stelle = von;
    for (g32 i = 0; i < p->anzahl && stelle < bis && !p->raus; ++i)
    {
        g32 ab = p->stücke[i].von < bis ? p->stücke[i].von : bis;
        if (ab > stelle)
        {
            zl_stück_merken(z, p, stelle, ab, ZL_ROH); // steht danach an der Stelle i
            stelle = ab;
        }
        else if (p->stücke[i].bis > stelle)
        {
            stelle = p->stücke[i].bis;
        }
    }
    zl_stück_merken(z, p, stelle, bis, ZL_ROH);
}

// Liegt der Zugriff ganz im Platz? Sonst bleibt der Platz, wie er ist
static w32
zl_passt(OPT_zerlegen_t* z, g32 wert, g64 bytes)
{
    const OPT_platz_t* p = zl_platz(z, wert);
    if (p != NULL && (bytes < 0 || z->versatz[wert] < 0 || z->versatz[wert] + bytes > p->größe))
    {
        zl_raus(z, wert);
        return false;
    }
    return p != NULL;
}

// Findet alle Werte, die mit festem Abstand in einen Platz zeigen
static void
zl_adressen_finden(OPT_zerlegen_t* z, const SPF_ir_anweisung_t** herkunft)
{
    w32 neu = true;
    while (neu) // Blöcke stehen nicht immer hinter ihren Dominatoren
    {
        neu = false;
        for (n64 bi = 0; bi < bis_sf_anzahl(&z->r->blöcke); ++bi)
        {
            const SPF_ir_block_t* b = bis_sf_element(&z->r->blöcke, bi);
            for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
            {
                const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
                if ((a->op != SPF_IR_OP_ADRESSE_VERSATZ && a->op != SPF_IR_OP_ADRESSE_INDEX && a->op != SPF_IR_OP_KOPIE) ||
                    a->ziel < 0 || a->op1 < 0 || z->platz_von[a->op1] < 0 || z->platz_von[a->ziel] >= 0)
                {
                    continue;
                }
                g64 abstand = a->op == SPF_IR_OP_ADRESSE_VERSATZ ? a->ganz_wert : 0;
                if (a->op == SPF_IR_OP_ADRESSE_INDEX)
                {
                    const SPF_ir_anweisung_t* index = a->op2 >= 0 ? herkunft[a->op2] : NULL;
                    if (index == NULL || index->op != SPF_IR_OP_KONST_GANZ ||
                        __builtin_mul_overflow(index->ganz_wert, a->ganz_wert, &abstand))
                    {
                        z->plätze[z->platz_von[a->op1]].raus = true;
                        continue;
                    }
                }
                if (__builtin_add_overflow(z->versatz[a->op1], abstand, &z->versatz[a->ziel]))
                {
                    z->plätze[z->platz_von[a->op1]].raus = true;
                    continue;
                }
                z->platz_von[a->ziel] = z->platz_von[a->op1];
                neu = true;
            }
        }
    }
}

// Merkt die Zugriffe einer Anweisung vor; jede andere Verwendung der Adresse gibt sie aus der Hand
static void
zl_anweisung_ansehen(OPT_zerlegen_t* z, const SPF_ir_anweisung_t* a)
{
    SPF_ir_routine_t* r = z->r;
    switch (a->op)
    {
        case SPF_IR_OP_ADRESSE_VERSATZ:
        case SPF_IR_OP_KOPIE:
            return;
        case SPF_IR_OP_ADRESSE_INDEX:
            zl_raus(z, a->op2);
            return;
        case SPF_IR_OP_LADEN:
        case SPF_IR_OP_SPEICHERN:
        {
            g32 bytes = (g32)spf_ir_typ_byte_größe(a->typ);
            w32 typ_passt = a->op == SPF_IR_OP_LADEN ||
                (a->op2 >= 0 && a->op2 < z->wert_anz && bis_sf_wert(&r->wert_typen, (n64)a->op2) == a->typ);
            zl_raus(z, a->op2);
            if (bytes == 0 || !typ_passt)
            {
                zl_raus(z, a->op1);
            }
            if (zl_passt(z, a->op1, bytes))
            {
                g32 von = (g32)z->versatz[a->op1];
                zl_stück_merken(z, zl_platz(z, a->op1), von, von + bytes, a->typ);
            }
            return;
        }
        case SPF_IR_OP_NULLEN:
            zl_passt(z, a->op1, a->ganz_wert);
            return;
        case SPF_IR_OP_KOPIEREN:
        {
            w32 ziel = zl_passt(z, a->op1, a->ganz_wert);
            w32 quelle = zl_passt(z, a->op2, a->ganz_wert);
            g64 abstand = ziel && quelle ? z->versatz[a->op1] - z->versatz[a->op2] : 0;
            if (ziel && quelle && z->platz_von[a->op1] == z->platz_von[a->op2] &&
                abstand < a->ganz_wert && -abstand < a->ganz_wert)
            {
                // Beide Seiten überschneiden sich
                zl_raus(z, a->op1);
                return;
            }
            if (ziel)   zl_platz(z, a->op1)->kopiert = true;
            if (quelle) zl_platz(z, a->op2)->kopiert = true;
            return;
        }
        default:
            break;
    }
    zl_raus(z, a->op1);
    zl_raus(z, a->op2);
    for (g32 k = 0; k < a->arg_anzahl && a->arg_start >= 0; ++k)
    {
        zl_raus(z, bis_sf_wert(&r->aufruf_argumente, (n64)(a->arg_start + k)));
    }
    for (g32 k = 0; a->op == SPF_IR_OP_VERZWEIGUNG && k < a->sonst_arg_anzahl && a->sonst_arg_start >= 0; ++k)
    {
        zl_raus(z, bis_sf_wert(&r->aufruf_argumente, (n64)(a->sonst_arg_start + k)));
    }
}

// Gleicht die Stücke über alle Kopien ab
static void
zl_stücke_abgleichen(OPT_zerlegen_t* z, const OPT_anweisungen_t* kopien)
{
    w32 lücken = false;
    do
    {
        z->geändert = false;
        for (n64 i = 0; i < bis_sf_anzahl(kopien); ++i)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(kopien, i);
            g32 bytes = (g32)a->ganz_wert;
            OPT_platz_t* ziel = zl_platz(z, a->op1);
            OPT_platz_t* quelle = a->op == SPF_IR_OP_KOPIEREN ? zl_platz(z, a->op2) : NULL;
            g32 ab_ziel = ziel != NULL ? (g32)z->versatz[a->op1] : 0;
            g32 ab_quelle = quelle != NULL ? (g32)z->versatz[a->op2] : 0;
            if (ziel != NULL)
            {
                zl_angeschnittene_roh(z, ziel, ab_ziel, ab_ziel + bytes);
                if (lücken && a->op == SPF_IR_OP_KOPIEREN) zl_lücken_füllen(z, ziel, ab_ziel, ab_ziel + bytes);
            }
            if (quelle != NULL)
            {
                zl_angeschnittene_roh(z, quelle, ab_quelle, ab_quelle + bytes);
                if (lücken) zl_lücken_füllen(z, quelle, ab_quelle, ab_quelle + bytes);
            }
            if (ziel != NULL && quelle != NULL)
            {
                zl_stücke_übertragen(z, ziel, ab_ziel, quelle, ab_quelle, bytes);
                zl_stücke_übertragen(z, quelle, ab_quelle, ziel, ab_ziel, bytes);
            }
        }
        // Lücken erst füllen, wenn alle Felder bekannt sind: Sonst belegten sie deren Platz mit dem falschen Typ
        if (!z->geändert && !lücken)
        {
            lücken = true;
            z->geändert = true;
        }
    } while (z->geändert);
}

// Welche Stücke liest jemand, auch über Kopien? Der Rest fällt weg
static void
zl_gelesene_finden(OPT_zerlegen_t* z, const OPT_anweisungen_t* kopien)
{
    w32 neu = true;
    while (neu)
    {
        neu = false;
        for (n64 i = bis_sf_anzahl(kopien); i-- > 0;)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(kopien, i);
            OPT_platz_t* quelle = a->op == SPF_IR_OP_KOPIEREN ? zl_platz(z, a->op2) : NULL;
            if (quelle == NULL)
            {
                continue;
            }
            const OPT_platz_t* ziel = zl_platz(z, a->op1);
            g32 ab_quelle = (g32)z->versatz[a->op2];
            g32 ab_ziel = ziel != NULL ? (g32)z->versatz[a->op1] : 0;
            for (g32 k = 0; k < quelle->anzahl; ++k)
            {
                OPT_stück_t* s = &quelle->stücke[k];
                g32 von = s->von > ab_quelle ? s->von - ab_quelle : 0;
                g32 bis = s->bis - ab_quelle < (g32)a->ganz_wert ? s->bis - ab_quelle : (g32)a->ganz_wert;
                w32 gelesen = von < bis && ziel == NULL;
                for (g32 m = 0; von < bis && ziel != NULL && m < ziel->anzahl; ++m)
                {
                    const OPT_stück_t* d = &ziel->stücke[m];
                    gelesen = gelesen || (d->gelesen && d->von < bis + ab_ziel && d->bis > von + ab_ziel);
                }
                if (gelesen && !s->gelesen)
                {
                    s->gelesen = true;
                    neu = true;
                }
            }
        }
    }
}

// Plätze aus lauter rohen Stücken zu zerlegen gewänne nichts, es sei denn, niemand liest sie. true: Einer bleibt nun
// ganz, damit werden auch alle Bytes gelesen, die jemand dorthin kopiert
static w32
zl_rohe_verwerfen(OPT_zerlegen_t* z)
{
    w32 verworfen = false;
    for (g32 i = 0; i < z->platz_anz; ++i)
    {
        OPT_platz_t* p = &z->plätze[i];
        w32 roh = true;
        w32 gelesen = false;
        for (g32 k = 0; k < p->anzahl; ++k)
        {
            roh = roh && p->stücke[k].typ == ZL_ROH;
            gelesen = gelesen || p->stücke[k].gelesen;
        }
        if (!p->raus && roh && gelesen)
        {
            p->raus = true;
            verworfen = true;
        }
    }
    return verworfen;
}

static OPT_stück_t*
zl_stück_an(OPT_platz_t* p, g32 stelle)
{
    for (g32 i = 0; i < p->anzahl; ++i)
    {
        if (p->stücke[i].von <= stelle && p->stücke[i].bis > stelle)
        {
            return &p->stücke[i];
        }
    }
    return NULL;
}

// Adresse von `basis` + `abstand`; gehört zur selben Stelle im Quelltext wie `vorbild`
static g32
zl_adresse(OPT_zerlegen_t* z, OPT_anweisungen_t* neu, const SPF_ir_anweisung_t* vorbild, g32 basis, g64 abstand)
{
    if (abstand == 0)
    {
        return basis;
    }
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_ADRESSE_VERSATZ,
        .typ = SPF_IR_TYP_ZEIGER,
        .ziel = spf_ir_wert_neu(z->speicher, z->r, SPF_IR_TYP_ZEIGER),
        .op1 = basis,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = abstand,
        .rufstelle = vorbild->rufstelle,
        .ort = vorbild->ort,
    };
    bis_sf_hinzufügen(z->arbeit, neu, a);
    return a.ziel;
}

// KOPIEREN und NULLEN Stück für Stück
static void
zl_kopie_zerlegen(OPT_zerlegen_t* z, OPT_anweisungen_t* neu, const SPF_ir_anweisung_t* a)
{
    OPT_platz_t* ziel = zl_platz(z, a->op1);
    OPT_platz_t* quelle = a->op == SPF_IR_OP_KOPIEREN ? zl_platz(z, a->op2) : NULL;
    OPT_platz_t* führt = ziel != NULL ? ziel : quelle;
    g32 ab_ziel = ziel != NULL ? (g32)z->versatz[a->op1] : 0;
    g32 ab_quelle = quelle != NULL ? (g32)z->versatz[a->op2] : 0;
    g32 ab_führt = ziel != NULL ? ab_ziel : ab_quelle;
    for (g32 i = 0; i < führt->anzahl; ++i)
    {
        const OPT_stück_t* s = &führt->stücke[i];
        g32 stelle = (s->von > ab_führt ? s->von : ab_führt) - ab_führt;
        g32 ende = (s->bis < ab_führt + (g32)a->ganz_wert ? s->bis : ab_führt + (g32)a->ganz_wert) - ab_führt;
        if (!s->gelesen)
        {
            continue;
        }
        while (stelle < ende)
        {
            // Ein rohes Stück kann auf der anderen Seite aus mehreren bestehen
            g32 bis = ende;
            g32 von_adresse = SPF_IR_WERT_UNGÜLTIG;
            if (quelle != NULL)
            {
                const OPT_stück_t* q = zl_stück_an(quelle, stelle + ab_quelle);
                bis = q->bis - ab_quelle < bis ? q->bis - ab_quelle : bis;
                von_adresse = zl_adresse(z, neu, a, q->alloka, stelle + ab_quelle - q->von);
            }
            else if (a->op == SPF_IR_OP_KOPIEREN)
            {
                von_adresse = zl_adresse(z, neu, a, a->op2, stelle);
            }
            g32 nach_adresse = ziel != NULL
                ? zl_adresse(z, neu, a, s->alloka, stelle + ab_ziel - s->von)
                : zl_adresse(z, neu, a, a->op1, stelle);

            SPF_ir_anweisung_t n = *a;
            n.op1 = nach_adresse;
            n.op2 = von_adresse;
            n.ganz_wert = bis - stelle;
            if (a->op == SPF_IR_OP_KOPIEREN && s->typ != ZL_ROH)
            {
                SPF_ir_anweisung_t laden = *a;
                laden.op = SPF_IR_OP_LADEN;
                laden.typ = s->typ;
                laden.ziel = spf_ir_wert_neu(z->speicher, z->r, s->typ);
                laden.op1 = von_adresse;
                laden.op2 = SPF_IR_WERT_UNGÜLTIG;
                laden.ganz_wert = 0;
                bis_sf_hinzufügen(z->arbeit, neu, laden);
                n.op = SPF_IR_OP_SPEICHERN;
                n.typ = s->typ;
                n.op2 = laden.ziel;
                n.ganz_wert = 0;
            }
            bis_sf_hinzufügen(z->arbeit, neu, n);
            stelle = bis;
        }
    }
}

static void
zl_umschreiben(OPT_zerlegen_t* z)
{
    OPT_anweisungen_t vorn = {0}; // die neuen Plätze stehen alle im Einstieg, sonst sieht mem2reg sie nicht
    for (n64 bi = 0; bi < bis_sf_anzahl(&z->r->blöcke); ++bi)
    {
        SPF_ir_block_t* b = bis_sf_element(&z->r->blöcke, bi);
        w32 betroffen = false;
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen) && !betroffen; ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            betroffen = zl_platz(z, a->ziel) != NULL || zl_platz(z, a->op1) != NULL || zl_platz(z, a->op2) != NULL;
        }
        if (!betroffen)
        {
            continue;
        }
        OPT_anweisungen_t neu = {0};
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            SPF_ir_anweisung_t a = bis_sf_wert(&b->anweisungen, ai);
            OPT_platz_t* eigen = zl_platz(z, a.ziel);
            if (a.op == SPF_IR_OP_ALLOKA && eigen != NULL)
            {
                for (g32 i = 0; i < eigen->anzahl; ++i)
                {
                    OPT_stück_t* s = &eigen->stücke[i];
                    if (s->gelesen)
                    {
                        SPF_ir_anweisung_t n = a;
                        n.ziel = s->alloka;
                        n.ganz_wert = s->bis - s->von;
                        bis_sf_hinzufügen(z->arbeit, &vorn, n);
                    }
                }
                continue;
            }
            if (eigen != NULL)
            {
                continue; // Adressen in den alten Platz
            }
            OPT_platz_t* p = zl_platz(z, a.op1);
            if (p != NULL && (a.op == SPF_IR_OP_LADEN || a.op == SPF_IR_OP_SPEICHERN))
            {
                const OPT_stück_t* s = zl_stück_an(p, (g32)z->versatz[a.op1]);
                if (!s->gelesen)
                {
                    continue;
                }
                a.op1 = zl_adresse(z, &neu, &a, s->alloka, z->versatz[a.op1] - s->von);
            }
            else if (p != NULL || zl_platz(z, a.op2) != NULL)
            {
                zl_kopie_zerlegen(z, &neu, &a); // mehr Arten von Zugriffen gibt es nicht
                continue;
            }
            bis_sf_hinzufügen(z->arbeit, &neu, a);
        }
        opt_anweisungen_übernehmen(z->speicher, b, &neu);
    }
    opt_einstieg_voranstellen(z->speicher, z->arbeit, z->r, &vorn);
}

w32
spf_opt_routine_zerlegen(BIS_speicher_t* speicher, BIS_speicher_t* arbeit, SPF_ir_routine_t* r, SPF_opt_statistik_t* stat)
{
    if (speicher == NULL || r == NULL || bis_sf_anzahl(&r->blöcke) == 0 || r->nächste_wert_id <= 0)
    {
        return false;
    }

    g32 anzahl = 0;
    w32 alle_im_einstieg = true;
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            if (a->op == SPF_IR_OP_ALLOKA && a->ganz_wert > 0 && a->ganz_wert <= ZL_MAX_BYTES)
            {
                anzahl += 1;
                alle_im_einstieg = alle_im_einstieg && bi == 0;
            }
        }
    }
    if (anzahl == 0)
    {
        return false;
    }

    // In einer Schleife bekäme jede Runde einen neuen Platz
    const n8* in_schleife = NULL;
    if (!alle_im_einstieg)
    {
        spf_ir_cfg_neu_aufbauen(speicher, r);
        opt_plätze_vor_die_frage(speicher, r);
        in_schleife = opt_blöcke_in_schleifen(arbeit, r);
    }
    g32 wert_anz = r->nächste_wert_id;
    OPT_zerlegen_t z = {
        .speicher = speicher,
        .arbeit = arbeit,
        .r = r,
        .wert_anz = wert_anz,
        .plätze = arbeit->Anfordern(arbeit, (g64)anzahl * (g64)sizeof(OPT_platz_t)),
        .platz_von = arbeit->Anfordern(arbeit, (g64)wert_anz * (g64)sizeof(g32)),
        .versatz = arbeit->Anfordern(arbeit, (g64)wert_anz * (g64)sizeof(g64)),
    };
    const SPF_ir_anweisung_t** herkunft = arbeit->Anfordern(arbeit, (g64)wert_anz * (g64)sizeof(*herkunft));
    for (g32 i = 0; i < wert_anz; ++i)
    {
        z.platz_von[i] = -1;
    }
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            if (a->ziel < 0)
            {
                continue;
            }
            herkunft[a->ziel] = a;
            if (a->op == SPF_IR_OP_ALLOKA && a->ganz_wert > 0 && a->ganz_wert <= ZL_MAX_BYTES &&
                (bi == 0 || !in_schleife[bi]))
            {
                z.plätze[z.platz_anz].größe = (g32)a->ganz_wert;
                z.plätze[z.platz_anz].im_einstieg = bi == 0;
                z.platz_von[a->ziel] = z.platz_anz++;
            }
        }
    }
    zl_adressen_finden(&z, herkunft);

    OPT_anweisungen_t kopien = {0};
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            zl_anweisung_ansehen(&z, a);
            if ((a->op == SPF_IR_OP_KOPIEREN || a->op == SPF_IR_OP_NULLEN) &&
                (zl_platz(&z, a->op1) != NULL || zl_platz(&z, a->op2) != NULL))
            {
                bis_sf_hinzufügen(arbeit, &kopien, *a);
            }
        }
    }
    zl_stücke_abgleichen(&z, &kopien);

    // Ein einzelner Wert ohne Kopien ist im Einstieg schon Sache von mem2reg
    for (g32 i = 0; i < z.platz_anz; ++i)
    {
        OPT_platz_t* p = &z.plätze[i];
        w32 ganz = p->anzahl == 1 && p->stücke[0].von == 0 && p->stücke[0].bis == p->größe;
        p->raus = p->raus || (ganz && !p->kopiert && p->im_einstieg);
    }
    for (n64 bi = 0; bi < bis_sf_anzahl(&r->blöcke); ++bi)
    {
        const SPF_ir_block_t* b = bis_sf_element(&r->blöcke, bi);
        for (n64 ai = 0; ai < bis_sf_anzahl(&b->anweisungen); ++ai)
        {
            const SPF_ir_anweisung_t* a = bis_sf_element(&b->anweisungen, ai);
            OPT_platz_t* p = a->op == SPF_IR_OP_LADEN ? zl_platz(&z, a->op1) : NULL;
            if (p != NULL)
            {
                zl_stück_an(p, (g32)z.versatz[a->op1])->gelesen = true;
            }
        }
    }
    do
    {
        zl_gelesene_finden(&z, &kopien);
    } while (zl_rohe_verwerfen(&z));

    g32 zerlegt = 0;
    for (g32 i = 0; i < z.platz_anz; ++i)
    {
        OPT_platz_t* p = &z.plätze[i];
        for (g32 k = 0; k < p->anzahl && !p->raus; ++k)
        {
            if (p->stücke[k].gelesen)
            {
                p->stücke[k].alloka = spf_ir_wert_neu(speicher, r, SPF_IR_TYP_ZEIGER);
            }
        }
        zerlegt += p->raus ? 0 : 1;
    }
    if (zerlegt == 0)
    {
        return false;
    }
    zl_umschreiben(&z);
    if (stat != NULL)
    {
        stat->verbunde_zerlegt += zerlegt;
    }
    return true;
}
