// Ein Programm, das stückweise wächst und dabei weiterläuft (vm.h). Eingebunden am Ende von vm.c.
//
// Jedes Stück bringt das ganze Programm neu übersetzt mit. Die Sitzung hängt es an ihr eigenes Programm an: Routinen,
// Globale, Texte und VTables, die sie an Name und Quellstelle wiedererkennt, behalten Nummer und Platz, neue kommen
// dahinter. Hat eine bekannte Routine jetzt anderen Code, gilt für alle der neue.

#if defined(__wasm__)
#define SPF_VM_SITZUNG_DATEN (8ULL * 1024ULL * 1024ULL)
#else
#define SPF_VM_SITZUNG_DATEN (64ULL * 1024ULL * 1024ULL)
#endif
#define SPF_VM_SITZUNG_UMGEBUNG (64ULL * 1024ULL) // Platz der `umgebung`, die mit jedem `#umgebung`-Feld wächst
// Dahinter liegt der Bereich für Code (spf/vm_code.c), den nur »#!« benutzt, dann der Stapel
#define SPF_VM_SITZUNG_CODE (SPF_VM_SITZUNG_DATEN + SPF_VM_SITZUNG_UMGEBUNG)
#define SPF_VM_SITZUNG_STAPEL (SPF_VM_SITZUNG_CODE + SPF_VM_CODEBEREICH_GRÖSSE)

typedef struct SPF_vm_sitzung_name_t
{
    g32 nummer; // im Programm der Sitzung
    n64 größe;  // nur Globale
    n64 stück;  // in welchem Stück zuletzt gesehen: ein zweites Vorkommen dort ist etwas anderes
} SPF_vm_sitzung_name_t;

typedef struct SPF_vm_sitzung_neu_t
{
    BIS_tabelle_t* tabelle;
    BIS_text_t schlüssel;
} SPF_vm_sitzung_neu_t;

struct SPF_vm_sitzung_t
{
    BIS_speicher_t speicher;
    SPF_vm_programm_t prog; // `modul` ist NULL
    BIS_tabelle_t* routinen;
    BIS_tabelle_t* globale;
    BIS_tabelle_t* vtables;
    BIS_tabelle_t* texte;
    BIS_SegmentFeld(SPF_vm_sitzung_neu_t) neu; // Namen aus dem letzten Stück
    n8* roh;
    n8* mem; // Daten, `umgebung`, Code, Stapel, Fäden, Fasern
    n64 roh_größe;
    w32 faserbereich; // der Platz für Fasern ist reserviert
    n64 frei;
    n64 stück;
    w32 fremd_erreicht; // im Speicher können Adressen aus C stehen: die Grenzprüfung bleibt aus
    w32 hat_fäden;
    w32 hat_fasern;
    w32 aufgegeben;     // ein hängender Faden benutzt Speicher und Programm weiter
    SPF_vm_sitzungsfaden_t* faden; // NULL: noch kein Stück hat C erreicht
};

// Nummern des neuen Stücks -> Nummern der Sitzung
typedef struct SPF_vm_sitzung_abbildung_t
{
    g32* routinen;
    g32* globale;
    g32* vtables;
    g32* texte;
    g32* bibliotheken;
} SPF_vm_sitzung_abbildung_t;

SPF_vm_sitzung_t*
spf_vm_sitzung_erstellen(void)
{
    BIS_speicher_t arena = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_vm_sitzung_t* s = (SPF_vm_sitzung_t*)arena.Anfordern(&arena, (g64)sizeof(SPF_vm_sitzung_t));
    memset(s, 0, sizeof(*s));
    s->speicher = arena;
    BIS_speicher_t* sp = &s->speicher;
    spf_vm_programm_init(sp, &s->prog);
    s->routinen = bis_tabelle_erstellen(sp);
    bis_tabelle_init(sp, s->routinen, 256);
    s->globale = bis_tabelle_erstellen(sp);
    bis_tabelle_init(sp, s->globale, 64);
    s->vtables = bis_tabelle_erstellen(sp);
    bis_tabelle_init(sp, s->vtables, 64);
    s->texte = bis_tabelle_erstellen(sp);
    bis_tabelle_init(sp, s->texte, 256);
    bis_sf_init(&s->neu);
    return s;
}

BIS_speicher_t*
spf_vm_sitzung_speicher(SPF_vm_sitzung_t* sitzung)
{
    return &sitzung->speicher;
}

void
spf_vm_sitzung_freigeben(SPF_vm_sitzung_t* sitzung)
{
    if (sitzung == NULL)
    {
        return;
    }
    vm_sitzungsfaden_beenden(sitzung->faden);
    sitzung->faden = NULL;
    if (sitzung->aufgegeben)
    {
        return;
    }
    vm_speicher_mit_fasern_freigeben(sitzung->roh, sitzung->roh_größe, sitzung->faserbereich);
    BIS_speicher_t arena = sitzung->speicher;
    bis_speicher_arena_zerstören(&arena);
}

static BIS_text_t
vm_sitzung_text_behalten(SPF_vm_sitzung_t* s, BIS_text_t text)
{
    char* kopie = (char*)s->speicher.Anfordern(&s->speicher, text.größe + 1);
    if (text.größe > 0)
    {
        memcpy(kopie, text.daten, (size_t)text.größe);
    }
    kopie[text.größe] = '\0';
    text.daten = kopie;
    return text;
}

static SPF_vm_sitzung_name_t*
vm_sitzung_name_setzen(SPF_vm_sitzung_t* s, BIS_tabelle_t* tabelle, BIS_text_t schlüssel, g32 nummer, n64 größe)
{
    SPF_vm_sitzung_name_t* n = (SPF_vm_sitzung_name_t*)s->speicher.Anfordern(&s->speicher, (g64)sizeof(*n));
    *n = (SPF_vm_sitzung_name_t){ .nummer = nummer, .größe = größe, .stück = s->stück };
    SPF_vm_sitzung_neu_t neu = { .tabelle = tabelle, .schlüssel = vm_sitzung_text_behalten(s, schlüssel) };
    bis_tabelle_setzen(&s->speicher, tabelle, neu.schlüssel, n);
    bis_sf_hinzufügen(&s->speicher, &s->neu, neu);
    return n;
}

static BIS_text_t
vm_sitzung_schlüssel(BIS_speicher_t* speicher, BIS_text_t anfang, BIS_text_t mitte, g64 zahl, n64 wievieltes)
{
    g64 platz = anfang.größe + mitte.größe + 64;
    char* puffer = (char*)speicher->Anfordern(speicher, platz);
    int n = snprintf(puffer, (size_t)platz, "%.*s\n%.*s\n%lld\n%llu", (int)anfang.größe,
        anfang.größe > 0 ? anfang.daten : "", (int)mitte.größe, mitte.größe > 0 ? mitte.daten : "",
        (long long)zahl, (unsigned long long)wievieltes);
    return (BIS_text_t){ .daten = puffer, .größe = n, .länge = n };
}

// Der Eintrag zu einem Namen, der im selben Stück mehrmals vorkommen darf. NULL: neu, `schlüssel` ist dann gesetzt
static SPF_vm_sitzung_name_t*
vm_sitzung_wiedererkennen(
    BIS_speicher_t* speicher, SPF_vm_sitzung_t* s, BIS_tabelle_t* tabelle, BIS_text_t anfang, BIS_text_t mitte,
    g64 zahl, BIS_text_t* schlüssel)
{
    for (n64 wievieltes = 0;; ++wievieltes)
    {
        *schlüssel = vm_sitzung_schlüssel(speicher, anfang, mitte, zahl, wievieltes);
        SPF_vm_sitzung_name_t* bekannt = (SPF_vm_sitzung_name_t*)bis_tabelle_suchen(tabelle, *schlüssel);
        if (bekannt == NULL)
        {
            return NULL;
        }
        if (bekannt->stück != s->stück)
        {
            bekannt->stück = s->stück;
            return bekannt;
        }
    }
}

static g32*
vm_sitzung_nummern(BIS_speicher_t* speicher, n64 anzahl)
{
    return (g32*)speicher->Anfordern(speicher, (g64)(anzahl + 1) * (g64)sizeof(g32));
}

// Gibt jeder Routine des Stücks ihre Nummer; Code haben neue noch keinen
static void
vm_sitzung_routinen_zuordnen(
    BIS_speicher_t* speicher, SPF_vm_sitzung_t* s, SPF_vm_programm_t* stück, SPF_vm_sitzung_abbildung_t* ab)
{
    n64 anzahl = bis_sf_anzahl(&stück->routinen);
    ab->routinen = vm_sitzung_nummern(speicher, anzahl);
    for (n64 i = 0; i < anzahl; ++i)
    {
        const SPF_vm_routine_t* r = bis_sf_element(&stück->routinen, i);
        BIS_text_t quelle = r->ir->ort.quelle > 0
            ? ((SPF_ir_quelle_t*)bis_sf_element(&stück->modul->quellen, (n64)r->ir->ort.quelle - 1))->name
            : bis_text("");

        // Wer die Routine über ihren Wert ruft, verlässt sich auf die Signatur
        g64 platz = quelle.größe + (g64)r->parameter_anzahl * 4 + 32;
        char* mitte = (char*)speicher->Anfordern(speicher, platz);
        g64 n = snprintf(mitte, (size_t)platz, "%.*s\n%d %d", (int)quelle.größe,
            quelle.größe > 0 ? quelle.daten : "", (int)r->ist_fremd, (int)r->rückgabe_typ);
        for (g32 p = 0; p < r->parameter_anzahl; ++p)
        {
            n += snprintf(mitte + n, (size_t)(platz - n), " %d", (int)r->parameter_typen[p]);
        }

        BIS_text_t schlüssel;
        const SPF_vm_sitzung_name_t* name = vm_sitzung_wiedererkennen(speicher, s, s->routinen, r->name,
            (BIS_text_t){ .daten = mitte, .größe = n, .länge = n }, r->ir->ort.versatz, &schlüssel);
        if (name == NULL)
        {
            g32 nummer = (g32)bis_sf_anzahl(&s->prog.routinen);
            SPF_vm_routine_t* neu = bis_sf_anfügen(&s->speicher, &s->prog.routinen);
            memset(neu, 0, sizeof(*neu));
            neu->id = nummer;
            name = vm_sitzung_name_setzen(s, s->routinen, schlüssel, nummer, 0);
        }
        ab->routinen[i] = name->nummer;
    }
}

// Reicht der Platz auch dann, wenn alles Unbekannte dazukommt?
static w32
vm_sitzung_passt(BIS_speicher_t* speicher, SPF_vm_sitzung_t* s, const SPF_ir_modul_t* modul)
{
    n64 bedarf = 0;
    for (n64 i = 0; i < bis_sf_anzahl(&modul->globale); ++i)
    {
        const SPF_ir_global_t* g = bis_sf_element(&modul->globale, i);
        const SPF_vm_sitzung_name_t* name = (SPF_vm_sitzung_name_t*)bis_tabelle_suchen(
            s->globale, vm_sitzung_schlüssel(speicher, g->name, g->modul, 0, 0));
        if (name == NULL || (n64)g->byte_größe > name->größe)
        {
            bedarf += (n64)g->byte_größe + (n64)g->ausrichtung + 16;
        }
    }
    for (n64 i = 0; i < bis_sf_anzahl(&modul->vtables); ++i)
    {
        const SPF_ir_vtable_t* vt = bis_sf_element(&modul->vtables, i);
        bedarf += 8 * (bis_sf_anzahl(&vt->methoden_ids) + bis_sf_anzahl(&vt->ober_ids) + 2);
    }
    for (n64 i = 0; i < bis_sf_anzahl(&modul->texte); ++i)
    {
        BIS_text_t text = bis_sf_wert(&modul->texte, i);
        if (text.größe > 0 && bis_tabelle_suchen(s->texte, text) == NULL)
        {
            bedarf += (n64)text.größe + 48;
        }
    }
    // Die Standard-umgebung wächst in ihrem eigenen Platz
    return s->frei + bedarf <= SPF_VM_SITZUNG_DATEN && (n64)modul->umgebung_größe <= SPF_VM_SITZUNG_UMGEBUNG;
}

static n64
vm_sitzung_platz(SPF_vm_sitzung_t* s, n64 größe, n64 ausrichtung)
{
    n64 erg = vm_ausrichten(s->frei, ausrichtung);
    s->frei = erg + größe;
    return erg;
}

// Die Tabellen der Oberverträge zuerst: Ihre Adressen gehören zum Inhalt. Im Kreis kann das nicht laufen, Oberverträge
// sind nie zirkulär
static void
vm_sitzung_vtable_zuordnen(
    BIS_speicher_t* speicher, SPF_vm_sitzung_t* s, const SPF_ir_modul_t* modul, SPF_vm_sitzung_abbildung_t* ab, g32 i)
{
    if (ab->vtables[i] >= 0)
    {
        return;
    }
    const SPF_ir_vtable_t* vt = bis_sf_element(&modul->vtables, (n64)i);
    n64 methoden = bis_sf_anzahl(&vt->methoden_ids);
    n64 plätze = methoden + bis_sf_anzahl(&vt->ober_ids);
    g64* inhalt = (g64*)speicher->Anfordern(speicher, (g64)(plätze + 1) * (g64)sizeof(g64));
    for (n64 m = 0; m < methoden; ++m)
    {
        g32 id = bis_sf_wert(&vt->methoden_ids, m);
        inhalt[m] = id >= 0 ? ab->routinen[id] : id;
    }
    for (n64 o = methoden; o < plätze; ++o)
    {
        g32 ober = bis_sf_wert(&vt->ober_ids, o - methoden);
        if (ober >= 0)
        {
            vm_sitzung_vtable_zuordnen(speicher, s, modul, ab, ober);
        }
        inhalt[o] = (g64)vm_tabellen_adresse(&s->prog, s->mem, ober >= 0 ? ab->vtables[ober] : -1);
    }

    BIS_text_t mitte = { .daten = (char*)inhalt, .größe = (g64)(plätze * 8), .länge = (g64)(plätze * 8) };
    char* roh = (char*)speicher->Anfordern(speicher, mitte.größe * 2 + 1);
    for (g64 b = 0; b < mitte.größe; ++b) // als Text: Nullbytes beenden einen Schlüssel
    {
        roh[b * 2] = (char)('a' + ((n8)mitte.daten[b] >> 4));
        roh[b * 2 + 1] = (char)('a' + ((n8)mitte.daten[b] & 15));
    }
    mitte = (BIS_text_t){ .daten = roh, .größe = mitte.größe * 2, .länge = mitte.größe * 2 };

    BIS_text_t schlüssel;
    const SPF_vm_sitzung_name_t* name =
        vm_sitzung_wiedererkennen(speicher, s, s->vtables, vt->name, mitte, 0, &schlüssel);
    if (name == NULL)
    {
        n64 versatz = vm_sitzung_platz(s, plätze > 0 ? plätze * 8 : 8, 8);
        memcpy(s->mem + versatz, inhalt, (size_t)plätze * 8);
        g32 nummer = (g32)bis_sf_anzahl(&s->prog.vtable_versätze);
        bis_sf_hinzufügen(&s->speicher, &s->prog.vtable_versätze, versatz);
        name = vm_sitzung_name_setzen(s, s->vtables, schlüssel, nummer, 0);
    }
    ab->vtables[i] = name->nummer;
}

// Belegt den Speicher für Globale, Texte und VTables, die neu sind
static void
vm_sitzung_daten_zuordnen(
    BIS_speicher_t* speicher, SPF_vm_sitzung_t* s, SPF_vm_programm_t* stück, SPF_vm_sitzung_abbildung_t* ab)
{
    const SPF_ir_modul_t* modul = stück->modul;
    ab->globale = vm_sitzung_nummern(speicher, bis_sf_anzahl(&modul->globale));
    for (n64 i = 0; i < bis_sf_anzahl(&modul->globale); ++i)
    {
        const SPF_ir_global_t* g = bis_sf_element(&modul->globale, i);
        n64 größe = g->byte_größe > 0 ? (n64)g->byte_größe : 8;
        n64 ausrichtung = g->ausrichtung > 0 ? (n64)g->ausrichtung : 8;
        BIS_text_t schlüssel;
        SPF_vm_sitzung_name_t* name =
            vm_sitzung_wiedererkennen(speicher, s, s->globale, g->name, g->modul, 0, &schlüssel);
        if (name == NULL)
        {
            w32 ist_umgebung = bis_text_ist_gleich(g->name, bis_text("__standard_umgebung"));
            größe = ist_umgebung ? SPF_VM_SITZUNG_UMGEBUNG : größe;
            g32 nummer = (g32)bis_sf_anzahl(&s->prog.global_versätze);
            bis_sf_hinzufügen(&s->speicher, &s->prog.global_versätze, vm_sitzung_platz(s, größe, ausrichtung));
            name = vm_sitzung_name_setzen(s, s->globale, schlüssel, nummer, größe);
        }
        else if (größe > name->größe)
        {
            // Der Typ ist gewachsen, etwa `Umgebung` um ein Feld: der Wert zieht um
            n64 ziel = vm_sitzung_platz(s, größe, ausrichtung);
            n64* versatz = bis_sf_element(&s->prog.global_versätze, (n64)name->nummer);
            memcpy(s->mem + ziel, s->mem + *versatz, (size_t)name->größe);
            *versatz = ziel;
            name->größe = größe;
        }
        ab->globale[i] = name->nummer;
    }

    ab->texte = vm_sitzung_nummern(speicher, bis_sf_anzahl(&stück->texte));
    for (n64 i = 0; i < bis_sf_anzahl(&stück->texte); ++i)
    {
        BIS_text_t text = bis_sf_wert(&stück->texte, i);
        if (text.größe <= 0)
        {
            ab->texte[i] = 0;
            continue;
        }
        const SPF_vm_sitzung_name_t* name = (SPF_vm_sitzung_name_t*)bis_tabelle_suchen(s->texte, text);
        if (name == NULL)
        {
            // `KONST_TEXT` rechnet in Schritten von 16 Bytes ab `text_verbunde`
            n64 verbund = vm_sitzung_platz(s, 16 + (n64)text.größe + 1, 16);
            vm_text_ablegen(s->mem, verbund + 16, verbund, text);
            text.daten = (char*)s->mem + verbund + 16;
            name = vm_sitzung_name_setzen(s, s->texte, text, (g32)bis_sf_anzahl(&s->prog.texte), 0);
            BIS_text_t behalten = vm_sitzung_text_behalten(s, text); // das Programm kann seinen Speicher überschreiben
            bis_sf_hinzufügen(&s->speicher, &s->prog.texte, behalten);
            bis_sf_hinzufügen(&s->speicher, &s->prog.text_versätze, verbund + 16);
            bis_sf_hinzufügen(&s->speicher, &s->prog.text_plätze, (g64)((verbund - s->prog.text_verbunde) / 16));
        }
        ab->texte[i] = name->nummer;
    }

    ab->vtables = vm_sitzung_nummern(speicher, bis_sf_anzahl(&modul->vtables));
    for (n64 i = 0; i < bis_sf_anzahl(&modul->vtables); ++i)
    {
        ab->vtables[i] = -1;
    }
    for (n64 i = 0; i < bis_sf_anzahl(&modul->vtables); ++i)
    {
        vm_sitzung_vtable_zuordnen(speicher, s, modul, ab, (g32)i);
    }

    ab->bibliotheken = vm_sitzung_nummern(speicher, bis_sf_anzahl(&stück->bibliotheken));
    for (n64 i = 0; i < bis_sf_anzahl(&stück->bibliotheken); ++i)
    {
        SPF_ir_bibliothek_t b = bis_sf_wert(&stück->bibliotheken, i);
        n64 k = 0;
        for (; k < bis_sf_anzahl(&s->prog.bibliotheken); ++k)
        {
            SPF_ir_bibliothek_t alt = bis_sf_wert(&s->prog.bibliotheken, k);
            if (bis_text_ist_gleich(alt.name, b.name) && bis_text_ist_gleich(alt.quelldatei, b.quelldatei))
            {
                break;
            }
        }
        if (k == bis_sf_anzahl(&s->prog.bibliotheken))
        {
            b.name = vm_sitzung_text_behalten(s, b.name);
            b.quelldatei = vm_sitzung_text_behalten(s, b.quelldatei);
            bis_sf_hinzufügen(&s->speicher, &s->prog.bibliotheken, b);
        }
        ab->bibliotheken[i] = (g32)k;
    }
}

// Der Befehl `pc` von `r` mit den Nummern der Sitzung, als stünde die Routine ab `code_start` und `arg_start`
static SPF_vm_befehl_t
vm_sitzung_befehl(
    const SPF_vm_sitzung_t* s, const SPF_vm_programm_t* stück, const SPF_vm_routine_t* r, g32 pc,
    const SPF_vm_sitzung_abbildung_t* ab, g32 code_start, g32 arg_start)
{
    SPF_vm_befehl_t b = bis_sf_wert(&stück->befehle, (n64)pc);
    b.arg_start = b.arg_anzahl > 0 ? b.arg_start - r->arg_pool_start + arg_start : 0;
    if (b.panik_routine > 0)
    {
        b.panik_routine = ab->routinen[b.panik_routine - 1] + 1;
    }
    switch (b.op)
    {
        case SPF_IR_OP_AUFRUF:
        case SPF_IR_OP_ROUTINE_ADRESSE:
        case SPF_IR_OP_RÜCKRUF_ADRESSE: b.imm_ganz = ab->routinen[b.imm_ganz]; break;
        case SPF_IR_OP_GLOBAL_ADRESSE: b.imm_ganz = ab->globale[b.imm_ganz]; break;
        case SPF_IR_OP_VTABLE_ADRESSE: b.imm_ganz = ab->vtables[b.imm_ganz]; break;
        case SPF_IR_OP_KONST_TEXT:
            b.imm_ganz = bis_sf_wert(&s->prog.text_plätze, (n64)ab->texte[b.imm_ganz]);
            break;
        case SPF_IR_OP_PANIK:
            if (b.imm_ganz >= 0 && (n64)b.imm_ganz < bis_sf_anzahl(&stück->texte))
            {
                b.imm_ganz = ab->texte[b.imm_ganz];
            }
            break;
        case SPF_IR_OP_SPRUNG: b.a += code_start - r->code_start; break;
        case SPF_IR_OP_VERZWEIGUNG:
            b.b += code_start - r->code_start;
            b.imm_ganz += code_start - r->code_start;
            break;
        default: break;
    }
    return b;
}

static w32
vm_sitzung_befehl_gleich(const SPF_vm_befehl_t* a, const SPF_vm_befehl_t* b)
{
    return a->op == b->op && a->typ == b->typ && a->ziel == b->ziel && a->a == b->a && a->b == b->b &&
        a->imm_ganz == b->imm_ganz && a->imm_hoch == b->imm_hoch &&
        memcmp(&a->imm_dezimal, &b->imm_dezimal, sizeof(a->imm_dezimal)) == 0 && a->arg_start == b->arg_start &&
        a->arg_anzahl == b->arg_anzahl && a->panik_routine == b->panik_routine;
}

static n64
vm_sitzung_argument_anzahl(const SPF_vm_programm_t* stück, n64 routine)
{
    n64 ende = routine + 1 < bis_sf_anzahl(&stück->routinen)
        ? (n64)((SPF_vm_routine_t*)bis_sf_element(&stück->routinen, routine + 1))->arg_pool_start
        : bis_sf_anzahl(&stück->aufruf_argumente);
    return ende - (n64)((SPF_vm_routine_t*)bis_sf_element(&stück->routinen, routine))->arg_pool_start;
}

static w32
vm_sitzung_code_gleich(
    const SPF_vm_sitzung_t* s, const SPF_vm_programm_t* stück, n64 i, const SPF_vm_routine_t* alt,
    const SPF_vm_sitzung_abbildung_t* ab)
{
    const SPF_vm_routine_t* r = bis_sf_element(&stück->routinen, i);
    if (alt->name.daten == NULL || alt->code_anzahl != r->code_anzahl || alt->register_anzahl != r->register_anzahl)
    {
        return false;
    }
    for (n64 k = 0; k < vm_sitzung_argument_anzahl(stück, i); ++k)
    {
        n64 von = (n64)r->arg_pool_start + k;
        n64 nach = (n64)alt->arg_pool_start + k;
        if (nach >= bis_sf_anzahl(&s->prog.aufruf_argumente) ||
            bis_sf_wert(&stück->aufruf_argumente, von) != bis_sf_wert(&s->prog.aufruf_argumente, nach) ||
            bis_sf_wert(&stück->aufruf_argument_typen, von) != bis_sf_wert(&s->prog.aufruf_argument_typen, nach))
        {
            return false;
        }
    }
    for (g32 k = 0; k < r->code_anzahl; ++k)
    {
        SPF_vm_befehl_t neu = vm_sitzung_befehl(
            s, stück, r, r->code_start + k, ab, alt->code_start, alt->arg_pool_start);
        if (!vm_sitzung_befehl_gleich(&neu, bis_sf_element(&s->prog.befehle, (n64)(alt->code_start + k))))
        {
            return false;
        }
    }
    return true;
}

static void
vm_sitzung_code_übernehmen(
    SPF_vm_sitzung_t* s, const SPF_vm_programm_t* stück, n64 i, const SPF_vm_sitzung_abbildung_t* ab)
{
    const SPF_vm_routine_t* r = bis_sf_element(&stück->routinen, i);
    SPF_vm_routine_t* ziel = bis_sf_element(&s->prog.routinen, (n64)ab->routinen[i]);
    if (!r->ist_fremd && vm_sitzung_code_gleich(s, stück, i, ziel, ab))
    {
        ziel->ir = r->ir;
        ziel->parameter_nischen = r->parameter_nischen;
        ziel->rückgabe_ist_nische = r->rückgabe_ist_nische;
        return;
    }

    SPF_vm_routine_t neu = *r;
    neu.id = ab->routinen[i];
    // Was schon dasteht, passt weiter: Name und Signatur stehen im Schlüssel der Routine
    w32 bekannt = ziel->name.daten != NULL;
    neu.name = bekannt ? ziel->name : vm_sitzung_text_behalten(s, r->name);
    if (r->parameter_typen != NULL)
    {
        g64 bytes = (g64)r->parameter_anzahl * (g64)sizeof(SPF_ir_typ_e);
        neu.parameter_typen = bekannt ? ziel->parameter_typen : (SPF_ir_typ_e*)s->speicher.Anfordern(&s->speicher, bytes);
        memcpy(neu.parameter_typen, r->parameter_typen, (size_t)bytes);
    }
    if (r->ist_fremd)
    {
        if (r->parameter_stapel != NULL)
        {
            g64 bytes = (g64)bis_sf_anzahl(&r->ir->parameter_stapel);
            neu.parameter_stapel = (n8*)s->speicher.Anfordern(&s->speicher, bytes);
            memcpy(neu.parameter_stapel, r->parameter_stapel, (size_t)bytes);
        }
        neu.fremd_symbol = bekannt && bis_text_ist_gleich(ziel->fremd_symbol, r->fremd_symbol)
            ? ziel->fremd_symbol : vm_sitzung_text_behalten(s, r->fremd_symbol);
        if (r->fremd_bibliothek >= 0 && (n64)r->fremd_bibliothek < bis_sf_anzahl(&stück->bibliotheken))
        {
            neu.fremd_bibliothek = ab->bibliotheken[r->fremd_bibliothek];
        }
    }

    neu.code_start = (g32)bis_sf_anzahl(&s->prog.befehle);
    neu.arg_pool_start = (g32)bis_sf_anzahl(&s->prog.aufruf_argumente);
    for (n64 k = 0; k < vm_sitzung_argument_anzahl(stück, i); ++k)
    {
        n64 von = (n64)r->arg_pool_start + k;
        bis_sf_hinzufügen(&s->speicher, &s->prog.aufruf_argumente, bis_sf_wert(&stück->aufruf_argumente, von));
        bis_sf_hinzufügen(
            &s->speicher, &s->prog.aufruf_argument_typen, bis_sf_wert(&stück->aufruf_argument_typen, von));
    }
    for (g32 k = 0; k < r->code_anzahl; ++k)
    {
        SPF_vm_befehl_t b =
            vm_sitzung_befehl(s, stück, r, r->code_start + k, ab, neu.code_start, neu.arg_pool_start);
        bis_sf_hinzufügen(&s->speicher, &s->prog.befehle, b);
    }
    *ziel = neu;
}

static w32
vm_sitzung_speicher_anlegen(SPF_vm_sitzung_t* s)
{
    if (s->mem != NULL)
    {
        return true;
    }
    n64 größe = SPF_VM_SITZUNG_STAPEL + SPF_VM_STANDARD_SPEICHER_GRÖSSE;
    größe += bis_bs_hat_fäden() ? SPF_VM_FADEN_BEREICH + 16 : 0;
    s->roh = vm_speicher_mit_fasern(größe, bis_bs_hat_fäden(), &s->faserbereich, &s->roh_größe);
    if (s->roh == NULL)
    {
        return false;
    }
    s->mem = s->roh + (SPF_VM_AUSRICHTUNG - (uintptr_t)s->roh % SPF_VM_AUSRICHTUNG) % SPF_VM_AUSRICHTUNG;
#if defined(__wasm__)
    memset(s->mem, 0, (size_t)größe);
#endif
    // Text 0 ist der leere
    s->prog.text_verbunde = 16;
    vm_text_ablegen(s->mem, 32, 16, bis_text(""));
    bis_sf_hinzufügen(&s->speicher, &s->prog.texte, bis_text(""));
    bis_sf_hinzufügen(&s->speicher, &s->prog.text_versätze, 32);
    bis_sf_hinzufügen(&s->speicher, &s->prog.text_plätze, 0);
    s->frei = 48;
    return true;
}

typedef struct SPF_vm_sitzung_ruf_t
{
    BIS_speicher_t* speicher;
    SPF_vm_sitzung_t* sitzung;
    n64 mem_größe;
    n64 sp;
    n64 umgebung;
    n64 max_schritte;
    SPF_backend_optionen_t optionen;
    SPF_backend_ergebnis_t ergebnis;
} SPF_vm_sitzung_ruf_t;

static void
vm_sitzung_ohne_fäden(void* kontext)
{
    SPF_vm_sitzung_ruf_t* r = (SPF_vm_sitzung_ruf_t*)kontext;
    SPF_vm_programm_t* prog = &r->sitzung->prog;
    r->ergebnis = vm_ohne_fäden_ausführen(r->speicher, prog, prog->haupt_routine_id, r->sitzung->mem, r->mem_größe, r->sp,
        r->umgebung, r->max_schritte, false, r->optionen);
}

SPF_backend_ergebnis_t
spf_vm_sitzung_ausführen(
    BIS_speicher_t* speicher, SPF_vm_sitzung_t* s, void* artefakt, g32 start_id, SPF_backend_optionen_t optionen)
{
    SPF_backend_ergebnis_t erg = {0};
    SPF_vm_programm_t* stück = (SPF_vm_programm_t*)artefakt;
    if (stück == NULL || start_id == SPF_IR_ROUTINE_UNGÜLTIG)
    {
        erg.fehler_text = bis_text("VM: Ungültiges Programm oder Speicher");
        return erg;
    }
    if (!vm_sitzung_speicher_anlegen(s))
    {
        erg.fehler_text = bis_text("VM: Kein Speicher für die Sitzung");
        return erg;
    }
    if (!vm_sitzung_passt(speicher, s, stück->modul))
    {
        erg.fehler_text = bis_text("VM: Der Speicher der Sitzung ist verbraucht");
        return erg;
    }

    s->stück += 1;
    SPF_vm_sitzung_abbildung_t ab = {0};
    vm_sitzung_routinen_zuordnen(speicher, s, stück, &ab);
    vm_sitzung_daten_zuordnen(speicher, s, stück, &ab);
    for (n64 i = 0; i < bis_sf_anzahl(&stück->global_versätze); ++i)
    {
        *(n64*)bis_sf_element(&stück->global_versätze, i) =
            bis_sf_wert(&s->prog.global_versätze, (n64)ab.globale[i]);
    }
    n64 routinen = bis_sf_anzahl(&stück->routinen);
    for (n64 i = 0; i < routinen; ++i)
    {
        vm_sitzung_code_übernehmen(s, stück, i, &ab);
    }

    SPF_vm_programm_t* prog = &s->prog;
    prog->haupt_routine_id = ab.routinen[start_id];
    prog->init_routine_id = stück->init_routine_id != SPF_IR_ROUTINE_UNGÜLTIG
        ? ab.routinen[stück->init_routine_id] : SPF_IR_ROUTINE_UNGÜLTIG;
    prog->sicherheits_modus = stück->sicherheits_modus;
    prog->umgebung_größe = stück->umgebung_größe;
    prog->globale_bytes = SPF_VM_SITZUNG_CODE;
    prog->text_bereich = vm_text_bereich(stück);
    prog->bereich_texte = NULL;
    prog->code_bäume = NULL;
    prog->symbole_aus = stück;
    if (prog->text_bereich > 0)
    {
        memset(s->mem + SPF_VM_SITZUNG_CODE, 0, 8); // vorn, wo die Texte enden, hinten, wie viel die Verbunde belegen
        memset(s->mem + SPF_VM_SITZUNG_CODE + prog->text_bereich - 8, 0, 8);
    }

    // Einmal erreicht, immer erreichbar: über Routinenwerte und Adressen in Variablen
    w32 fasern = false;
    s->hat_fäden = vm_hat_fäden(stück, &fasern) || s->hat_fäden;
    s->hat_fasern = s->hat_fasern || fasern;
    s->fremd_erreicht = s->fremd_erreicht ||
        (optionen.fremd != NULL && spf_ir_fremd_erreichbar(speicher, stück->modul, start_id) != NULL);
    w32 mit_fäden = s->hat_fäden && optionen.fremd != NULL && !optionen.fäden_verboten && bis_bs_hat_fäden();
    if (!s->fremd_erreicht)
    {
        optionen.fremd = NULL;
    }
    optionen.ebene = NULL;
    optionen.inspektion = NULL;
    optionen.anhaltbar = false;
    optionen.profil = NULL;
    optionen.profil_faden = NULL;

    n64 max_schritte = optionen.max_schritte > 0 ? optionen.max_schritte : SPF_VM_STANDARD_MAX_SCHRITTE;
    n64 umgebung = vm_adresse(s->mem, SPF_VM_SITZUNG_DATEN);
    n64 sp = SPF_VM_SITZUNG_STAPEL;
    n64 mem_größe = sp + SPF_VM_STANDARD_SPEICHER_GRÖSSE;
    // Ohne C ist es gleich, welcher Faden rechnet
    w32 im_sitzungsfaden = mit_fäden || optionen.fremd != NULL;
    if (im_sitzungsfaden && s->faden == NULL)
    {
        s->faden = vm_sitzungsfaden_starten();
    }
    if (mit_fäden)
    {
        SPF_vm_lauf_t* lauf = vm_lauf_erstellen(
            speicher, prog, optionen, s->mem, mem_größe, max_schritte, s->hat_fasern, s->faserbereich);
        if (lauf == NULL)
        {
            erg.fehler_text = bis_text("VM: Kein Speicher für Fäden");
        }
        else
        {
            lauf->aufgegeben = &s->aufgegeben;
            spf_fremd_vorbereiten(optionen.fremd);
            erg = vm_lauf_ausführen(lauf, prog->haupt_routine_id, sp, umgebung, s->faden);
        }
    }
    else
    {
        SPF_vm_sitzung_ruf_t ruf = { .speicher = speicher, .sitzung = s, .mem_größe = mem_größe, .sp = sp,
            .umgebung = umgebung, .max_schritte = max_schritte, .optionen = optionen };
        if (im_sitzungsfaden && s->faden != NULL)
        {
            vm_sitzungsfaden_geben(s->faden, vm_sitzung_ohne_fäden, &ruf);
            vm_sitzungsfaden_warten(s->faden);
        }
        else
        {
            vm_sitzung_ohne_fäden(&ruf);
        }
        erg = ruf.ergebnis;
    }

    w32 ersetzen = s->faden != NULL && vm_sitzungsfaden_hängt(s->faden);
#if defined(_WIN32)
    // Ein abgebrochener Lauf kann einen überlappten Aufruf zurücklassen, der noch in den Speicher der Sitzung schriebe.
    // Windows bricht ihn ab, wenn der Faden endet
    ersetzen = ersetzen || !erg.erfolgreich;
#endif
    if (ersetzen)
    {
        vm_sitzungsfaden_beenden(s->faden);
        s->faden = NULL;
    }

    // Die IR, die Bäume von Code und die Tabelle der Texte leben nur so lange wie `speicher`
    prog->symbole_aus = NULL;
    prog->code_bäume = NULL;
    prog->bereich_texte = NULL;
    for (n64 i = 0; i < routinen; ++i)
    {
        ((SPF_vm_routine_t*)bis_sf_element(&prog->routinen, (n64)ab.routinen[i]))->ir = NULL;
    }
    return erg;
}

void
spf_vm_sitzung_globale_vergessen(SPF_vm_sitzung_t* s)
{
    for (n64 i = 0; i < bis_sf_anzahl(&s->neu); ++i)
    {
        SPF_vm_sitzung_neu_t neu = bis_sf_wert(&s->neu, i);
        if (neu.tabelle == s->globale)
        {
            bis_tabelle_setzen(&s->speicher, neu.tabelle, neu.schlüssel, NULL);
        }
    }
}

void
spf_vm_sitzung_abschließen(SPF_vm_sitzung_t* s, w32 behalten)
{
    for (n64 i = 0; !behalten && i < bis_sf_anzahl(&s->neu); ++i)
    {
        SPF_vm_sitzung_neu_t neu = bis_sf_wert(&s->neu, i);
        if (neu.tabelle != s->texte && neu.tabelle != s->vtables) // die hängen nur vom Inhalt ab
        {
            bis_tabelle_setzen(&s->speicher, neu.tabelle, neu.schlüssel, NULL);
        }
    }
    bis_sf_leeren(&s->neu);
}
