// Ausführungszeit je Routine (k/workbench.md Abschnitt 7), eingebunden von vm.c.
//
// Ein Uhrfaden schreibt jedem angemeldeten Faden im Mittel jede Millisekunde die Zeit seit dem letzten Mal gut
// (`offen_ns`). Der Faden bucht sie bei nächster Gelegenheit auf die Routinen seines Aufrufstapels: im Interpreter
// nach dem laufenden Befehl, im Maschinencode, bevor die laufende Strecke zu Ende ist (jit_abtasten). So gehört auch
// die Zeit in einem langen fremden Aufruf dem Aufruf, und kein Faden sieht selbst auf die Uhr.
//
// Alles hier stammt vom Betriebssystem: Ein aufgegebener Faden kann es nach dem Lauf noch berühren.

// Die Abstände sind zufällig: Ein fester Takt träfe Schleifen ähnlicher Dauer immer an derselben Stelle
#define SPF_VM_PROFIL_ABSTAND_MIN_US 500U
#define SPF_VM_PROFIL_STREUUNG_US    1000U
// Linearer Kongruenzgenerator mit den Werten aus Numerical Recipes; die oberen Bits sind die guten
#define SPF_VM_PROFIL_ZUFALL_FAKTOR  1664525U
#define SPF_VM_PROFIL_ZUFALL_SCHRITT 1013904223U

static void* vm_lauf_anfordern(n64 größe);

typedef struct SPF_vm_profil_t SPF_vm_profil_t;

struct SPF_vm_profil_faden_t
{
    n64 offen_ns; // atomar; liest auch der Maschinencode
    SPF_vm_profil_t* profil;
    const SPF_vm_rahmen_t* anfang; // unterster Rahmen; Callbacks setzen den Stapel lückenlos fort
    SPF_vm_profil_faden_t* davor;
    SPF_vm_profil_faden_t* danach;
};

typedef struct SPF_vm_profil_zähler_t
{
    n64 eigen_ns;
    n64 gesamt_ns;
    n64 proben;
    n64 letzte_probe; // damit eine rekursive Routine je Probe einmal zählt
} SPF_vm_profil_zähler_t;

struct SPF_vm_profil_t
{
    const SPF_vm_programm_t* prog;
    BIS_sperre_t sperre;
    SPF_vm_profil_faden_t* fäden;
    SPF_vm_profil_zähler_t* zähler; // je Routine
    n64 proben;
    n64 gemessen_ns;
    BIS_faden_t uhr;
    g32 beendet; // atomar
    SPF_vm_profil_faden_t haupt; // für Läufe ohne Fäden
};

static void
vm_profil_uhr(void* kontext)
{
    SPF_vm_profil_t* p = (SPF_vm_profil_t*)kontext;
    BIS_betriebssystem_t bs = bis_bs();
    BIS_takt_t takt;
    bis_bs_takt_init(&takt);
    n64 zuletzt = bis_bs_zeit_ns(&bs);
    n32 zufall = (n32)zuletzt;
    while (__atomic_load_n(&p->beendet, __ATOMIC_ACQUIRE) == 0)
    {
        zufall = zufall * SPF_VM_PROFIL_ZUFALL_FAKTOR + SPF_VM_PROFIL_ZUFALL_SCHRITT;
        bis_bs_takt_warten(&takt, SPF_VM_PROFIL_ABSTAND_MIN_US + (zufall >> 16) % SPF_VM_PROFIL_STREUUNG_US);
        bis_bs_sperre_sperren(&p->sperre);
        n64 jetzt = bis_bs_zeit_ns(&bs);
        for (SPF_vm_profil_faden_t* f = p->fäden; f != NULL; f = f->danach)
        {
            __atomic_fetch_add(&f->offen_ns, jetzt - zuletzt, __ATOMIC_RELAXED);
        }
        bis_bs_sperre_entsperren(&p->sperre);
        zuletzt = jetzt;
    }
    bis_bs_takt_zerstören(&takt);
}

static void
vm_profil_anmelden(SPF_vm_profil_t* p, SPF_vm_profil_faden_t* f, const SPF_vm_rahmen_t* rahmen_stapel)
{
    f->profil = p;
    f->anfang = rahmen_stapel;
    bis_bs_sperre_sperren(&p->sperre);
    f->davor = NULL;
    f->danach = p->fäden;
    if (p->fäden != NULL)
    {
        p->fäden->davor = f;
    }
    p->fäden = f;
    bis_bs_sperre_entsperren(&p->sperre);
}

static void
vm_profil_abmelden(SPF_vm_profil_faden_t* f)
{
    SPF_vm_profil_t* p = f->profil;
    bis_bs_sperre_sperren(&p->sperre);
    if (f->davor != NULL) f->davor->danach = f->danach;
    else p->fäden = f->danach;
    if (f->danach != NULL) f->danach->davor = f->davor;
    bis_bs_sperre_entsperren(&p->sperre);
}

// Beginnt zu messen; NULL ohne Speicher oder ohne Fäden
static SPF_vm_profil_t*
vm_profil_starten(const SPF_vm_programm_t* prog)
{
    SPF_vm_profil_t* p = (SPF_vm_profil_t*)vm_lauf_anfordern(sizeof(SPF_vm_profil_t));
    if (p == NULL)
    {
        return NULL;
    }
    p->prog = prog;
    p->zähler = (SPF_vm_profil_zähler_t*)vm_lauf_anfordern(
        (bis_sf_anzahl(&prog->routinen) + 1) * (n64)sizeof(SPF_vm_profil_zähler_t));
    bis_bs_sperre_init(&p->sperre);
    if (p->zähler == NULL || !bis_bs_faden_starten(&p->uhr, vm_profil_uhr, p))
    {
        bis_bs_sperre_zerstören(&p->sperre);
        bis_betriebssystem_speicher_freigeben(p->zähler);
        bis_betriebssystem_speicher_freigeben(p);
        return NULL;
    }
    return p;
}

static void
vm_profil_zählen(SPF_vm_profil_t* p, g32 routine, n64 ns, w32* innerste)
{
    SPF_vm_profil_zähler_t* z = &p->zähler[routine];
    if (*innerste)
    {
        *innerste = false;
        z->eigen_ns += ns;
        z->proben += 1;
    }
    if (z->letzte_probe != p->proben)
    {
        z->letzte_probe = p->proben;
        z->gesamt_ns += ns;
    }
}

// Bucht die gutgeschriebene Zeit auf den Stapel bis `oben`, dessen Befehl `pc` gerade gelaufen ist
static void
vm_profil_buchen(SPF_vm_profil_faden_t* f, const SPF_vm_rahmen_t* oben, g32 pc)
{
    n64 ns = __atomic_exchange_n(&f->offen_ns, 0, __ATOMIC_RELAXED);
    if (ns == 0)
    {
        return;
    }
    SPF_vm_profil_t* p = f->profil;
    const SPF_vm_programm_t* prog = p->prog;
    const SPF_ir_modul_t* modul = prog->modul;
    w32 innerste = true;
    bis_bs_sperre_sperren(&p->sperre);
    p->proben += 1;
    p->gemessen_ns += ns;
    for (const SPF_vm_rahmen_t* r = oben; r >= f->anfang; --r)
    {
        g32 stelle = r == oben ? pc : r->pc - 1;
        const SPF_vm_befehl_t* bef = bis_sf_element(&prog->befehle, (n64)stelle);
        if (bef->op == SPF_IR_OP_AUFRUF &&
            ((SPF_vm_routine_t*)bis_sf_element(&prog->routinen, (n64)bef->imm_ganz))->ist_fremd)
        {
            vm_profil_zählen(p, (g32)bef->imm_ganz, ns, &innerste);
        }
        g32 nummer = bis_sf_wert(&prog->herkunft, (n64)stelle);
        if (nummer == 0)
        {
            vm_profil_zählen(p, r->routine_id, ns, &innerste);
        }
        while (nummer > 0)
        {
            vm_profil_zählen(p, bis_sf_wert(&modul->rufstelle_routinen, (n64)nummer - 1), ns, &innerste);
            nummer = ((SPF_ir_rufstelle_t*)bis_sf_element(&modul->rufstellen, (n64)nummer - 1))->außen;
        }
    }
    bis_bs_sperre_entsperren(&p->sperre);
}

static w32
vm_profil_offen(const SPF_vm_profil_faden_t* f)
{
    return __atomic_load_n(&f->offen_ns, __ATOMIC_RELAXED) != 0;
}

// Der Maschinencode steht vor dem Befehl `rahmen->pc`. Gelaufen ist der davor, außer an einem Blockanfang
static g32
vm_profil_stelle(const SPF_vm_programm_t* prog, const SPF_vm_rahmen_t* rahmen)
{
    const SPF_vm_routine_t* r = bis_sf_element(&prog->routinen, (n64)rahmen->routine_id);
    if (rahmen->pc <= r->code_start ||
        spf_ir_op_ist_terminator(((SPF_vm_befehl_t*)bis_sf_element(&prog->befehle, (n64)rahmen->pc - 1))->op))
    {
        return rahmen->pc;
    }
    return rahmen->pc - 1;
}

static int
vm_profil_eintrag_vergleich(const void* a, const void* b)
{
    const SPF_profil_eintrag_t* x = a;
    const SPF_profil_eintrag_t* y = b;
    if (x->eigen_ns != y->eigen_ns) return x->eigen_ns < y->eigen_ns ? 1 : -1;
    if (x->gesamt_ns != y->gesamt_ns) return x->gesamt_ns < y->gesamt_ns ? 1 : -1;
    return x->nummer < y->nummer ? -1 : x->nummer > y->nummer;
}

// Hält die Uhr an und legt das Ergebnis in `speicher` ab, die längste Eigenzeit zuerst. `aufgegeben`: Ein Faden
// hängt noch und benutzt das Profil vielleicht weiter
static void
vm_profil_beenden(BIS_speicher_t* speicher, SPF_vm_profil_t* p, SPF_profil_t* erg, w32 aufgegeben)
{
    __atomic_store_n(&p->beendet, 1, __ATOMIC_RELEASE);
    bis_bs_faden_warten(&p->uhr);

    bis_bs_sperre_sperren(&p->sperre);
    SPF_ir_modul_t* modul = p->prog->modul;
    n64 routinen = bis_sf_anzahl(&p->prog->routinen);
    g32 anzahl = 0;
    for (n64 i = 0; i < routinen; ++i)
    {
        anzahl += p->zähler[i].gesamt_ns > 0;
    }
    *erg = (SPF_profil_t){ .gemessen_ns = p->gemessen_ns, .proben = p->proben, .anzahl = anzahl };
    erg->einträge = (SPF_profil_eintrag_t*)speicher->Anfordern(
        speicher, ((g64)anzahl + 1) * (g64)sizeof(SPF_profil_eintrag_t));
    g32 nächster = 0;
    for (n64 i = 0; i < routinen; ++i)
    {
        const SPF_vm_profil_zähler_t* z = &p->zähler[i];
        if (z->gesamt_ns == 0)
        {
            continue;
        }
        const SPF_ir_routine_t* r = bis_sf_element(&modul->routinen, i);
        SPF_profil_eintrag_t eintrag = {
            .nummer = (g32)i, .name = r->name, .datei = bis_text(""), .ist_fremd = r->ist_fremd,
            .eigen_ns = z->eigen_ns, .gesamt_ns = z->gesamt_ns, .proben = z->proben,
        };
        g32 spalte = 0;
        const SPF_ir_quelle_t* quelle = spf_ir_ort_auflösen(modul, r->ort, &eintrag.zeile, &spalte);
        if (quelle != NULL)
        {
            eintrag.datei = quelle->name;
        }
        erg->einträge[nächster++] = eintrag;
    }
    bis_bs_sperre_entsperren(&p->sperre);
    qsort(erg->einträge, (size_t)anzahl, sizeof(SPF_profil_eintrag_t), vm_profil_eintrag_vergleich);

    if (!aufgegeben)
    {
        bis_bs_sperre_zerstören(&p->sperre);
        bis_betriebssystem_speicher_freigeben(p->zähler);
        bis_betriebssystem_speicher_freigeben(p);
    }
}
