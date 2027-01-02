// Fäden in der VM (k/parallel-programming.md Abschnitt 6.1), eingebunden von vm.c.
//
// Jeder Faden ist ein Betriebssystemfaden mit eigenem Register- und Aufrufstapel. Seine lokalen
// Variablen und seine `umgebung` liegen in einem Bereich hinter dem Speicher des Hauptfadens,
// damit die Zugriffsprüfungen auch für ihn gelten.
//
// Alles, was ein aufgegebener Faden nach seiner Rückkehr noch berührt (Lauf, Fadeneintrag,
// VM-Speicher), stammt vom Betriebssystem und nicht aus dem Speicher des Aufrufers.

#define SPF_VM_FADEN_BEREICH     (64ULL * 1024ULL * 1024ULL)
#define SPF_VM_KONTINGENT        1000ULL
#define SPF_VM_KONTINGENT_GROSS  100000ULL // solange das Budget praktisch unbegrenzt ist
#define SPF_VM_FEHLERSTELLE_SPRÜNGE 3 // so viele liegen höchstens zwischen dem Holen der Adresse von `errno` und ihrer Benutzung
#define SPF_VM_AUFGEBEN_NS       2000000000ULL
#define SPF_VM_KENNUNG_FASER     UINT64_MAX // in `kennung` und `starter`; Fasern stehen nicht in `fäden`

// Ein Stück des Faserbereichs: umgebung und lokale Variablen einer Faser. Beendete geben es an die nächste weiter
typedef struct SPF_vm_faserblock_t SPF_vm_faserblock_t;
struct SPF_vm_faserblock_t
{
    SPF_vm_faserblock_t* danach; // im Vorrat des Laufs
    n64 versatz; // im VM-Speicher
    n64 größe;
    n64 belegt;
};

typedef enum SPF_vm_faden_zustand_e
{
    SPF_VM_FADEN_OFFEN,
    SPF_VM_FADEN_WIRD_ERWARTET,
    SPF_VM_FADEN_LOSGELÖST, // niemand wartet; endet spätestens mit `Ausführen`
    SPF_VM_FADEN_BEENDET,
} SPF_vm_faden_zustand_e;

struct SPF_vm_faden_t
{
    BIS_faden_t os;
    SPF_vm_lauf_t* lauf;
    n64 kennung; // 0: Hauptfaden
    n64 starter; // Kennung des Fadens, der ihn gestartet hat
    n32 index;   // `thread_index`: So heißt er in Meldungen und im Inspektor, auch als Faser
    n64 renn_platz; // seine Uhr in vm_datenrennen.c, 0: Hauptfaden
    SPF_vm_faden_zustand_e zustand;
    g32 im_fremden; // atomar: führt gerade C aus, danach prüft er zuerst das Abbruchzeichen
    g32 fertig; // die Fadenroutine ist zurückgekehrt (unter `lauf->sperre`)
    n64 block;  // Versatz des eigenen Bereichs im VM-Speicher
    n64 block_größe;
    n64 sp;
    n64 sp_grenze;
    n64 umgebung_adr;
    n64 daten;
    g32 routine_id;
    n64 kontingent; // noch zugeteilte Schritte
    n64 schritte;
    w32 ausgabe_gesperrt; // hält gerade `lauf->ausgabe_sperre` für ein mehrteiliges `#ausgabe`
    w32 ausgabe_geliehen; // `ausgabe_gesperrt` gilt ohne die Sperre: alle anderen Fäden stehen (spf_vm_ebene_rufen)
    SPF_vm_wert_t* reg_stapel;
    SPF_vm_rahmen_t* rahmen_stapel;
    SPF_vm_profil_faden_t* profil; // NULL: nicht messen; gehört dem Einstieg des Fadens
    // Nur Fasern (vm_faser.c). `sp_grenze` ist bei ihnen das Ende dessen, was belegt ist
    w32 ist_faser;
    w32 wechsel_fällig; // hat ihre Zeit verbraucht und gibt beim nächsten Sprung nach
    g32 sprünge_ohne_wechsel; // SPF_VM_FEHLERSTELLE_SPRÜNGE, seit sie die Adresse von `errno` geholt hat
    g32 zusammengehalten;     // > 0: wechselt nicht, auch wenn es fällig ist, und darf nicht warten
    SPF_vm_wert_t* reg_ende; // so weit sind die Stapel belegt
    SPF_vm_rahmen_t* rahmen_ende;
    n64 reg_belegt; // in Bytes
    n64 rahmen_belegt;
    SPF_vm_faserblock_t* faserblock;
    SPF_vm_faden_t* davor; // in `lauf->fasern`
    SPF_vm_faden_t* danach;
};

struct SPF_vm_lauf_t
{
    BIS_speicher_t* speicher; // Speicher des Aufrufers: nur unter `sperre` und nie nach einem Abbruch
    SPF_vm_programm_t* prog;
    n8* roh;
    n8* mem;
    n64 roh_größe;
    w32 roh_reserviert; // mit bis_bs_bereich_reservieren
    n64 mem_größe;      // samt Fadenbereich
    n64 bereich_anfang; // Beginn des Fadenbereichs = Ende des Hauptfaden-Speichers
    SPF_backend_optionen_t opt;
    BIS_sperre_t sperre;
    BIS_sperre_t ausgabe_sperre; // hält ein mehrteiliges `#ausgabe` zusammenhängend (Reihenfolge: ausgabe_sperre -> sperre)
    BIS_bedingung_t geändert;
    SPF_vm_faden_t** fäden; // Index = Kennung - 1; Einträge bleiben, um doppeltes Warten zu erkennen
    n64 anzahl;
    n64 platz;
    n64 rest_schritte;
    n64 verbraucht; // Schritte beendeter Fäden
    g32 abbruch;    // atomar gelesen
    w32 regulär;    // der Abbruch gilt nur losgelösten Fäden: `Ausführen` ist ohne Fehler zu Ende
    char meldung[512];
    SPF_backend_stelle_t stelle; // wo der erste Fehler auftrat
    w32* aufgegeben; // NULL oder wohin zu melden ist, dass ein Faden hängt und den Speicher weiter benutzt
    w32 gesteuert; // die Meldung kam schon von umgebung/panik_steuerung
    SPF_vm_jit_t jit;
    struct SPF_vm_rennen_t* rennen; // NULL: Datenrennen werden nicht geprüft
    SPF_vm_profil_t* profil; // NULL: nicht messen
    n32 index_folge;  // letzter vergebener `thread_index`, für Fäden und Fasern
    w32 mit_fasern;   // das Programm kann welche starten, und jemand kann an einer Adresse warten
    SPF_vm_bereiche_t faserbereich; // hinter `mem_größe`; leer, wenn es den Adressraum dafür nicht gibt
    n64 faser_frei;   // Versatz im VM-Speicher: ab hier ist er noch nie benutzt worden
    n64 faser_ende;
    SPF_vm_faserblock_t* faserblöcke; // Vorrat
    SPF_vm_faden_t* fasern; // alle, die leben
    n64 fasern_anzahl;
};

static n64
vm_faden_renn_platz(const SPF_vm_faden_t* faden)
{
    return faden != NULL ? faden->renn_platz : 0;
}

// Speicher, der außer dem des Laufs zu seinen Zugriffen gehört
static SPF_vm_bereiche_t*
vm_faden_bereiche(SPF_vm_faden_t* faden)
{
    return faden != NULL && faden->lauf->faserbereich.fasern != NULL ? &faden->lauf->faserbereich : NULL;
}

static w32
vm_lauf_abgebrochen(SPF_vm_lauf_t* lauf)
{
    return __atomic_load_n(&lauf->abbruch, __ATOMIC_ACQUIRE) != 0;
}

static w32
vm_faden_abgebrochen(const SPF_vm_faden_t* faden)
{
    return faden != NULL && vm_lauf_abgebrochen(faden->lauf);
}

static void vm_faser_in_c(SPF_vm_faden_t* faden, w32 in_c);

static void
vm_faden_im_fremden(SPF_vm_faden_t* faden, g32 wert)
{
    if (faden != NULL)
    {
        __atomic_store_n(&faden->im_fremden, wert, __ATOMIC_SEQ_CST);
        vm_faser_in_c(faden, wert != 0);
    }
}

// Sperrt bzw. entsperrt `ausgabe_sperre`, unter der ein `#ausgabe` zusammenhängend bleibt
static void
vm_lauf_ausgabe_sperren(SPF_vm_faden_t* faden)
{
    if (faden != NULL && !faden->ausgabe_gesperrt)
    {
        vm_faser_in_c(faden, true); // eine volle Leitung hält die Ausgabe auf, und mit ihr alle, die hier warten
        bis_bs_sperre_sperren(&faden->lauf->ausgabe_sperre);
        faden->ausgabe_gesperrt = true;
    }
}

static void
vm_lauf_ausgabe_freigeben(SPF_vm_faden_t* faden)
{
    if (faden != NULL && faden->ausgabe_gesperrt && !faden->ausgabe_geliehen)
    {
        faden->ausgabe_gesperrt = false;
        bis_bs_sperre_entsperren(&faden->lauf->ausgabe_sperre);
        vm_faser_in_c(faden, false);
    }
}

static void*
vm_lauf_anfordern(n64 größe)
{
    void* erg = bis_betriebssystem_speicher_anfordern((g64)größe);
    if (erg != NULL)
    {
        memset(erg, 0, (size_t)größe);
    }
    return erg;
}

// Nach dem letzten fängt die Folge wieder bei 1 an, 0 bleibt der Hauptfaden (unter `sperre`)
static n32
vm_lauf_index_neu(SPF_vm_lauf_t* lauf)
{
    lauf->index_folge = lauf->index_folge == UINT32_MAX ? 1 : lauf->index_folge + 1;
    return lauf->index_folge;
}

#include "spf/vm_datenrennen.c"
#include "spf/vm_faser.c"

// Erster Fehler gewinnt. Alle Fäden sehen das Abbruchzeichen beim nächsten Befehl.
static void
vm_lauf_fehler(SPF_vm_lauf_t* lauf, BIS_text_t meldung, SPF_backend_stelle_t stelle, w32 gesteuert)
{
    bis_bs_sperre_sperren(&lauf->sperre);
    w32 erster = !vm_lauf_abgebrochen(lauf);
    if (erster)
    {
        snprintf(lauf->meldung, sizeof(lauf->meldung), "%.*s", (int)meldung.größe,
            meldung.daten != NULL ? meldung.daten : "");
        lauf->stelle = stelle;
        lauf->gesteuert = gesteuert;
        __atomic_store_n(&lauf->abbruch, 1, __ATOMIC_RELEASE);
        bis_bs_bedingung_wecken_alle(&lauf->geändert);
    }
    w32 beenden = erster && lauf->opt.beende_prozess && (lauf->anzahl > 0 || lauf->fasern_anzahl > 0);
    bis_bs_sperre_entsperren(&lauf->sperre);
    if (erster && !beenden)
    {
        vm_fasern_wecken(lauf);
    }

    if (beenden)
    {
        if (lauf->opt.ausgabe != NULL)
        {
            fflush(lauf->opt.ausgabe);
        }
        if (!gesteuert)
        {
            spf_vm_fehler_ausgeben(bis_text(lauf->meldung), stelle, stderr);
        }
        fflush(stdout);
        fflush(stderr);
        _Exit(1);
    }
}

// Holt die nächste Portion aus dem gemeinsamen Schrittbudget
static w32
vm_lauf_kontingent(SPF_vm_faden_t* faden)
{
    SPF_vm_lauf_t* lauf = faden->lauf;
    bis_bs_sperre_sperren(&lauf->sperre);
    n64 portion = lauf->rest_schritte > UINT64_MAX / 2 ? SPF_VM_KONTINGENT_GROSS : SPF_VM_KONTINGENT;
    if (portion > lauf->rest_schritte)
    {
        portion = lauf->rest_schritte;
    }
    lauf->rest_schritte -= portion;
    bis_bs_sperre_entsperren(&lauf->sperre);
    faden->kontingent = portion;
    faden->wechsel_fällig = faden->ist_faser;
    return portion > 0;
}

static void
vm_faden_stapel_freigeben(SPF_vm_faden_t* faden)
{
    bis_betriebssystem_speicher_freigeben(faden->reg_stapel);
    bis_betriebssystem_speicher_freigeben(faden->rahmen_stapel);
    faden->reg_stapel = NULL;
    faden->rahmen_stapel = NULL;
}

static w32
vm_faden_stapel_anlegen(SPF_vm_faden_t* faden)
{
    faden->reg_stapel = (SPF_vm_wert_t*)vm_lauf_anfordern(
        (n64)SPF_VM_REGISTER_STAPEL_GRÖSSE * (n64)sizeof(SPF_vm_wert_t));
    faden->rahmen_stapel = (SPF_vm_rahmen_t*)vm_lauf_anfordern(
        (n64)SPF_VM_MAX_AUFRUF_TIEFE * (n64)sizeof(SPF_vm_rahmen_t));
    if (faden->reg_stapel == NULL || faden->rahmen_stapel == NULL)
    {
        vm_faden_stapel_freigeben(faden);
        return false;
    }
    return true;
}

static void
vm_faden_einstieg(void* kontext)
{
    SPF_vm_faden_t* faden = (SPF_vm_faden_t*)kontext;
    SPF_vm_lauf_t* lauf = faden->lauf;
    SPF_vm_wert_t argument = { .n = faden->daten };
    SPF_vm_profil_faden_t profil = {0};
    if (lauf->profil != NULL)
    {
        faden->profil = &profil;
        vm_profil_anmelden(lauf->profil, faden->profil, faden->rahmen_stapel);
    }

    SPF_backend_ergebnis_t erg = vm_routine_ausführen_intern(
        lauf->speicher, lauf->prog, faden->routine_id, lauf->mem, lauf->mem_größe, &faden->sp,
        faden->umgebung_adr, faden->reg_stapel, faden->rahmen_stapel,
        0, &faden->schritte, &lauf->opt, faden, &argument);
    if (faden->profil != NULL)
    {
        vm_profil_abmelden(faden->profil);
        faden->profil = NULL;
    }
    vm_lauf_ausgabe_freigeben(faden);

    if (!erg.erfolgreich && !vm_lauf_abgebrochen(lauf))
    {
        vm_lauf_fehler(lauf, erg.fehler_text, erg.fehler_stelle, erg.panik_gesteuert);
    }

    bis_bs_sperre_sperren(&lauf->sperre);
    lauf->verbraucht += faden->schritte;
    faden->fertig = true;
    bis_bs_bedingung_wecken_alle(&lauf->geändert);
    bis_bs_sperre_entsperren(&lauf->sperre);
}

// Räumt einen Faden ab, dessen Routine zurückgekehrt ist (unter `sperre`)
static void
vm_faden_abräumen(SPF_vm_faden_t* faden)
{
    bis_bs_faden_warten(&faden->os);
    faden->zustand = SPF_VM_FADEN_BEENDET;
    vm_rennen_beenden(faden->lauf->rennen, faden->renn_platz);
    vm_faden_stapel_freigeben(faden);
}

// Ob er selbst oder einer der Fäden, von denen er abstammt, losgelöst ist und noch läuft oder ob ihn eine Faser gestartet
// hat (unter `sperre`)
static w32
vm_faden_gehört_losgelöstem(const SPF_vm_lauf_t* lauf, const SPF_vm_faden_t* faden)
{
    while (faden->zustand != SPF_VM_FADEN_LOSGELÖST)
    {
        if (faden->starter == 0)
        {
            return false;
        }
        if (faden->starter == SPF_VM_KENNUNG_FASER)
        {
            return true;
        }
        faden = lauf->fäden[faden->starter - 1];
    }
    return true;
}

// Erste Lücke der Länge `größe` im Fadenbereich (unter `sperre`); 0: kein Platz
static n64
vm_faden_block_suchen(const SPF_vm_lauf_t* lauf, n64 größe)
{
    n64 anfang = lauf->bereich_anfang;
    n64 ende = lauf->mem_größe;
    for (w32 verschoben = true; verschoben;)
    {
        verschoben = false;
        for (n64 i = 0; i < lauf->anzahl; ++i)
        {
            const SPF_vm_faden_t* f = lauf->fäden[i];
            if (f->zustand != SPF_VM_FADEN_BEENDET &&
                anfang < f->block + f->block_größe && f->block < anfang + größe)
            {
                anfang = f->block + f->block_größe;
                verschoben = true;
            }
        }
    }
    return größe <= ende && anfang <= ende - größe ? anfang : 0;
}

// Liefert in `kennung` die Nummer des Fadens (ab 1) oder 0, wenn er nicht starten konnte.
// Rückgabe NULL oder die Meldung eines Laufzeitfehlers.
static const char*
vm_faden_starten(
    SPF_vm_faden_t* aufrufer, n64 routine_wert, n64 daten, n64 stapel_größe, n64 umgebung_adr, n64* kennung)
{
    SPF_vm_lauf_t* lauf = aufrufer->lauf;
    *kennung = 0;

    if ((routine_wert & SPF_VM_ROUTINENWERT) == 0)
    {
        return "VM: Faden mit leerem Routinenwert gestartet";
    }
    n64 routine_id = routine_wert & ~SPF_VM_ROUTINENWERT;
    if (routine_id >= bis_sf_anzahl(&lauf->prog->routinen))
    {
        return "VM: Ungültige Routine für einen Faden";
    }

    n64 größe = stapel_größe < 4096 ? 4096 : stapel_größe;
    n64 umg_größe = lauf->prog->umgebung_größe > 0 ? (n64)lauf->prog->umgebung_größe : 64;
    n64 umg_platz = vm_ausrichten(umg_größe, 16);
    if (größe > SPF_VM_FADEN_BEREICH)
    {
        return NULL;
    }
    n64 block_größe = umg_platz + vm_ausrichten(größe, 16);

    const n8* umg_quelle = vm_bereich(lauf->mem, lauf->opt.fremd != NULL ? SPF_VM_OHNE_GRENZE : lauf->mem_größe,
        vm_faden_bereiche(aufrufer), umgebung_adr, umg_größe);
    if (umg_quelle == NULL)
    {
        return "VM: Ungültige umgebung beim Start eines Fadens";
    }

    SPF_vm_faden_t* faden = (SPF_vm_faden_t*)vm_lauf_anfordern(sizeof(SPF_vm_faden_t));
    if (faden == NULL || !vm_faden_stapel_anlegen(faden))
    {
        bis_betriebssystem_speicher_freigeben(faden);
        return NULL;
    }

    w32 gestartet = false;
    bis_bs_sperre_sperren(&lauf->sperre);
    if (lauf->anzahl == lauf->platz)
    {
        n64 platz = lauf->platz > 0 ? lauf->platz * 2 : 16;
        SPF_vm_faden_t** mehr = (SPF_vm_faden_t**)vm_lauf_anfordern(platz * sizeof(SPF_vm_faden_t*));
        if (mehr != NULL)
        {
            if (lauf->anzahl > 0)
            {
                memcpy(mehr, lauf->fäden, (size_t)lauf->anzahl * sizeof(SPF_vm_faden_t*));
            }
            bis_betriebssystem_speicher_freigeben(lauf->fäden);
            lauf->fäden = mehr;
            lauf->platz = platz;
        }
    }
    for (n64 i = 0; i < lauf->anzahl; ++i)
    {
        if (lauf->fäden[i]->zustand == SPF_VM_FADEN_LOSGELÖST && lauf->fäden[i]->fertig)
        {
            vm_faden_abräumen(lauf->fäden[i]);
        }
    }
    n64 block = lauf->anzahl < lauf->platz ? vm_faden_block_suchen(lauf, block_größe) : 0;
    if (block != 0 && !vm_lauf_abgebrochen(lauf))
    {
        faden->lauf = lauf;
        faden->kennung = lauf->anzahl + 1;
        faden->starter = aufrufer->kennung;
        faden->zustand = SPF_VM_FADEN_OFFEN;
        faden->block = block;
        faden->block_größe = block_größe;
        faden->routine_id = (g32)routine_id;
        faden->daten = daten;
        faden->umgebung_adr = vm_adresse(lauf->mem, block);
        faden->sp = block + umg_platz;
        faden->sp_grenze = block + block_größe;

        // Kopie der umgebung vom Startzeitpunkt: eigener thread_index, den Rest wie beim Aufrufer
        n8* umg = lauf->mem + block;
        memcpy(umg, umg_quelle, (size_t)umg_größe);
        faden->index = vm_lauf_index_neu(lauf);
        memcpy(umg, &faden->index, sizeof(faden->index));

        vm_rennen_vergessen(lauf->rennen, vm_adresse(lauf->mem, block), block_größe);
        faden->renn_platz = vm_rennen_starten(lauf->rennen, aufrufer->renn_platz, faden->index, false);

        // Vor dem Start eintragen: der neue Faden sieht sich selbst
        lauf->fäden[lauf->anzahl++] = faden;
        gestartet = bis_bs_faden_starten(&faden->os, vm_faden_einstieg, faden);
        if (!gestartet)
        {
            vm_rennen_beenden(lauf->rennen, faden->renn_platz);
            lauf->anzahl -= 1;
        }
    }
    bis_bs_sperre_entsperren(&lauf->sperre);

    if (!gestartet)
    {
        vm_faden_stapel_freigeben(faden);
        bis_betriebssystem_speicher_freigeben(faden);
        return NULL;
    }
    *kennung = faden->kennung;
    return NULL;
}

// Auch für Läufe ohne Fäden: Dort kann keiner gestartet sein
#define SPF_VM_MELDUNG_WARTEN_UNGESTARTET   "VM: Warten auf einen Faden, der nie gestartet wurde"
#define SPF_VM_MELDUNG_LOSLÖSEN_UNGESTARTET "VM: Loslösen eines Fadens, der nie gestartet wurde"

// NULL oder die Meldung eines Laufzeitfehlers. Bei einem Abbruch kehrt sie ohne Warten zurück.
static const char*
vm_faden_warten(SPF_vm_faden_t* aufrufer, n64 kennung)
{
    SPF_vm_lauf_t* lauf = aufrufer->lauf;
    const char* fehler = NULL;

    bis_bs_sperre_sperren(&lauf->sperre);
    SPF_vm_faden_t* faden = (kennung > 0 && kennung <= lauf->anzahl) ? lauf->fäden[kennung - 1] : NULL;
    if (faden == NULL)
    {
        fehler = SPF_VM_MELDUNG_WARTEN_UNGESTARTET;
    }
    else if (kennung == aufrufer->kennung)
    {
        fehler = "VM: Ein Faden kann nicht auf sich selbst warten";
    }
    else if (faden->zustand == SPF_VM_FADEN_LOSGELÖST)
    {
        fehler = "VM: Warten auf einen losgelösten Faden";
    }
    else if (faden->zustand != SPF_VM_FADEN_OFFEN)
    {
        fehler = "VM: Auf diesen Faden wurde schon gewartet";
    }
    else
    {
        faden->zustand = SPF_VM_FADEN_WIRD_ERWARTET;
        while (!faden->fertig && !vm_lauf_abgebrochen(lauf))
        {
            bis_bs_bedingung_warten(&lauf->geändert, &lauf->sperre);
        }
    }
    w32 fertig = fehler == NULL && faden->fertig;
    bis_bs_sperre_entsperren(&lauf->sperre);

    if (fertig)
    {
        bis_bs_faden_warten(&faden->os);
        vm_rennen_warten(lauf->rennen, aufrufer->renn_platz, faden->renn_platz);
        bis_bs_sperre_sperren(&lauf->sperre);
        faden->zustand = SPF_VM_FADEN_BEENDET;
        bis_bs_sperre_entsperren(&lauf->sperre);
        vm_faden_stapel_freigeben(faden);
    }
    return fehler;
}

// NULL oder die Meldung eines Laufzeitfehlers
static const char*
vm_faden_loslösen(SPF_vm_lauf_t* lauf, n64 kennung)
{
    const char* fehler = NULL;
    bis_bs_sperre_sperren(&lauf->sperre);
    SPF_vm_faden_t* faden = (kennung > 0 && kennung <= lauf->anzahl) ? lauf->fäden[kennung - 1] : NULL;
    if (faden == NULL)
    {
        fehler = SPF_VM_MELDUNG_LOSLÖSEN_UNGESTARTET;
    }
    else if (faden->zustand != SPF_VM_FADEN_OFFEN)
    {
        fehler = "VM: Dieser Faden ist schon losgelöst, oder es wurde auf ihn gewartet";
    }
    else
    {
        faden->zustand = SPF_VM_FADEN_LOSGELÖST;
        if (faden->fertig)
        {
            vm_faden_abräumen(faden);
        }
    }
    bis_bs_sperre_entsperren(&lauf->sperre);
    return fehler;
}

// Speicher für `größe` Bytes und die Ausrichtung, dahinter SPF_VM_FASER_BEREICH, wenn `mit_fasern` und wenn es den Adressraum
// dafür gibt; `reserviert` sagt das. Genullt
static n8*
vm_speicher_mit_fasern(n64 größe, w32 mit_fasern, w32* reserviert, n64* roh_größe)
{
    n64 vorn = vm_ausrichten(größe + SPF_VM_AUSRICHTUNG, SPF_VM_AUSRICHTUNG);
    *reserviert = false;
    *roh_größe = vorn + SPF_VM_FASER_BEREICH;
    n8* erg = mit_fasern ? (n8*)bis_bs_bereich_reservieren(*roh_größe) : NULL;
    if (erg != NULL && bis_bs_bereich_belegen(erg, vorn))
    {
        *reserviert = true;
        return erg;
    }
    bis_bs_bereich_freigeben(erg, *roh_größe);
    *roh_größe = vorn;
    return (n8*)bis_betriebssystem_speicher_anfordern((g64)vorn);
}

static void
vm_speicher_mit_fasern_freigeben(n8* roh, n64 roh_größe, w32 reserviert)
{
    if (reserviert)
    {
        bis_bs_bereich_freigeben(roh, roh_größe);
    }
    else
    {
        bis_betriebssystem_speicher_freigeben(roh);
    }
}

static SPF_vm_lauf_t*
vm_lauf_erstellen(
    BIS_speicher_t* speicher, SPF_vm_programm_t* prog, SPF_backend_optionen_t optionen,
    n8* mem, // NULL: eigener Speicher, sonst der einer Sitzung, schon belegt und mit Platz für SPF_VM_FADEN_BEREICH dahinter
    n64 haupt_größe, n64 max_schritte,
    w32 mit_fasern,
    w32 faserbereich) // nur mit `mem`: Dahinter ist auch SPF_VM_FASER_BEREICH reserviert
{
    SPF_vm_lauf_t* lauf = (SPF_vm_lauf_t*)vm_lauf_anfordern(sizeof(SPF_vm_lauf_t));
    if (lauf == NULL)
    {
        return NULL;
    }
    lauf->speicher = speicher;
    lauf->prog = prog;
    lauf->opt = optionen;
    lauf->bereich_anfang = vm_ausrichten(haupt_größe, 16);
    lauf->mem_größe = lauf->bereich_anfang + SPF_VM_FADEN_BEREICH;
    lauf->mit_fasern = mit_fasern;
    lauf->rest_schritte = max_schritte;
    // Das Betriebssystem liefert genullten Speicher; im Fadenbereich nullt ALLOKA, was ein Faden benutzt
    lauf->mem = mem;
    if (mem == NULL)
    {
        lauf->roh = vm_speicher_mit_fasern(lauf->mem_größe, mit_fasern, &faserbereich, &lauf->roh_größe);
        lauf->roh_reserviert = faserbereich;
        if (lauf->roh == NULL)
        {
            bis_betriebssystem_speicher_freigeben(lauf);
            return NULL;
        }
        lauf->mem = lauf->roh + (SPF_VM_AUSRICHTUNG - (uintptr_t)lauf->roh % SPF_VM_AUSRICHTUNG) % SPF_VM_AUSRICHTUNG;
    }
    if (mit_fasern && faserbereich)
    {
        lauf->faserbereich.faser_seiten = (const n8*)vm_lauf_anfordern(SPF_VM_FASER_BEREICH / SPF_VM_FASER_SEITE);
    }
    if (lauf->faserbereich.faser_seiten != NULL)
    {
        lauf->faser_frei = vm_ausrichten(lauf->mem_größe, SPF_VM_FASER_SEITE);
        lauf->faser_ende = lauf->faser_frei + SPF_VM_FASER_BEREICH - SPF_VM_FASER_SEITE;
        lauf->faserbereich.fasern = lauf->mem + lauf->faser_frei;
        lauf->faserbereich.faser_größe = lauf->faser_ende - lauf->faser_frei;
    }
    bis_bs_sperre_init(&lauf->sperre);
    bis_bs_sperre_init(&lauf->ausgabe_sperre);
    bis_bs_bedingung_init(&lauf->geändert);
    if (optionen.datenrennen)
    {
        lauf->rennen = vm_rennen_erstellen(
            prog, optionen.warnung_ausgabe != NULL ? optionen.warnung_ausgabe : stderr);
        if (lauf->rennen == NULL)
        {
            vm_speicher_mit_fasern_freigeben(lauf->roh, lauf->roh_größe, lauf->roh_reserviert);
            bis_betriebssystem_speicher_freigeben((void*)(uintptr_t)lauf->faserbereich.faser_seiten);
            bis_betriebssystem_speicher_freigeben(lauf);
            return NULL;
        }
    }
    lauf->opt.jit = NULL;
    if (!optionen.ohne_jit)
    {
        vm_jit_init(&lauf->jit, prog, lauf->mem, lauf->mem_größe, &optionen, true);
        lauf->opt.jit = &lauf->jit;
        lauf->jit.mit_fasern = mit_fasern;
    }
    return lauf;
}

// Wartet nach einem Abbruch höchstens bis `frist` auf den Faden; unwahr: er hängt noch. Endet das Programm regulär,
// hält ein losgelöster Faden, der gerade in C wartet, es nicht auf.
static w32
vm_faden_abfangen(SPF_vm_faden_t* faden, n64 frist)
{
    BIS_betriebssystem_t bs = bis_bs();
    for (;;)
    {
        bis_bs_sperre_sperren(&faden->lauf->sperre);
        w32 fertig = faden->fertig;
        bis_bs_sperre_entsperren(&faden->lauf->sperre);
        if (fertig)
        {
            return true;
        }
        if (bis_bs_zeit_ns(&bs) >= frist ||
            (faden->lauf->regulär && __atomic_load_n(&faden->im_fremden, __ATOMIC_SEQ_CST) != 0))
        {
            return false;
        }
        bis_bs_schlafen_ms(1);
    }
}

// Räumt den Lauf ab. Hängende Fäden werden aufgegeben; dann bleibt alles absichtlich belegt.
static void
vm_lauf_abschließen(SPF_vm_lauf_t* lauf, w32 haupt_aufgegeben)
{
    BIS_betriebssystem_t bs = bis_bs();
    n64 frist = bis_bs_zeit_ns(&bs) + SPF_VM_AUFGEBEN_NS;
    w32 aufgegeben = haupt_aufgegeben;

    // `anzahl` wächst nach dem Abbruch nicht mehr; ohne Abbruch ist auf alle gewartet worden
    for (n64 i = 0; i < lauf->anzahl; ++i)
    {
        SPF_vm_faden_t* faden = lauf->fäden[i];
        if (faden->zustand == SPF_VM_FADEN_BEENDET)
        {
            continue;
        }
        if (!vm_faden_abfangen(faden, frist))
        {
            aufgegeben = true;
            continue;
        }
        bis_bs_faden_warten(&faden->os);
        faden->zustand = SPF_VM_FADEN_BEENDET;
        vm_faden_stapel_freigeben(faden);
    }

    // Auch wenn schon ein Faden hängt: So viele wie möglich sollen ihren Arbeiterfaden hergeben
    aufgegeben = !vm_fasern_abfangen(lauf, frist) || aufgegeben;
    aufgegeben = !vm_fasern_netz_abbrechen(lauf) || aufgegeben;

    if (aufgegeben)
    {
        spf_fremd_behalten(lauf->opt.fremd);
        if (lauf->aufgegeben != NULL)
        {
            *lauf->aufgegeben = true;
        }
        if (lauf->opt.inspektion != NULL)
        {
            lauf->opt.inspektion->aufgegeben = true;
        }
        return;
    }
    for (n64 i = 0; i < lauf->anzahl; ++i)
    {
        bis_betriebssystem_speicher_freigeben(lauf->fäden[i]);
    }
    bis_betriebssystem_speicher_freigeben(lauf->fäden);
    vm_jit_freigeben(lauf->opt.jit);
    vm_rennen_freigeben(lauf->rennen);
    bis_bs_bedingung_zerstören(&lauf->geändert);
    bis_bs_sperre_zerstören(&lauf->ausgabe_sperre);
    bis_bs_sperre_zerstören(&lauf->sperre);
    for (SPF_vm_faserblock_t* b = lauf->faserblöcke; b != NULL;)
    {
        SPF_vm_faserblock_t* danach = b->danach;
        free(b);
        b = danach;
    }
    bis_betriebssystem_speicher_freigeben((void*)(uintptr_t)lauf->faserbereich.faser_seiten);
    vm_speicher_mit_fasern_freigeben(lauf->roh, lauf->roh_größe, lauf->roh_reserviert);
    bis_betriebssystem_speicher_freigeben(lauf);
}

// --- Faden einer Sitzung -----------------------------------------------------------------------

// Führt alle Eingaben einer Sitzung aus. C merkt sich manches je Faden: wer eine pthread_rwlock_t zum Schreiben gesperrt
// hat, `errno`, unter Windows die Fenster. Mit einem eigenen Faden je Eingabe passte das in der nächsten nicht mehr.
typedef struct SPF_vm_sitzungsfaden_t
{
    BIS_faden_t os;
    BIS_sperre_t sperre;
    BIS_bedingung_t geändert;
    BIS_faden_fn aufgabe; // NULL: wartet auf die nächste
    void* kontext;
    w32 beenden; // nach der laufenden Aufgabe
} SPF_vm_sitzungsfaden_t;

static void
vm_sitzungsfaden_einstieg(void* kontext)
{
    SPF_vm_sitzungsfaden_t* f = (SPF_vm_sitzungsfaden_t*)kontext;
    bis_bs_sperre_sperren(&f->sperre);
    for (;;)
    {
        while (f->aufgabe == NULL && !f->beenden)
        {
            bis_bs_bedingung_warten(&f->geändert, &f->sperre);
        }
        if (f->aufgabe == NULL)
        {
            break;
        }
        bis_bs_sperre_entsperren(&f->sperre);
        f->aufgabe(f->kontext);
        bis_bs_sperre_sperren(&f->sperre);
        f->aufgabe = NULL;
        bis_bs_bedingung_wecken_alle(&f->geändert);
    }
    bis_bs_sperre_entsperren(&f->sperre);
}

// NULL: Es gibt keine Fäden oder keinen mehr
static SPF_vm_sitzungsfaden_t*
vm_sitzungsfaden_starten(void)
{
    SPF_vm_sitzungsfaden_t* f = bis_bs_hat_fäden()
        ? (SPF_vm_sitzungsfaden_t*)vm_lauf_anfordern(sizeof(SPF_vm_sitzungsfaden_t)) : NULL;
    if (f == NULL)
    {
        return NULL;
    }
    bis_bs_sperre_init(&f->sperre);
    bis_bs_bedingung_init(&f->geändert);
    if (!bis_bs_faden_starten(&f->os, vm_sitzungsfaden_einstieg, f))
    {
        bis_bs_bedingung_zerstören(&f->geändert);
        bis_bs_sperre_zerstören(&f->sperre);
        bis_betriebssystem_speicher_freigeben(f);
        return NULL;
    }
    return f;
}

// Die vorige Aufgabe muss fertig sein
static void
vm_sitzungsfaden_geben(SPF_vm_sitzungsfaden_t* f, BIS_faden_fn aufgabe, void* kontext)
{
    bis_bs_sperre_sperren(&f->sperre);
    f->kontext = kontext;
    f->aufgabe = aufgabe;
    bis_bs_bedingung_wecken_alle(&f->geändert);
    bis_bs_sperre_entsperren(&f->sperre);
}

static void
vm_sitzungsfaden_warten(SPF_vm_sitzungsfaden_t* f)
{
    bis_bs_sperre_sperren(&f->sperre);
    while (f->aufgabe != NULL)
    {
        bis_bs_bedingung_warten(&f->geändert, &f->sperre);
    }
    bis_bs_sperre_entsperren(&f->sperre);
}

// Steckt er noch in einer Aufgabe, endet er danach von selbst, und `f` bleibt absichtlich belegt
static void
vm_sitzungsfaden_beenden(SPF_vm_sitzungsfaden_t* f)
{
    if (f == NULL)
    {
        return;
    }
    bis_bs_sperre_sperren(&f->sperre);
    w32 hängt = f->aufgabe != NULL;
    f->beenden = true;
    bis_bs_bedingung_wecken_alle(&f->geändert);
    bis_bs_sperre_entsperren(&f->sperre);
    if (hängt)
    {
        return;
    }
    bis_bs_faden_warten(&f->os);
    bis_bs_bedingung_zerstören(&f->geändert);
    bis_bs_sperre_zerstören(&f->sperre);
    bis_betriebssystem_speicher_freigeben(f);
}

static w32
vm_sitzungsfaden_hängt(SPF_vm_sitzungsfaden_t* f)
{
    bis_bs_sperre_sperren(&f->sperre);
    w32 erg = f->aufgabe != NULL;
    bis_bs_sperre_entsperren(&f->sperre);
    return erg;
}

// --- Hauptfaden eines Laufs mit Fäden ----------------------------------------------------------

typedef struct SPF_vm_haupt_t
{
    SPF_vm_faden_t faden;
    g32 init_id;
    g32 start_id;
    SPF_backend_ergebnis_t ergebnis;
} SPF_vm_haupt_t;

static void
vm_haupt_einstieg(void* kontext)
{
    SPF_vm_haupt_t* haupt = (SPF_vm_haupt_t*)kontext;
    SPF_vm_faden_t* faden = &haupt->faden;
    SPF_vm_lauf_t* lauf = faden->lauf;
    n64 sp = faden->sp;
    SPF_vm_profil_faden_t profil = {0};
    if (lauf->profil != NULL)
    {
        faden->profil = &profil;
        vm_profil_anmelden(lauf->profil, faden->profil, faden->rahmen_stapel);
    }

    SPF_backend_ergebnis_t erg = { .erfolgreich = true };
    if (haupt->init_id != SPF_IR_ROUTINE_UNGÜLTIG && haupt->init_id != haupt->start_id)
    {
        erg = vm_routine_ausführen_intern(
            lauf->speicher, lauf->prog, haupt->init_id, lauf->mem, lauf->mem_größe, &sp, faden->umgebung_adr,
            faden->reg_stapel, faden->rahmen_stapel, 0, &faden->schritte, &lauf->opt, faden, NULL);
    }
    if (erg.erfolgreich)
    {
        erg = vm_routine_ausführen_intern(
            lauf->speicher, lauf->prog, haupt->start_id, lauf->mem, lauf->mem_größe, &sp, faden->umgebung_adr,
            faden->reg_stapel, faden->rahmen_stapel, 0, &faden->schritte, &lauf->opt, faden, NULL);
    }
    if (faden->profil != NULL)
    {
        vm_profil_abmelden(faden->profil);
        faden->profil = NULL;
    }
    vm_lauf_ausgabe_freigeben(faden);

    if (erg.erfolgreich && !vm_lauf_abgebrochen(lauf))
    {
        // Beim Ende von `Ausführen` muss auf jeden Faden gewartet worden sein, außer er ist losgelöst
        bis_bs_sperre_sperren(&lauf->sperre);
        w32 offen = false;
        w32 losgelöst = lauf->fasern_anzahl > 0; // auf Fasern wartet niemand
        for (n64 i = 0; i < lauf->anzahl; ++i)
        {
            const SPF_vm_faden_t* f = lauf->fäden[i];
            w32 gehört = vm_faden_gehört_losgelöstem(lauf, f);
            offen = offen || (f->zustand != SPF_VM_FADEN_BEENDET && !gehört);
            losgelöst = losgelöst || (gehört && !f->fertig);
        }
        if (losgelöst && !offen && !vm_lauf_abgebrochen(lauf))
        {
            lauf->regulär = true;
            __atomic_store_n(&lauf->abbruch, 1, __ATOMIC_SEQ_CST);
            bis_bs_bedingung_wecken_alle(&lauf->geändert);
        }
        bis_bs_sperre_entsperren(&lauf->sperre);
        if (lauf->regulär)
        {
            vm_fasern_wecken(lauf);
        }
        if (offen)
        {
            vm_lauf_fehler(lauf, bis_text("VM: Das Programm endet, ohne auf alle Fäden gewartet zu haben"),
                (SPF_backend_stelle_t){0}, false);
        }
    }
    else if (!erg.erfolgreich && !vm_lauf_abgebrochen(lauf))
    {
        vm_lauf_fehler(lauf, erg.fehler_text, erg.fehler_stelle, erg.panik_gesteuert);
    }

    bis_bs_sperre_sperren(&lauf->sperre);
    haupt->ergebnis = erg;
    faden->fertig = true;
    bis_bs_bedingung_wecken_alle(&lauf->geändert);
    bis_bs_sperre_entsperren(&lauf->sperre);
}

// Führt einen fertig vorbereiteten Lauf aus und räumt ihn ab. Für REPL und Bibliothek läuft auch
// `Ausführen` in einem eigenen Faden, damit selbst ein hängender Hauptfaden aufgegeben werden kann.
// Mit `sitzungsfaden` in diesem; danach hängt er vielleicht.
static SPF_backend_ergebnis_t
vm_lauf_ausführen(SPF_vm_lauf_t* lauf, g32 start_id, n64 sp, n64 umgebung_adr, SPF_vm_sitzungsfaden_t* sitzungsfaden)
{
    SPF_backend_ergebnis_t erg = { .erfolgreich = false, .fehler_text = bis_text("VM: Kein Speicher für Fäden") };
    BIS_speicher_t* speicher = lauf->speicher;

    SPF_vm_haupt_t* haupt = (SPF_vm_haupt_t*)vm_lauf_anfordern(sizeof(SPF_vm_haupt_t));
    if (haupt == NULL || !vm_faden_stapel_anlegen(&haupt->faden))
    {
        bis_betriebssystem_speicher_freigeben(haupt);
        vm_lauf_abschließen(lauf, false);
        return erg;
    }
    haupt->faden.lauf = lauf;
    haupt->faden.sp = sp;
    haupt->faden.sp_grenze = lauf->bereich_anfang;
    haupt->faden.umgebung_adr = umgebung_adr;
    haupt->init_id = lauf->prog->init_routine_id;
    haupt->start_id = start_id;

    w32 aufgegeben = false;
    if (sitzungsfaden != NULL)
    {
        vm_sitzungsfaden_geben(sitzungsfaden, vm_haupt_einstieg, haupt);
    }
    if (sitzungsfaden == NULL &&
        (lauf->opt.beende_prozess || !bis_bs_faden_starten(&haupt->faden.os, vm_haupt_einstieg, haupt)))
    {
        vm_haupt_einstieg(haupt);
    }
    else
    {
        bis_bs_sperre_sperren(&lauf->sperre);
        while (!haupt->faden.fertig && (!vm_lauf_abgebrochen(lauf) || lauf->regulär))
        {
            bis_bs_bedingung_warten(&lauf->geändert, &lauf->sperre);
        }
        bis_bs_sperre_entsperren(&lauf->sperre);

        BIS_betriebssystem_t bs = bis_bs();
        aufgegeben = !vm_faden_abfangen(&haupt->faden, bis_bs_zeit_ns(&bs) + SPF_VM_AUFGEBEN_NS);
        if (!aufgegeben && sitzungsfaden != NULL)
        {
            vm_sitzungsfaden_warten(sitzungsfaden);
        }
        else if (!aufgegeben)
        {
            bis_bs_faden_warten(&haupt->faden.os);
        }
    }

    bis_bs_sperre_sperren(&lauf->sperre);
    if (!aufgegeben)
    {
        erg = haupt->ergebnis;
    }
    n64 schritte = lauf->verbraucht + haupt->faden.schritte;
    if (vm_lauf_abgebrochen(lauf) && !lauf->regulär)
    {
        size_t länge = strlen(lauf->meldung);
        char* kopie = (char*)speicher->Anfordern(speicher, (g64)länge + 1);
        memcpy(kopie, lauf->meldung, länge + 1);
        erg.erfolgreich = false;
        erg.fehler_text = bis_text(kopie);
        erg.fehler_stelle = lauf->stelle;
        erg.panik_gesteuert = lauf->gesteuert;
    }
    bis_bs_sperre_entsperren(&lauf->sperre);
    erg.schritte_ausgeführt = schritte;
    erg.jit_routinen = vm_jit_anzahl(lauf->opt.jit);
    if (lauf->rennen != NULL)
    {
        vm_rennen_ergebnis(lauf->rennen, &erg);
    }

    if (!aufgegeben)
    {
        vm_faden_stapel_freigeben(&haupt->faden);
    }
    vm_lauf_abschließen(lauf, aufgegeben);
    if (!aufgegeben)
    {
        bis_betriebssystem_speicher_freigeben(haupt);
    }
    return erg;
}
