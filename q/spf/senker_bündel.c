// Operatoren und Methoden von `Bündel` und `Maske` (k/bündel.md; Teil von spf/senker.c). Beides wird am Ort zu
// IR-Befehlen, ein Aufruf bleibt auch ohne Optimierer nicht übrig. Was der Prozessor nicht in einem Befehl kann und
// selten ist, zerlegt schon der Senker: VM und Backend sehen dieselbe Zerlegung.

static g32
senker_bündel_konst(SPF_senker_t* s, SPF_ir_typ_e typ, SPF_ir_bündel_t b)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_KONST_BÜNDEL,
        .typ = typ,
        .op1 = SPF_IR_WERT_UNGÜLTIG,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = (g64)b.teil[0],
        .ganz_hoch = (g64)b.teil[1],
    };
    return senker_emit(s, a, true);
}

static g32
senker_bündel_alle(SPF_senker_t* s, g32 zahl, SPF_ir_typ_e typ)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_BÜNDEL_ALLE,
        .typ = typ,
        .op1 = senker_wert_anpassen(s, zahl, spf_ir_typ_bahn(typ)),
        .op2 = SPF_IR_WERT_UNGÜLTIG,
    };
    return senker_emit(s, a, true);
}

static g32
senker_bündel_alle_ganz(SPF_senker_t* s, g64 zahl, SPF_ir_typ_e typ)
{
    SPF_ir_bündel_t b = { .teil = { 0, 0 } };
    for (g32 i = 0; i < spf_ir_typ_bahnen(spf_ir_typ_hälfte(typ)); ++i)
    {
        spf_ir_bündel_bahn_ganz_setzen(&b, spf_ir_typ_bahn(typ), i, zahl);
    }
    return senker_bündel_konst(s, typ, b);
}

static g32
senker_bündel_rechnen(SPF_senker_t* s, SPF_bündel_rechnung_e rechnung, SPF_ir_typ_e typ, g32 a, g32 b)
{
    SPF_ir_anweisung_t anw = {
        .op = SPF_IR_OP_BÜNDEL_RECHNEN,
        .typ = typ,
        .op1 = a,
        .op2 = b,
        .ganz_wert = (g64)rechnung,
    };
    return senker_emit(s, anw, true);
}

static g32
senker_bündel_umdeuten(SPF_senker_t* s, g32 wert, SPF_ir_typ_e typ)
{
    return senker_wert_typ(s, wert) == typ
        ? wert : senker_bündel_rechnen(s, SPF_BÜNDEL_UMDEUTEN, typ, wert, SPF_IR_WERT_UNGÜLTIG);
}

// Hälfte `nummer` (0 unten, 1 oben) eines Bündels zu 32 Byte
static g32
senker_bündel_hälfte(SPF_senker_t* s, g32 bündel, g64 nummer)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_BÜNDEL_HÄLFTE,
        .typ = spf_ir_typ_hälfte(senker_wert_typ(s, bündel)),
        .op1 = bündel,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = nummer,
    };
    return senker_emit(s, a, true);
}

static g32
senker_bündel_fügen(SPF_senker_t* s, g32 unten, g32 oben)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_BÜNDEL_FÜGEN,
        .typ = spf_ir_typ_bündel_von(spf_ir_typ_bahn(senker_wert_typ(s, unten)), 32),
        .op1 = unten,
        .op2 = oben,
    };
    return senker_emit(s, a, true);
}

static w32
senker_bündel_ist_breit(SPF_senker_t* s, g32 wert)
{
    return spf_ir_typ_ist_breites_bündel(senker_wert_typ(s, wert));
}

static g32
senker_bündel_lesen(SPF_senker_t* s, g32 bündel, g64 bahn)
{
    if (senker_bündel_ist_breit(s, bündel))
    {
        g64 hälfte = spf_ir_typ_bahnen(senker_wert_typ(s, bündel)) / 2;
        return senker_bündel_lesen(s, senker_bündel_hälfte(s, bündel, bahn / hälfte), bahn % hälfte);
    }
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_BÜNDEL_BAHN_LESEN,
        .typ = spf_ir_typ_bahn(senker_wert_typ(s, bündel)),
        .op1 = bündel,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = bahn,
    };
    return senker_emit(s, a, true);
}

static g32
senker_bündel_setzen(SPF_senker_t* s, g32 bündel, g64 bahn, g32 zahl)
{
    SPF_ir_typ_e typ = senker_wert_typ(s, bündel);
    if (spf_ir_typ_ist_breites_bündel(typ))
    {
        g64 je_hälfte = spf_ir_typ_bahnen(typ) / 2;
        g32 hälften[2] = { senker_bündel_hälfte(s, bündel, 0), senker_bündel_hälfte(s, bündel, 1) };
        hälften[bahn / je_hälfte] = senker_bündel_setzen(s, hälften[bahn / je_hälfte], bahn % je_hälfte, zahl);
        return senker_bündel_fügen(s, hälften[0], hälften[1]);
    }
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_BÜNDEL_BAHN_SETZEN,
        .typ = typ,
        .op1 = bündel,
        .op2 = senker_wert_anpassen(s, zahl, spf_ir_typ_bahn(typ)),
        .ganz_wert = bahn,
    };
    return senker_emit(s, a, true);
}

static g32
senker_bündel_ordnen(SPF_senker_t* s, g32 bündel, SPF_ir_bündel_t muster)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_BÜNDEL_ORDNEN,
        .typ = senker_wert_typ(s, bündel),
        .op1 = bündel,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = (g64)muster.teil[0],
        .ganz_hoch = (g64)muster.teil[1],
    };
    return senker_emit(s, a, true);
}

static g32
senker_bündel_wählen(SPF_senker_t* s, g32 maske, g32 wahr_wert, g32 sonst_wert)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_BÜNDEL_WÄHLEN,
        .typ = senker_wert_typ(s, wahr_wert),
        .op1 = maske,
        .op2 = wahr_wert,
        .arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente),
        .arg_anzahl = 1,
    };
    bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, sonst_wert);
    return senker_emit(s, a, true);
}

static g32
senker_bündel_bits(SPF_senker_t* s, g32 maske, SPF_bündel_frage_e frage)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_BÜNDEL_BITS,
        .typ = frage == SPF_BÜNDEL_BITS ? SPF_IR_TYP_N32 : SPF_IR_TYP_N64,
        .op1 = maske,
        .op2 = SPF_IR_WERT_UNGÜLTIG,
        .ganz_wert = (g64)frage,
    };
    return senker_emit(s, a, true);
}

// `links op rechts`, mindestens eine Seite ist ein Bündel; eine Zahl daneben gilt für jede Bahn
static g32
senker_bündel_binär(SPF_senker_t* s, g32 op_art, g32 links, g32 rechts)
{
    SPF_ir_typ_e typ = spf_ir_typ_ist_bündel(senker_wert_typ(s, links)) ? senker_wert_typ(s, links) : senker_wert_typ(s, rechts);
    SPF_ir_op_e op = SPF_IR_OP_ADD;
    switch (op_art)
    {
        case AST_AUSDRUCK_BINÄR_SUBTRAKTION:       op = SPF_IR_OP_SUB; break;
        case AST_AUSDRUCK_BINÄR_MULTIPLIKATION:    op = SPF_IR_OP_MUL; break;
        case AST_AUSDRUCK_BINÄR_ADD_UMBRUCH:       op = SPF_IR_OP_ADD_UMBRUCH; break;
        case AST_AUSDRUCK_BINÄR_SUB_UMBRUCH:       op = SPF_IR_OP_SUB_UMBRUCH; break;
        case AST_AUSDRUCK_BINÄR_MUL_UMBRUCH:       op = SPF_IR_OP_MUL_UMBRUCH; break;
        case AST_AUSDRUCK_BINÄR_DIVISION:          op = SPF_IR_OP_DIV; break;
        case AST_AUSDRUCK_BINÄR_BIT_VERSATZ_LINKS: op = SPF_IR_OP_SCHIEBEN_LINKS; break;
        case AST_AUSDRUCK_BINÄR_BIT_VERSATZ_RECHTS:op = SPF_IR_OP_SCHIEBEN_RECHTS; break;
        case AST_AUSDRUCK_BINÄR_GLEICH:            op = SPF_IR_OP_GLEICH; break;
        case AST_AUSDRUCK_BINÄR_UNGLEICH:          op = SPF_IR_OP_UNGLEICH; break;
        case AST_AUSDRUCK_BINÄR_KLEINER:           op = SPF_IR_OP_KLEINER; break;
        case AST_AUSDRUCK_BINÄR_KLEINER_GLEICH:    op = SPF_IR_OP_KLEINER_GLEICH; break;
        case AST_AUSDRUCK_BINÄR_GRÖẞER:            op = SPF_IR_OP_GRÖSSER; break;
        case AST_AUSDRUCK_BINÄR_GRÖẞER_GLEICH:     op = SPF_IR_OP_GRÖSSER_GLEICH; break;
        case AST_AUSDRUCK_BINÄR_LUND:              op = SPF_IR_OP_BIT_UND; break;
        case AST_AUSDRUCK_BINÄR_LODER:             op = SPF_IR_OP_BIT_ODER; break;
        default: break;
    }
    if (op == SPF_IR_OP_SCHIEBEN_LINKS || op == SPF_IR_OP_SCHIEBEN_RECHTS)
    {
        return senker_emit_binär(s, op, typ, links, senker_wert_anpassen(s, rechts, SPF_IR_TYP_N64));
    }
    links = senker_wert_anpassen(s, links, typ);
    rechts = senker_wert_anpassen(s, rechts, typ);
    w32 vergleich = op >= SPF_IR_OP_GLEICH && op <= SPF_IR_OP_GRÖSSER_GLEICH;
    return senker_emit_binär(s, op, vergleich ? spf_ir_typ_maske(typ) : typ, links, rechts);
}

// Bündel mit den Werten eines Literals `{ 1; 2; 3; 4 }`; ohne Werte alle 0
static g32
senker_bündel_literal(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    SPF_ir_typ_e typ = spf_ir_typ_von_datentyp(knoten->datentyp);
    BIS_feld_t elemente = knoten->ausdruck->kompositum.eigenschaften;
    g32 anzahl = bis_feld_anzahl(elemente);
    g32 zahlen[32];
    for (g32 i = 0; i < anzahl && i < 32; ++i)
    {
        SYN_ausdruck_kompositum_eigenschaft_t* e = bis_feld_zgr_element(elemente, i);
        zahlen[i] = senker_ausdruck_senken(s, e->ausdruck);
    }
    if (anzahl == 0)
    {
        return senker_bündel_konst(s, typ, (SPF_ir_bündel_t){ .teil = { 0, 0 } });
    }
    g32 hälften = spf_ir_typ_ist_breites_bündel(typ) ? 2 : 1;
    g32 je_hälfte = spf_ir_typ_bahnen(typ) / hälften;
    g32 erg[2];
    for (g32 h = 0; h < hälften; ++h)
    {
        erg[h] = senker_bündel_konst(s, spf_ir_typ_hälfte(typ), (SPF_ir_bündel_t){ .teil = { 0, 0 } });
        for (g32 i = 0; i < je_hälfte && h * je_hälfte + i < anzahl; ++i)
        {
            erg[h] = senker_bündel_setzen(s, erg[h], i, zahlen[h * je_hälfte + i]);
        }
    }
    return hälften == 2 ? senker_bündel_fügen(s, erg[0], erg[1]) : erg[0];
}

// Eine Bahn als Ziel einer Zuweisung oder als Quelle
typedef struct SPF_senker_bahn_t
{
    g32 adresse;       // des Bündels
    SPF_ir_typ_e typ;  // des Bündels
    g32 nummer_wert;   // UNGÜLTIG: `nummer` steht fest
    g64 nummer;
} SPF_senker_bahn_t;

static void
senker_bahn_nummer(SPF_senker_t* s, SYN_knoten_t* index, SPF_senker_bahn_t* bahn)
{
    bahn->nummer_wert = SPF_IR_WERT_UNGÜLTIG;
    if (sem_konstante_ganzzahl_auswerten(index, &bahn->nummer) &&
        bahn->nummer >= 0 && bahn->nummer < spf_ir_typ_bahnen(bahn->typ))
    {
        return;
    }
    g32 nummer = senker_wert_anpassen(s, senker_ausdruck_senken(s, index), SPF_IR_TYP_G64);
    bahn->nummer_wert = senker_wert_anpassen(s, nummer, SPF_IR_TYP_N64);
    if (senker_sicherheits_prüfungen_aktiv(s))
    {
        g32 in_grenzen = senker_emit_binär(s, SPF_IR_OP_KLEINER, SPF_IR_TYP_BOOL, bahn->nummer_wert,
            senker_konst_ganz(s, SPF_IR_TYP_N64, spf_ir_typ_bahnen(bahn->typ)));
        SPF_ir_block_t* b_ok = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("bahn_ok"));
        SPF_ir_block_t* b_oob = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("bahn_oob"));
        senker_emit_verzweigung(s, in_grenzen, b_ok->id, b_oob->id);
        s->aktueller_block = b_oob->id;
        senker_emit_panik(s, "VM: Index außerhalb der Grenzen");
        s->aktueller_block = b_ok->id;
    }
}

// Adresse der Bahn `bahn` in einer Kopie des Bündels im Rahmen: für Nummern, die erst zur Laufzeit feststehen
static g32
senker_bahn_im_rahmen(SPF_senker_t* s, g32 platz, const SPF_senker_bahn_t* bahn)
{
    SPF_ir_anweisung_t a = {
        .op = SPF_IR_OP_ADRESSE_INDEX,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = platz,
        .op2 = senker_wert_anpassen(s, bahn->nummer_wert, SPF_IR_TYP_G64),
        .ganz_wert = spf_ir_typ_byte_größe(spf_ir_typ_bahn(bahn->typ)),
    };
    return senker_emit(s, a, true);
}

static g32
senker_bahn_lesen(SPF_senker_t* s, g32 bündel, const SPF_senker_bahn_t* bahn)
{
    if (bahn->nummer_wert == SPF_IR_WERT_UNGÜLTIG)
    {
        return senker_bündel_lesen(s, bündel, bahn->nummer);
    }
    g32 platz = senker_emit_alloka(s, spf_ir_typ_byte_größe(bahn->typ));
    senker_emit_speichern(s, platz, bündel, bahn->typ);
    return senker_emit_laden(s, senker_bahn_im_rahmen(s, platz, bahn), spf_ir_typ_bahn(bahn->typ));
}

// `v[i]` als Wert
static g32
senker_bündel_index(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    SYN_knoten_t* basis = knoten->ausdruck->index.basis;
    SPF_senker_bahn_t bahn = { .typ = spf_ir_typ_von_datentyp(basis->datentyp) };
    g32 bündel = senker_ausdruck_senken(s, basis);
    senker_bahn_nummer(s, knoten->ausdruck->index.index, &bahn);
    return senker_bahn_lesen(s, bündel, &bahn);
}

// `v[i]` als Ziel: die Adresse des Bündels und die Nummer, beides einmal ausgewertet
static SPF_senker_bahn_t
senker_bahn_ziel(SPF_senker_t* s, SYN_knoten_t* knoten)
{
    while (knoten->art == AST_KNOTEN_AUSDRUCK_KLAMMER)
    {
        knoten = knoten->ausdruck->klammer.ausdruck;
    }
    SYN_knoten_t* basis = knoten->ausdruck->index.basis;
    SPF_senker_bahn_t bahn = { .typ = spf_ir_typ_von_datentyp(basis->datentyp) };
    bahn.adresse = senker_lwert_adresse(s, basis);
    senker_bahn_nummer(s, knoten->ausdruck->index.index, &bahn);
    return bahn;
}

static void
senker_bahn_schreiben(SPF_senker_t* s, const SPF_senker_bahn_t* bahn, g32 zahl)
{
    g32 bündel = senker_emit_laden(s, bahn->adresse, bahn->typ);
    if (bahn->nummer_wert == SPF_IR_WERT_UNGÜLTIG)
    {
        bündel = senker_bündel_setzen(s, bündel, bahn->nummer, zahl);
    }
    else
    {
        g32 platz = senker_emit_alloka(s, spf_ir_typ_byte_größe(bahn->typ));
        senker_emit_speichern(s, platz, bündel, bahn->typ);
        senker_emit_speichern(s, senker_bahn_im_rahmen(s, platz, bahn), zahl, spf_ir_typ_bahn(bahn->typ));
        bündel = senker_emit_laden(s, platz, bahn->typ);
    }
    senker_emit_speichern(s, bahn->adresse, bündel, bahn->typ);
}

// Zeiger und Länge der Sicht `sicht` ([]T); mit Prüfungen Panik, wenn `ab` + `anzahl` dahinter liegt
static g32
senker_bündel_stelle(SPF_senker_t* s, g32 sicht, g32 ab, g32 anzahl, g64 schritt)
{
    if (senker_sicherheits_prüfungen_aktiv(s))
    {
        g32 länge = senker_emit_laden(s, senker_adresse_versetzen(s, sicht, 8), SPF_IR_TYP_N64);
        g32 bis = senker_emit_binär(s, SPF_IR_OP_ADD, SPF_IR_TYP_N64, ab, anzahl);
        senker_emit_grenze_prüfen(s, senker_emit_binär(s, SPF_IR_OP_KLEINER_GLEICH, SPF_IR_TYP_BOOL, bis, länge));
    }
    SPF_ir_anweisung_t adresse = {
        .op = SPF_IR_OP_ADRESSE_INDEX,
        .typ = SPF_IR_TYP_ZEIGER,
        .op1 = senker_emit_laden(s, sicht, SPF_IR_TYP_ZEIGER),
        .op2 = senker_wert_anpassen(s, ab, SPF_IR_TYP_G64),
        .ganz_wert = schritt,
    };
    return senker_emit(s, adresse, true);
}

// Die kleinere von `zahl` und `grenze` (N64)
static g32
senker_bündel_höchstens(SPF_senker_t* s, g32 zahl, g64 grenze)
{
    g32 platz = senker_emit_alloka(s, 8);
    senker_emit_speichern(s, platz, zahl, SPF_IR_TYP_N64);
    g32 oben = senker_konst_ganz(s, SPF_IR_TYP_N64, grenze);
    SPF_ir_block_t* b_kürzen = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("teil_kürzen"));
    SPF_ir_block_t* b_ende = spf_ir_block_hinzufügen(s->speicher, s->aktuelle_routine, bis_text("teil_ende"));
    senker_emit_verzweigung(
        s, senker_emit_binär(s, SPF_IR_OP_KLEINER, SPF_IR_TYP_BOOL, oben, zahl), b_kürzen->id, b_ende->id);
    s->aktueller_block = b_kürzen->id;
    senker_emit_speichern(s, platz, oben, SPF_IR_TYP_N64);
    senker_emit_sprung(s, b_ende->id);
    s->aktueller_block = b_ende->id;
    return senker_emit_laden(s, platz, SPF_IR_TYP_N64);
}

static void
senker_bündel_bytes_kopieren(SPF_senker_t* s, g32 ziel, g32 quelle, g32 bahnen, g64 schritt)
{
    g32 bytes = senker_emit_binär(
        s, SPF_IR_OP_MUL_UMBRUCH, SPF_IR_TYP_N64, bahnen, senker_konst_ganz(s, SPF_IR_TYP_N64, schritt));
    SPF_ir_anweisung_t kopieren = {
        .op = SPF_IR_OP_SPEICHER_KOPIEREN,
        .typ = SPF_IR_TYP_EINHEIT,
        .op1 = ziel,
        .op2 = quelle,
        .arg_start = (g32)bis_sf_anzahl(&s->aktuelle_routine->aufruf_argumente),
        .arg_anzahl = 1,
    };
    bis_sf_hinzufügen(s->speicher, &s->aktuelle_routine->aufruf_argumente, bytes);
    senker_emit(s, kopieren, false);
}

static g32
senker_bündel_lade_teil(SPF_senker_t* s, SPF_ir_typ_e typ, g32 sicht, g32 ab)
{
    g64 schritt = spf_ir_typ_byte_größe(spf_ir_typ_bahn(typ));
    g32 null = senker_konst_ganz(s, SPF_IR_TYP_N64, 0);
    g32 quelle = senker_bündel_stelle(s, sicht, ab, null, schritt);
    g32 länge = senker_emit_laden(s, senker_adresse_versetzen(s, sicht, 8), SPF_IR_TYP_N64);
    g32 rest = senker_emit_binär(s, SPF_IR_OP_SUB_UMBRUCH, SPF_IR_TYP_N64, länge, ab);
    g32 bahnen = senker_bündel_höchstens(s, rest, spf_ir_typ_bahnen(typ));
    g32 platz = senker_emit_alloka(s, spf_ir_typ_byte_größe(typ));
    senker_emit_speichern(s, platz, senker_bündel_konst(s, typ, (SPF_ir_bündel_t){ .teil = { 0, 0 } }), typ);
    senker_bündel_bytes_kopieren(s, platz, quelle, bahnen, schritt);
    return senker_emit_laden(s, platz, typ);
}

static void
senker_bündel_speichere_teil(SPF_senker_t* s, g32 bündel, g32 sicht, g32 ab, g32 anzahl)
{
    SPF_ir_typ_e typ = senker_wert_typ(s, bündel);
    g64 schritt = spf_ir_typ_byte_größe(spf_ir_typ_bahn(typ));
    g32 bahnen = senker_bündel_höchstens(s, anzahl, spf_ir_typ_bahnen(typ));
    g32 ziel = senker_bündel_stelle(s, sicht, ab, bahnen, schritt);
    g32 platz = senker_emit_alloka(s, spf_ir_typ_byte_größe(typ));
    senker_emit_speichern(s, platz, bündel, typ);
    senker_bündel_bytes_kopieren(s, ziel, platz, bahnen, schritt);
}

// Faltet das Bündel auf eine Bahn: die obere Hälfte kommt zur unteren, bis eine übrig ist
static g32
senker_bündel_falten(SPF_senker_t* s, SYN_eingebaut_e methode, g32 bündel)
{
    SPF_ir_typ_e typ = spf_ir_typ_hälfte(senker_wert_typ(s, bündel));
    SPF_bündel_rechnung_e auswahl = methode == SYN_EINGEBAUT_BÜNDEL_KLEINSTE ? SPF_BÜNDEL_MIN : SPF_BÜNDEL_MAX;
    g32 schritt = (g32)spf_ir_typ_byte_größe(spf_ir_typ_bahn(typ));
    if (senker_bündel_ist_breit(s, bündel))
    {
        g32 unten = senker_bündel_hälfte(s, bündel, 0);
        g32 oben = senker_bündel_hälfte(s, bündel, 1);
        bündel = methode == SYN_EINGEBAUT_BÜNDEL_SUMME
            ? senker_emit_binär(s, SPF_IR_OP_ADD, typ, unten, oben) : senker_bündel_rechnen(s, auswahl, typ, unten, oben);
    }
    for (g32 hälfte = 8; hälfte >= schritt; hälfte /= 2)
    {
        // Oberhalb der Hälfte stehen Nullen: dort darf eine geprüfte Summe nicht überlaufen
        SPF_ir_bündel_t muster;
        for (g32 i = 0; i < 16; ++i)
        {
            muster.bytes[i] = (n8)(i < hälfte ? i + hälfte : 0x80);
        }
        g32 oben = senker_bündel_ordnen(s, bündel, muster);
        bündel = methode == SYN_EINGEBAUT_BÜNDEL_SUMME
            ? senker_emit_binär(s, SPF_IR_OP_ADD, typ, bündel, oben)
            : senker_bündel_rechnen(s, auswahl, typ, bündel, oben);
    }
    return senker_bündel_lesen(s, bündel, 0);
}

// `B/Von(w)`: gleich viele Bahnen, je Bahn wie `T(x)`
static g32
senker_bündel_von(SPF_senker_t* s, g32 wert, SPF_ir_typ_e typ)
{
    SPF_ir_typ_e quelle = senker_wert_typ(s, wert);
    if (spf_ir_typ_ist_ganzzahl(spf_ir_typ_bahn(quelle)) && spf_ir_typ_ist_ganzzahl(spf_ir_typ_bahn(typ)))
    {
        return senker_bündel_umdeuten(s, wert, typ); // gleich breit: G32(n) behält die Bits
    }
    if (quelle == typ)
    {
        return wert;
    }
    SPF_ir_typ_e von = spf_ir_typ_bahn(quelle);
    SPF_ir_typ_e nach = spf_ir_typ_bahn(typ);
    if ((von == SPF_IR_TYP_G32 && nach == SPF_IR_TYP_D32) || (von == SPF_IR_TYP_D32 && nach == SPF_IR_TYP_G32))
    {
        SPF_ir_anweisung_t a = {
            .op = SPF_IR_OP_WANDELN,
            .typ = typ,
            .op1 = wert,
            .op2 = SPF_IR_WERT_UNGÜLTIG,
            .ganz_wert = (g64)quelle,
        };
        return senker_emit(s, a, true);
    }
    if (spf_ir_typ_ist_breites_bündel(typ))
    {
        g32 unten = senker_bündel_von(s, senker_bündel_hälfte(s, wert, 0), spf_ir_typ_hälfte(typ));
        return senker_bündel_fügen(
            s, unten, senker_bündel_von(s, senker_bündel_hälfte(s, wert, 1), spf_ir_typ_hälfte(typ)));
    }
    g32 erg = senker_bündel_konst(s, typ, (SPF_ir_bündel_t){ .teil = { 0, 0 } });
    for (g32 i = 0; i < spf_ir_typ_bahnen(typ); ++i)
    {
        erg = senker_bündel_setzen(s, erg, i, senker_bündel_lesen(s, wert, i));
    }
    return erg;
}

// Kürzt die Bahnen von `wert` auf den Bereich von `ziel` (Zahlentyp halber Breite)
static g32
senker_bündel_begrenzen(SPF_senker_t* s, g32 wert, SPF_ir_typ_e ziel)
{
    SPF_ir_typ_e typ = senker_wert_typ(s, wert);
    g64 bits = spf_ir_typ_byte_größe(ziel) * 8;
    w32 vorzeichenlos = spf_ir_typ_ist_vorzeichenlos(ziel);
    g64 oben = ((g64)1 << (vorzeichenlos ? bits : bits - 1)) - 1;
    wert = senker_bündel_rechnen(s, SPF_BÜNDEL_MIN, typ, wert, senker_bündel_alle_ganz(s, oben, typ));
    if (spf_ir_typ_ist_vorzeichenlos(spf_ir_typ_bahn(typ)))
    {
        return wert;
    }
    g64 unten = vorzeichenlos ? 0 : -oben - 1;
    return senker_bündel_rechnen(s, SPF_BÜNDEL_MAX, typ, wert, senker_bündel_alle_ganz(s, unten, typ));
}

static g32
senker_bündel_verengen(SPF_senker_t* s, g32 unten, g32 oben, SPF_ir_typ_e typ)
{
    SPF_ir_typ_e quelle = senker_wert_typ(s, unten);
    SPF_ir_typ_e von = spf_ir_typ_bahn(quelle);
    if (von == SPF_IR_TYP_N16 || von == SPF_IR_TYP_N32)
    {
        // Der Prozessor verengt nur Zahlen mit Vorzeichen; begrenzt liest er dieselben Bits richtig
        SPF_ir_typ_e mit_vorzeichen = spf_ir_typ_bündel_von(
            von == SPF_IR_TYP_N16 ? SPF_IR_TYP_G16 : SPF_IR_TYP_G32, spf_ir_typ_byte_größe(quelle));
        unten = senker_bündel_umdeuten(s, senker_bündel_begrenzen(s, unten, spf_ir_typ_bahn(typ)), mit_vorzeichen);
        oben = senker_bündel_umdeuten(s, senker_bündel_begrenzen(s, oben, spf_ir_typ_bahn(typ)), mit_vorzeichen);
    }
    else if ((von == SPF_IR_TYP_G64 || von == SPF_IR_TYP_N64) && spf_ir_typ_ist_breites_bündel(quelle))
    {
        SPF_ir_typ_e hälfte = spf_ir_typ_hälfte(typ);
        unten = senker_bündel_verengen(s, senker_bündel_hälfte(s, unten, 0), senker_bündel_hälfte(s, unten, 1), hälfte);
        oben = senker_bündel_verengen(s, senker_bündel_hälfte(s, oben, 0), senker_bündel_hälfte(s, oben, 1), hälfte);
        return senker_bündel_fügen(s, unten, oben);
    }
    else if (von == SPF_IR_TYP_G64 || von == SPF_IR_TYP_N64)
    {
        SPF_ir_bündel_t muster = { .bytes = { 0, 1, 2, 3, 8, 9, 10, 11, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80, 0x80 } };
        unten = senker_bündel_ordnen(s, senker_bündel_begrenzen(s, unten, spf_ir_typ_bahn(typ)), muster);
        oben = senker_bündel_ordnen(s, senker_bündel_begrenzen(s, oben, spf_ir_typ_bahn(typ)), muster);
        return senker_bündel_umdeuten(
            s, senker_bündel_rechnen(s, SPF_BÜNDEL_VERZAHNEN_UNTEN, quelle, unten, oben), typ);
    }
    return senker_bündel_rechnen(s, SPF_BÜNDEL_VERENGEN, typ, unten, oben);
}

// Der Befehl zur Methode, wenn zwei Bündel hineingehen und eines herauskommt; sonst -1
static g32
senker_bündel_rechnung_von(SYN_eingebaut_e methode)
{
    switch (methode)
    {
        case SYN_EINGEBAUT_BÜNDEL_MIN:                    return SPF_BÜNDEL_MIN;
        case SYN_EINGEBAUT_BÜNDEL_MAX:                    return SPF_BÜNDEL_MAX;
        case SYN_EINGEBAUT_BÜNDEL_ADDIERE_GESÄTTIGT:      return SPF_BÜNDEL_ADDIERE_GESÄTTIGT;
        case SYN_EINGEBAUT_BÜNDEL_SUBTRAHIERE_GESÄTTIGT:  return SPF_BÜNDEL_SUBTRAHIERE_GESÄTTIGT;
        case SYN_EINGEBAUT_BÜNDEL_MITTEL:                 return SPF_BÜNDEL_MITTEL;
        case SYN_EINGEBAUT_BÜNDEL_MAL_HOCH:               return SPF_BÜNDEL_MAL_HOCH;
        case SYN_EINGEBAUT_BÜNDEL_MAL_PAARE:              return SPF_BÜNDEL_MAL_PAARE;
        case SYN_EINGEBAUT_BÜNDEL_VERZAHNE_UNTEN:         return SPF_BÜNDEL_VERZAHNEN_UNTEN;
        case SYN_EINGEBAUT_BÜNDEL_VERZAHNE_OBEN:          return SPF_BÜNDEL_VERZAHNEN_OBEN;
        default:                                          return -1;
    }
}

// `stellen`: je Bahn die Nummer der Quelle, aus dem Literal des Aufrufs
static g32
senker_bündel_ordne(SPF_senker_t* s, const n8* stellen, g32 bündel)
{
    if (stellen == NULL)
    {
        return bündel;
    }
    SPF_ir_typ_e typ = senker_wert_typ(s, bündel);
    g32 schritt = (g32)spf_ir_typ_byte_größe(spf_ir_typ_bahn(typ));
    n8 von[32]; // je Byte des Ergebnisses das Byte der Quelle
    for (g32 i = 0; i < spf_ir_typ_byte_größe(typ); ++i)
    {
        von[i] = (n8)(stellen[i / schritt] * schritt + i % schritt);
    }
    SPF_ir_bündel_t muster;
    memcpy(muster.bytes, von, 16);
    if (!spf_ir_typ_ist_breites_bündel(typ))
    {
        return senker_bündel_ordnen(s, bündel, muster);
    }

    // Bleibt jede Hälfte unter sich und ordnet sich wie die andere, ist es ein Befehl
    w32 unter_sich = true;
    for (g32 i = 0; i < 16; ++i)
    {
        unter_sich = unter_sich && von[i] < 16 && von[i + 16] == von[i] + 16;
    }
    if (unter_sich)
    {
        return senker_bündel_ordnen(s, bündel, muster);
    }
    g32 quellen[2] = { senker_bündel_hälfte(s, bündel, 0), senker_bündel_hälfte(s, bündel, 1) };
    g32 erg[2];
    for (g32 h = 0; h < 2; ++h)
    {
        erg[h] = SPF_IR_WERT_UNGÜLTIG;
        for (g32 q = 0; q < 2; ++q)
        {
            w32 gebraucht = false;
            for (g32 i = 0; i < 16; ++i)
            {
                g32 stelle = von[h * 16 + i];
                muster.bytes[i] = (n8)(stelle / 16 == q ? stelle % 16 : 0x80);
                gebraucht = gebraucht || stelle / 16 == q;
            }
            if (gebraucht)
            {
                g32 teil = senker_bündel_ordnen(s, quellen[q], muster);
                erg[h] = erg[h] == SPF_IR_WERT_UNGÜLTIG
                    ? teil : senker_emit_binär(s, SPF_IR_OP_BIT_ODER, spf_ir_typ_hälfte(typ), erg[h], teil);
            }
        }
    }
    return senker_bündel_fügen(s, erg[0], erg[1]);
}

// `tafel/Tafel(stellen)`: Tafel und Stellen sind je 16 oder 32 Byte. Der Befehl schlägt in 16 Einträgen nach, je
// Hälfte der Stellen, und liefert für andere Stellen 0
static g32
senker_bündel_tafel(SPF_senker_t* s, g32 tafel, g32 stellen)
{
    SPF_ir_typ_e typ = senker_wert_typ(s, stellen);
    w32 breite_stellen = spf_ir_typ_ist_breites_bündel(typ);
    if (!senker_bündel_ist_breit(s, tafel))
    {
        return senker_bündel_rechnen(
            s, SPF_BÜNDEL_TAFEL, typ, breite_stellen ? senker_bündel_fügen(s, tafel, tafel) : tafel, stellen);
    }
    g32 unten = senker_bündel_tafel(s, senker_bündel_hälfte(s, tafel, 0), stellen);
    // Stellen unter 16 brechen dabei um und liegen dann hinter dem Ende
    stellen = senker_emit_binär(s, SPF_IR_OP_SUB_UMBRUCH, typ, stellen, senker_bündel_alle_ganz(s, 16, typ));
    g32 oben = senker_bündel_tafel(s, senker_bündel_hälfte(s, tafel, 1), stellen);
    return senker_emit_binär(s, SPF_IR_OP_BIT_ODER, typ, unten, oben);
}

// Setzt die eingebaute Methode `methode` um; `w` sind Empfänger und Argumente, `typ` der des Ergebnisses
static g32
senker_bündel_methode_senken(
    SPF_senker_t* s, SYN_eingebaut_e methode, const g32* w, SPF_ir_typ_e typ, const n8* stellen)
{
    g32 rechnung = senker_bündel_rechnung_von(methode);
    if (rechnung >= 0)
    {
        return senker_bündel_rechnen(s, (SPF_bündel_rechnung_e)rechnung, typ, w[0], w[1]);
    }
    SPF_ir_typ_e erstes = senker_wert_typ(s, w[0]);
    switch (methode)
    {
        case SYN_EINGEBAUT_BÜNDEL_ALLE:
            return senker_bündel_alle(s, w[0], typ);
        case SYN_EINGEBAUT_BÜNDEL_LADE:
        {
            g32 bahnen = senker_konst_ganz(s, SPF_IR_TYP_N64, spf_ir_typ_bahnen(typ));
            return senker_emit_laden(s,
                senker_bündel_stelle(s, w[0], w[1], bahnen, spf_ir_typ_byte_größe(spf_ir_typ_bahn(typ))), typ);
        }
        case SYN_EINGEBAUT_BÜNDEL_LADE_TEIL:
            return senker_bündel_lade_teil(s, typ, w[0], w[1]);
        case SYN_EINGEBAUT_BÜNDEL_SPEICHERE:
        {
            g32 bahnen = senker_konst_ganz(s, SPF_IR_TYP_N64, spf_ir_typ_bahnen(erstes));
            senker_emit_speichern(s,
                senker_bündel_stelle(s, w[1], w[2], bahnen, spf_ir_typ_byte_größe(spf_ir_typ_bahn(erstes))), w[0], erstes);
            return SPF_IR_WERT_UNGÜLTIG;
        }
        case SYN_EINGEBAUT_BÜNDEL_SPEICHERE_TEIL:
            senker_bündel_speichere_teil(s, w[0], w[1], w[2], w[3]);
            return SPF_IR_WERT_UNGÜLTIG;
        case SYN_EINGEBAUT_BÜNDEL_BETRAG:
            if (spf_ir_typ_ist_dezimal(spf_ir_typ_bahn(typ)))
            {
                SPF_ir_anweisung_t betrag = {
                    .op = SPF_IR_OP_MATHE,
                    .typ = typ,
                    .op1 = w[0],
                    .op2 = SPF_IR_WERT_UNGÜLTIG,
                    .ganz_wert = SPF_MATHE_ABS,
                };
                return senker_emit(s, betrag, true);
            }
            return senker_bündel_rechnen(s, SPF_BÜNDEL_BETRAG, typ, w[0], SPF_IR_WERT_UNGÜLTIG);
        case SYN_EINGEBAUT_BÜNDEL_UND:
            return senker_emit_binär(s, SPF_IR_OP_BIT_UND, typ, w[0], w[1]);
        case SYN_EINGEBAUT_BÜNDEL_ODER:
            return senker_emit_binär(s, SPF_IR_OP_BIT_ODER, typ, w[0], w[1]);
        case SYN_EINGEBAUT_BÜNDEL_XODER:
            return senker_emit_binär(s, SPF_IR_OP_BIT_XOR, typ, w[0], w[1]);
        case SYN_EINGEBAUT_BÜNDEL_NICHT:
            return senker_emit_binär(s, SPF_IR_OP_BIT_NICHT, typ, w[0], SPF_IR_WERT_UNGÜLTIG);
        case SYN_EINGEBAUT_BÜNDEL_SUMME:
        case SYN_EINGEBAUT_BÜNDEL_KLEINSTE:
        case SYN_EINGEBAUT_BÜNDEL_GRÖẞTE:
            return senker_bündel_falten(s, methode, w[0]);
        case SYN_EINGEBAUT_BÜNDEL_WÄHLE:
            return senker_bündel_wählen(s, w[0], w[1], w[2]);
        case SYN_EINGEBAUT_BÜNDEL_JEDE_WAHR:
            return senker_emit_binär(s, SPF_IR_OP_GLEICH, SPF_IR_TYP_BOOL, senker_bündel_bits(s, w[0], SPF_BÜNDEL_BITS),
                senker_konst_ganz(s, SPF_IR_TYP_N32, ((g64)1 << spf_ir_typ_bahnen(erstes)) - 1));
        case SYN_EINGEBAUT_BÜNDEL_EINE_WAHR:
            return senker_emit_binär(s, SPF_IR_OP_UNGLEICH, SPF_IR_TYP_BOOL, senker_bündel_bits(s, w[0], SPF_BÜNDEL_BITS),
                senker_konst_ganz(s, SPF_IR_TYP_N32, 0));
        case SYN_EINGEBAUT_BÜNDEL_ANZAHL:
            return senker_bündel_bits(s, w[0], SPF_BÜNDEL_ANZAHL);
        case SYN_EINGEBAUT_BÜNDEL_ERSTE:
            return senker_bündel_bits(s, w[0], SPF_BÜNDEL_ERSTE);
        case SYN_EINGEBAUT_BÜNDEL_BITS:
            return senker_bündel_bits(s, w[0], SPF_BÜNDEL_BITS);
        case SYN_EINGEBAUT_BÜNDEL_TAFEL:
            return senker_bündel_tafel(s, w[0], w[1]);
        case SYN_EINGEBAUT_BÜNDEL_ZUSAMMEN:
            return senker_bündel_fügen(s, w[0], w[1]);
        case SYN_EINGEBAUT_BÜNDEL_UNTERE_HÄLFTE:
            return senker_bündel_hälfte(s, w[0], 0);
        case SYN_EINGEBAUT_BÜNDEL_OBERE_HÄLFTE:
            return senker_bündel_hälfte(s, w[0], 1);
        case SYN_EINGEBAUT_BÜNDEL_ORDNE:
            return senker_bündel_ordne(s, stellen, w[0]);
        case SYN_EINGEBAUT_BÜNDEL_VON:
            return senker_bündel_von(s, w[0], typ);
        case SYN_EINGEBAUT_BÜNDEL_ERWEITERE_UNTEN:
            return senker_bündel_rechnen(s, SPF_BÜNDEL_ERWEITERN_UNTEN, typ, w[0], SPF_IR_WERT_UNGÜLTIG);
        case SYN_EINGEBAUT_BÜNDEL_ERWEITERE_OBEN:
            return senker_bündel_rechnen(s, SPF_BÜNDEL_ERWEITERN_OBEN, typ, w[0], SPF_IR_WERT_UNGÜLTIG);
        case SYN_EINGEBAUT_BÜNDEL_VERENGE:
            return senker_bündel_verengen(s, w[0], w[1], typ);
        case SYN_EINGEBAUT_BÜNDEL_UMGEDEUTET:
            return senker_bündel_umdeuten(s, w[0], typ);
        default:
            return SPF_IR_WERT_UNGÜLTIG;
    }
}

static g32
senker_bündel_aufruf_senken(SPF_senker_t* s, SYN_knoten_t* knoten, SYN_eingebaut_e methode)
{
    BIS_feld_t argumente = knoten->ausdruck->aufruf.argumente;
    if (methode == SYN_EINGEBAUT_PROZESSOR_KANN)
    {
        SYN_knoten_t* stufe = sem_ohne_klammern(bis_feld_zgr_element(argumente, 0));
        return senker_prozessor_kann(s, (SPF_prozessor_stufe_e)(1 + stufe->ausdruck->variante_kurz.aufgelöster_index), false);
    }
    SEM_datentyp_t* routine_dt = knoten->ausdruck->aufruf.aufgelöste_routine->datentyp;
    g32 w[4] = { SPF_IR_WERT_UNGÜLTIG, SPF_IR_WERT_UNGÜLTIG, SPF_IR_WERT_UNGÜLTIG, SPF_IR_WERT_UNGÜLTIG };
    g32 anzahl = 0;
    if (knoten->ausdruck->aufruf.ist_methoden_aufruf)
    {
        SYN_knoten_t* empf = knoten->ausdruck->aufruf.empfänger;
        w[anzahl] = senker_ausdruck_senken(s, empf);
        if (knoten->ausdruck->aufruf.auto_deref)
        {
            w[anzahl] = senker_emit_laden(s, w[anzahl], spf_ir_typ_von_datentyp(empf->datentyp->zeiger.basis));
        }
        ++anzahl;
    }
    // Das Muster von `Ordne` ist Teil des Befehls und steht schon in `bündel_muster`
    g32 zu_senken = bis_feld_anzahl(argumente) - (methode == SYN_EINGEBAUT_BÜNDEL_ORDNE ? 1 : 0);
    for (g32 i = 0; i < zu_senken && anzahl < 4; ++i)
    {
        SEM_datentyp_t* pdt = anzahl < bis_feld_anzahl(routine_dt->routine.parameter)
            ? *(SEM_datentyp_t**)bis_feld_zgr_element(routine_dt->routine.parameter, anzahl) : NULL;
        g32 wert = senker_ausdruck_mit_zieltyp_senken(s, bis_feld_zgr_element(argumente, i), pdt);
        if (pdt != NULL && !senker_ist_aggregat(pdt))
        {
            wert = senker_wert_anpassen(s, wert, spf_ir_typ_von_datentyp(pdt));
        }
        w[anzahl++] = wert;
    }
    if (w[0] == SPF_IR_WERT_UNGÜLTIG)
    {
        return SPF_IR_WERT_UNGÜLTIG; // der Block ist schon abgeschlossen
    }
    return senker_bündel_methode_senken(s, methode, w, spf_ir_typ_von_datentyp(knoten->datentyp),
        knoten->ausdruck->aufruf.bündel_muster);
}
