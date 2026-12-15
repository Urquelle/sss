// textDocument/semanticTokens/full. Wird von lsp.c nach lsp_umbenennen.c eingebunden.
//
// Ergänzt die TextMate-Grammatik um das, was nur die Semantik weiß: wofür ein Name steht.
// Schlüsselwörter, Zahlen und Texte bleiben bei der Grammatik. Quelle ist das Namensverzeichnis;
// was dort fehlt (nicht gewählte `#wenn`-Zweige), behält die Farbe der Grammatik.

// Die Reihenfolge ist die Legende: Nummer in `LSP_token_art_e` = Stelle in der Liste
#define LSP_TOKEN_ARTEN \
    "\"namespace\",\"type\",\"struct\",\"enum\",\"interface\",\"typeParameter\",\"parameter\",\"variable\"," \
    "\"property\",\"enumMember\",\"function\",\"method\",\"label\""
#define LSP_TOKEN_MERKMALE "\"declaration\",\"readonly\",\"defaultLibrary\""

typedef enum LSP_token_art_e
{
    LSP_TOKEN_NAMESPACE = 0,
    LSP_TOKEN_TYPE,
    LSP_TOKEN_STRUCT,
    LSP_TOKEN_ENUM,
    LSP_TOKEN_INTERFACE,
    LSP_TOKEN_TYPE_PARAMETER,
    LSP_TOKEN_PARAMETER,
    LSP_TOKEN_VARIABLE,
    LSP_TOKEN_PROPERTY,
    LSP_TOKEN_ENUM_MEMBER,
    LSP_TOKEN_FUNCTION,
    LSP_TOKEN_METHOD,
    LSP_TOKEN_LABEL,
} LSP_token_art_e;

#define LSP_MERKMAL_DEKLARATION   1
#define LSP_MERKMAL_NUR_LESBAR    2
#define LSP_MERKMAL_MITGELIEFERT  4

static g32
lsp_token_art(const SPF_name_stelle_t* s)
{
    switch (s->art)
    {
        case SPF_NAME_VARIABLE:
        case SPF_NAME_KONSTANTE:     return LSP_TOKEN_VARIABLE;
        case SPF_NAME_ROUTINE:       return LSP_TOKEN_FUNCTION;
        case SPF_NAME_MODUL:
        case SPF_NAME_BIBLIOTHEK:    return LSP_TOKEN_NAMESPACE;
        case SPF_NAME_PARAMETER:     return LSP_TOKEN_PARAMETER;
        case SPF_NAME_TYPPARAMETER:  return LSP_TOKEN_TYPE_PARAMETER;
        case SPF_NAME_FELD:          return LSP_TOKEN_PROPERTY;
        case SPF_NAME_VARIANTENFALL: return LSP_TOKEN_ENUM_MEMBER;
        case SPF_NAME_METHODE:       return LSP_TOKEN_METHOD;
        case SPF_NAME_MARKE:         return LSP_TOKEN_LABEL;
        case SPF_NAME_TYP:
            if (s->datentyp != NULL)
            {
                if (s->datentyp->art == SPF_DATENTYP_ART_SCHABLONE || s->datentyp->art == SPF_DATENTYP_ART_VEREINIGUNG) return LSP_TOKEN_STRUCT;
                if (s->datentyp->art == SPF_DATENTYP_ART_VARIANTE)  return LSP_TOKEN_ENUM;
                if (s->datentyp->art == SPF_DATENTYP_ART_VERTRAG)   return LSP_TOKEN_INTERFACE;
            }
            return LSP_TOKEN_TYPE;
        default:
            return -1;
    }
}

static void
lsp_semantic_tokens_behandeln(
    SPF_lsp_server_t* server,
    const BIS_json_wert_t* id,
    const BIS_json_wert_t* params,
    BIS_json_schreiber_t* ausgabe)
{
    BIS_json_schreiber_t body;
    bis_json_schreiber_init(&body, server->bs);
    bis_json_schreiber_cstr(&body, "{\"jsonrpc\":\"2.0\",\"id\":");
    lsp_id_schreiben(&body, id);
    bis_json_schreiber_cstr(&body, ",\"result\":{\"data\":[");

    const BIS_json_wert_t* td = bis_json_objekt_feld(params, "textDocument");
    SPF_lsp_dokument_t* dok = spf_lsp_dokument_suchen_uri(
        server, bis_json_text_wert(bis_json_objekt_feld(td, "uri")));

    if (dok != NULL && dok->hat_analyse && dok->verzeichnis != NULL)
    {
        g32 vorige_zeile = 0;
        g32 vorige_spalte = 0;
        w32 erstes = true;
        // Die letzte Antwort auf »gehört diese Datei zur Bibliothek?« deckt fast alle Folgefragen
        const char* geprüft = NULL;
        w32 mitgeliefert = false;

        // Die Stellen liegen je Datei aufsteigend, wie es die Antwort verlangt
        for (n64 i = 0; i < bis_sf_anzahl(&dok->verzeichnis->stellen); ++i)
        {
            const SPF_name_stelle_t* s = bis_sf_element(&dok->verzeichnis->stellen, i);
            g32 art = lsp_token_art(s);
            // Schlüsselwörter bleiben bei der Grammatik, außer sie sind hier ein deklarierter Name
            w32 vorgegeben = lsp_ist_schlüsselwort(s->name) && (s->dekl_datei.daten == NULL ||
                bis_text_ist_gleich(s->name, bis_text(SCHLÜSSELWORT_EGO)) ||
                bis_text_ist_gleich(s->name, bis_text(SCHLÜSSELWORT_EGO_TYP)));
            if (art < 0 || vorgegeben || !lsp_pfade_gleich(s->datei, dok->quelle->name))
            {
                continue;
            }

            g32 merkmale = s->ist_deklaration ? LSP_MERKMAL_DEKLARATION : 0;
            if (s->art == SPF_NAME_KONSTANTE)
            {
                merkmale |= LSP_MERKMAL_NUR_LESBAR;
            }
            if (s->dekl_datei.daten == NULL)
            {
                // Eingebautes; das `es` einer `für`-Schleife hat nur keine geschriebene Deklaration
                merkmale |= s->art != SPF_NAME_VARIABLE ? LSP_MERKMAL_MITGELIEFERT : 0;
            }
            else
            {
                if (geprüft != s->dekl_datei.daten)
                {
                    geprüft = s->dekl_datei.daten;
                    mitgeliefert = spf_syn_pfad_ist_mitgeliefert(s->dekl_datei);
                }
                merkmale |= mitgeliefert ? LSP_MERKMAL_MITGELIEFERT : 0;
            }

            SPF_quelle_position_t a = spf_quelle_position(dok->quelle, s->von);
            SPF_quelle_position_t b = spf_quelle_position(dok->quelle, s->bis);
            g32 zeile = a.zeile - 1;
            g32 spalte = a.spalte_utf16 - 1;

            // Je Eintrag: Zeilenabstand, Spalte (in derselben Zeile als Abstand), Länge, Art, Merkmale
            const g32 werte[] = {
                zeile - vorige_zeile,
                zeile == vorige_zeile ? spalte - vorige_spalte : spalte,
                b.spalte_utf16 - a.spalte_utf16,
                art,
                merkmale,
            };
            for (g32 w = 0; w < 5; ++w)
            {
                if (!erstes)
                {
                    bis_json_schreiber_zeichen(&body, ',');
                }
                erstes = false;
                bis_json_schreiber_ganz(&body, werte[w]);
            }
            vorige_zeile = zeile;
            vorige_spalte = spalte;
        }
    }

    bis_json_schreiber_cstr(&body, "]}}");
    lsp_frame_anhängen(ausgabe, &body);
    bis_json_schreiber_zerstören(&body);
}
