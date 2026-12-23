// Das Dateisystem der Programme im WebAssembly-Modul (k/ffi.md 5.8): alle Dateien liegen im Speicher und leben so lange
// wie das Programm. Es beginnt leer; die Quelltexte und die Bibliothek, die der Ersteller über WASI liest, sieht das
// Programm nicht. Aufbau der Strukturen und Merkmale wie bei glibc auf x86-64, denn so liest sie die Standardbibliothek
// (d/std/datei_system.sss). Eingebunden von vm_fremd_web.c.

#define DATEI_WEB_ERSTE_KENNUNG 1000 // darunter liegen die Standardströme
#define DATEI_WEB_OFFENE        256
#define DATEI_WEB_PFAD          4096

#define DATEI_WEB_SCHREIBEN  1     // O_WRONLY
#define DATEI_WEB_BEIDES     2     // O_RDWR
#define DATEI_WEB_ANLEGEN    0100  // O_CREAT
#define DATEI_WEB_NUR_NEU    0200  // O_EXCL
#define DATEI_WEB_LEEREN     01000 // O_TRUNC
#define DATEI_WEB_ANHÄNGEN   02000 // O_APPEND

// Ein Eintrag; sein Platz in der Liste bleibt fest, damit offene Dateien und Verzeichnisse darauf zeigen können
typedef struct datei_web_knoten_t
{
    char* pfad; // absolut, ohne »/« am Ende; NULL: gelöscht (die Bytes bleiben, solange `offen` > 0)
    n8* daten;
    size_t größe;
    size_t platz;
    g64 geändert[2]; // Sekunden und Nanosekunden
    g32 offen;
    w32 ordner;
} datei_web_knoten_t;

typedef struct datei_web_offen_t
{
    g32 knoten; // -1: frei
    g32 merkmale;
    size_t stelle;
} datei_web_offen_t;

// struct dirent
typedef struct datei_web_eintrag_t
{
    n64 nummer;
    g64 versatz;
    n16 länge;
    n8 art;
    char name[256];
} datei_web_eintrag_t;

typedef struct datei_web_verzeichnis_t
{
    char pfad[DATEI_WEB_PFAD];
    g32 nächster;
    datei_web_eintrag_t eintrag;
} datei_web_verzeichnis_t;

static datei_web_knoten_t* datei_web_knoten = NULL;
static g32 datei_web_anzahl = 0;
static g32 datei_web_platz = 0;
static datei_web_offen_t datei_web_offene[DATEI_WEB_OFFENE];
static w32 datei_web_bereit = false;

static void
datei_web_stempeln(datei_web_knoten_t* k)
{
    struct timespec t = { 0 };
    clock_gettime(CLOCK_REALTIME, &t);
    k->geändert[0] = (g64)t.tv_sec;
    k->geändert[1] = (g64)t.tv_nsec;
}

// Macht den Pfad absolut und löst ».« und »..« auf; die Wurzel ist der leere Pfad. Liefert 0 oder die Fehlerkennung.
static g32
datei_web_pfad(const char* roh, char ziel[DATEI_WEB_PFAD])
{
    if (roh == NULL || roh[0] == 0)
    {
        return WEB_ENOENT;
    }
    size_t n = 0;
    while (*roh != 0)
    {
        while (*roh == '/')
        {
            ++roh;
        }
        size_t teil = strcspn(roh, "/");
        if (teil == 2 && roh[0] == '.' && roh[1] == '.')
        {
            while (n > 0 && ziel[--n] != '/')
            {
            }
        }
        else if (teil > 0 && !(teil == 1 && roh[0] == '.'))
        {
            if (teil > 255 || n + teil + 2 > DATEI_WEB_PFAD)
            {
                return WEB_ENAMETOOLONG;
            }
            ziel[n++] = '/';
            memcpy(ziel + n, roh, teil);
            n += teil;
        }
        roh += teil;
    }
    ziel[n] = 0;
    return 0;
}

static g32
datei_web_suchen(const char* pfad)
{
    for (g32 i = 0; i < datei_web_anzahl; ++i)
    {
        if (datei_web_knoten[i].pfad != NULL && strcmp(datei_web_knoten[i].pfad, pfad) == 0)
        {
            return i;
        }
    }
    return -1;
}

static w32
datei_web_ist_ordner(const char* pfad)
{
    if (pfad[0] == 0)
    {
        return true;
    }
    g32 i = datei_web_suchen(pfad);
    return i >= 0 && datei_web_knoten[i].ordner;
}

// Liegt `pfad` unmittelbar im Ordner `ordner`? Dann der Name darin, sonst NULL
static const char*
datei_web_name_in(const char* pfad, const char* ordner)
{
    size_t n = strlen(ordner);
    if (pfad == NULL || strncmp(pfad, ordner, n) != 0 || pfad[n] != '/' || strchr(pfad + n + 1, '/') != NULL)
    {
        return NULL;
    }
    return pfad + n + 1;
}

// Das übergeordnete Verzeichnis muss da sein. Liefert 0 oder die Fehlerkennung.
static g32
datei_web_eltern_prüfen(const char* pfad)
{
    char eltern[DATEI_WEB_PFAD];
    size_t n = (size_t)(strrchr(pfad, '/') - pfad);
    memcpy(eltern, pfad, n);
    eltern[n] = 0;
    if (datei_web_ist_ordner(eltern))
    {
        return 0;
    }
    return datei_web_suchen(eltern) >= 0 ? WEB_ENOTDIR : WEB_ENOENT;
}

static void
datei_web_aufräumen(datei_web_knoten_t* k)
{
    if (k->pfad == NULL && k->offen == 0)
    {
        free(k->daten);
        memset(k, 0, sizeof(*k));
    }
}

static void
datei_web_entfernen(g32 i)
{
    free(datei_web_knoten[i].pfad);
    datei_web_knoten[i].pfad = NULL;
    datei_web_aufräumen(&datei_web_knoten[i]);
}

// Legt einen Eintrag an; -1 ohne Speicher
static g32
datei_web_neu(const char* pfad, w32 ordner)
{
    g32 i = 0;
    while (i < datei_web_anzahl && (datei_web_knoten[i].pfad != NULL || datei_web_knoten[i].offen > 0))
    {
        ++i;
    }
    if (i == datei_web_platz)
    {
        g32 platz = datei_web_platz == 0 ? 16 : datei_web_platz * 2;
        datei_web_knoten_t* neu = realloc(datei_web_knoten, (size_t)platz * sizeof(*neu));
        if (neu == NULL)
        {
            return -1;
        }
        datei_web_knoten = neu;
        datei_web_platz = platz;
    }
    size_t n = strlen(pfad) + 1;
    char* kopie = malloc(n);
    if (kopie == NULL)
    {
        return -1;
    }
    memcpy(kopie, pfad, n);
    datei_web_knoten[i] = (datei_web_knoten_t){ .pfad = kopie, .ordner = ordner };
    datei_web_stempeln(&datei_web_knoten[i]);
    if (i == datei_web_anzahl)
    {
        ++datei_web_anzahl;
    }
    return i;
}

// Die offene Datei zu einer Kennung oder NULL (dann ist es ein Standardstrom oder ungültig)
static datei_web_offen_t*
datei_web_offen(n64 kennung)
{
    g32 i = (g32)kennung - DATEI_WEB_ERSTE_KENNUNG;
    if (!datei_web_bereit || i < 0 || i >= DATEI_WEB_OFFENE || datei_web_offene[i].knoten < 0)
    {
        return NULL;
    }
    return &datei_web_offene[i];
}

static w32
datei_web_open(const n64* a, n64* erg)
{
    g32 merkmale = (g32)a[1];
    char pfad[DATEI_WEB_PFAD];
    g32 fehler = datei_web_pfad(web_zeiger(a[0]), pfad);
    if (fehler != 0)
    {
        return web_scheitern(erg, fehler);
    }
    if (!datei_web_bereit)
    {
        for (g32 i = 0; i < DATEI_WEB_OFFENE; ++i)
        {
            datei_web_offene[i].knoten = -1;
        }
        datei_web_bereit = true;
    }
    g32 frei = 0;
    while (frei < DATEI_WEB_OFFENE && datei_web_offene[frei].knoten >= 0)
    {
        ++frei;
    }
    if (frei == DATEI_WEB_OFFENE)
    {
        return web_scheitern(erg, WEB_EMFILE);
    }

    w32 schreibt = (merkmale & (DATEI_WEB_SCHREIBEN | DATEI_WEB_BEIDES)) != 0;
    // Einen Ordner braucht niemand als Datei: dafür gibt es opendir
    if (datei_web_ist_ordner(pfad))
    {
        return web_scheitern(erg, WEB_EISDIR);
    }
    g32 i = datei_web_suchen(pfad);
    if (i >= 0 && (merkmale & DATEI_WEB_ANLEGEN) && (merkmale & DATEI_WEB_NUR_NEU))
    {
        return web_scheitern(erg, WEB_EEXIST);
    }
    if (i < 0)
    {
        fehler = datei_web_eltern_prüfen(pfad);
        if (fehler != 0 || !(merkmale & DATEI_WEB_ANLEGEN))
        {
            return web_scheitern(erg, fehler != 0 ? fehler : WEB_ENOENT);
        }
        i = datei_web_neu(pfad, false);
        if (i < 0)
        {
            return web_scheitern(erg, WEB_ENOMEM);
        }
    }
    else if (schreibt && (merkmale & DATEI_WEB_LEEREN))
    {
        datei_web_knoten[i].größe = 0;
        datei_web_stempeln(&datei_web_knoten[i]);
    }
    ++datei_web_knoten[i].offen;
    datei_web_offene[frei] = (datei_web_offen_t){ .knoten = i, .merkmale = merkmale };
    *erg = (n64)(DATEI_WEB_ERSTE_KENNUNG + frei);
    return false;
}

static w32
datei_web_close(const n64* a, n64* erg)
{
    datei_web_offen_t* o = datei_web_offen(a[0]);
    if (o == NULL)
    {
        return web_scheitern(erg, WEB_EBADF);
    }
    datei_web_knoten_t* k = &datei_web_knoten[o->knoten];
    --k->offen;
    datei_web_aufräumen(k);
    o->knoten = -1;
    *erg = 0;
    return false;
}

static w32
datei_web_read(datei_web_offen_t* o, const n64* a, n64* erg)
{
    if (o->merkmale & DATEI_WEB_SCHREIBEN)
    {
        return web_scheitern(erg, WEB_EBADF);
    }
    datei_web_knoten_t* k = &datei_web_knoten[o->knoten];
    size_t da = o->stelle < k->größe ? k->größe - o->stelle : 0;
    size_t n = a[2] < da ? (size_t)a[2] : da;
    if (n > 0)
    {
        memcpy(web_zeiger(a[1]), k->daten + o->stelle, n);
        o->stelle += n;
    }
    *erg = (n64)n;
    return false;
}

static w32
datei_web_write(datei_web_offen_t* o, const n64* a, n64* erg)
{
    if (!(o->merkmale & (DATEI_WEB_SCHREIBEN | DATEI_WEB_BEIDES)))
    {
        return web_scheitern(erg, WEB_EBADF);
    }
    datei_web_knoten_t* k = &datei_web_knoten[o->knoten];
    size_t ab = (o->merkmale & DATEI_WEB_ANHÄNGEN) ? k->größe : o->stelle;
    if (a[2] > INT32_MAX || ab > (size_t)INT32_MAX - (size_t)a[2])
    {
        return web_scheitern(erg, WEB_EFBIG);
    }
    size_t n = (size_t)a[2];
    if (ab + n > k->platz)
    {
        size_t platz = k->platz * 2 > ab + n ? k->platz * 2 : ab + n;
        n8* neu = realloc(k->daten, platz);
        if (neu == NULL)
        {
            return web_scheitern(erg, WEB_ENOSPC);
        }
        k->daten = neu;
        k->platz = platz;
    }
    if (n > 0)
    {
        // Hinter dem Ende weiterzuschreiben lässt eine Lücke aus Nullen
        if (ab > k->größe)
        {
            memset(k->daten + k->größe, 0, ab - k->größe);
        }
        memcpy(k->daten + ab, web_zeiger(a[1]), n);
        k->größe = ab + n > k->größe ? ab + n : k->größe;
        datei_web_stempeln(k);
    }
    o->stelle = ab + n;
    *erg = (n64)n;
    return false;
}

static w32
datei_web_lseek(const n64* a, n64* erg)
{
    datei_web_offen_t* o = datei_web_offen(a[0]);
    if (o == NULL)
    {
        return web_scheitern(erg, (g32)a[0] >= 0 && (g32)a[0] <= 2 ? WEB_ESPIPE : WEB_EBADF);
    }
    g64 basis = 0;
    switch ((g32)a[2])
    {
        case 0: break;
        case 1: basis = (g64)o->stelle; break;
        case 2: basis = (g64)datei_web_knoten[o->knoten].größe; break;
        default: return web_scheitern(erg, WEB_EINVAL);
    }
    g64 versatz = (g64)a[1];
    if (versatz < -basis || versatz > INT32_MAX - basis)
    {
        return web_scheitern(erg, WEB_EINVAL);
    }
    o->stelle = (size_t)(basis + versatz);
    *erg = (n64)o->stelle;
    return false;
}

static w32
datei_web_stat(const n64* a, n64* erg)
{
    // struct stat: gerät, knoten, verweise, dann modus, besitzer, gruppe, füllung (je 4 Byte), rgerät, größe,
    // blockgröße, blöcke, drei Zeiten zu je zwei Wörtern und drei Wörter Reserve
    n64 s[18] = { 0 };
    char pfad[DATEI_WEB_PFAD];
    g32 fehler = datei_web_pfad(web_zeiger(a[0]), pfad);
    g32 i = fehler == 0 ? datei_web_suchen(pfad) : -1;
    if (fehler != 0 || (i < 0 && pfad[0] != 0))
    {
        return web_scheitern(erg, fehler != 0 ? fehler : WEB_ENOENT);
    }
    w32 ordner = i < 0 || datei_web_knoten[i].ordner;
    s[1] = (n64)(i + 2);
    s[2] = 1;
    s[3] = ordner ? 0040755 : 0100644;
    s[7] = 4096;
    if (i >= 0)
    {
        s[6] = (n64)datei_web_knoten[i].größe;
        s[8] = (s[6] + 511) / 512;
        for (g32 zeit = 0; zeit < 3; ++zeit)
        {
            s[9 + 2 * zeit] = (n64)datei_web_knoten[i].geändert[0];
            s[10 + 2 * zeit] = (n64)datei_web_knoten[i].geändert[1];
        }
    }
    memcpy(web_zeiger(a[1]), s, sizeof(s));
    *erg = 0;
    return false;
}

static w32
datei_web_unlink(const n64* a, n64* erg)
{
    char pfad[DATEI_WEB_PFAD];
    g32 fehler = datei_web_pfad(web_zeiger(a[0]), pfad);
    if (fehler == 0 && datei_web_ist_ordner(pfad))
    {
        fehler = WEB_EISDIR;
    }
    g32 i = fehler == 0 ? datei_web_suchen(pfad) : -1;
    if (i < 0)
    {
        return web_scheitern(erg, fehler != 0 ? fehler : WEB_ENOENT);
    }
    datei_web_entfernen(i);
    *erg = 0;
    return false;
}

static w32
datei_web_mkdir(const n64* a, n64* erg)
{
    char pfad[DATEI_WEB_PFAD];
    g32 fehler = datei_web_pfad(web_zeiger(a[0]), pfad);
    if (fehler == 0 && (pfad[0] == 0 || datei_web_suchen(pfad) >= 0))
    {
        fehler = WEB_EEXIST;
    }
    if (fehler == 0)
    {
        fehler = datei_web_eltern_prüfen(pfad);
    }
    if (fehler == 0 && datei_web_neu(pfad, true) < 0)
    {
        fehler = WEB_ENOMEM;
    }
    if (fehler != 0)
    {
        return web_scheitern(erg, fehler);
    }
    *erg = 0;
    return false;
}

static w32
datei_web_ist_leer(const char* ordner)
{
    for (g32 i = 0; i < datei_web_anzahl; ++i)
    {
        if (datei_web_name_in(datei_web_knoten[i].pfad, ordner) != NULL)
        {
            return false;
        }
    }
    return true;
}

static w32
datei_web_rmdir(const n64* a, n64* erg)
{
    char pfad[DATEI_WEB_PFAD];
    g32 fehler = datei_web_pfad(web_zeiger(a[0]), pfad);
    g32 i = fehler == 0 ? datei_web_suchen(pfad) : -1;
    if (fehler == 0 && pfad[0] == 0)
    {
        fehler = WEB_EINVAL;
    }
    else if (fehler == 0 && i < 0)
    {
        fehler = WEB_ENOENT;
    }
    else if (fehler == 0 && !datei_web_knoten[i].ordner)
    {
        fehler = WEB_ENOTDIR;
    }
    else if (fehler == 0 && !datei_web_ist_leer(pfad))
    {
        fehler = WEB_ENOTEMPTY;
    }
    if (fehler != 0)
    {
        return web_scheitern(erg, fehler);
    }
    datei_web_entfernen(i);
    *erg = 0;
    return false;
}

static w32
datei_web_rename(const n64* a, n64* erg)
{
    char von[DATEI_WEB_PFAD];
    char nach[DATEI_WEB_PFAD];
    g32 fehler = datei_web_pfad(web_zeiger(a[0]), von);
    if (fehler == 0)
    {
        fehler = datei_web_pfad(web_zeiger(a[1]), nach);
    }
    g32 i = fehler == 0 ? datei_web_suchen(von) : -1;
    if (i < 0)
    {
        return web_scheitern(erg, fehler != 0 ? fehler : WEB_ENOENT);
    }
    size_t n = strlen(von);
    w32 ordner = datei_web_knoten[i].ordner;
    g32 ziel = datei_web_suchen(nach);
    if (ziel == i)
    {
        *erg = 0;
        return false;
    }
    if (nach[0] == 0 || (ordner && strncmp(nach, von, n) == 0 && nach[n] == '/'))
    {
        fehler = WEB_EINVAL;
    }
    else if (ziel >= 0 && datei_web_knoten[ziel].ordner != ordner)
    {
        fehler = ordner ? WEB_ENOTDIR : WEB_EISDIR;
    }
    else if (ziel >= 0 && ordner && !datei_web_ist_leer(nach))
    {
        fehler = WEB_ENOTEMPTY;
    }
    else
    {
        fehler = datei_web_eltern_prüfen(nach);
    }

    // Erst alle neuen Pfade anlegen, dann tauschen: scheitert einer, bleibt alles beim Alten
    char** neue = fehler == 0 ? calloc((size_t)datei_web_anzahl, sizeof(char*)) : NULL;
    if (fehler == 0 && neue == NULL)
    {
        fehler = WEB_ENOMEM;
    }
    size_t länge = fehler == 0 ? strlen(nach) : 0;
    for (g32 k = 0; k < datei_web_anzahl && fehler == 0; ++k)
    {
        const char* alt = datei_web_knoten[k].pfad;
        if (alt == NULL || strncmp(alt, von, n) != 0 || (alt[n] != 0 && alt[n] != '/'))
        {
            continue;
        }
        size_t rest = strlen(alt + n) + 1;
        neue[k] = länge + rest <= DATEI_WEB_PFAD ? malloc(länge + rest) : NULL;
        if (neue[k] == NULL)
        {
            fehler = länge + rest <= DATEI_WEB_PFAD ? WEB_ENOMEM : WEB_ENAMETOOLONG;
            break;
        }
        memcpy(neue[k], nach, länge);
        memcpy(neue[k] + länge, alt + n, rest);
    }
    if (fehler == 0 && ziel >= 0)
    {
        datei_web_entfernen(ziel);
    }
    for (g32 k = 0; neue != NULL && k < datei_web_anzahl; ++k)
    {
        if (neue[k] != NULL && fehler == 0)
        {
            free(datei_web_knoten[k].pfad);
            datei_web_knoten[k].pfad = neue[k];
        }
        else
        {
            free(neue[k]);
        }
    }
    free(neue);
    if (fehler != 0)
    {
        return web_scheitern(erg, fehler);
    }
    *erg = 0;
    return false;
}

static w32
datei_web_opendir(const n64* a, n64* erg)
{
    datei_web_verzeichnis_t* v = calloc(1, sizeof(*v));
    g32 fehler = v == NULL ? WEB_ENOMEM : datei_web_pfad(web_zeiger(a[0]), v->pfad);
    if (fehler == 0 && !datei_web_ist_ordner(v->pfad))
    {
        fehler = datei_web_suchen(v->pfad) >= 0 ? WEB_ENOTDIR : WEB_ENOENT;
    }
    if (fehler != 0)
    {
        free(v);
        v = NULL;
        web_fehlerkennung = fehler;
    }
    *erg = (n64)(uintptr_t)v;
    return false;
}

static w32
datei_web_readdir(const n64* a, n64* erg)
{
    datei_web_verzeichnis_t* v = web_zeiger(a[0]);
    *erg = 0;
    while (v->nächster < datei_web_anzahl)
    {
        const datei_web_knoten_t* k = &datei_web_knoten[v->nächster++];
        const char* name = datei_web_name_in(k->pfad, v->pfad);
        if (name != NULL)
        {
            v->eintrag.nummer = (n64)v->nächster + 1;
            v->eintrag.versatz = v->nächster;
            v->eintrag.länge = sizeof(v->eintrag);
            v->eintrag.art = k->ordner ? 4 : 8; // DT_DIR, DT_REG
            memcpy(v->eintrag.name, name, strlen(name) + 1);
            *erg = (n64)(uintptr_t)&v->eintrag;
            break;
        }
    }
    return false;
}

static w32
datei_web_closedir(const n64* a, n64* erg)
{
    free(web_zeiger(a[0]));
    *erg = 0;
    return false;
}
