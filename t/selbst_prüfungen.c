// Prüfungen der Selbstwahrnehmung (k/introspection.md, sss-2e7.1 bis .4) und des Selbstbezugs über Zeiger
// (sss-gil). Nutzt die Hilfen aus x64_ und fremd_prüfungen.c.
#include "selbst_prüfungen.h"

#include <stdio.h>
#include <string.h>

#define QS_SW "Selbst || #import \"std/selbst.sss\".\n"

static const char qs_selbst_programm[] =
    QS_SW
    "Option[T] || variante { Nichts. Etwas | T. }\n"
    "Punkt || schablone { x, y | D32. }\n"
    "Form || variante(N8) { Leer. Strecke | (G32; Punkt). Rechteck | { breite | G32. höhe | N8. }. Ende = 7. }\n"
    "Knoten || schablone { wert | G32. nächster | Option[*Knoten]. }\n"
    "Liste[T] || schablone { daten | []T. anzahl | N64. }\n"
    "Rechner || typ = (G32; D64) -> Bool.\n"
    "#marke tabelle, alt\n"
    "Konto || schablone { #marke geheim\n stand | G32. #marke a\n #marke b\n x, y | G32. offen | G32. }\n"
    "#marke wahlweise\n"
    "Wahl || variante { #marke leer\n Nein. Ja | { #marke breit breite | G32. }. }\n"
    "#marke vorlage\n"
    "Kiste[T] || schablone { #marke inhalt wert | T. }\n"
    "#marke wichtig\n"
    "Merke || (#marke streng, geheim passwort | Text; offen | G32) { }\n"
    "#wenn SELBSTWAHRNEHMUNG { #marke gewählt\n Gewählt || schablone { x | G32. } }\n"
    "Teile || (a | G32; b | *Punkt) -> (ganz | G32; rest | G32) { ergo ganz = a; rest = a. }\n"
    "Summe || (werte | ..G32) -> G32 { ergo 0. }\n"
    "Name || (?T | typ) -> Text { ergo Selbst/Info(T)/name. }\n"
    "Zahl || () -> N64 { ergo Selbst/Info(Punkt)/größe. }\n"
    "global | Text = Selbst/Info(Punkt)/name.\n"
    "Felder || (s | *Selbst/Symbol) -> []Selbst/Feldangabe\n"
    "{\n"
    "  weiche s/art { /Schablone(f) => { ergo f. } sonst => {} }\n"
    "  leer | []Selbst/Feldangabe = {}. ergo leer.\n"
    "}\n"
    "Einträge || (s | *Selbst/Symbol) -> []Selbst/Eintrag\n"
    "{\n"
    "  weiche s/art { /Variante(e) => { ergo e. } sonst => {} }\n"
    "  leer | []Selbst/Eintrag = {}. ergo leer.\n"
    "}\n"
    "Signatur || (s | *Selbst/Symbol) -> Selbst/Signatur\n"
    "{\n"
    "  weiche s/art { /Routine(r) => { ergo r. } /Routinentyp(r) => { ergo r. } sonst => {} }\n"
    "  leer | Selbst/Signatur = {}. ergo leer.\n"
    "}\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "  p |= Selbst/Info(Punkt).\n"
    "  annahme(p/name == »Punkt« ∧ p/größe == 8 ∧ p/ausrichtung == 4 ∧ p/marken/länge == 0).\n"
    "  f |= Felder(p).\n"
    "  annahme(f/länge == 2 ∧ f[0]/name == »x« ∧ f[1]/name == »y« ∧ f[1]/versatz == 4).\n"
    "  annahme(f[0]/typ == Selbst/Info(D32) ∧ f[1]/typ == f[0]/typ).\n"
    "  e |= Einträge(Selbst/Info(Form)).\n"
    "  annahme(e/länge == 4 ∧ e[0]/felder/länge == 0 ∧ e[3]/kennzahl == 7).\n"
    "  annahme(e[1]/felder/länge == 2 ∧ e[1]/felder[1]/typ == p).\n"
    "  annahme(e[2]/felder[0]/name == »breite« ∧ e[2]/felder[1]/typ == Selbst/Info(N8)).\n"
    "  k |= Felder(Selbst/Info(Knoten)).\n"
    "  o |= Einträge(k[1]/typ).\n"
    "  annahme(k[1]/typ/name == »Option[*Knoten]« ∧ o[1]/felder[0]/typ/name == »*Knoten«).\n"
    "  l |= Selbst/Info(Liste[G32]).\n"
    "  annahme(l/name == »Liste[G32]« ∧ Felder(l)[0]/typ/name == »[]G32«).\n"
    "  t |= Signatur(Selbst/Info(Teile)).\n"
    "  annahme(t/parameter/länge == 2 ∧ t/parameter[1]/name == »b« ∧ t/parameter[1]/typ/name == »*Punkt«).\n"
    "  annahme(t/ergebnisse/länge == 2 ∧ t/ergebnisse[1]/name == »rest« ∧ ¬t/variadisch ∧ ¬t/fremd).\n"
    "  annahme(Signatur(Selbst/Info(Summe))/variadisch).\n"
    "  r |= Signatur(Selbst/Info(Rechner)).\n"
    "  annahme(r/parameter/länge == 2 ∧ r/ergebnisse[0]/typ == Selbst/Info(Bool)).\n"
    "  q | Punkt = {}.\n"
    "  zq |= &q.\n"
    "  werte | [4]N16.\n"
    "  annahme(Selbst/Info(q) == p ∧ Selbst/Info(*zq) == p ∧ Selbst/Info(zq) == Selbst/Info(*Punkt)).\n"
    "  annahme(Selbst/Info(q/x)/name == »D32« ∧ Selbst/Info(werte[0])/name == »N16«).\n"
    "  annahme(Selbst/Info(werte)/name == »[4]N16« ∧ Selbst/Info([*]N8)/name == »[*]N8«).\n"
    "  annahme(Selbst/Info(Selbst/Symbol)/name == »Symbol«).\n"
    "  annahme(Name(Form) == »Form« ∧ global == »Punkt«).\n"
    "  n |= #! Zahl().\n"
    "  m |= #! Selbst/Info([3]G64)/größe.\n"
    "  annahme(n == 8 ∧ m == 24 ∧ Selbst/Info([3]G64)/größe == 24).\n"
    "  ko |= Selbst/Info(Konto).\n"
    "  kf |= Felder(ko).\n"
    "  annahme(ko/marken/länge == 2 ∧ ko/marken[0] == »tabelle« ∧ ko/marken[1] == »alt«).\n"
    "  annahme(kf[0]/marken[0] == »geheim« ∧ kf[1]/marken/länge == 2 ∧ kf[2]/marken[1] == »b« ∧ kf[3]/marken/länge == 0).\n"
    "  wa |= Einträge(Selbst/Info(Wahl)).\n"
    "  annahme(Selbst/Info(Wahl)/marken[0] == »wahlweise« ∧ wa[0]/marken[0] == »leer« ∧ wa[1]/marken/länge == 0).\n"
    "  annahme(wa[1]/felder[0]/marken[0] == »breit«).\n"
    "  ki |= Selbst/Info(Kiste[G32]).\n"
    "  annahme(ki/marken[0] == »vorlage« ∧ Felder(ki)[0]/marken[0] == »inhalt«).\n"
    "  mk |= Selbst/Info(Merke).\n"
    "  ms |= Signatur(mk).\n"
    "  annahme(mk/marken[0] == »wichtig« ∧ ms/parameter[0]/marken/länge == 2 ∧ ms/parameter[1]/marken/länge == 0).\n"
    "  annahme(Selbst/Info(Gewählt)/marken[0] == »gewählt«).\n"
    "  #wenn SELBSTWAHRNEHMUNG { #ausgabe 2718 }\n"
    "  ergo 0.\n"
    "}\n";

static const char qs_selbst_beliebig[] =
    QS_SW
    "Breit || variante(N8) { Aus = 3. An = 200. }\n"
    "Vorz || variante(G16) { Minus = -2. Plus = 7. }\n"
    "Rueck || variante { Nichts. Etwas | (G32) -> G32. }\n"
    "Form || variante { Leer. Rechteck | { breite | G32. höhe | G32. }. }\n"
    "Paar[T] || schablone { a, b | T. }\n"
    "Basis || schablone { id | G32. }\n"
    "Kind || schablone { mit basis | Basis. extra | G32. }\n"
    "Konto || schablone { stand | G32. nummer | G32. werte | []G32. nur_lesen | []G32. ziel | *G32. }\n"
    "Halter || schablone { w | Selbst/Beliebig. n | G32. }\n"
    "Zeigbar || vertrag { Zeige || (*ego). }\n"
    "Kiste[T] || schablone { wert | T. }\n"
    "impl[T] Zeigbar für Kiste[T] { Zeige || (*ego) { } }\n"
    "impl Zeigbar für G32 { Zeige || (*ego) { } }\n"
    "Leer || vertrag {}\n"
    "A || schablone { n | G32. }\n"
    "B || schablone { m | G32. }\n"
    "impl Leer für A {}\n"
    "impl Leer für B {}\n"
    "global_zahl | G32 = 8.\n"
    "global_wert | Selbst/Beliebig = &global_zahl.\n"
    "Doppelt || (x | G32) -> G32 { ergo x * 2. }\n"
    "Wert || (w | Selbst/Beliebig) -> G128 { ergo Selbst/AlsGanzzahl(w). }\n"
    "Aktiv || (w | Selbst/Beliebig) -> N64 { ergo Selbst/AktiverEintrag(w). }\n"
    "Als_Beliebig || (p | *G32) -> Selbst/Beliebig { ergo p. }\n"
    "Zwei || (p | *G32) -> (a | Selbst/Beliebig; n | G32) { ergo a = p; n = 2. }\n"
    "Zwei_ohne_Namen || (p | *G32) -> (Selbst/Beliebig; G32) { ergo p; 2. }\n"
    "Zähle || (werte | ..Selbst/Beliebig) -> N64 { ergo werte/länge. }\n"
    "Weiter || (werte | ..Selbst/Beliebig) -> N64 { ergo Zähle(..werte). }\n"
    "Typname || (d | *dyn Zeigbar) -> Text { ergo Selbst/Dahinter(d)/typ/name. }\n"
    "Marke || (d | *dyn Leer) -> Text { ergo Selbst/Dahinter(d)/typ/name. }\n"
    "Alle || (teile | ..*dyn Zeigbar) -> Text { ergo Typname(teile[1]). }\n"
    "Sicher || (d | *dyn Zeigbar) -> G32\n"
    "{ wenn Selbst/IstDahinter(Kiste[G32]; d) { ergo Selbst/DahinterAls(Kiste[G32]; d)/wert. } ergo -1. }\n"
    "Setze || (?T | typ; d | *dyn Zeigbar; w | T) { wenn Selbst/IstDahinter(T; d) { *Selbst/DahinterAls(T; d) = w. } }\n"
    "Schreibe || (w | Selbst/Beliebig) { p | *G32 = Selbst/Als(G32; w). *p = *p + 100. }\n"
    "Generisch || (inhalt | ?T) -> Text { lokal | T = inhalt. w | Selbst/Beliebig = &lokal. ergo w/typ/name. }\n"
    "Anzahl || () -> N64 { p | Paar[G32]. ergo Selbst/Länge(&p). }\n"
    "FELDER || #! Anzahl().\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "  b | Breit = /An. annahme(Aktiv(&b) == 1). b = /Aus. annahme(Aktiv(&b) == 0).\n"
    "  v | Vorz = /Minus. annahme(Aktiv(&v) == 0). v = /Plus. annahme(Aktiv(&v) == 1).\n"
    "  r | Rueck = /Etwas(Doppelt). annahme(Aktiv(&r) == 1). r = /Nichts. annahme(Aktiv(&r) == 0).\n"
    "  f | Form = /Rechteck { /breite = 3; /höhe = 4 }.\n"
    "  annahme(Selbst/Länge(&f) == 2 ∧ Wert(Selbst/Feld(&f; 1)) == 4).\n"
    "  f = /Leer. annahme(Selbst/Länge(&f) == 0).\n"
    "  p | Paar[N8] = { /a = 250; /b = 2 }.\n"
    "  annahme(Wert(Selbst/Feld(&p; 0)) == 250).\n"
    "  gross | N128 = 5. minus | G64 = -9. annahme(Wert(&gross) == 5 ∧ Wert(&minus) == -9).\n"
    "  d32 | D32 = 1,5. annahme(Selbst/AlsDezimalzahl(&d32) == 1,5).\n"
    "  name | Text = »hallo«. annahme(*Selbst/Als(Text; &name) == »hallo«).\n"
    "  k | Kind = { /id = 4; /extra = 5 }.\n"
    "  basis | Selbst/Beliebig = Selbst/Feld(&k; 0).\n"
    "  annahme(basis/typ == Selbst/Info(Basis) ∧ Wert(Selbst/Feld(basis; 0)) == 4).\n"
    "  annahme(Wert(Selbst/Feld(&k; 1)) == 5).\n"
    "  annahme(Wert(global_wert) == 8).\n"
    "  x | G32 = 11.\n"
    "  annahme(Wert(Als_Beliebig(&x)) == 11).\n"
    "  a; n |= Zwei(&x). annahme(Wert(a) == 11 ∧ n == 2).\n"
    "  c; m |= Zwei_ohne_Namen(&x). annahme(Wert(c) == 11 ∧ m == 2).\n"
    "  h | Halter = { /w = &x; /n = 1 }. annahme(Wert(h/w) == 11).\n"
    "  liste | [2]Selbst/Beliebig = undefiniert. liste[1] = &global_zahl. annahme(Wert(liste[1]) == 8).\n"
    "  annahme(Weiter(&x; &p; &k) == 3 ∧ Zähle() == 0).\n"
    "  annahme(Generisch(x) == »G32« ∧ Generisch(p) == »Paar[N8]« ∧ FELDER == 2).\n"
    "  i | N64 = 0.\n"
    "  solange i < 3 { w | Selbst/Beliebig = &x. wenn i == 1 { w = &global_zahl. }\n"
    "    wenn i == 1 { annahme(Wert(w) == 8). } sonst { annahme(Wert(w) == 11). } i += 1. }\n"
    "  zahlen | [3]G32. sicht | []G32 = zahlen. zahl | G32 = 1.\n"
    "  konto | Konto = { /stand = 1; /nummer = 2; /werte = zahlen; /nur_lesen = zahlen; /ziel = &zahl }.\n"
    "  kw | Selbst/Beliebig = &konto.\n"
    "  annahme(Selbst/Länge(kw) == 5 ∧ Selbst/Länge(Selbst/Feld(kw; 2)) == 3).\n"
    "  Schreibe(Selbst/Feld(kw; 0)). Schreibe(Selbst/Element(Selbst/Feld(kw; 2); 1)).\n"
    "  Schreibe(Selbst/Ziel(Selbst/Feld(kw; 4))). Schreibe(Selbst/Element(&sicht; 2)).\n"
    "  annahme(konto/stand == 101 ∧ zahlen[1] == 100 ∧ zahl == 101 ∧ zahlen[2] == 100).\n"
    "  fest | Konto = konto. annahme(Selbst/Länge(&fest) == 5).\n"
    "  kiste | Kiste[G32] = { /wert = 3 }. n8 | Kiste[N8].\n"
    "  annahme(Typname(&kiste) == »Kiste[G32]« ∧ Typname(&x) == »G32« ∧ Alle(&kiste; &n8) == »Kiste[N8]«).\n"
    "  annahme(Alle(&n8; 5) == »G32«).\n"
    "  annahme(Sicher(&kiste) == 3 ∧ Sicher(&n8) == -1 ∧ Sicher(&x) == -1).\n"
    "  y | G32 = 1. Setze(G32; &y; 42). Setze(Kiste[N8]; &y; n8). annahme(y == 42).\n"
    "  ea | A. eb | B. annahme(Marke(&ea) == »A« ∧ Marke(&eb) == »B«).\n"
    "  #ausgabe 2718\n"
    "  ergo 0.\n"
    "}\n";

// `SetzeEintrag`: Kennzahlen, Feldstandards, nicht setzbare Einträge
static const char qs_selbst_setzen[] =
    QS_SW
    "Option[T] || variante { Nichts. Etwas | T. }\n"
    "Server || schablone { port | G32 = 80. aktiv | Bool. rechne | (G32) -> G32 = Doppelt. }\n"
    "Doppelt || (x | G32) -> G32 { ergo x * 2. }\n"
    "Innen || variante { A = 5. B = 6. }\n"
    "Null_Zuerst || variante { Aus. An | G32. }\n"
    "Ding || variante { Leer. Zahl | G64. Paar | (Server; N8). Viele | [2]Server. Kasten | { s | Server. t | Text. }.\n"
    "  Zeiger | *G32. Mehr | [*]N8. Wert | Selbst/Beliebig. Fremd | Innen. Gut | Null_Zuerst.\n"
    "  Rechne | (G32) -> G32. Vielleicht | Option[*G32]. Tief | { z | *G32. }. Sicht | []*G32. }\n"
    "Breit || variante(N16) { Aus = 3. An = 700. }\n"
    "Vorz || variante(G16) { Minus = -2. Plus = 7. }\n"
    "Einträge || (s | *Selbst/Symbol) -> []Selbst/Eintrag\n"
    "{\n"
    "  weiche s/art { /Variante(e) => { ergo e. } sonst => {} }\n"
    "  leer | []Selbst/Eintrag = {}. ergo leer.\n"
    "}\n"
    "Setze || (w | Selbst/Beliebig; i | N64) { Selbst/SetzeEintrag(w; i). }\n"
    "Wert || (w | Selbst/Beliebig) -> G128 { ergo Selbst/AlsGanzzahl(w). }\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "  d | Ding = /Zahl(-1).\n"
    "  e |= Einträge(Selbst/Info(Ding)).\n"
    "  annahme(e[0]/setzbar ∧ e[1]/setzbar ∧ e[2]/setzbar ∧ e[3]/setzbar ∧ e[4]/setzbar).\n"
    "  annahme(¬e[5]/setzbar ∧ ¬e[6]/setzbar ∧ ¬e[7]/setzbar ∧ e[8]/setzbar ∧ e[9]/setzbar).\n"
    "  annahme(¬e[10]/setzbar ∧ e[11]/setzbar ∧ ¬e[12]/setzbar ∧ e[13]/setzbar ∧ e[5]/anfang/länge == 0).\n"
    "  Setze(&d; 2). annahme(Selbst/AktiverEintrag(&d) == 2).\n"
    "  annahme(Wert(Selbst/Feld(Selbst/Feld(&d; 0); 0)) == 80 ∧ Wert(Selbst/Feld(&d; 1)) == 0).\n"
    "  *Selbst/Als(N8; Selbst/Feld(&d; 1)) = 9.\n"
    "  weiche d { /Paar(s; n) => { annahme(s/port == 80 ∧ s/rechne(4) == 8 ∧ n == 9). } sonst => { unerreichbar. } }\n"
    "  Setze(&d; 2). annahme(Wert(Selbst/Feld(&d; 1)) == 0).\n"
    "  Setze(&d; 3). annahme(Wert(Selbst/Feld(Selbst/Element(Selbst/Feld(&d; 0); 1); 0)) == 80).\n"
    "  Setze(&d; 4). annahme(Wert(Selbst/Feld(Selbst/Feld(&d; 0); 0)) == 80).\n"
    "  annahme(*Selbst/Als(Text; Selbst/Feld(&d; 1)) == »«).\n"
    "  Setze(&d; 1). annahme(Wert(Selbst/Feld(&d; 0)) == 0).\n"
    "  Setze(&d; 0). annahme(Selbst/Länge(&d) == 0).\n"
    "  Setze(&d; 8). annahme(Selbst/AktiverEintrag(Selbst/Feld(&d; 0)) == 0).\n"
    "  b | Breit = /Aus. Setze(&b; 1). annahme(b == /An). Setze(&b; 0). annahme(b == /Aus).\n"
    "  v | Vorz = /Plus. Setze(&v; 0). annahme(v == /Minus).\n"
    "  zahl | G32 = 1. o | Option[*G32] = /Etwas(&zahl). Setze(&o; 0). annahme(o == /Nichts).\n"
    "  n |= #! Einträge(Selbst/Info(Ding))[2]/anfang/länge.\n"
    "  annahme(n == Selbst/Info(Ding)/größe).\n"
    "  #ausgabe 2718\n"
    "  ergo 0.\n"
    "}\n";

// Methoden, Verträge, Module und abhängige `#wenn`
static const char qs_selbst_stufe4[] =
    QS_SW
    "Ordnung || vertrag { Kleiner || (*ego; andere | *Ego) -> Bool. }\n"
    "Zeigbar || vertrag | Ordnung\n"
    "{\n"
    "  Element | typ.\n"
    "  GRÖSSE | N64.\n"
    "  #marke wichtig\n"
    "  Zeige || (*ego) -> Element.\n"
    "}\n"
    "Punkt || schablone { id | G32. x | G32. }\n"
    "Frei || schablone { x | G32. }\n"
    "#marke tabelle\n"
    "Konto || schablone { stand | G64. }\n"
    "Kiste[T] || schablone { wert | T. }\n"
    "Form || variante { Kreis. Rechteck. }\n"
    "impl Punkt { #marke laut\n Länge || (*ego; faktor | G32) -> G32 { ergo ego/x * faktor. } }\n"
    "impl Ordnung für Punkt { Kleiner || (*ego; andere | *Ego) -> Bool { ergo ego/x < andere/x. } }\n"
    "Merkbar || vertrag { Merke || (*ego). }\n"
    "impl Merkbar für Konto { Merke || (*ego) { } }\n"
    "impl[T] Merkbar für Kiste[T] { Merke || (*ego) { } }\n"
    "Zahlfelder || (?T | typ) -> N64\n"
    "{\n"
    "  n | N64 = 0.\n"
    "  weiche Selbst/Info(T)/art\n"
    "  {\n"
    "    /Schablone(felder) => { für f | felder { weiche f/typ/art { /Ganzzahl { .. } => { n += 1. } sonst => {} } } }\n"
    "    sonst => {}\n"
    "  }\n"
    "  ergo n.\n"
    "}\n"
    "Prüfe || (w | *?T) -> G32\n"
    "{\n"
    "  summe | G32 = 0.\n"
    "  #wenn Selbst/HatFeld(T; »id«) { summe += w/id. }\n"
    "  #wenn Selbst/HatFeld(T; »id«) ∧ Selbst/FeldTyp(T; »id«) == Selbst/Info(G32) { summe += 10. }\n"
    "  #wenn Selbst/HatMarke(T; »tabelle«) { summe += 100. }\n"
    "  #wenn Selbst/HatMethode(T; »Merke«) { w/Merke(). summe += 1000. }\n"
    "  #wenn Zahlfelder(T) == 2 { summe += 10000. }\n"
    "  #wenn T | Merkbar ∧ Selbst/Info(T)/größe == 8 { summe += 100000. }\n"
    "  #wenn Selbst/Info(T) == Selbst/Info(Frei) ∨ ¬Selbst/HatFeld(T; »x«) { summe += 1000000. }\n"
    "  ergo summe.\n"
    "}\n"
    "Zahl || (?n | N64) -> Bool { #wenn Selbst/Info([4]G8)/größe == n { ergo wahr. } sonst { ergo unwahr. } }\n"
    "Halter[T] || schablone { wert | T.\n #wenn Selbst/HatFeld(T; »id«) { schlüssel | G32. } }\n"
    "Namen || (s | *Selbst/Symbol) -> N64\n"
    "{\n"
    "  weiche s/art { /Modul(m) => { ergo m/länge. } sonst => {} }\n"
    "  ergo 0.\n"
    "}\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "  p |= Selbst/Info(Punkt).\n"
    "  annahme(p/methoden/länge == 2 ∧ p/verträge/länge == 1 ∧ p/verträge[0]/name == »Ordnung«).\n"
    "  annahme(p/methoden[0]/name == »Länge« ∧ p/methoden[0]/vertrag == »« ∧ p/methoden[0]/marken[0] == »laut«).\n"
    "  annahme(p/methoden[1]/name == »Kleiner« ∧ p/methoden[1]/vertrag == »Ordnung«).\n"
    "  annahme(Selbst/Info(Punkt/Länge) == p/methoden[0]/signatur).\n"
    "  weiche Selbst/Info(Punkt/Länge)/art\n"
    "  {\n"
    "    /Routine(r) => { annahme(r/parameter/länge == 2 ∧ r/parameter[0]/typ == Selbst/Info(*Punkt)). }\n"
    "    sonst => { unerreichbar. }\n"
    "  }\n"
    "  annahme(Selbst/Info(Kiste[G32])/methoden/länge == 1).\n"
    "  v |= Selbst/Info(Zeigbar).\n"
    "  weiche v/art\n"
    "  {\n"
    "    /Vertrag(a) =>\n"
    "    {\n"
    "      annahme(a/methoden/länge == 1 ∧ a/methoden[0]/name == »Zeige« ∧ a/methoden[0]/marken[0] == »wichtig«).\n"
    "      annahme(a/typen[0] == »Element« ∧ a/konstanten[0]/name == »GRÖSSE«).\n"
    "      annahme(a/konstanten[0]/typ == Selbst/Info(N64) ∧ a/oberverträge[0] == p/verträge[0]).\n"
    "      weiche a/methoden[0]/signatur/art\n"
    "      {\n"
    "        /Routine(r) => { annahme(r/parameter[0]/typ/name == »*Ego« ∧ r/ergebnisse[0]/typ/name == »Element«). }\n"
    "        sonst => { unerreichbar. }\n"
    "      }\n"
    "    }\n"
    "    sonst => { unerreichbar. }\n"
    "  }\n"
    "  eigen |= Selbst/EigenesModul().\n"
    "  annahme(eigen == Selbst/EigenesModul() ∧ Namen(eigen) == 14 ∧ Namen(Selbst/Info(Selbst)) > 20).\n"
    "  weiche eigen/art\n"
    "  {\n"
    "    /Modul(m) => { annahme(m[0]/name == »Ordnung« ∧ m[2] == p ∧ m[5]/name == »Kiste«).\n"
    "      weiche m[5]/art { /Generisch => {} sonst => { unerreichbar. } } }\n"
    "    sonst => { unerreichbar. }\n"
    "  }\n"
    "  punkt | Punkt = { /id = 7; /x = 1 }. frei | Frei. konto | Konto. kiste | Kiste[G32].\n"
    "  annahme(Prüfe(&punkt) == 10017).\n"
    "  annahme(Prüfe(&frei) == 1000000).\n"
    "  annahme(Prüfe(&konto) == 1101100).\n"
    "  annahme(Prüfe(&kiste) == 1001000).\n"
    "  annahme(Zahl(4) ∧ ¬Zahl(5)).\n"
    "  mit_id | Halter[Punkt]. ohne | Halter[Frei].\n"
    "  annahme(Selbst/Länge(&mit_id) == 2 ∧ Selbst/Länge(&ohne) == 1).\n"
    "  #ausgabe 2718\n"
    "  ergo 0.\n"
    "}\n";

// Aufrufe über Metadaten (sss-dzr): Typen und Übergabearten, Überladungen, Methoden, Routinenwerte
static const char qs_selbst_rufen[] =
    QS_SW
    "Option[T] || variante { Nichts. Etwas | T. }\n"
    "Punkt || schablone { x, y | G32. }\n"
    "Gross || schablone { a | [40]G64. }\n"
    "Form || variante { Leer. Kreis | G32. }\n"
    "Rechenart || typ = (G32; G32) -> G32.\n"
    "Komma || typ = (D32; D32) -> D32.\n"
    "Nichtsda || typ = ().\n"
    "Paarig || typ = (G32) -> (G32; Punkt).\n"
    "zähler | G32 = 100.\n"
    "Add || (a, b | G32) -> G32 { ergo a + b. }\n"
    "Add || (a, b | D32) -> D32 { ergo a + b. }\n"
    "Zwei || (a | G32) -> (n | G32; p | Punkt) { ergo n = a * 2; p = { /x = a; /y = a + 1 }. }\n"
    "Erhöhe || () { zähler += 1. }\n"
    "Summe || (werte | ..G32) -> G64 { s | G64 = 0. für w | werte { s += w. } ergo s. }\n"
    "Groß || (g | Gross; f | N8; t | Text; o | Option[*G32]) -> Gross { e | Gross = g. e/a[0] = f. e/a[1] = G64(t/länge). weiche o { /Etwas(z) => { e/a[2] = *z. } sonst => {} } ergo e. }\n"
    "Wechsle || (f | Form; b | Bool; d | D64) -> Form { wenn b { ergo /Kreis(G32(d)). } ergo f. }\n"
    "Tausche || (a, b | *Punkt) -> (Punkt; Punkt) { ergo *b; *a. }\n"
    "Gen || (x | ?T) -> T { ergo x. }\n"
    "Verschieb || vertrag { Schieb || (*ego; um | G32). Weit || (ego) -> G32. }\n"
    "impl Verschieb für Punkt { Schieb || (*ego; um | G32) { ego/x += um. } Weit || (ego) -> G32 { ergo ego/x * 1000. } }\n"
    "Rufer || typ = (*Selbst/Symbol) -> G32.\n"
    "Finde || (name | Text) -> *Selbst/Symbol\n"
    "{\n"
    "    weiche Selbst/EigenesModul()/art { /Modul(alle) => { für s | alle { wenn s/name == name { ergo s. } } } sonst => {} }\n"
    "    unerreichbar.\n"
    "}\n"
    "BeimErstellen || () -> G32 { a | G32 = 40. b | G32 = 2. e | G32. z | [1]Selbst/Beliebig = { &e }. Selbst/Rufe(Finde(»Add«); z; &a; &b). ergo e. }\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "    a | G32 = 3. b | G32 = 4. e | G32.\n"
    "    ez | [1]Selbst/Beliebig = { &e }.\n"
    "    add |= Selbst/Info(Add).\n"
    "    annahme(Selbst/KannRufen(add; ez; &a; &b)).\n"
    "    annahme(¬Selbst/KannRufen(add; ez; &a)).\n"
    "    annahme(¬Selbst/KannRufen(add; {}; &a; &b)).\n"
    "    Selbst/Rufe(add; ez; &a; &b). annahme(e == 7).\n"
    "    ## zweite Überladung über das Modul\n"
    "    x | D32 = 1,5. y | D32 = 2,25. s | D32. sz | [1]Selbst/Beliebig = { &s }. n | G32 = 0.\n"
    "    weiche Selbst/EigenesModul()/art { /Modul(alle) => { für r | alle { wenn Selbst/KannRufen(r; sz; &x; &y) { Selbst/Rufe(r; sz; &x; &y). n += 1. f |= Selbst/AlsRoutine(Komma; r). annahme(f(x; y) == 3,75). } } } sonst => {} }\n"
    "    annahme(n == 1 ∧ s == 3,75).\n"
    "    p | Punkt. zz | [2]Selbst/Beliebig = { &e; &p }.\n"
    "    Selbst/Rufe(Selbst/Info(Zwei); zz; &a). annahme(e == 6 ∧ p/x == 3 ∧ p/y == 4).\n"
    "    e2; p2 |= Selbst/AlsRoutine(Paarig; Selbst/Info(Zwei))(a). annahme(e2 == 6 ∧ p2/y == 4).\n"
    "    Selbst/Rufe(Selbst/Info(Erhöhe); {}). Selbst/AlsRoutine(Nichtsda; Selbst/Info(Erhöhe))(). annahme(zähler == 102).\n"
    "    zahlen | [3]G32 = { 5; 6; 7 }. folge | []G32 = zahlen. summe | G64. suz | [1]Selbst/Beliebig = { &summe }.\n"
    "    Selbst/Rufe(Selbst/Info(Summe); suz; &folge). annahme(summe == 18).\n"
    "    g | Gross. g/a[39] = 77. ge | Gross. gz | [1]Selbst/Beliebig = { &ge }. f8 | N8 = 250. t | Text = »hallo«. o | Option[*G32] = /Etwas(&a).\n"
    "    Selbst/Rufe(Selbst/Info(Groß); gz; &g; &f8; &t; &o). annahme(ge/a[0] == 250 ∧ ge/a[1] == 5 ∧ ge/a[2] == 3 ∧ ge/a[39] == 77 ∧ g/a[0] == 0).\n"
    "    form | Form = /Leer. fz | [1]Selbst/Beliebig = { &form }. ja | Bool = wahr. d | D64 = 9,0.\n"
    "    Selbst/Rufe(Selbst/Info(Wechsle); fz; &form; &ja; &d). weiche form { /Kreis(r) => { annahme(r == 9). } sonst => { unerreichbar. } }\n"
    "    p1 | Punkt = { /x = 1; /y = 2 }. q1 | Punkt = { /x = 3; /y = 4 }. pz1 | *Punkt = &p1. qz1 | *Punkt = &q1. tz | [2]Selbst/Beliebig = { &p1; &q1 }.\n"
    "    Selbst/Rufe(Selbst/Info(Tausche); tz; &pz1; &qz1). annahme(p1/x == 3 ∧ q1/x == 1 ∧ q1/y == 2).\n"
    "    pz | *Punkt = &p. um | G32 = 10.\n"
    "    Selbst/Rufe(Selbst/Info(Punkt/Schieb); {}; &pz; &um). annahme(p/x == 13).\n"
    "    für m | Selbst/Info(Punkt)/methoden { wenn m/name == »Weit« { Selbst/Rufe(m/signatur; ez; &p). annahme(e == 13000). } }\n"
    "    weiche Selbst/Info(Verschieb)/art { /Vertrag(v) => { annahme(¬Selbst/KannRufen(v/methoden[0]/signatur; {}; &pz; &um)). } sonst => {} }\n"
    "    annahme(¬Selbst/KannRufen(Finde(»Gen«); ez; &a) ∧ ¬Selbst/KannRufen(Selbst/Info(G32); {})).\n"
    "    annahme(Selbst/IstRoutine(Rechenart; add) ∧ ¬Selbst/IstRoutine(Komma; add) ∧ ¬Selbst/IstRoutine(G32; add) ∧ ¬Selbst/IstRoutine(Rechenart; Selbst/Info(Rechenart))).\n"
    "    c |= #! BeimErstellen(). annahme(c == 42).\n"
    "    #ausgabe 2718\n"
    "    ergo 0.\n"
    "}\n";

// Anfangswerte und »#!«, die über Metadaten Routinen rufen: Deren Variablen haben schon ihren Wert
static const char qs_selbst_rufen_reihenfolge[] =
    QS_SW
    "Hol || (s | *Selbst/Symbol) -> G32 { e | G32. z | [1]Selbst/Beliebig = { &e }. Selbst/Rufe(s; z). ergo e. }\n"
    "früh |= Hol(Selbst/Info(LiesSpät)).\n"
    "fest |= #! Hol(Selbst/Info(LiesSpät)).\n"
    "spät | G32 = Rechne().\n"
    "Rechne || () -> G32 { ergo 41 + 1. }\n"
    "LiesSpät || () -> G32 { ergo spät. }\n"
    "Alle || () -> G32 { n | G32 = 0. weiche Selbst/EigenesModul()/art { /Modul(m) => { für s | m { wenn s/marken/länge > 0 { n += Hol(s). } } } sonst => {} } ergo n. }\n"
    "#marke p\n"
    "Eins || () -> G32 { ergo spät + 1. }\n"
    "#marke p\n"
    "Zwo || () -> G32 { ergo Innen(). }\n"
    "Innen || () -> G32 { c |= #! 5 + 6. ergo c. }\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "    annahme(früh == 42 ∧ fest == 42).\n"
    "    k |= #! Alle().\n"
    "    annahme(k == 54 ∧ Alle() == 54).\n"
    "    #ausgabe 2718\n"
    "    ergo 0.\n"
    "}\n";

// Zwei Ausprägungen eines Moduls: eigene Metadaten je Typ, eigener Name je Modul (sss-by8.6, sss-by8.11)
#define QS_SELBST_AUSPRÄGUNG_DATEI "e/qs_selbst_ausprägung.sss"
#define QS_SELBST_AUSPRÄGUNG_IMPORTE \
    "A || #import \"qs_selbst_ausprägung.sss\".\n" \
    "B || #import \"qs_selbst_ausprägung.sss\" { /KAPAZITÄT = 4 }.\n"
static const char qs_selbst_ausprägung_modul[] =
    QS_SW
    "#parameter (KAPAZITÄT | N64 = 128; E | typ = N8).\n"
    "Zeigbar || vertrag { Platz || (*ego) -> N64. }\n"
    "Halter || schablone { x | [KAPAZITÄT]E. }\n"
    "impl Zeigbar für Halter { Platz || (*ego) -> N64 { ergo KAPAZITÄT. } }\n"
    "Eigen || () -> *Selbst/Symbol { ergo Selbst/EigenesModul(). }\n"
    "GRÖSSE || #! Selbst/Info(Halter)/größe.\n";
static const char qs_selbst_ausprägungen[] =
    QS_SW
    "D || #import \"qs_selbst_ausprägung.sss\" { /KAPAZITÄT = 128 }.\n"
    QS_SELBST_AUSPRÄGUNG_IMPORTE
    "C || #import \"qs_selbst_ausprägung.sss\" { /E = P }.\n"
    "P || schablone { a | G64. b | G64. }\n"
    "Kasten[T] || schablone { w | T. }\n"
    "Stufe || (?T | typ) -> G32\n"
    "{\n"
    "    #wenn Selbst/Info(T)/größe == 4 ∧ Selbst/Info(T)/verträge/länge == 1 { ergo 1. }\n"
    "    sonst #wenn Selbst/Info(T)/größe == 128 ∧ Selbst/Info(T)/methoden/länge == 1 { ergo 2. }\n"
    "    sonst { ergo 3. }\n"
    "}\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "    annahme(Selbst/Info(A/Halter)/größe == 128 ∧ Selbst/Info(B/Halter)/größe == 4 ∧ Selbst/Info(C/Halter)/größe == 2048).\n"
    "    annahme(Selbst/Info(A/Halter) != Selbst/Info(B/Halter) ∧ Selbst/Info(A/Halter) != Selbst/Info(C/Halter)).\n"
    "    annahme(Selbst/Info(A/Halter) == Selbst/Info(D/Halter) ∧ A/Eigen() == D/Eigen()).\n"
    "    annahme(Selbst/Info(Kasten[A/Halter])/größe == 128 ∧ Selbst/Info(Kasten[B/Halter])/größe == 4).\n"
    "    annahme(Selbst/Info(B/Halter)/methoden/länge == 1 ∧ Selbst/Info(B/Halter)/verträge[0] == Selbst/Info(B/Zeigbar)).\n"
    "    annahme(A/GRÖSSE == 128 ∧ B/GRÖSSE == 4 ∧ (#! Selbst/Info(B/Halter)/größe) == 4).\n"
    "    annahme(Stufe(B/Halter) == 1 ∧ Stufe(A/Halter) == 2 ∧ Stufe(C/Halter) == 3).\n"
    "    annahme(A/Eigen()/name == »qs_selbst_ausprägung« ∧ B/Eigen()/name == »qs_selbst_ausprägung{KAPAZITÄT=4}«).\n"
    "    annahme(C/Eigen()/name == »qs_selbst_ausprägung{E=P}« ∧ Selbst/Info(B) == B/Eigen()).\n"
    "    b | B/Halter = {}. b/x[3] = 7. annahme(Selbst/Länge(Selbst/Feld(&b; 0)) == 4 ∧ (*Selbst/Als(B/Halter; &b))/x[3] == 7).\n"
    "    #ausgabe 2718\n"
    "    ergo 0.\n"
    "}\n";

// Zwei Module binden dieselbe Datei mit `#lade` ein: jedes hat eigene Typen, auch in `#wenn` und `#anpassen`, dessen
// Teilprogramm die Module neu lädt (sss-by8.12)
#define QS_SELBST_LADE_TEIL "e/qs_selbst_lade_teil.sss"
#define QS_SELBST_LADE_KLEIN "e/qs_selbst_lade_klein.sss"
#define QS_SELBST_LADE_GROSS "e/qs_selbst_lade_groß.sss"
#define QS_SELBST_LADE_IMPORTE \
    "A || #import \"qs_selbst_lade_klein.sss\".\n" \
    "B || #import \"qs_selbst_lade_groß.sss\".\n"
static const char qs_selbst_lade_teil[] =
    QS_SW
    "Zeigbar || vertrag { Platz || (*ego) -> N64. }\n"
    "Halter || schablone { x | [N]N8. }\n"
    "impl Zeigbar für Halter { Platz || (*ego) -> N64 { ergo N. } }\n"
    "GRÖSSE || #! Selbst/Info(Halter)/größe.\n"
    "Eins || () -> G32 { ergo 1. }\n"
    "Eigen || (?X | typ) -> N64\n"
    "#anpassen { #wenn X == G32 { X = Halter. } }\n"
    "{ #wenn Eins() == 1 ∧ X == Halter { ergo Selbst/Info(X)/größe. } sonst { ergo 0. } }\n";
static const char qs_selbst_lade[] =
    QS_SW
    QS_SELBST_LADE_IMPORTE
    "Kasten[T] || schablone { w | T. }\n"
    "IstB || (?T | typ) -> Bool { #wenn T == B/Halter { ergo wahr. } sonst { ergo unwahr. } }\n"
    "Stufe || (?T | typ) -> G32 { #wenn IstB(T) { ergo 9. } sonst { ergo 4. } }\n"
    "Wähle || (?T | typ) -> N64\n"
    "#anpassen { #wenn T == G32 { T = B/Halter. } sonst { T = Kasten[A/Halter]. } }\n"
    "{ ergo Selbst/Info(T)/größe. }\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "    annahme(Selbst/Info(A/Halter)/größe == 4 ∧ Selbst/Info(B/Halter)/größe == 9).\n"
    "    annahme(Selbst/Info(A/Halter) != Selbst/Info(B/Halter) ∧ Selbst/Info(B/Halter) == Selbst/Info(B/Halter)).\n"
    "    annahme(Selbst/Info(Kasten[A/Halter])/größe == 4 ∧ Selbst/Info(Kasten[B/Halter])/größe == 9).\n"
    "    annahme(Selbst/Info(B/Halter)/methoden/länge == 1 ∧ Selbst/Info(B/Halter)/verträge[0] == Selbst/Info(B/Zeigbar)).\n"
    "    annahme(A/GRÖSSE == 4 ∧ B/GRÖSSE == 9 ∧ (#! Selbst/Info(B/Halter)/größe) == 9).\n"
    "    annahme(Stufe(A/Halter) == 4 ∧ Stufe(B/Halter) == 9 ∧ Wähle(G32) == 9 ∧ Wähle(G64) == 4).\n"
    "    annahme(A/Eigen(G32) == 4 ∧ B/Eigen(G32) == 9 ∧ A/Eigen(B/Halter) == 0 ∧ B/Eigen(B/Halter) == 9).\n"
    "    b | B/Halter = {}. b/x[8] = 7. annahme(Selbst/Länge(Selbst/Feld(&b; 0)) == 9 ∧ (*Selbst/Als(B/Halter; &b))/x[8] == 7).\n"
    "    #ausgabe 2718\n"
    "    ergo 0.\n"
    "}\n";

static w32
qs_selbst_module_schreiben(BIS_betriebssystem_t* bs)
{
    return bis_bs_datei_schreiben(bs, bis_text(QS_SELBST_AUSPRÄGUNG_DATEI), bis_text((char*)qs_selbst_ausprägung_modul))
        && bis_bs_datei_schreiben(bs, bis_text(QS_SELBST_LADE_TEIL), bis_text((char*)qs_selbst_lade_teil))
        && bis_bs_datei_schreiben(bs, bis_text(QS_SELBST_LADE_KLEIN),
            bis_text("N || 4.\n#lade \"qs_selbst_lade_teil.sss\".\n"))
        && bis_bs_datei_schreiben(bs, bis_text(QS_SELBST_LADE_GROSS),
            bis_text("N || 9.\n#lade \"qs_selbst_lade_teil.sss\".\n"));
}

static void
qs_selbst_module_löschen(BIS_betriebssystem_t* bs)
{
    bis_bs_datei_löschen(bs, bis_text(QS_SELBST_AUSPRÄGUNG_DATEI));
    bis_bs_datei_löschen(bs, bis_text(QS_SELBST_LADE_TEIL));
    bis_bs_datei_löschen(bs, bis_text(QS_SELBST_LADE_KLEIN));
    bis_bs_datei_löschen(bs, bis_text(QS_SELBST_LADE_GROSS));
}

// Bündel, Generik, `#prägen` und alle passenden Routinen eines Moduls
static const char qs_selbst_rufen_modul[] =
    QS_SW
    "Punkt || schablone { x | G32. }\n"
    "Kiste[T] || schablone { wert | T. }\n"
    "impl[T] Kiste[T] { Hole || (*ego) -> T { ergo ego/wert. } }\n"
    "Mal || (p | Punkt) -> G32 { ergo p/x * 5. }\n"
    "Mal || (p | Punkt; q | G32) -> G32 { ergo p/x * q. }\n"
    "Geheim || () -> G32 { ergo 9. }\n"
    "#import \"std/bündel.sss\".\n"
    "Breit || (a, b | Bündel[D32; 8]; f | D32) -> Bündel[D32; 8] { ergo a * b + Bündel[D32; 8]/Alle(f). }\n"
    "Vier || (a | Bündel[D32; 4]) -> (Bündel[D32; 4]; G32) { ergo a + a; 7. }\n"
    "Um || (x | G32; faktor | G32) -> G32 { ergo x * faktor. }\n"
    "Drei || #prägen Um(faktor = 3).\n"
    "Ausführen || () -> G32\n"
    "{\n"
    "    n | G32 = 0. p | Punkt = { /x = 6 }. q | G32 = 7. e | G32. z | [1]Selbst/Beliebig = { &e }.\n"
    "    weiche Selbst/EigenesModul()/art { /Modul(m) => { für s | m {\n"
    "        wenn Selbst/KannRufen(s; z; &p) { Selbst/Rufe(s; z; &p). annahme(e == 30). n += 1. }\n"
    "        wenn Selbst/KannRufen(s; z; &p; &q) { Selbst/Rufe(s; z; &p; &q). annahme(e == 42). n += 10. }\n"
    "        wenn s/name == »Geheim« ∧ Selbst/KannRufen(s; z) { Selbst/Rufe(s; z). annahme(e == 9). n += 100. }\n"
    "    } } sonst => {} }\n"
    "    annahme(n == 111).\n"
    "    k | Kiste[G32] = { /wert = 8 }. kz |= &k.\n"
    "    Selbst/Rufe(Selbst/Info(Kiste[G32])/methoden[0]/signatur; z; &kz). annahme(e == 8).\n"
    "    a | Bündel[D32; 8] = Bündel[D32; 8]/Alle(2,0). b | Bündel[D32; 8] = Bündel[D32; 8]/Alle(3,0). f | D32 = 1,0. r | Bündel[D32; 8]. rz | [1]Selbst/Beliebig = { &r }.\n"
    "    Selbst/Rufe(Selbst/Info(Breit); rz; &a; &b; &f). annahme(r[0] == 7,0 ∧ r[7] == 7,0).\n"
    "    v | Bündel[D32; 4] = Bündel[D32; 4]/Alle(2,0). w | Bündel[D32; 4]. vz | [2]Selbst/Beliebig = { &w; &e }.\n"
    "    Selbst/Rufe(Selbst/Info(Vier); vz; &v). annahme(w[3] == 4,0 ∧ e == 7).\n"
    "    annahme(Selbst/KannRufen(Selbst/Info(Drei); z; &q)).\n"
    "    #ausgabe 2718\n"
    "    ergo 0.\n"
    "}\n";

static void
selbst_prüfer_prüfung_ausführen(
    SPF_schöpfer_t* schöpfer,
    Selbst_Prüfer* prüfer,
    BIS_text_t name,
    Selbst_Prüfung* prüfung,
    FILE* ausgabe)
{
    QS_AUSGABE(prüfung(schöpfer, prüfer));
}

Selbst_Prüfer
selbst_prüfer(void)
{
    Selbst_Prüfer erg = {0};
    return erg;
}

void
selbst_prüfer_alle_prüfungen_ausführen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer, FILE* ausgabe)
{
    selbst_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Selbstwahrnehmung in VM und nativ (-O0/-O2)"), selbst_prüfer_ausführung_prüfen, ausgabe);
    selbst_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Selbstwahrnehmung: Diagnosen"), selbst_prüfer_fehler_prüfen, ausgabe);
    selbst_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Selbstwahrnehmung: --ohne-sw"), selbst_prüfer_schalter_prüfen, ausgabe);
    selbst_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Abhängige #wenn mit Aufrufen: Diagnosen"), selbst_prüfer_bedingt_prüfen, ausgabe);
    selbst_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Selbst/Beliebig und Dahinter: Diagnosen"), selbst_prüfer_beliebig_prüfen, ausgabe);
    selbst_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Selbst/Beliebig: Abbruch bei falschem Zugriff"), selbst_prüfer_abbruch_prüfen, ausgabe);
    selbst_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("#marke: erlaubte und verbotene Stellen"), selbst_prüfer_marken_prüfen, ausgabe);
    selbst_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Selbstbezug über Zeiger und Sicht, Zyklen als Wert"), selbst_prüfer_selbstbezug_prüfen, ausgabe);
    selbst_prüfer_prüfung_ausführen(schöpfer, prüfer, bis_text("Selbst/Rufe: Schalen nur, wenn das Programm ruft"), selbst_prüfer_schalen_prüfen, ausgabe);
}

Prüfung_Ergebnis
selbst_prüfer_ausführung_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();
#if defined(_WIN32) || defined(WIN32)
    const char* exe = "e/qs_selbst.exe";
#else
    const char* exe = "e/qs_selbst";
#endif

    const SPF_opt_stufe_e stufen[] = {SPF_OPT_STUFE_O0, SPF_OPT_STUFE_O2};
    const char* const programme[] = {qs_selbst_programm, qs_selbst_beliebig, qs_selbst_stufe4, qs_selbst_setzen,
        qs_selbst_rufen, qs_selbst_rufen_reihenfolge, qs_selbst_rufen_modul, qs_selbst_ausprägungen, qs_selbst_lade};
    TEST_ANNAHME(qs_selbst_module_schreiben(&bs), "Module schreiben");
    for (g32 i = 0; i < 2 * (g32)(sizeof(programme) / sizeof(programme[0])); ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, bs, bis_text("e/qs_selbst.sss"), bis_text((char*)programme[i / 2]),
            SPF_SICHERHEIT_DEBUG, stufen[i % 2]);
        TEST_ANNAHME(modul != NULL, "IR fehlt");

        char ausgabe[1024] = {0};
        g32 code = -1;
        TEST_ANNAHME(qs_x64_nativ_bauen_und_ausführen(&sp, &bs, modul, exe, &code, ausgabe, (g64)sizeof(ausgabe)),
            "Verknüpfen");
        if (code != 0)
        {
            fprintf(stderr, "%s\n", ausgabe);
        }
        TEST_ANNAHME_GL_G32(0, code, "Natives Programm muss mit 0 enden");
        TEST_ANNAHME(strstr(ausgabe, "2718") != NULL, "Ausgabe fehlt");

        SPF_diagnostik_t* diag = spf_diagnostik(&sp);
        SPF_backend_t backend = spf_vm_backend();
        void* art = backend.Übersetzen(&sp, modul, diag);
        TEST_ANNAHME(art != NULL, "VM-Übersetzung");
        SPF_ausgabe_puffer_t puffer;
        bis_sf_init(&puffer);
        SPF_backend_optionen_t opt = {.ausgabe_puffer = &puffer};
        SPF_backend_ergebnis_t erg = backend.Ausführen(&sp, art, bis_text("Ausführen"), opt);
        if (!erg.erfolgreich)
        {
            fprintf(stderr, "%.*s\n", (int)erg.fehler_text.größe, erg.fehler_text.daten);
        }
        TEST_ANNAHME(erg.erfolgreich, "VM-Ausführung");
        TEST_ANNAHME(bis_sf_anzahl(&puffer) >= 4, "VM-Ausgabe fehlt");
    }
    qs_selbst_module_löschen(&bs);

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
selbst_prüfer_fehler_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

#define QS_G(A) QS_SW "V || vertrag { M || (*ego) -> G32. }\nListe[T] || schablone { d | []T. }\n" \
    "Id || (x | ?T) -> T { ergo x. }\nF || () -> G32 { ergo 1. }\nG || () { a |= Selbst/Info(" A "). }"
    static const char* const fälle[][2] = {
        { QS_G("V/Fehlt"), "nicht" },
        { QS_G("Liste"), "braucht Typargumente" },
        { QS_G("Id"), "erst als Ausprägung" },
        { QS_G("1 + 2"), "nicht ausgewertet" },
        { QS_G("F()"), "nicht ausgewertet" },
        { QS_G(""), "genau ein Argument" },
        { QS_G("G32; G64"), "genau ein Argument" },
        { QS_G("Unbekannt"), "Unbekannter Bezeichner" },
        { QS_SW "G || () { a |= #! Selbst/Info(G32). }", "keine Adresse" },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, fälle[i][0], fälle[i][1]), "Diagnose fehlt oder ist falsch");
    }
#undef QS_G

    return prüfung_ergebnis_erfolg();
}

// Senkt `quelle` mit »--ohne-sw«; liefert die Anzahl der Meldungen zur Laufzeitverwendung, -1 bei anderem Fehler
static g32
qs_selbst_ohne_sw(BIS_betriebssystem_t bs, const char* quelle)
{
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    SPF_schöpfer_t sch = spf_schöpfer(&sp, &sp, bs);
    sch.ohne_sw = true;
    BIS_text_t datei = bis_text("e/qs_selbst_schalter.sss");

    SPF_lexer_t* lex = spf_lexer(&sp, datei, bis_text((char*)quelle));
    BIS_Feld(SPF_glied_t*) glieder = spf_lexer_starten(&sch, lex, 0);
    SPF_syntax_t* syn = spf_syntax(&sch, datei, glieder);
    SYN_asb_t* asb = spf_syn_starten(syn, 0);

    SEM_zone_t* system = spf_sem_zone(&sp, bis_text("system"), NULL);
    SEM_zone_t* global = spf_sem_zone(&sp, bis_text("global"), system);
    sem_system_zone_init(&sp, system);
    SEM_t* sem = sem_neu(&sp, asb, system, global);
    sem_starten(&sch, sem, true);

    g32 erg = -1;
    SPF_comptime_optionen_t ct_opt = { .max_schritte = SPF_COMPTIME_STANDARD_FUEL };
    if (!spf_diagnostik_hat_fehler(*sem->diagnostik) && spf_comptime_ausführen(&sp, &sch, asb, sem, ct_opt))
    {
        SPF_senker_t* senker = spf_senker_erstellen(&sp);
        spf_senker_init(&sp, senker, &sch, asb, sem);
        if (spf_senker_ausführen(senker) != NULL)
        {
            g32 vorher = bis_feld_anzahl(senker->diagnostik->meldungen);
            w32 ok = spf_senker_selbst_prüfen(senker, bis_text("Ausführen"));
            g32 neu = bis_feld_anzahl(senker->diagnostik->meldungen) - vorher;
            erg = ok == (neu == 0) ? neu : -1;
        }
    }
    bis_speicher_arena_zerstören(&sp);
    return erg;
}

Prüfung_Ergebnis
selbst_prüfer_schalter_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

    // Zur Erstellungszeit und hinter `#wenn` erlaubt, auch wenn die Routine selbst `Info` ruft
    TEST_ANNAHME_GL_G32(0, qs_selbst_ohne_sw(bs, QS_SW
        "Z || () -> N64 { ergo Selbst/Info(G64)/größe. }\n"
        "Ausführen || () -> G32 { a |= #! Z(). annahme(a == 8).\n"
        "  #wenn SELBSTWAHRNEHMUNG { annahme(Z() == 8). } ergo 0. }"), "nur Erstellungszeit");

    // Direkt, über eine aufgerufene Routine und in einer globalen Variable
    TEST_ANNAHME_GL_G32(1, qs_selbst_ohne_sw(bs, QS_SW
        "Ausführen || () -> G32 { a |= Selbst/Info(G32). ergo 0. }"), "direkt");
    TEST_ANNAHME_GL_G32(1, qs_selbst_ohne_sw(bs, QS_SW
        "Z || () -> N64 { ergo Selbst/Info(G64)/größe. }\n"
        "Ausführen || () -> G32 { a |= Z(). ergo 0. }"), "über Aufruf");
    TEST_ANNAHME_GL_G32(1, qs_selbst_ohne_sw(bs, QS_SW
        "g | Text = Selbst/Info(G64)/name.\n"
        "Ausführen || () -> G32 { ergo 0. }"), "global");

    // `Beliebig` und `Dahinter`: gemeldet wird die Stelle im Programm, nicht das `Info` in `Als`
    TEST_ANNAHME_GL_G32(1, qs_selbst_ohne_sw(bs, QS_SW
        "Ausführen || () -> G32 { x | G32. p |= Selbst/Als(G32; &x). ergo 0. }"), "Umwandlung");
    TEST_ANNAHME_GL_G32(1, qs_selbst_ohne_sw(bs, QS_SW
        "V || vertrag { M || (*ego). }\nimpl V für G32 { M || (*ego) { } }\n"
        "F || (d | *dyn V) { w | = Selbst/Dahinter(d). }\n"
        "Ausführen || () -> G32 { x | G32. F(&x). ergo 0. }"), "Dahinter");
    // `IstDahinter` und `DahinterAls` vergleichen nur die Methodentabelle: keine Meldung
    TEST_ANNAHME_GL_G32(0, qs_selbst_ohne_sw(bs, QS_SW
        "V || vertrag { M || (*ego). }\nimpl V für G32 { M || (*ego) { } }\nimpl V für N8 { M || (*ego) { } }\n"
        "F || (d | *dyn V) -> G32 { wenn Selbst/IstDahinter(N8; d) { ergo 0. } ergo *Selbst/DahinterAls(G32; d). }\n"
        "Ausführen || () -> G32 { x | G32. ergo F(&x). }"), "IstDahinter");
    TEST_ANNAHME_GL_G32(0, qs_selbst_ohne_sw(bs, QS_SW
        "Ausführen || () -> G32 { x | G32.\n"
        "  #wenn SELBSTWAHRNEHMUNG { p |= Selbst/Als(G32; &x). } ergo 0. }"), "hinter #wenn");

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
selbst_prüfer_bedingt_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

#define QS_BED(A) QS_SW "P || schablone { x | G32. }\n" A "\nR || () { p | P. F(&p). }"
    static const char* const fälle[][2] = {
        { QS_BED("F || (w | *?T) { #wenn Selbst/FeldTyp(T; »id«) == Selbst/Info(G32) { } }"), "fehlgeschlagen" },
        { QS_BED("F || (w | *?T) { n | N64 = 4. #wenn Selbst/Info(T)/größe == n { } }"), "erst zur Laufzeit" },
        { QS_BED("F || (w | *?T) { #wenn Gibtsnicht(T) { } }"), "Gibtsnicht" },
        { QS_BED("F || (w | *?T) { #wenn Selbst/Info(T)/größe { } }"), "muss Bool sein" },
        { QS_BED("F || (w | *?T) { #wenn Selbst/EigenesModul()/größe == 0 { } }"), "noch unvollständig" },
        { QS_BED("G || (?T | typ) -> Bool { #wenn G(T) { ergo wahr. } ergo unwahr. }\n"
                 "F || (w | *?T) { x |= G(T). }"), "ruft sich selbst auf" },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, fälle[i][0], fälle[i][1]), "Diagnose fehlt oder ist falsch");
    }
#undef QS_BED

    // Methoden des Typparameters (sss-by8.14): es fehlt eine, ihr Rumpf ist falsch, sie braucht die Bedingung selbst
#define QS_MET(RUMPF, MEHR) "Rang || vertrag { Stufe || () -> G32. }\nP || schablone { x | G32. }\n" \
    "impl Rang für P { Stufe || () -> G32 { " RUMPF " } }\n" MEHR \
    "\nF || (x | ?T) -> G32 { #wenn T/Stufe() > 2 { ergo 1. } sonst { ergo 2. } }\nR || () -> G32 { p | P = {}. ergo F(p). }"
#define QS_ALLE(N, A, B, C) "T" N " || schablone { x | G32. }\nimpl Rang für T" N " { Stufe || () -> G32 " \
    "{ a | T" A " = {}. b | T" B " = {}. c | T" C " = {}. ergo F(a) + F(b) + F(c). } }\n"
    static const char* const methoden[][2] = {
        { QS_MET("ergo 7.", ""), NULL },
        { QS_MET("ergo 7.", "O || schablone { x | G32. }\nS || () -> G32 { o | O = {}. ergo F(o). }"), "Eigenschaft 'Stufe'" },
        { QS_MET("ergo gibtsnicht.", ""), "»P/Stufe« lässt sich hier nicht prüfen: Unbekannter Bezeichner 'gibtsnicht'" },
        { QS_MET("p | P = {}. ergo F(p).", ""), "»P/Stufe« lässt sich hier nicht prüfen: Diese Bedingung braucht ihr eigenes Ergebnis" },
        // Jeder braucht jeden: das darf nicht mit jeder Reihenfolge neu beginnen
        { QS_MET("t | T0 = {}. ergo F(t).", QS_ALLE("0", "1", "2", "3") QS_ALLE("1", "0", "2", "3")
            QS_ALLE("2", "0", "1", "3") QS_ALLE("3", "0", "1", "2")), "braucht ihr eigenes Ergebnis" },
        { QS_MET("ergo abs(7).", "C || #bibliothek »c«.\nfremd C { abs || (x | G32) -> G32. }"), "keinen fremden Code" },
    };
    for (size_t i = 0; i < sizeof(methoden) / sizeof(methoden[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, methoden[i][0], methoden[i][1]), "Methoden des Typparameters: Diagnose fehlt oder ist falsch");
    }
#undef QS_ALLE
#undef QS_MET

    // `#annahme` auf Metadaten (sss-eeo)
#define QS_ANN(A) QS_SW "P || schablone { x | G32. }\n" \
    "Parameter || (s | *Selbst/Symbol) -> N64 { weiche s/art { /Routine(r) => { ergo r/parameter/länge. } sonst => {} } ergo 0. }\n" A
    static const char* const annahmen[][2] = {
        { QS_ANN("V || vertrag { #annahme Selbst/HatFeld(Ego; »id«) »braucht id«. }\nimpl V für P { }"),
            "»P« erfüllt eine Annahme des Vertrags »V« nicht: braucht id" },
        { QS_ANN("V || vertrag { #annahme Selbst/HatFeld(Ego/E; »id«) »E braucht id«. E | typ. }\nimpl V für P { E | typ = P. }"),
            "E braucht id" },
        { QS_ANN("F || (a | G32) { }\n#annahme Parameter(Selbst/Info(F)) == 2 »zwei Parameter«."), "zwei Parameter" },
        { QS_ANN("F || () { a | G32. #annahme Selbst/Info(a) == Selbst/Info(G64) »a ist G64«. }"), "a ist G64" },
        { QS_ANN("a | G32 = 1.\n#annahme Selbst/Info(a) == Selbst/Info(G64) »a ist G64«."), "a ist G64" },
        { QS_ANN("F || (n | N64) { #annahme Selbst/Info(n)/größe == n. }"), "erst zur Laufzeit" },
        { QS_ANN("F || (w | ?T) { #annahme Selbst/Info(w)/größe == 8 »8 Bytes«. }\nG || () { F(G64(1)). F(G32(1)). }"), "8 Bytes" },
        { QS_ANN("F || (w | *?T) { #annahme Selbst/HatFeld(T; »id«) »T braucht id«. }\nG || () { p | P. F(&p). }"), "T braucht id" },
        { QS_ANN("V || vertrag { #annahme Selbst/Info(Ego)/größe == 8 »8 Bytes«. F || (*ego) -> G32. }\n"
                 "R || (f | *dyn V) { }\nS || () { n |= 5. R(() -> G32 mit (n) { ergo n. }). }"), "8 Bytes" },
    };
    for (size_t i = 0; i < sizeof(annahmen) / sizeof(annahmen[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, annahmen[i][0], annahmen[i][1]), "#annahme: Diagnose fehlt oder ist falsch");
    }
    // Eine Methode darf nach ihrem eigenen Typ fragen, ein Vertrag nach Methoden, die erst später stehen
    TEST_ANNAHME(qs_fremd_meldet(bs, QS_ANN(
        "V || vertrag { #annahme Selbst/HatMethode(Ego; »Später«) »braucht Später«. }\nimpl V für P { }\n"
        "impl P { Später || (*ego; n | G64) {\n"
        "  #annahme Selbst/Info(ego) == Selbst/Info(*P). #annahme Selbst/Info(ego/x) == Selbst/Info(G32).\n"
        "  für i | 0..2 { #annahme Selbst/Info(i) == Selbst/Info(G32) ∧ Selbst/Info(n) == Selbst/Info(G64). } } }\n"
        "Id || (w | *?T) -> G32 { #annahme Selbst/HatFeld(T; »x«) »x«. ergo w/x. }\n"
        "Hol || () -> G32 { p | P = { /x = 9 }. ergo Id(&p). }\n#annahme Hol() == 9 »neun«."), NULL),
        "#annahme auf Metadaten erfüllt");
#undef QS_ANN

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
selbst_prüfer_beliebig_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

#define QS_BEL(A) QS_SW "P || schablone { x | G32. }\nV || vertrag { M || (*ego). }\nimpl V für P { M || (*ego) { } }\n" \
    "N || (w | Selbst/Beliebig) { }\nG || () { p | P. d | *dyn V = &p. x | G32. " A " }"
    static const char* const fälle[][2] = {
        { QS_BEL("w | Selbst/Beliebig = { /typ = Selbst/Info(G64) }."), "lässt sich nicht zusammensetzen" },
        { QS_BEL("w | Selbst/Beliebig = { }."), "lässt sich nicht zusammensetzen" },
        { QS_BEL("a | = { /typ = Selbst/Info(G64) }. w | Selbst/Beliebig = a."), "entsteht aus einem Zeiger" },
        { QS_BEL("w | Selbst/Beliebig = &x. w/typ = Selbst/Info(G64)."), "unveränderlichen Wert" },
        { QS_BEL("w | Selbst/Beliebig = &x. q |= &w/typ."), "keine Adresse" },
        { QS_BEL("q | *G64 = Selbst/Umdeuten(G64; (&x))."), "vorbehalten" },
        { QS_BEL("N(p)."), "entsteht aus einem Zeiger" },
        { QS_BEL("N(5)."), "entsteht aus einem Zeiger" },
        { QS_BEL("N(nichts)."), "entsteht aus einem Zeiger" },
        { QS_BEL("N(d)."), "Selbst/Dahinter" },
        { QS_BEL("w | = Selbst/Dahinter(&p)."), "erwartet einen Wert vom Typ" },
        { QS_BEL("w | = Selbst/Dahinter(d; d)."), "genau ein Argument" },
        { QS_BEL("b | = Selbst/IstDahinter(P; &p)."), "zweites Argument" },
        { QS_BEL("b | = Selbst/IstDahinter(G64; d)."), "erfüllt den Vertrag" },
        { QS_BEL("q | = Selbst/DahinterAls(P)."), "einen Typ und einen" },
        { QS_SW "T || schablone { mit w | Selbst/Beliebig. }", "nicht einbetten" },
        { QS_SW "B || schablone #eingebaut { a | G32. }", "mitgelieferten Modulen" },
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, fälle[i][0], fälle[i][1]), "Diagnose fehlt oder ist falsch");
    }
#undef QS_BEL

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
selbst_prüfer_abbruch_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

#define QS_ABB(A) QS_SW "Option[T] || variante { Nichts. Etwas | T. }\n" "K || schablone { a | G32. }\n" \
    "S || (w | Selbst/Beliebig) { p |= Selbst/Als(G32; w). *p = 1. }\n" \
    "Ausführen || () -> G32 { x | G32. k | K. w | [2]G32. " A " ergo 0. }"
#define QS_RUF(A) QS_SW "Weit || typ = (G64) -> G32.\nF || (x | G32) -> G32 { ergo x. }\n" \
    "Ausführen || () -> G32 { x | G32. g | G64. z | [1]Selbst/Beliebig = { &x }. " \
    "falsch | [1]Selbst/Beliebig = { &g }. " A " ergo 0. }"
    static const char* const fälle[] = {
        QS_ABB("p |= Selbst/Als(G64; &x)."),
        QS_ABB("S(Selbst/Element(&w; 2))."),
        QS_ABB("S(Selbst/Feld(&k; 1))."),
        QS_ABB("S(Selbst/Feld(&x; 0))."),
        QS_ABB("S(Selbst/Ziel(&x))."),
        QS_ABB("Selbst/SetzeEintrag(&x; 0)."),
        QS_ABB("o | Option[G32]. Selbst/SetzeEintrag(&o; 2)."),
        QS_ABB("o | Option[*G32] = /Nichts. Selbst/SetzeEintrag(&o; 1)."),
        QS_SW "V || vertrag { M || (*ego). }\nimpl V für G32 { M || (*ego) { } }\nimpl V für G64 { M || (*ego) { } }\n"
              "Ausführen || () -> G32 { x | G32. d | *dyn V = &x. p |= Selbst/DahinterAls(G64; d). ergo 0. }",
        QS_RUF("Selbst/Rufe(Selbst/Info(F); z)."),
        QS_RUF("Selbst/Rufe(Selbst/Info(F); {}; &x)."),
        QS_RUF("Selbst/Rufe(Selbst/Info(F); z; &g)."),
        QS_RUF("Selbst/Rufe(Selbst/Info(F); falsch; &x)."),
        QS_RUF("Selbst/Rufe(Selbst/Info(G32); {})."),
        QS_RUF("f |= Selbst/AlsRoutine(Weit; Selbst/Info(F))."),
        QS_RUF("f |= Selbst/AlsRoutine(Weit; Selbst/Info(G32))."),
        QS_SW QS_SELBST_AUSPRÄGUNG_IMPORTE
        "Ausführen || () -> G32 { b | B/Halter = {}. p |= Selbst/Als(A/Halter; &b). ergo 0. }",
        QS_SW QS_SELBST_LADE_IMPORTE
        "Ausführen || () -> G32 { b | B/Halter = {}. p |= Selbst/Als(A/Halter; &b). ergo 0. }",
    };
    TEST_ANNAHME(qs_selbst_module_schreiben(&bs), "Module schreiben");
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(
            &sp, bs, bis_text("e/qs_selbst_abbruch.sss"), bis_text((char*)fälle[i]),
            SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
        TEST_ANNAHME(modul != NULL, "IR fehlt");
        SPF_backend_t backend = spf_vm_backend();
        void* art = backend.Übersetzen(&sp, modul, spf_diagnostik(&sp));
        TEST_ANNAHME(art != NULL, "VM-Übersetzung");
        SPF_backend_optionen_t opt = {0};
        SPF_backend_ergebnis_t erg = backend.Ausführen(&sp, art, bis_text("Ausführen"), opt);
        TEST_ANNAHME(!erg.erfolgreich, "Der falsche Zugriff muss abbrechen");
        bis_speicher_arena_zerstören(&sp);
    }
#undef QS_ABB
#undef QS_RUF
    qs_selbst_module_löschen(&bs);

    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
selbst_prüfer_marken_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

    static const char* const verboten[] = {
        "F || () { #marke a\n x |= 1. }",
        "F || () { x |= 1.\n #marke a\n }",
        "F || () { #marke a\n <b>. }",
        "#marke a\nx | G32 = 1.",
        "#marke a\nN || 4.",
        "#marke a\nG || typ = G32.",
        "#marke a\nP || schablone { }\n#marke b\nimpl P { }",
        "#marke a\nC || #bibliothek »c«.",
        "C || #bibliothek »c«.\n#marke a\nfremd C { M || () -> G32. }",
        "#marke a\n#wenn wahr { }",
        "P || schablone { x | G32.\n #marke a\n }",
        "P || schablone {\n #marke a\n #wenn wahr { x | G32. } }",
        "V || variante { A.\n #marke a\n }",
        "V || vertrag { #marke a\n E | typ. }",
        "F || (#marke a ?T | typ) { }",
        "F || () { }\n#marke a\n",
    };
    for (size_t i = 0; i < sizeof(verboten) / sizeof(verboten[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, verboten[i], "steht nur vor"), "Marke an dieser Stelle ist ein Fehler");
    }
    TEST_ANNAHME(qs_fremd_meldet(bs, "#marke 5\nP || schablone { }", "steht ein Name"), "Marke ohne Namen");
    TEST_ANNAHME(qs_fremd_meldet(bs,
        "C || #bibliothek »c«.\nfremd C { #marke a\n M || () -> G32. }\n"
        "V || vertrag { #marke b\n N || (*ego). }\nS || schablone { }\nimpl S { #marke c\n O || () { } }", NULL),
        "Marken an fremden Routinen und Methoden sind erlaubt");

    return prüfung_ergebnis_erfolg();
}

// Zählt Routinen, deren Name mit `anfang` beginnt
static g32
qs_selbst_routinen_zählen(SPF_ir_modul_t* modul, const char* anfang)
{
    g32 erg = 0;
    for (n64 i = 0; i < bis_sf_anzahl(&modul->routinen); ++i)
    {
        BIS_text_t name = bis_sf_element(&modul->routinen, i)->name;
        erg += name.größe >= (g64)strlen(anfang) && memcmp(name.daten, anfang, strlen(anfang)) == 0;
    }
    return erg;
}

Prüfung_Ergebnis
selbst_prüfer_schalen_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_speicher_t sp = bis_speicher_arena(BIS_SPEICHER_MERKMAL_0);
    BIS_betriebssystem_t bs = bis_bs();

#define QS_SCHALE(A) QS_SW "F || (x | G32) -> G32 { ergo x. }\nG || (y | G32) -> G32 { ergo y + 1. }\n" \
    "Ausführen || () -> G32 { x | G32. z | [1]Selbst/Beliebig = { &x }. #ausgabe Selbst/Info(F)/name " \
    "#ausgabe Selbst/Info(G)/name " A " ergo 0. }"
    static const struct { const char* quelle; g32 schalen; } fälle[] = {
        { QS_SCHALE(""), 0 },
        { QS_SCHALE("Selbst/Rufe(Selbst/Info(F); z; &x)."), 1 }, // eine für beide: gleiche Signatur
    };
    for (size_t i = 0; i < sizeof(fälle) / sizeof(fälle[0]); ++i)
    {
        SPF_ir_modul_t* modul = qs_x64_text_zu_ir(&sp, bs, bis_text("e/qs_selbst_schale.sss"),
            bis_text((char*)fälle[i].quelle), SPF_SICHERHEIT_DEBUG, SPF_OPT_STUFE_O0);
        TEST_ANNAHME(modul != NULL, "IR fehlt");
        TEST_ANNAHME_GL_G32(fälle[i].schalen, qs_selbst_routinen_zählen(modul, "__selbst_schale::"), "Anzahl der Schalen");
    }
#undef QS_SCHALE

    bis_speicher_arena_zerstören(&sp);
    return prüfung_ergebnis_erfolg();
}

Prüfung_Ergebnis
selbst_prüfer_selbstbezug_prüfen(SPF_schöpfer_t* schöpfer, Selbst_Prüfer* prüfer)
{
    (void)schöpfer;
    (void)prüfer;
    BIS_betriebssystem_t bs = bis_bs();

    // Keine Routine nennt die Typen in ihrer Signatur: so trat der falsche Zyklus auf
    static const char* const erlaubt[] = {
        "K || schablone { w | G32. n | *K. }",
        "K || schablone { w | G32. n | *K. }",
        "K || schablone { n | []K. m | [*]K. }",
        "Option[T] || variante { Nichts. Etwas | T. }\nK || schablone { n | Option[*K]. }",
        "S || schablone { a | A. }\nA || variante { Z | { z | *S. }. N. }",
        "S || schablone { a | A. }\nA || variante { L | []F. N. }\nF || schablone { t | *S. }",
        "A || variante { Z | *A. N. }",
        "A || variante { Z | []A. N. }",
    };
    for (size_t i = 0; i < sizeof(erlaubt) / sizeof(erlaubt[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, erlaubt[i], NULL), "Selbstbezug über Zeiger oder Sicht ist erlaubt");
    }

    static const char* const verboten[] = {
        "A || schablone { a | A. }",
        "A || schablone { b | B. }\nB || schablone { a | A. }",
        "A || schablone { a | [2]A. }",
        "A || schablone { b | [2]B. }\nB || schablone { a | [2]A. }",
        "V || variante { Z | V. N. }",
        "V || variante { Z | (G32; V). N. }",
        "A || schablone { v | V. }\nV || variante { Z | A. N. }",
    };
    for (size_t i = 0; i < sizeof(verboten) / sizeof(verboten[0]); ++i)
    {
        TEST_ANNAHME(qs_fremd_meldet(bs, verboten[i], "Zirkul"), "Ein Typ kann sich nicht als Wert enthalten");
    }

    return prüfung_ergebnis_erfolg();
}

#undef QS_SW
