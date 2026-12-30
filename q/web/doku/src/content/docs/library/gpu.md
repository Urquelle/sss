---
title: Grafikeinheit
description: Dreiecke mit Shadern in SSS zeichnen, mit std/grafik und seinem Softwarezeichner.
sidebar:
  order: 13
---

`#import "std/grafik/software.sss".`. Es gibt zwei Module:

- `std/grafik/einheit.sss` definiert den Vertrag `Grafikeinheit`, die Kennungen der Ressourcen, die Leitungsbeschreibung und den Vertrag
  `Shader`.
- `std/grafik/software.sss` setzt ihn als `Softwaregrafikeinheit` um, als 3D-Rasterung in SSS, die auf dem Prozessor läuft. Denselben
  Vertrag erfüllt das Backend für [Direct3D 12](#auf-der-grafikkarte-zeichnen-windows).

Ein Programm spricht mit einer `*dyn Grafikeinheit` und hängt deshalb nicht vom Backend ab. Einen eingebauten Bildschirm gibt es nicht:
Gezeichnet wird immer in Texturen. Ein Fenster bekommt eine `Oberfläche`, die die Farbtextur des laufenden Einzelbilds herausgibt.

## Ein Shader

Ein Shader ist eine gewöhnliche `schablone`. Ihre Felder sind die Uniforms, und es zählen die Werte, die sie bei `Zeichne` haben.

```sss
#import "std/grafik/software.sss".
#import "std/grafik/einheit.sss".
Mathe || #import "std/mathe.sss".
#import "std/kern.sss".

Einfarbig || schablone
{
    matrix | Mathe/Mat4.
    farbe  | Mathe/Vek4.
}

impl Shader für Einfarbig
{
    Vertex || (*ego; ein | *Vertexeingabe) -> Vertexausgabe
    {
        aus | Vertexausgabe = {}.
        ort | Mathe/Vek4 = ein/werte[0].
        aus/ort = ego/matrix/MalVek4(ort).
        ergo aus.
    }

    Fragment || (*ego; ein | *Fragmenteingabe) -> Option[Mathe/Vek4]
    {
        ergo /Etwas(ego/farbe).
    }
}
```

| Typ | Inhalt |
|---|---|
| `Vertexeingabe` | `nummer` (Nummer des Vertex), `werte` (8 × `Vek4`, gefüllt nach der Vertexanordnung) |
| `Vertexausgabe` | `ort` (Clip-Raum), `werte` (8 × `Vek4`, interpoliert) |
| `Fragmenteingabe` | `ort` (Pixelmitte x und y, Tiefe, 1 : w), `werte`, `Abtaste(platz; uv)` für Texturen |

Mit `/Nichts` verwirft `Fragment` das Pixel.

## Einen Shader in HLSL übersetzen

Mit `#import "std/grafik/hlsl.sss".` übersetzt der Ersteller jedes `impl Shader` nach HLSL (Shader Model 5.1, Einstiegspunkte `sss_vs` und
`sss_ps`). `shader/HlslQuelle()` gibt den Quelltext zurück, `HlslUniformGröße()` und `HlslUniforms()` die Bytes der Uniforms. Das benutzen
Backends auf der Grafikkarte; der Softwarezeichner braucht es nicht.

Ein Shader, dessen `Fragment` immer `ein/Abtaste(0; uv)` mal `werte[1]` ergibt, mit `uv` in x und y von `werte[0]`, kann das mit
`Art || (*ego) -> Fragmentart { ergo /TexelMalFarbe. }` sagen. Der Softwarezeichner füllt dann ganze Pixelzeilen, statt `Fragment` für
jedes zu rufen. `Zeichner2D` tut das.

Ein Shader, den der Übersetzer annimmt, darf lokale Variablen, Rechnen, `wenn`, `für` über Bereiche und Felder, `solange`, `weiche`, eigene
Routinen und Methoden (auch generische), `std/mathe`, [Bündel](../bundles/#in-shadern) aus vier Bahnen mit 32 Bit (`D32x4`, `G32x4`,
`N32x4`), Schablonen, Varianten ohne Nutzdaten, `Option[Vek4]` und `ein/Abtaste` benutzen. **Nicht** erlaubt sind Zeiger außer als
Parameter, Sichten, `Text`, Speicher anfordern, `*dyn`, veränderliche globale Variablen, Rekursion, `fremd`-Routinen und Schreiben nach
`ego`. Was sich nicht übersetzen lässt, ist ein Fehler an seiner Stelle.

- `N64` und `G64` sind auf der Grafikkarte nur 32 Bit breit; `N8`, `N16`, `G8`, `G16`, `D64` und Ganzzahlen mit 128 Bit sind Fehler.
- Prüfungen zur Laufzeit gibt es dort nicht: `annahme` und `Panik` entfallen, und ein Index außerhalb eines Feldes wird nicht gemeldet.
  Solche Fehler findet man mit dem Softwarezeichner.

## Ein Einzelbild zeichnen

```sss
#import "std/grafik/software.sss".
#import "std/prüf.sss".
#import "std/fenster.sss".
#import "std/grafik/einheit.sss".
Mathe || #import "std/mathe.sss".
#import "std/grafik/bild.sss".
#import "std/kern.sss".

Dreieck || schablone { farbe | Mathe/Vek4. }

impl Shader für Dreieck
{
    ## Ohne Vertexpuffer: Die drei Ecken entstehen aus der Nummer des Vertex
    Vertex || (*ego; ein | *Vertexeingabe) -> Vertexausgabe
    {
        aus | Vertexausgabe = {}.
        aus/ort = { /x = -1; /y = -1; /z = 0,5; /w = 1 }.
        wenn ein/nummer == 1 { aus/ort/x = 1. }
        wenn ein/nummer == 2 { aus/ort/x = 0. aus/ort/y = 1. }
        ergo aus.
    }

    Fragment || (*ego; ein | *Fragmenteingabe) -> Option[Mathe/Vek4]
    {
        ergo /Etwas(ego/farbe).
    }
}

Zeichnen || (einheit | *dyn Grafikeinheit)
{
    ziel; f |= einheit/ErstelleTextur(/Rgba8; 64; 48).
    PrüfeFehler(f; /KeinFehler).

    shader | Dreieck = { /farbe = { /x = 1; /y = 0,5; /z = 0; /w = 1 } }.
    kennung; g |= einheit/ErstelleShader(&shader).
    PrüfeFehler(g; /KeinFehler).

    beschreibung | Leitungsbeschreibung = {}.
    beschreibung/shader = kennung.
    leitung; h |= einheit/ErstelleLeitung(&beschreibung).
    PrüfeFehler(h; /KeinFehler).

    einheit/EinzelbildBeginnen().
    durchgang | Durchgang = {}.
    durchgang/farbe = ziel.
    durchgang/farbe_leeren = /Etwas(Farbe/Rgb(0; 0; 0)).
    einheit/DurchgangBeginnen(&durchgang).
    einheit/SetzeLeitung(leitung).
    einheit/Zeichne(3).
    einheit/DurchgangBeenden().
    einheit/EinzelbildBeenden().

    bild; i |= einheit/LeseTextur(ziel).
    PrüfeFehler(i; /KeinFehler).
    bild/Freigeben().
}

Ausführen || () -> G32
{
    soft | Softwaregrafikeinheit = Softwaregrafikeinheit/Neu().
    final soft/Freigeben().
    Zeichnen(&soft).
    ergo 0.
}
```

## Ressourcen

Jede Ressource ist eine kleine Kennung als Wert, mit einer Generation. Eine zerstörte Kennung bleibt ungültig, auch wenn ihr Platz wieder
benutzt wird.

| Ressource | Erzeugen | Hinweise |
|---|---|---|
| `Pufferkennung` | `ErstellePuffer(größe)` | genullte Bytes; füllen mit `SchreibePuffer(p; daten; ab)`. `AlsBytes(sicht)` macht aus einer Sicht Bytes |
| `Texturkennung` | `ErstelleTextur(format; breite; höhe)` | `/Rgba8` oder `/Tiefe32F`; `SchreibeTextur`, `LeseTextur`, `TexturGröße` |
| `Abtasterkennung` | `ErstelleAbtaster(art)` | `filter`: `/Nächster`, `/Linear`; `rand`: `/Klemmen`, `/Wiederholen` |
| `Shaderkennung` | `ErstelleShader(&shader)` | der Shaderwert muss länger leben als die Kennung |
| `Leitungskennung` | `ErstelleLeitung(&beschreibung)` | Shader, Vertexanordnung, `übergaben`, `tiefentest`, `rückseiten_ausblenden`, `mischung` (`Mischart`: `/Aus`, `/Alpha`, `/Vormultipliziert`) |
| `Oberfläche` | `ErstelleOberfläche(&fenster)` | siehe unten |

Fehlt etwas (Speicher, eine unmögliche Größe), kommt ein `Fehler` zurück. Programmierfehler halten das Programm an: eine veraltete Kennung,
`Zeichne` außerhalb eines Durchgangs, ein Index außerhalb eines Puffers, das Abtasten des eigenen Ziels.

Eine **Vertexanordnung** zählt die Attribute eines Vertex auf. Das i-te Attribut kommt in `ein/werte[i]` an; fehlende Komponenten sind 0,
die vierte ist 1.

```sss fragment
beschreibung/layout/abstand = TypGröße(Ecke).
beschreibung/layout/Attribut(/Zahl3; 0).      ## 1 bis 4 D32: /Zahl1 … /Zahl4
beschreibung/layout/Attribut(/Farbe8; 12).    ## 4 × N8, gelesen als 0..1
beschreibung/übergaben = 1.                   ## wie viele werte den Fragmentshader erreichen
```

Indizes sind `N32` (`/Voll`, die Vorgabe) oder `N16` (`/Kurz`): `SetzeIndexpuffer(puffer; /Kurz)`, dann
`ZeichneIndiziert(anzahl; erster; basis)`.

## Gepflogenheiten

- Der Ursprung von Texturen, Sichtfenster und Schnittbereich ist oben links.
- Im Clip-Raum zeigt y nach oben, die Tiefe geht von 0 bis 1.
- Vorderseiten laufen gegen den Uhrzeigersinn.
- Pixelmitten liegen bei 0,5, und es gilt die Regel »oben links«, wie in Direct3D.
- `Mat4/Perspektive`, `BlickAuf` und `Orthogonal` aus [`std/mathe`](../math/) passen dazu.

## Ein Einzelbild im Fenster zeigen

`ErstelleOberfläche(&fenster)` erzeugt eine Oberfläche in der Größe des Fensters. Für jedes Einzelbild zeichnet man in
`AktuelleTextur(fläche)`, beendet das Einzelbild und ruft `Präsentieren(fläche)`. Nach einem Ereignis `/GrößeGeändert` ruft man
`GrößeSetzen`; von selbst ändert die Oberfläche ihre Größe nicht, und die alte Texturkennung wird ungültig. Eine kleinere Oberfläche als
das Fenster wird gestreckt, ein billiger Weg zu mehr Tempo.

Die Variable `Fenster` muss so lange leben wie die Oberfläche.

## Auf der Grafikkarte zeichnen (Windows)

`std/grafik/d3d12.sss` bietet `D3D12Grafikeinheit`, denselben Vertrag über D3D12. Ein Programm, das über `*dyn Grafikeinheit` zeichnet,
ändert sich nicht.

```sss fragment
#import "std/grafik/d3d12.sss".

karte; f |= D3D12Grafikeinheit/Neu().
wenn f/IstNio() { … }                      ## hier kein D3D12: /NichtUnterstützt
final karte/Freigeben().
einheit | *dyn Grafikeinheit = &karte.
```

- `Neu({ /software = wahr })` benutzt WARP, die Rasterung von Microsoft, die keine Grafikkarte braucht; `{ /prüfschicht = wahr }` schaltet
  die Prüfschicht von D3D12 ein, und `Prüfmeldungen()` gibt deren Fehler aus und zurück.
- Außerhalb von Windows und auf einem Rechner ohne D3D12 gibt `Neu` den Fehler `NichtUnterstützt` zurück.
- Shader werden zur Erstellungszeit nach HLSL übersetzt (siehe oben) und beim Erzeugen von `D3DCompile` übersetzt. Am Ende jedes
  Einzelbilds wartet das Programm auf die Grafikkarte.
- Eine Oberfläche ist eine Swapchain von DXGI; eine kleinere Oberfläche als das Fenster wird mit Filter gestreckt. Ohne Desktop (eine
  Dienstsitzung) gibt `ErstelleOberfläche` den Fehler `NichtUnterstützt` zurück. Ein verlorenes Gerät meldet `Präsentieren` als
  `GrafikFehler`; die Einheit lässt sich dann nur noch freigeben.
- Vertexattribute müssen an Vielfachen von 4 beginnen, und Texturen sind höchstens 16384 Pixel breit und hoch.

Beispiel: [`d/beispiel_d3d12.sss`](https://github.com/Urquelle/sss/blob/master/d/beispiel_d3d12.sss).

## Tempo

Der Softwarezeichner läuft auf einem Faden und verspricht keine Bildrate. Flüssig ist er nur in nativen Programmen. In der VM ist er für
kleine Bilder gedacht.

`TexturBild(textur)` gibt das Bild hinter einer `Rgba8`-Textur ohne Kopie heraus. Wer selbst hineinzeichnet, ruft danach
`TexturGeändert(textur)`. `TexturStand(textur; x0; y0; x1; y1)` gibt eine Zahl zurück, die gleich bleibt, solange die Pixel dieses
Ausschnitts es tun.

Oberflächen malt der [`WielandKachelzeichner`](../wieland/) viel schneller, als der Shader es auf dieser Einheit tut.

```bash
sss --backend x64 -o wuerfel.exe d/beispiel_wuerfel.sss
```

Beispiele: [`d/beispiel_grafik.sss`](https://github.com/Urquelle/sss/blob/master/d/beispiel_grafik.sss) (ohne Fenster) und
[`d/beispiel_wuerfel.sss`](https://github.com/Urquelle/sss/blob/master/d/beispiel_wuerfel.sss) (ein Würfel mit Textur im Fenster).
