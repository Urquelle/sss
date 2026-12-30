// Zeichnet die Zeichenliste von Wieland mit WebGL2 auf eine Leinwand. Der Shader ist der `WielandShader` aus
// d/std/wieland/grafikzeichner.sss; wer dort etwas ändert, ändert es auch hier (s/web_grafik_prüfen.mjs vergleicht).

const ECKE = 64; // Bytes einer `ZeichenEcke`
const BEFEHL = 7; // Zahlen eines Befehls: Schnittbereich (x, y, Breite, Höhe), Textur, erster Index, Anzahl
const VERLUST_WARTET = 3000; // ms: so lange darf der Erkunder brauchen, um einen verlorenen Kontext wiederzubringen

// Ort, u v, lx ly, hb hh, Radien, rand modus, farbe, rand_farbe: [Zahlen, Versatz in Bytes, Bytes statt Gleitkomma]
const ATTRIBUTE = [[2, 0], [2, 8], [2, 16], [2, 24], [4, 32], [2, 48], [4, 56, true], [4, 60, true]];

const VERTEX = `#version 300 es
precision highp float;
layout(location = 0) in vec2 ort;
layout(location = 1) in vec2 uv_ein;
layout(location = 2) in vec2 l_ein;
layout(location = 3) in vec2 h_ein;
layout(location = 4) in vec4 r_ein;
layout(location = 5) in vec2 art_ein;
layout(location = 6) in vec4 farbe_ein;
layout(location = 7) in vec4 rand_ein;
uniform vec2 ziel;
out vec2 uv;
out vec2 l;
flat out vec2 h;
flat out vec4 r;
out vec2 art;
out vec4 farbe;
out vec4 rand_farbe;
void main() {
    uv = uv_ein; l = l_ein; h = h_ein; r = r_ein; art = art_ein; farbe = farbe_ein; rand_farbe = rand_ein;
    gl_Position = vec4(ort.x * 2.0 / ziel.x - 1.0, 1.0 - ort.y * 2.0 / ziel.y, 0.0, 1.0);
}`;

const FRAGMENT = `#version 300 es
precision highp float;
in vec2 uv;
in vec2 l;
flat in vec2 h;
flat in vec4 r;
in vec2 art; // x (rand) ist bei freier Rasterung an jeder Ecke anders
in vec4 farbe;
in vec4 rand_farbe;
uniform sampler2D bild;
out vec4 aus;

float ws_erf(float x) {
    float a = abs(x);
    float t = 1.0 / (1.0 + 0.3275911 * a);
    float p = t * (0.254829592 + t * (-0.284496736 + t * (1.421413741 + t * (-1.453152027 + t * 1.061405429))));
    float y = 1.0 - p * exp(-a * a);
    return x < 0.0 ? -y : y;
}
float deckung(float d) { return clamp(0.5 - d, 0.0, 1.0); }
float ecke() {
    float e = l.x >= 0.0 ? (l.y < 0.0 ? r.y : r.z) : (l.y < 0.0 ? r.x : r.w);
    return min(min(e, h.x), h.y);
}
float abstand() {
    float e = max(ecke(), 0.0);
    vec2 q = abs(l) - h + e;
    vec2 a = max(q, 0.0);
    return sqrt(a.x * a.x + a.y * a.y) + min(max(q.x, q.y), 0.0) - e;
}
float schatten_x(float x, float y, float sigma, float e) {
    float delta = min(h.y - e - abs(y), 0.0);
    float kurve = h.x - e + sqrt(max(e * e - delta * delta, 0.0));
    float s = 0.70710678 / sigma;
    return ws_erf((x + kurve) * s) * 0.5 - ws_erf((x - kurve) * s) * 0.5;
}
float schatten(float sigma) {
    float e = ecke();
    float tief = l.y - h.y, hoch = l.y + h.y;
    float anfang = clamp(-3.0 * sigma, tief, hoch), ende = clamp(3.0 * sigma, tief, hoch);
    float schritt = (ende - anfang) * 0.25;
    float norm = 0.3989423 / sigma;
    float w = 0.0;
    for (int i = 0; i < 4; i++) {
        float y = anfang + schritt * (float(i) + 0.5);
        w += schatten_x(l.x, l.y - y, sigma, e) * norm * exp(-y * y / (2.0 * sigma * sigma)) * schritt;
    }
    return clamp(w, 0.0, 1.0);
}
float bit(float zahl, float teiler) {
    float q = floor(zahl / teiler);
    return q - floor(q * 0.5) * 2.0;
}
float bayer(vec2 p) {
    float w = 0.0;
    float teiler = 1.0, gewicht = 16.0;
    for (int i = 0; i < 3; i++) {
        float x = bit(p.x, teiler), y = bit(p.y, teiler);
        w += (2.0 * abs(x - y) + y) * gewicht;
        teiler *= 2.0;
        gewicht *= 0.25;
    }
    return (w + 0.5) / 64.0;
}
float end_abstand(vec2 u) {
    float dx = max(abs(dot(l, u) - h.x) - h.y, 0.0);
    float tau = l.y * u.x - l.x * u.y;
    return sqrt(dx * dx + tau * tau);
}
float bogen() {
    float winkel = (l.x == 0.0 && l.y == 0.0 ? 0.0 : atan(l.y, l.x)) - r.x;
    winkel -= floor(winkel / 6.2831853) * 6.2831853;
    if (winkel <= r.y) return abs(length(l) - h.x) - h.y;
    vec2 a = vec2(cos(r.x), sin(r.x)), b = vec2(cos(r.x + r.y), sin(r.x + r.y));
    if (r.z > 0.5) return min(length(l - h.x * a), length(l - h.x * b)) - h.y;
    return min(end_abstand(a), end_abstand(b));
}
vec4 gedeckt(float a) { return vec4(farbe.rgb * a, a); }

void main() {
    float modus = art.y;
    vec4 t = texture(bild, uv); // außerhalb der Verzweigungen, wie GLSL es verlangt
    if (modus < 0.5) aus = gedeckt(t.a * farbe.a);
    else if (modus < 1.5) {
        float d = abstand();
        float aussen = deckung(d);
        float innen = art.x > 0.0 ? deckung(d + art.x) : aussen;
        float fuellung = farbe.a * innen, rahmen = rand_farbe.a * (aussen - innen);
        aus = vec4(farbe.rgb * fuellung + rand_farbe.rgb * rahmen, fuellung + rahmen);
    }
    else if (modus < 2.5) aus = gedeckt(schatten(art.x) * farbe.a);
    else if (modus < 3.5) {
        float a = t.a * farbe.a * deckung(abstand());
        aus = vec4(t.rgb * farbe.rgb * a, a);
    }
    else if (modus < 4.5) aus = gedeckt(farbe.a);
    else if (modus < 5.5) aus = gedeckt(art.x > bayer(uv) ? farbe.a * deckung(abstand()) : 0.0);
    else if (modus < 6.5) {
        float dx = abs(l.x) - h.x;
        aus = gedeckt(farbe.a * deckung(r.x > 0.5 ? length(vec2(max(dx, 0.0), l.y)) - h.y : max(dx, abs(l.y) - h.y)));
    }
    else aus = gedeckt(farbe.a * deckung(bogen()));
}`;

const EIGENSCHAFTEN = { alpha: false, antialias: false, depth: false, stencil: false };

// Ob der Erkunder mit WebGL2 zeichnen kann. Rechnet er es selbst statt auf der Grafikkarte, ist der Kachelzeichner des Programms
// schneller; `erzwingen` nimmt auch das
export function kannWebGL2(erzwingen = false) {
    const gl = document.createElement('canvas').getContext('webgl2', { ...EIGENSCHAFTEN, failIfMajorPerformanceCaveat: !erzwingen });
    gl?.getExtension('WEBGL_lose_context')?.loseContext();
    return gl !== null;
}

export class Grafikfläche {
    element = document.createElement('canvas');
    #gl;
    #ziel; // Ort der Uniform
    #texturen = new Map(); // Nummer → { textur, breite, höhe }
    #leer; // 1 × 1 Pixel Weiß für Befehle ohne Textur
    #melde;
    #verloren = null;
    #ende = new AbortController();

    // `melde(true)`: Der Kontext ist neu, alle Texturen fehlen; `melde(false)`: Es geht nicht mehr
    constructor(melde) {
        this.#melde = melde;
        this.element.setAttribute('aria-hidden', 'true');
        this.element.style.cssText = 'position: absolute; inset: 0; pointer-events: none';
        this.#gl = this.element.getContext('webgl2', EIGENSCHAFTEN);
        if (!this.#gl) throw new Error('kein WebGL2');
        const { signal } = this.#ende;
        this.element.addEventListener('webglcontextlost', (e) => {
            e.preventDefault(); // sonst kommt er nicht wieder
            this.#verloren = setTimeout(() => this.#melde(false), VERLUST_WARTET);
        }, { signal });
        this.element.addEventListener('webglcontextrestored', () => {
            clearTimeout(this.#verloren);
            this.#verloren = null;
            this.#texturen.clear();
            this.#versuche(() => {
                this.#einrichten();
                this.#melde(true);
            });
        }, { signal });
        this.#einrichten();
    }

    // Eine Zeichnung ist { breite, höhe, hintergrund, ecken, indizes, befehle } (die letzten drei als Bytes)
    zeichne(n) {
        this.#versuche(() => this.#zeichne(n));
    }

    // { nummer, breite, höhe, x, y, b, h, pixel } oder { nummer, weg: true }; auch dann, wenn die Zeichnung dazu ausfällt
    ändere(texturen) {
        this.#versuche(() => {
            for (const t of texturen) this.#textur(t);
        });
    }

    schließen() {
        this.#ende.abort();
        clearTimeout(this.#verloren);
        // Ein Erkunder hält nur wenige Kontexte zugleich
        this.#gl.getExtension('WEBGL_lose_context')?.loseContext();
        this.element.remove();
    }

    // Was hier scheitert, scheitert wieder: Dann malt das Programm selbst
    #versuche(tu) {
        if (this.#verloren !== null) return;
        try {
            tu();
        } catch (fehler) {
            if (this.#gl.isContextLost()) return; // das Ereignis dazu kommt noch
            console.warn(`WebGL2: ${fehler.message}`);
            this.#melde(false);
        }
    }

    #einrichten() {
        const gl = this.#gl;
        const programm = gl.createProgram();
        for (const [art, quelle] of [[gl.VERTEX_SHADER, VERTEX], [gl.FRAGMENT_SHADER, FRAGMENT]]) {
            const shader = gl.createShader(art);
            gl.shaderSource(shader, quelle);
            gl.compileShader(shader);
            if (!gl.getShaderParameter(shader, gl.COMPILE_STATUS)) throw new Error(gl.getShaderInfoLog(shader) ?? 'Shader');
            gl.attachShader(programm, shader);
        }
        gl.linkProgram(programm);
        if (!gl.getProgramParameter(programm, gl.LINK_STATUS)) throw new Error(gl.getProgramInfoLog(programm) ?? 'Programm');
        gl.useProgram(programm);
        this.#ziel = gl.getUniformLocation(programm, 'ziel');
        // Die Fläche hat nur dieses eine Programm und diese zwei Puffer, sie bleiben gebunden
        gl.bindBuffer(gl.ARRAY_BUFFER, gl.createBuffer());
        gl.bindBuffer(gl.ELEMENT_ARRAY_BUFFER, gl.createBuffer());
        ATTRIBUTE.forEach(([zahlen, versatz, bytes], i) => {
            gl.enableVertexAttribArray(i);
            gl.vertexAttribPointer(i, zahlen, bytes ? gl.UNSIGNED_BYTE : gl.FLOAT, Boolean(bytes), ECKE, versatz);
        });
        gl.enable(gl.BLEND);
        gl.blendFunc(gl.ONE, gl.ONE_MINUS_SRC_ALPHA);
        this.#leer = this.#neueTextur(1, 1, new Uint8Array([255, 255, 255, 255]));
    }

    #neueTextur(breite, höhe, pixel) {
        const gl = this.#gl;
        if (Math.max(breite, höhe) > gl.getParameter(gl.MAX_TEXTURE_SIZE)) throw new Error(`Textur ${breite} × ${höhe} ist zu groß`);
        const textur = gl.createTexture();
        gl.bindTexture(gl.TEXTURE_2D, textur);
        for (const [name, wert] of [[gl.TEXTURE_MIN_FILTER, gl.LINEAR], [gl.TEXTURE_MAG_FILTER, gl.LINEAR],
            [gl.TEXTURE_WRAP_S, gl.CLAMP_TO_EDGE], [gl.TEXTURE_WRAP_T, gl.CLAMP_TO_EDGE]]) gl.texParameteri(gl.TEXTURE_2D, name, wert);
        gl.texImage2D(gl.TEXTURE_2D, 0, gl.RGBA8, breite, höhe, 0, gl.RGBA, gl.UNSIGNED_BYTE, pixel);
        return textur;
    }

    #textur({ nummer, weg = false, breite, höhe, x, y, b, h, pixel }) {
        const gl = this.#gl;
        const alt = this.#texturen.get(nummer);
        const ganz = b === breite && h === höhe;
        if (alt && (weg || ganz)) {
            gl.deleteTexture(alt);
            this.#texturen.delete(nummer);
        }
        if (weg) return;
        if (ganz) {
            this.#texturen.set(nummer, this.#neueTextur(breite, höhe, pixel));
        } else if (alt) {
            gl.bindTexture(gl.TEXTURE_2D, alt);
            gl.texSubImage2D(gl.TEXTURE_2D, 0, x, y, b, h, gl.RGBA, gl.UNSIGNED_BYTE, pixel);
        }
    }

    #zeichne({ breite, höhe, hintergrund, ecken, indizes, befehle }) {
        const gl = this.#gl;
        if (this.element.width !== breite || this.element.height !== höhe) {
            this.element.width = breite;
            this.element.height = höhe;
        }
        gl.viewport(0, 0, breite, höhe);
        gl.disable(gl.SCISSOR_TEST);
        gl.clearColor((hintergrund >> 16) / 255, ((hintergrund >> 8) & 255) / 255, (hintergrund & 255) / 255, 1);
        gl.clear(gl.COLOR_BUFFER_BIT);
        gl.enable(gl.SCISSOR_TEST);
        gl.uniform2f(this.#ziel, breite, höhe);
        gl.bufferData(gl.ARRAY_BUFFER, ecken, gl.STREAM_DRAW);
        gl.bufferData(gl.ELEMENT_ARRAY_BUFFER, indizes, gl.STREAM_DRAW);
        const zahlen = new Uint32Array(befehle.buffer, befehle.byteOffset, befehle.byteLength / 4);
        let gebunden = null;
        for (let i = 0; i < zahlen.length; i += BEFEHL) {
            const [x, y, b, h, nummer, erster, anzahl] = zahlen.subarray(i, i + BEFEHL);
            const textur = this.#texturen.get(nummer) ?? this.#leer;
            if (textur !== gebunden) gl.bindTexture(gl.TEXTURE_2D, textur);
            gebunden = textur;
            gl.scissor(x, höhe - y - h, b, h); // WebGL zählt von unten
            gl.drawElements(gl.TRIANGLES, anzahl, gl.UNSIGNED_INT, erster * 4);
        }
    }
}
