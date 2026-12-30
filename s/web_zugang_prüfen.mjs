// Liest und bedient übersetzte Programme so, wie es ein Bildschirmleser im Erkunder tut: über den Zugänglichkeitsbaum von
// Chrome, nie über die Zeichenfläche. Ob es sich gut anhört, prüft das nicht.
// Nutzung: node s/web_zugang_prüfen.mjs        (vorher s/c; braucht Chrome oder Edge, anderer Pfad über CHROME=…)
import { baueSeite, bis, Chrome, laufe, liefereAus } from './chrome.mjs';
import { Prüfstand } from './gleichzeitig.mjs';

const FRIST = 60_000; // ms für alles im Erkunder
const stand = new Prüfstand();
const [hallo, zugang] = await Promise.all([baueSeite('d/beispiel_wieland_hallo.sss', 'zugang_hallo'), baueSeite('t/web/zugang.sss', 'zugang')]);
const server = await liefereAus({ hallo, zugang });
const chrome = new Chrome(['--window-size=700,700']);
const { zeilen, störungen } = chrome;

const eigenschaft = (n, name) => n.properties?.find((p) => p.name === name)?.value.value;
async function baum() {
    const { nodes } = await chrome.rufe('Accessibility.getFullAXTree');
    return nodes.filter((n) => !n.ignored);
}
const zeige = (n) => `${n.role.value} »${n.name?.value ?? ''}«`;
// Das Element mit Rolle und Name, für das `passt` gilt; wartet darauf
let zuletzt = [];
const element = (rolle, name, passt = () => true) => bis(async () => {
    zuletzt = await baum();
    return zuletzt.find((n) => n.role.value === rolle && n.name?.value === name && passt(n));
});
async function erwarte(was, rolle, name, passt) {
    const n = await element(rolle, name, passt);
    stand.prüfe(was, n, `${rolle} »${name}« fehlt in: ${zuletzt.map(zeige).join(', ')}\n${JSON.stringify(zuletzt.find((n) => n.name?.value === name)?.properties)}\nausgegeben: ${zeilen.slice(-5).join(' | ')}`);
    return n;
}
// Was ein Bildschirmleser an einem Element auslöst
async function tu(n, routine) {
    const { object } = await chrome.rufe('DOM.resolveNode', { backendNodeId: n.backendDOMNodeId });
    await chrome.rufe('Runtime.callFunctionOn', { objectId: object.objectId, functionDeclaration: routine });
}
const löseAus = (n) => tu(n, 'function () { (this.nodeType === 1 ? this : this.parentElement).click(); }');
async function zeile(was, soll, handlung) {
    const ab = zeilen.length;
    await handlung();
    const da = await bis(() => zeilen.slice(ab).includes(soll));
    stand.prüfe(was, da, `erwartet: ${soll}\nausgegeben: ${zeilen.slice(ab).join(' | ')}`);
}
const aktiv = () => chrome.js(`(() => { const a = document.activeElement; return {
    art: a.localName, rolle: a.getAttribute('role'), name: a.getAttribute('aria-label'), mehr: a.getAttribute('aria-description'),
    eintrag: document.getElementById(a.getAttribute('aria-activedescendant'))?.getAttribute('aria-label') ?? null }; })()`);
async function fokusAuf(was, passt) {
    let a;
    const da = await bis(async () => {
        a = await aktiv();
        return passt(a);
    });
    stand.prüfe(was, da, JSON.stringify(a));
}
const tab = () => chrome.taste('Tab', 'Tab', 9);

async function prüfungen() {
    await chrome.verbinde();
    await chrome.rufe('Accessibility.enable');
    await chrome.rufe('DOM.enable');

    // d/beispiel_wieland_hallo.sss
    await chrome.rufe('Page.navigate', { url: `${server.ursprung}/unter/hallo/` });
    await erwarte('Überschrift', 'heading', 'Hallo, Wieland', (n) => eigenschaft(n, 'level') === 2);
    await erwarte('Text', 'StaticText', 'Ein natives Fenster, klare Komponenten, reines SSS.');
    const schalter = await erwarte('Schalter ist an', 'switch', 'Benachrichtigungen', (n) => eigenschaft(n, 'checked') === 'true');
    await löseAus(schalter);
    await erwarte('Schalter ist aus', 'switch', 'Benachrichtigungen', (n) => eigenschaft(n, 'checked') === 'false');
    await erwarte('noch kein Klick', 'StaticText', '0 mal geklickt');
    await löseAus(await erwarte('Knopf', 'button', 'Klick mich'));
    await erwarte('ein Klick', 'StaticText', '1 mal geklickt');
    const lage = await chrome.js(`(() => { const r = document.querySelector('[aria-label="Klick mich"]').getBoundingClientRect(); return [r.x, r.y, r.width, r.height]; })()`);
    await chrome.klick(lage[0] + lage[2] / 2, lage[1] + lage[3] / 2);
    await erwarte('das Element liegt auf dem gemalten Knopf', 'StaticText', '2 mal geklickt');

    // t/web/zugang.sss
    await chrome.rufe('Page.navigate', { url: `${server.ursprung}/unter/zugang/` });
    await erwarte('Überschrift der zweiten Seite', 'heading', 'Angaben');
    await erwarte('Textfeld', 'textbox', 'Name', (n) => n.description?.value === 'Wie im Ausweis' && eigenschaft(n, 'required') === true);
    await erwarte('gesperrter Knopf', 'button', 'Gesperrt', (n) => eigenschaft(n, 'disabled') === true && !eigenschaft(n, 'focusable'));
    await löseAus(await element('button', 'Gesperrt'));

    // Der Fokus der Seite folgt der Tastatur
    await tab();
    await fokusAuf('Tab in das Textfeld', (a) => a.art === 'textarea' && a.name === 'Name' && a.mehr === 'Wie im Ausweis');
    await zeile('tippen', 'name [a]', () => chrome.taste('a', 'KeyA', 65, { text: 'a' }));
    await erwarte('der Inhalt steht im Baum', 'textbox', 'Name', (n) => n.value?.value === 'a');
    await tab();
    await fokusAuf('Tab auf das Kästchen', (a) => a.rolle === 'checkbox' && a.name === 'Zustimmen');
    await zeile('Leertaste', 'zustimmen wahr', () => chrome.taste(' ', 'Space', 32, { text: ' ' }));
    await erwarte('angekreuzt', 'checkbox', 'Zustimmen', (n) => eigenschaft(n, 'checked') === 'true');

    // Auswahlfeld: öffnen, wählen, wieder öffnen und zuklappen
    const zu = (n) => eigenschaft(n, 'expanded') === false;
    const auf = (n) => eigenschaft(n, 'expanded') === true;
    await löseAus(await erwarte('Auswahlfeld', 'combobox', 'Farbe', (n) => zu(n) && n.value?.value === 'Rot'));
    await erwarte('gewählter Eintrag', 'option', 'Rot', (n) => eigenschaft(n, 'selected') === true);
    await chrome.taste('ArrowDown', 'ArrowDown', 40);
    await fokusAuf('der hervorgehobene Eintrag', (a) => a.name === 'Grün' || a.eintrag === 'Grün');
    await zeile('Eintrag wählen', 'farbe Blau', async () => löseAus(await element('option', 'Blau')));
    await löseAus(await erwarte('neue Wahl', 'combobox', 'Farbe', (n) => zu(n) && n.value?.value === 'Blau'));
    await löseAus(await erwarte('wieder offen', 'combobox', 'Farbe', auf));
    await erwarte('zugeklappt', 'combobox', 'Farbe', zu);

    // Menü: mit Escape zu, dann den Eintrag wählen
    await löseAus(await erwarte('Menüknopf', 'button', 'Mehr', zu));
    await erwarte('Eintrag im Menü', 'menuitem', 'Drucken');
    await chrome.taste('Escape', 'Escape', 27);
    await löseAus(await erwarte('Menü wieder zu', 'button', 'Mehr', zu));
    await zeile('Menüeintrag', 'drucken', async () => löseAus(await element('menuitem', 'Drucken')));
    await erwarte('nach der Wahl zu', 'button', 'Mehr', zu);

    // Ein Bildschirmleser verstellt einen Regler ohne Tasten
    const regler = await erwarte('Regler', 'slider', 'Lautstärke', (n) => Number(n.value?.value) === 0.5 && eigenschaft(n, 'valuemax') === 1);
    await zeile('Regler stellen', 'laut 0,75', () => tu(regler, 'function () { this.value = 0.75; this.dispatchEvent(new Event("input", { bubbles: true })); }'));
    await erwarte('der Regler steht neu', 'slider', 'Lautstärke', (n) => Number(n.value?.value) === 0.75);
    await tu(await element('slider', 'Lautstärke'), 'function () { this.focus(); }');
    await zeile('Fokus vom Bildschirmleser, dann Pfeiltaste', 'laut 0,8', () => chrome.taste('ArrowRight', 'ArrowRight', 39));

    // Verschwindet das Element mit dem Fokus, bleibt die Tastatur beim Fenster
    await tu(await element('button', 'Verschwinde'), 'function () { this.focus(); }');
    await fokusAuf('Fokus auf dem Knopf', (a) => a.name === 'Verschwinde');
    await zeile('Knopf verschwindet', 'weg', () => chrome.taste('Enter', 'Enter', 13, { text: '\r' }));
    await bis(async () => !(await baum()).some((n) => n.name?.value === 'Verschwinde'));
    stand.prüfe('das Fenster behält den Fokus', await chrome.js('document.querySelector(".fensterflaeche").contains(document.activeElement)'), JSON.stringify(await aktiv()));

    // Dialog und Ansage
    await löseAus(await element('button', 'Löschen'));
    await erwarte('Dialog', 'dialog', 'Wirklich löschen?', (n) => eigenschaft(n, 'modal') === true);
    await zeile('im Dialog', 'gelöscht', async () => löseAus(await element('button', 'Ja')));
    await erwarte('Ansage', 'StaticText', 'Gelöscht');
    stand.prüfe('dringend', await chrome.js(`document.querySelector('[aria-live=assertive]').textContent`) === 'Gelöscht', '');

    // Nach Escape führt Tab aus dem Fenster heraus, auch von einem Element des Baums
    await tu(await element('checkbox', 'Zustimmen'), 'function () { this.focus(); }');
    await fokusAuf('Fokus auf dem Kästchen', (a) => a.name === 'Zustimmen');
    await chrome.taste('Escape', 'Escape', 27);
    await tab();
    stand.prüfe('Tab verlässt das Fenster', await bis(async () => !(await chrome.js('document.querySelector(".fensterflaeche").contains(document.activeElement)'))),
        JSON.stringify(await aktiv()));

    stand.prüfe('Gesperrtes blieb gesperrt', !zeilen.includes('gesperrt'), '');
    stand.prüfe('die Zeichenfläche ist nicht verrutscht', (await chrome.js('document.querySelector(".fensterflaeche").scrollTop')) === 0, '');
    stand.prüfe('keine Ausnahmen auf der Seite', störungen.length === 0, störungen.join('\n'));
}

await laufe(stand, chrome, server, FRIST, prüfungen);
