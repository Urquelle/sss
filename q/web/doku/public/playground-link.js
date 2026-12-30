// Fügt jedem lauffähigen SSS-Beispiel (mit »Ausführen ||«) den Knopf »Im Playground öffnen« hinzu.
// Das Programm reist im Fragment der Adresse (#code=…), es wird nichts an einen Server geschickt.
(() => {
    const englisch = document.documentElement.lang === 'en';
    const seite = new URL(englisch ? 'playground/en/' : 'playground/', document.currentScript.src).href;
    for (const pre of document.querySelectorAll('pre[data-language="sss"]')) {
        const kopie = pre.parentElement.querySelector('.copy button[data-code]');
        if (!kopie) continue;
        const code = kopie.dataset.code.replaceAll('\u007f', '\n');
        if (!/\bAusführen\s*\|\|/.test(code)) continue;
        const bytes = new TextEncoder().encode(code);
        const base64 = btoa(String.fromCharCode(...bytes)).replaceAll('+', '-').replaceAll('/', '_').replace(/=+$/, '');
        const a = document.createElement('a');
        a.className = 'sss-playground-link';
        a.textContent = englisch ? 'Open in playground' : 'Im Playground öffnen';
        a.href = `${seite}#code=${base64}`;
        pre.closest('figure').after(a);
    }
})();
