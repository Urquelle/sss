// Dokumentation der Sprache (englisch). Bauen über s/doku.mjs.
import { readFileSync } from 'node:fs';
import starlight from '@astrojs/starlight';
import { defineConfig } from 'astro/config';

// Dieselbe Grammatik wie in der VS-Code-Erweiterung
const sss = JSON.parse(
    readFileSync(new URL('../../../editors/vscode-sss/syntaxes/sss.tmLanguage.json', import.meta.url), 'utf8'),
);

export default defineConfig({
    site: 'https://urquelle.github.io',
    base: '/sss',
    trailingSlash: 'always',
    outDir: '../../../e/doku',
    integrations: [
        starlight({
            title: 'SSS',
            description: 'A compiled systems programming language with German syntax.',
            social: [{ icon: 'github', label: 'GitHub', href: 'https://github.com/Urquelle/sss' }],
            editLink: { baseUrl: 'https://github.com/Urquelle/sss/edit/master/q/web/doku/' },
            customCss: ['./src/styles/sss.css'],
            head: [{ tag: 'script', attrs: { src: '/sss/playground-link.js', defer: true } }],
            expressiveCode: { shiki: { langs: [{ ...sss, name: 'sss' }] } },
            sidebar: [
                { label: 'Getting started', items: [{ autogenerate: { directory: 'start' } }] },
                { label: 'Language', items: [{ autogenerate: { directory: 'language' } }] },
                { label: 'Standard library', items: [{ autogenerate: { directory: 'library' } }] },
                { label: 'Reference', items: [{ autogenerate: { directory: 'reference' } }] },
                { label: 'Playground', link: '/playground/' },
            ],
        }),
    ],
});
