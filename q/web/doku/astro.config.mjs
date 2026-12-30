// Dokumentation der Sprache: deutsch an der Wurzel, englisch unter /en/. Bauen über s/doku.mjs.
import { readFileSync } from 'node:fs';
import starlight from '@astrojs/starlight';
import { defineConfig } from 'astro/config';

// Dieselbe Grammatik wie in der VS-Code-Erweiterung
const sss = JSON.parse(
    readFileSync(new URL('../../../editors/vscode-sss/syntaxes/sss.tmLanguage.json', import.meta.url), 'utf8'),
);

// Die Version des Erstellers kommt aus derselben Quelle wie »sss --version«
const version = readFileSync(new URL('../../spf/version.h', import.meta.url), 'utf8').match(
    /#define\s+SPF_VERSION\s+"([^"]+)"/,
)?.[1];
if (!version) throw new Error('SPF_VERSION fehlt in q/spf/version.h');

export default defineConfig({
    site: 'https://urquelle.github.io',
    base: '/sss',
    trailingSlash: 'always',
    outDir: '../../../e/doku',
    // Die Seitenleiste setzt vor jeden Verweis die Sprache; der Playground liegt aber nur einmal da
    redirects: { '/en/playground': '/sss/playground/en/' },
    vite: { define: { __SSS_VERSION__: JSON.stringify(version) } },
    integrations: [
        starlight({
            title: 'SSS',
            description: 'Eine übersetzte Systemsprache mit deutscher Syntax.',
            defaultLocale: 'root',
            locales: { root: { label: 'Deutsch', lang: 'de' }, en: { label: 'English', lang: 'en' } },
            logo: { src: './src/assets/logo.png', alt: '' },
            favicon: '/favicon.png',
            components: { SiteTitle: './src/components/SiteTitle.astro' },
            social: [{ icon: 'github', label: 'GitHub', href: 'https://github.com/Urquelle/sss' }],
            editLink: { baseUrl: 'https://github.com/Urquelle/sss/edit/master/q/web/doku/' },
            customCss: ['./src/styles/sss.css'],
            head: [{ tag: 'script', attrs: { src: '/sss/playground-link.js', defer: true } }],
            expressiveCode: { shiki: { langs: [{ ...sss, name: 'sss' }] } },
            sidebar: [
                { label: 'Einstieg', translations: { en: 'Getting started' }, items: [{ autogenerate: { directory: 'start' } }] },
                { label: 'Sprache', translations: { en: 'Language' }, items: [{ autogenerate: { directory: 'language' } }] },
                { label: 'Standardbibliothek', translations: { en: 'Standard library' }, items: [{ autogenerate: { directory: 'library' } }] },
                { label: 'Referenz', translations: { en: 'Reference' }, items: [{ autogenerate: { directory: 'reference' } }] },
                { label: 'Wieland-Galerie', translations: { en: 'Wieland gallery' }, link: '/gallery/' },
                { label: 'Playground', link: '/playground/' },
            ],
        }),
    ],
});
