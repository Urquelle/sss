// Erzeugt d/std/daten/akzente.bin für `std/akzente.sss`: welche Buchstaben sich mit einem Akzent zu einem Zeichen
// zusammensetzen (NFC). Die Paare kommen aus der Normalisierung von Node; sie ändern sich in Unicode nicht mehr.
//
//     node s/akzente_tafel.mjs
//
// Aufbau: je Paar drei Zahlen zu 16 Bit, klein zuerst: Akzent, Buchstabe, Ergebnis; geordnet nach Akzent und Buchstabe.
import { writeFileSync } from 'node:fs';

const paare = [];
for (let z = 0x80; z < 0x10000; z++) {
    if (z >= 0xd800 && z < 0xe000) { continue; }
    const c = String.fromCharCode(z);
    // Die Zerlegung ganz auflösen und alles bis auf den letzten Akzent wieder zusammensetzen
    const teile = [...c.normalize('NFD')];
    if (teile.length < 2) { continue; }
    const akzent = teile.at(-1).codePointAt(0);
    if (akzent < 0x300 || akzent > 0x36f) { continue; }
    const davor = [...teile.slice(0, -1).join('').normalize('NFC')];
    if (davor.length !== 1) { continue; }
    if ((davor[0] + teile.at(-1)).normalize('NFC') !== c) { continue; }
    paare.push([akzent, davor[0].codePointAt(0), z]);
}
paare.sort((a, b) => a[0] - b[0] || a[1] - b[1]);
writeFileSync('d/std/daten/akzente.bin', Buffer.from(new Uint16Array(paare.flat()).buffer));
console.log(`d/std/daten/akzente.bin: ${paare.length} Paare`);
