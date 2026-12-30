#!/usr/bin/env bash
# Erzeugt die Zertifikate für t/stdlib/tls*.sss neu (sss-knhy.3). Nutzung: bash s/tls_zertifikate.sh
# Sie gelten nur für Prüfungen: Schlüssel und Passwort (»sss«) liegen offen im Projekt. Gültig bis 2099, damit keine
# Prüfung eines Tages von selbst scheitert.
set -euo pipefail
export MSYS_NO_PATHCONV=1

ZIEL="$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)/t/stdlib/tls"
ARBEIT="$(mktemp -d)"
trap 'rm -rf "$ARBEIT"' EXIT
mkdir -p "$ZIEL"
cd "$ARBEIT"

AB=20200101000000Z
BIS=20991231235959Z
LOKAL="DNS:localhost,IP:127.0.0.1,IP:::1"

touch liste
echo 1000 > nummer
cat > ca.cnf <<'CNF'
[ca]
default_ca = wurzel
[wurzel]
database = liste
serial = nummer
new_certs_dir = .
default_md = sha256
policy = alles
unique_subject = no
copy_extensions = none
[alles]
commonName = supplied
CNF

schlüssel() { openssl ecparam -name prime256v1 -genkey -noout -out "$1.key"; }

# zertifikat <Datei> <CN> <von> <bis> <Erweiterungen> [-selfsign | -cert … -keyfile …]
zertifikat() {
    local datei="$1" cn="$2" von="$3" bis="$4" erweiterungen="$5"
    shift 5
    schlüssel "$datei"
    # Der Name kommt aus einer Datei: Auf der Befehlszeile verlöre Windows die Umlaute
    printf '[req]\ndistinguished_name = name\nprompt = no\nstring_mask = utf8only\n[name]\nCN = %s\n' "$cn" > "$datei.cnf"
    openssl req -new -utf8 -config "$datei.cnf" -key "$datei.key" -out "$datei.csr"
    printf '%b' "$erweiterungen" > "$datei.ext"
    openssl ca -batch -notext -config ca.cnf -in "$datei.csr" -out "$datei.pem" -startdate "$von" -enddate "$bis" \
        -extfile "$datei.ext" "$@" 2>/dev/null
}

blatt() { echo "basicConstraints=critical,CA:FALSE\nkeyUsage=critical,digitalSignature\nextendedKeyUsage=$1\nsubjectAltName=$2\n"; }

zertifikat wurzel "SSS Prüfwurzel" $AB $BIS "basicConstraints=critical,CA:TRUE\nkeyUsage=critical,keyCertSign,cRLSign\nsubjectKeyIdentifier=hash\n" \
    -selfsign -keyfile wurzel.key
VON_WURZEL=(-cert wurzel.pem -keyfile wurzel.key)
zertifikat gut          localhost $AB             $BIS             "$(blatt serverAuth "$LOKAL")" "${VON_WURZEL[@]}"
zertifikat abgelaufen   localhost 20010101000000Z 20020101000000Z  "$(blatt serverAuth "$LOKAL")" "${VON_WURZEL[@]}"
zertifikat zu_frueh     localhost 20980101000000Z $BIS             "$(blatt serverAuth "$LOKAL")" "${VON_WURZEL[@]}"
zertifikat fremder_name localhost $AB             $BIS             "$(blatt serverAuth DNS:anderswo.example)" "${VON_WURZEL[@]}"
zertifikat falscher_zweck localhost $AB           $BIS             "$(blatt clientAuth "$LOKAL")" "${VON_WURZEL[@]}"
zertifikat selbst       localhost $AB             $BIS             "$(blatt serverAuth "$LOKAL")" -selfsign -keyfile selbst.key

for n in gut abgelaufen zu_frueh fremder_name falscher_zweck selbst; do
    openssl pkcs12 -export -keysig -inkey $n.key -in $n.pem -passout pass:sss -out $n.p12
done
cp ./*.p12 wurzel.pem selbst.pem "$ZIEL/"
ls -l "$ZIEL"
