#!/usr/bin/env bash
# Erzeugt die Zertifikate für t/stdlib/tls*.sss neu (sss-knhy.3). Nutzung: bash s/tls_zertifikate.sh
# Sie gelten nur für Prüfungen: Die Schlüssel liegen offen im Projekt. Gültig bis 2099, damit keine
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

# Jede Form, in der Schlüssel üblich sind, kommt einmal vor
schlüssel() {
    case "$1" in
        platzhalter) openssl genrsa -out "$1.key" 2048 2>/dev/null ;;                # PRIVATE KEY (PKCS#8), RSA
        kette) openssl genrsa -traditional -out "$1.key" 2048 2>/dev/null ;;         # RSA PRIVATE KEY
        fremder_name) openssl genpkey -algorithm EC -pkeyopt ec_paramgen_curve:P-384 -out "$1.key" ;; # PRIVATE KEY, ECDSA
        *) openssl ecparam -name prime256v1 -genkey -noout -out "$1.key" ;;          # EC PRIVATE KEY
    esac
}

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
zertifikat platzhalter  viele     $AB             $BIS             "$(blatt serverAuth "DNS:*.viele.example,DNS:viele.example")" "${VON_WURZEL[@]}"
zertifikat zwischen "SSS Zwischenstelle" $AB $BIS "basicConstraints=critical,CA:TRUE\nkeyUsage=critical,keyCertSign,cRLSign\nsubjectKeyIdentifier=hash\n" \
    "${VON_WURZEL[@]}"
zertifikat kette        localhost $AB             $BIS             "$(blatt serverAuth "$LOKAL")" -cert zwischen.pem -keyfile zwischen.key
zertifikat selbst       localhost $AB             $BIS             "$(blatt serverAuth "$LOKAL")" -selfsign -keyfile selbst.key

# Zertifikat und Schlüssel in einer Datei
for n in gut abgelaufen zu_frueh fremder_name falscher_zweck platzhalter selbst; do
    cat $n.pem $n.key > "$ZIEL/$n.pem"
done
cat kette.pem zwischen.pem kette.key > "$ZIEL/kette.pem"
cp wurzel.pem "$ZIEL/"
ls -l "$ZIEL"
