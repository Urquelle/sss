// LibFuzzer-Harness fuer die SSS-Pipeline (Lexer -> Syntax -> Semantik -> Comptime -> IR-Verifier)
// Erstellung unter Linux/POSIX mit Clang:
//   clang -O1 -g -std=c17 -fexec-charset=utf-8 -DSSS_SYNTAX_ANALYSE -D_XOPEN_SOURCE=700 -D_DEFAULT_SOURCE \
//         -Werror -Wall -Wextra -fsanitize=fuzzer,address,undefined -Iq -It \
//         t/fuzz/fuzz_pipeline.c -o e/fuzz_pipeline -lm

#include "bis/speicher.c"
#include "bis/feld.c"
#include "bis/segment_feld.c"
#include "bis/paar.c"
#include "bis/stapel.c"
#include "bis/kette.c"
#include "bis/text.c"
#include "bis/tabelle.c"
#include "bis/intern.c"
#include "bis/wert.c"
#include "bis/bs.c"
#include "bis/pool.c"
#include "spf/schöpfer.c"
#include "spf/modul.c"
#include "spf/ereignis.c"
#include "spf/quelle.c"
#include "spf/spanne.c"
#include "spf/fehler.c"
#include "spf/diagnostik.c"
#include "spf/zone.c"
#include "spf/symbol.c"
#include "spf/datentyp.c"
#include "spf/zeichen.c"
#include "spf/glied.c"
#include "spf/lexer.c"
#include "spf/asb.c"
#include "spf/asb_kinder.c"
#include "spf/syntax.c"
#include "spf/verzeichnis.c"
#include "spf/dokumentation.c"
#include "spf/semantik.c"
#include "spf/erweiterung.c"
#include "spf/ir.c"
#include "spf/ir_streng.c"
#include "spf/opt.c"
#include "spf/hlsl.c"
#include "spf/senker.c"
#include "spf/vm.c"
#include "spf/x64_kodierer.c"
#include "spf/x64_vektor.c"
#include "spf/vm_fremd.c"
#include "spf/comptime.c"
#include "spf/einfügung.c"
#include "spf/bedingt.c"
#include "spf/anpassen.c"

#include "fuzz/fuzz_kern.h"

int
LLVMFuzzerTestOneInput(const uint8_t* data, size_t size)
{
    sss_fuzz_eingabe_prüfen(data, size);
    return 0;
}
