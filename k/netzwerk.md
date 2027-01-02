# Concept: Networking (`std/netz`, `std/http`, TLS)

**Status:** Stage 1 implemented (`d/std/netz.sss`, `d/std/netz_system.sss`, `t/stdlib/netz.sss`, `t/stdlib/netz_warten.sss`). Stage 2 implemented (sections 9 to 13): `Entpackleser`, `HttpAuftraggeber` and `HttpAuftragnehmer` (`d/std/http.sss`, `t/stdlib/http*.sss`) and IDNA (section 16, `d/std/idna.sss`, `t/stdlib/idna.sss`). Stage 3 implemented (sections 14 and 15: `d/std/tls.sss`, `d/std/tls_ausweis.sss`, `d/std/tls_system.sss`, `t/stdlib/tls*.sss`, `t/stdlib/https*.sss`). Stage 4: WebSocket implemented (section 17, `d/std/websocket.sss`, `t/stdlib/websocket*.sss`); HTTP/2 implemented on both sides (section 18, `d/std/http_zwei.sss`, `d/std/http_zwei_annahme.sss`, `d/std/hpack.sss`, `t/stdlib/http2*.sss`, `t/stdlib/hpack.sss`), still open in the `HttpAuftragnehmer` (`sss-knhy.10`).  
**Related Issues:** `sss-knhy` (epic), `sss-knhy.1` to `sss-knhy.4` (stages), `sss-knhy.5` to `sss-knhy.7` (parts of stage 2, section 13), `sss-knhy.8` (part of stage 3, section 15), `sss-knhy.9` (WebSocket, section 17), `sss-knhy.4` and `sss-knhy.10` (HTTP/2, section 18), `sss-k537` (super-contracts behind `*dyn`, blocks stage 1), `sss-sfsk` (fibers), `sss-t6k3` (stale `Datei` copies)  
**Depends On:** [allocator-and-io.md](allocator-and-io.md), [parallel-programming.md](parallel-programming.md), [contracts-impl-generics.md](contracts-impl-generics.md), [ffi.md](ffi.md)

---

## 1. Overview

The model is Go: calls simply wait, and there is no `async` and no callback. An Auftragnehmer (the side that listens and answers; the side that asks is the Auftraggeber) uses one thread per connection.

```sss
Netz || #import "std/netz.sss".

frist |= Frist/In(Zeitspanne/AusSekunden(10)).
v; fehler |= Netz/TcpVerbindung/Verbinden("example.org"; 443; frist).
final v/Freigeben().
v/SetzeFrist(frist).
```

Go additionally runs its goroutines on few threads and parks them while they wait. SSS has fibers too (`std/faser`, [fibers.md](fibers.md), `sss-sfsk`): in a program that imports them, a waiting network call parks its fiber (section 9.3 there). Code written against `std/netz` and `std/http` does not change. Without fibers the limit is one thread per connection: hundreds of connections, not tens of thousands.

### 1.1 Stages

| Stage | Content |
|---|---|
| 1 | `std/netz.sss`: addresses, name resolution, TCP, UDP |
| 2 | `std/http.sss`: HTTP/1.1, first the Auftraggeber, then a simple Auftragnehmer |
| 3 | TLS through the system libraries (SChannel, OpenSSL), `https` |
| 4 | WebSocket, HTTP/2, as needed |

### 1.2 Where it runs

- VM, REPL and `#!` follow the existing rules (`ffi.md` 5.2, `parallel-programming.md` 6). Networking adds none.
- Browser: `std/netz` reports `NichtUnterstützt`. HTTP over `fetch` is possible later in the playground, because the VM can suspend in a waiting foreign call (`ffi.md` 5.8).
- No operating system type appears in the public API. Foreign calls live in `netz_system.sss`.

### 1.3 Out of scope for stage 1

Unix domain sockets, multicast, raw sockets and ICMP, listing the network interfaces.

---

## 2. Connections

### 2.1 The contract `Verbindung`

`Verbindung` has the super-contracts `LeserQuelle` and `SchreiberQuelle` and is used as `*dyn Verbindung`, which only borrows. TCP implements it in stage 1, TLS in stage 3, so HTTP does not know the difference.

This needs `sss-k537`: today a `*dyn V` neither knows the methods of the super-contracts of `V` nor converts to `*dyn` of one of them.

Rejected: methods `AlsLeser()` and `AlsSchreiber()` (works today, but every type repeats them and they would have to go again later); a generic parameter instead of `*dyn` (an Auftraggeber that mixes and reuses http and https connections needs one type at run time).

### 2.2 Handles

`TcpVerbindung`, `TcpLauscher` and `UdpSockel` are handles: slot number and generation in a table inside the module. The table holds the socket, the deadlines and the calls in progress.

- Copying is allowed; all copies mean the same connection. `Annehmen` and passing a connection through a `Kanal` depend on this.
- Closing increases the generation. Every later use through any copy reports `Geschlossen`; a second `Freigeben` is harmless.
- `Schließen` from another thread wakes the calls that wait on the connection. They report `Geschlossen`. The socket itself is closed only after the last call has left it, so its number cannot be reused under a running call. `Schließen` waits for that; afterwards the port is free again.
- The table takes its memory from a heap of its own, like `std/system`, not from `umgebung/speicherwirt`.

Rejected: storing the socket in the value like `Datei` (a stale copy reads from a stranger's connection, shown for `Datei` in `sss-t6k3`); a pointer to shared state (dangles without garbage collection); forbidding copies.

### 2.3 Reading and writing

- `LeseRoh` returns as soon as something has arrived. When the other side has closed in an orderly way it returns 0 bytes and `KeinFehler`, as `Leser` expects.
- `SchreibeRoh` writes everything, or reports an error together with the number of bytes written.
- One thread may read while another writes. Two writers at once do not interleave within one call.
- Writing to a broken connection never ends the program (`SIGPIPE`).
- `SchreibenBeenden()` closes only the own direction.
- `TCP_NODELAY` is on. Keepalive is on, every 15 seconds.

---

### 2.4 Waiting and waking

Every waiting call has a place of its own to sleep on, which `Schließen` and `SetzeFrist` wake.

- **Linux:** the sockets do not block. A call that cannot go on waits with `poll` for its socket and for an `eventfd`.
- **Windows:** overlapped calls with two events, one for the end of the call and one for waking. A woken call is cancelled with `CancelIoEx`; if it finished in the same moment, its result counts, so no data and no connection is lost.
- **Exception: sending over TCP on Windows.** A cancelled overlapped `WSASend` reports 0 bytes although its data still arrives, which would make the count from section 2.3 wrong. There the call does not block and waits for `FD_WRITE` or `FD_CLOSE`.
- **Programs with fibers** wait differently, threads in them included: see [fibers.md](fibers.md) 9.3.

---

## 3. Deadlines: `Frist`

A new type in `std/zeit.sss`, based on the monotonic clock. `Zeitpunkt` is the system clock and unsuitable: setting the clock would move every deadline.

- `Frist/In(zeitspanne)` counts from now, `/Nie` means none.
- A deadline is absolute. One `Frist` can cover several steps, such as resolving, connecting, TLS and reading.
- `SetzeFrist`, `SetzeLesefrist` and `SetzeSchreibfrist` apply to all following calls and, as in Go, to those already waiting. `SetzeFrist(/Nie)` lifts it.
- `Verbinden` takes the deadline as its last parameter, `/Nie` by default.
- An expired deadline reports `Zeitüberschreitung`. The connection stays open and is usable again with a new deadline.
- `WähleBis`, `WartenBis` and `WarteAufEreignisBis` keep their `Zeitspanne`.

---

## 4. Addresses and connecting

- `IpAdresse`: IPv4 or IPv6, the latter with a zone. `Netzadresse`: `ip` and `port | N16`. Both are plain values with `Lese`, can be compared, printed and used as keys of a `Tabelle`.
- `Verbinden(name | Text; port | N16; frist)` and `Verbinden(ziel | Netzadresse; frist)`. No combined `host:port` text as in Go, so nobody has to assemble one or remember the brackets of IPv6.
- **Several addresses** are tried staggered, as in Go (Happy Eyeballs): the family of the first address first, after 300 ms the other family in parallel. The first established connection wins, the others are closed. One thread waits for all of them; no helper threads. If all fail, the error of the first address is reported.
- `Netz/Auflösen(name; frist)` returns the list.

### 4.1 Name resolution

The system function `getaddrinfo`, so that the hosts file, VPN and company DNS behave as in every other program. It cannot be interrupted, therefore:

- An IP address as text is read without a system call.
- With `/Nie` the calling thread calls it directly. This also works in `#!`, where threads are forbidden.
- With a deadline a detached thread calls it. When the deadline passes, the caller gets `Zeitüberschreitung`; the thread ends by itself later and releases its memory, which comes from the module's own heap.
- At most 64 resolutions with a deadline run at once, further ones wait for a place until their own deadline.

Rejected: a DNS client of our own (much work and deviations from the system; possible later without changing the API); `GetAddrInfoExW` and `getaddrinfo_a` (two mechanisms, the latter only in glibc).

---

## 5. Listening

```sss
l; fehler |= TcpLauscher/Lauschen(8080).            ## this computer only
l; fehler |= TcpLauscher/Lauschen(8080; /Überall).  ## all interfaces, IPv4 and IPv6
l; fehler |= TcpLauscher/Lauschen(adresse).         ## one Netzadresse
v; fehler |= l/Annehmen().
```

- Deliberately different from Go: without further information only the own computer can connect. An Auftragnehmer in a container needs `/Überall`.
- Port 0 picks a free port; `l/Adresse()` tells which.
- `SO_REUSEADDR` is set on Linux, so a restarted Auftragnehmer gets its port back at once. It is not set on Windows, where it would let other programs take over the port.

## 6. UDP

```sss
u; fehler |= UdpSockel/Öffnen(0).
u/Sende(daten; ziel) oder_ergo.
anzahl; von; fehler |= u/Empfange(puffer).
```

Different from listening, `Öffnen(port)` means `/Überall`: a socket bound to `127.0.0.1` can neither send a packet to another computer nor receive its answer. `/NurHier` restricts it.

A packet larger than the buffer yields its beginning and `PufferVoll`, on every platform. Go hides this on Linux.

---

## 7. Errors

Five new cases in `Kern/Fehler`, only those a program reacts to differently:

| Case | When |
|---|---|
| `VerbindungAbgelehnt` | nobody listens on the port |
| `VerbindungGetrennt` | the other side breaks off during reading or writing |
| `NichtErreichbar` | no route to the host or to the DNS server |
| `AdresseBelegt` | the port is already taken when listening |
| `Geschlossen` | closed by the program itself, also from another thread |

Stage 3 adds `ZertifikatAbgelehnt` (section 14.3).

An unknown name is `NichtGefunden`, an expired deadline `Zeitüberschreitung`, everything rare `System(number)`. The error does not carry operation and address like Go's `OpError`; the caller knows them.

---

## 8. Acceptance for stage 1

- Tests use the loopback interface only (`127.0.0.1`, `::1`) and port 0, and pass on Windows and Linux, natively and in the VM.
- Covered: every case of section 7 that loopback can produce, expired and renewed deadlines, closing while another thread waits in `LeseRoh` and in `Annehmen`, use through a stale copy after the slot has been reused, orderly end and `SchreibenBeenden`, reading and writing at once from two threads.
- An example in `d/` with a small echo Auftragnehmer and its Auftraggeber.

---

## 9. HTTP: overview (`std/http`)

HTTP/1.1 on top of `*dyn Verbindung`, decided on 2026-12-30. The two sides are called **Auftraggeber** (sends requests) and **Auftragnehmer** (answers them), in names, comments and documentation.

```sss
Http || #import "std/http.sss".

auftraggeber |= Http/HttpAuftraggeber/Neu() oder_ergo.
final auftraggeber/Freigeben().
antwort |= auftraggeber/Hole("http://example.org/daten.json"; Frist/In(Zeitspanne/AusSekunden(30))) oder_ergo.
final antwort/Freigeben().
wenn antwort/IstErfolg() { … antwort/LeseAlles(1048576) … }
```

| Type | Meaning |
|---|---|
| `HttpAuftraggeber` | owns the free connections and the settings |
| `HttpAnfrage` | an outgoing request |
| `HttpAntwort` | the answer to it; a `LeserQuelle` |
| `HttpAuftragnehmer` | listens and serves |
| `HttpSteuerung` | contract: handles one request |
| `HttpAuftrag` | an incoming request together with its answer; a `LeserQuelle` |
| `Webadresse` | a parsed address |

`HttpAuftraggeber`, `HttpAntwort` and `HttpAuftragnehmer` are handles like `TcpVerbindung` (section 2.2): copies mean the same object, a second `Freigeben` is harmless, later use reports `Geschlossen`. Their state lives in the module's own heap.

In the browser `std/http` reports `NichtUnterstützt`, like `std/netz`.

### 9.1 Out of scope for stage 2

Proxies (also `HTTP_PROXY`), a cookie store, a cache, helpers for `multipart/form-data` and authentication, a router, serving files, sending compressed data, `fetch` in the browser.

---

## 10. Auftraggeber

### 10.1 Connections

- Free connections belong to an explicit `HttpAuftraggeber`, kept per scheme, host and port: at most 2 per target and 100 in total, each for up to 90 seconds. Connections in use are not limited.
- Several threads may use one `HttpAuftraggeber` at once.
- There is no helper thread. The next call closes expired connections, so it also works in `#!`.
- Freed before an answer, the answer can still be read to its end; its connection is then closed instead of kept.
- A kept connection is checked before it is used again. If it still breaks before the first byte of the answer, the request is tried once more on a new connection, within the same deadline. This holds only for `GET`, `HEAD`, `OPTIONS`, `PUT` and `DELETE` with a repeatable body. `POST` and `PATCH` report `VerbindungGetrennt`, because the other side may already have acted. Nothing else is ever repeated.

Rejected: free connections in the module with free routines (nobody visibly cleans up, settings would go to every call); an additional default object as in Go (global state; can be added later without breaking anything).

### 10.2 Requests

```sss
anfrage |= HttpAnfrage/Neu(/POST; "http://example.org/api").
final anfrage/Freigeben().
anfrage/ErgänzeAbfrage("ort"; "Köln & Umgebung").
anfrage/SetzeKopf("Content-Type"; "application/json").
anfrage/SetzeRumpf(daten).
antwort |= auftraggeber/Sende(&anfrage; frist) oder_ergo.
```

- Methods: `/GET`, `/HEAD`, `/POST`, `/PUT`, `/PATCH`, `/DELETE`, `/OPTIONS`, `/Andere(text)`. `Hole(adresse; frist)` is short for a `GET` request.
- **Errors while building stay**, as in `JsonSchreiber`: the first one counts, later calls have no effect, `Sende` reports it and sends nothing. `Ergebnis()` asks for it earlier. Rejected: every call reports at once; a forgotten `oder_ergo` would send the request without the header.
- Address and headers are copied, with the allocator as the last parameter of `Neu`. The body is only borrowed until `Sende` returns.
- `SetzeRumpf(daten)` takes `[]N8` or `Text`, `SetzeRumpf(quelle; länge)` a `LeserQuelle` of known length; both send `Content-Length`. `SetzeRumpf(quelle)` sends chunked.
- `SetzeKopf` replaces, `ErgänzeKopf` adds another line of the same name, `EntferneKopf` deletes. Names ignore case, the order is kept. `Content-Length`, `Transfer-Encoding` and `Connection` belong to the library (`UngültigesArgument`), `Host` may be overridden. Control characters in names and values are an error.
- A request may be sent several times, with a stream as its body only once.

Rejected: a plain value with named fields that borrows everything; writing the body between `Beginne` and `Abschließen`.

### 10.3 Deadline and abort

- The deadline is a **required** parameter of `Hole` and `Sende`; whoever wants none writes `/Nie`. One deadline covers resolving, connecting, sending, redirects, headers and reading the body. `antwort/SetzeFrist` sets a new one. Rejected: `/Nie` by default (the known trap in Go); a default at the `HttpAuftraggeber` (long downloads break without the call showing why).
- `anfrage/Abbrechen()` from another thread works in every phase, from resolving to reading the body, until the answer is freed. Waiting calls report `Geschlossen`. An aborted request stays aborted, also when the abort came before `Sende`. `Hole` cannot be aborted.
- Resolving and connecting in `std/netz` need an internal way to notice the abort. Both already wait in loops and may look about every 100 ms.

Rejected: closing the answer only (waiting for the headers could not be aborted); a general token like Go's `Context` (concerns the whole library, belongs to `sss-sfsk`).

### 10.4 Answers

- `Hole` and `Sende` return once status and headers are there. The body is a stream: `LeseRoh`, or `LeseAlles(grenze)`, whose limit is required and which reports `PufferVoll` beyond it, at once if `Content-Length` already announces more.
- `Freigeben` is required. If the body was read to its end the connection is kept, otherwise it is closed.
- Header texts are valid until `Freigeben`.
- A status such as 404 or 500 is not an error. `IstErfolg()` means 200 to 299. 1xx answers are skipped.
- `antwort/Adresse()` tells where the answer really came from.

### 10.5 Redirects

At most 10 are followed, the eleventh is an error. `anfrage/SetzeWeiterleitungen(0)` returns the 3xx answer itself.

| Status | Effect |
|---|---|
| 301, 302 | `POST` becomes `GET` without a body, other methods stay |
| 303 | becomes `GET` without a body, `HEAD` stays |
| 307, 308 | method and body stay; with a stream as the body the 3xx answer is returned |
| 300, 304, others | not followed |

If scheme, host or port change, `Authorization`, `Cookie`, `Proxy-Authorization` and an overridden `Host` are not sent along. A redirect from `https` to `http` is an error.

### 10.6 Compression

- `Accept-Encoding: gzip` is sent automatically and the body is unpacked silently, as in Go. `Content-Encoding` and `Content-Length` are then removed from the headers. A program that sets `Accept-Encoding` itself gets the body as it was sent.
- `deflate` is not requested: it is sent both with and without the zlib frame.
- The limit of `LeseAlles` counts unpacked bytes.
- Uses `Entpackleser` from `std/zlib` (implemented): a `LeserQuelle` on top of another one, with the frames `/Deflate`, `/Zlib` and `/Gzip` and a window of 32 KiB. A wrong checksum or length is `UngültigesFormat`, a cut-off stream `UnerwartetesEnde`. `DeflateEntpacken` and `ZlibEntpacken` stay for data that is in memory as a whole.

### 10.7 Addresses

`Webadresse/Lese(text)` yields scheme, host, port, path, query and fragment and borrows the text.

| Input | Result |
|---|---|
| non-ASCII in path and query | percent-encoded as UTF-8 |
| `%20` | stays, no double encoding |
| space, control character, `\`, `name:password@` | `UngültigesFormat` |
| `#fragment` | read, never sent |
| non-ASCII in the host name | converted by IDNA (section 16), otherwise `UngültigesFormat` |
| percent codes in the host name | `UngültigesFormat` |
| schemes other than `http` and `https` | `NichtUnterstützt` |

`ErgänzeAbfrage(name; wert)` encodes both completely. Rejected: forgiving like a browser (programs that read the same address differently are a security problem); strict without umlauts.

---

## 11. Auftragnehmer

```sss
auftragnehmer |= HttpAuftragnehmer/Lauschen(8080; /Überall; { /verbindungen = 64 }) oder_ergo.
final auftragnehmer/Freigeben().
fehler |= auftragnehmer/Bediene((auftrag | *HttpAuftrag) mit (&bestand)
{
    wenn auftrag/Pfad() != "/bestand" { ergo auftrag/Antworte(404; "text/plain"; "Gibt es nicht"). }
    ergo auftrag/Antworte(200; "application/json"; bestand/AlsJson()).
}).
```

### 11.1 Serving

- `HttpSteuerung` has one open method, `Bearbeite || (*ego; auftrag | *HttpAuftrag) -> Fehler`, so a closure fits.
- One thread per connection. The Steuerung runs in several threads at once; the program protects shared data itself.
- As with `TcpLauscher` only the own computer can connect unless `/Überall` is given.
- If the Steuerung reports an error before its answer has begun, the library sends 500 without the reason and disconnects.
- If the error is due to a broken body (`UngültigesFormat` while reading), the answer is 400 instead.
- `Bediene` returns `KeinFehler` after `Schließen` or `Beenden`, `BereitsVorhanden` if it is already running, `Geschlossen` after `Freigeben` and `FadenFehler` on a target without threads. A failed accept is repeated after a pause.
- A panic in the Steuerung ends the whole program ([memory-safety-and-context.md](memory-safety-and-context.md) 2.5).
- During the Steuerung `umgebung/temp_speicherwirt` is an arena that is emptied after every request. `umgebung/speicherwirt` stays as it is.

Rejected: fetching requests in a loop of one's own (keep-alive would need the network poller from `sss-sfsk`); a public routine that serves one accepted connection.

### 11.2 Answering

- `Antworte(status)`, or `Antworte(status; inhaltstyp; daten)` with `[]N8` or `Text`, sends everything with `Content-Length`.
- `Beginne(status; inhaltstyp)` returns a `*dyn SchreiberQuelle`; the answer goes out chunked and buffered, `Durchlüften()` sends at once. The library ends it when the Steuerung returns. If the Steuerung fails in the middle, the connection is cut without the final chunk, so the other side notices. A returned `*dyn` cannot have a default value, so with an error `Beginne` returns a writer that only reports it.
- An error while sending a stream stays: every later write and `Durchlüften` report it.
- `SetzeAntwortkopf` comes before both. `Content-Type` and `Date` are `UngültigesArgument` there, like the lengths and `Connection`. An error stays, too: `Antworte` and `Beginne` then report it and send nothing. A second answer reports `BereitsVorhanden`.
- Returning without an answer is a 500, unlike the empty 200 in Go, which hides forgotten branches. An empty answer is `Antworte(204)`.
- For `HEAD` the library leaves out the body.
- The body of the request is read like that of an answer: `LeseRoh`, `LeseAlles(grenze)`. If it is not read to its end, up to 256 KiB are skipped, otherwise the connection is closed. `Expect: 100-continue` is answered when the Steuerung starts reading.
- `Date` and the lengths are set automatically; no header names the software.
- `Methode()`, `Pfad()` (decoded) and `Abfrage(name)` replace a router for now.

Rejected: a second parameter like Go's `ResponseWriter` (the first byte silently fixes status and headers); the answer as a return value (streams and the lifetime of the body).

### 11.3 Limits

Safe defaults, each adjustable by a named field in the last parameter of `Lauschen`:

| Limit | Default | Beyond it |
|---|---|---|
| connections at once | 256 | idle ones are closed, otherwise new ones wait |
| requests at once over HTTP/2, all connections together (`aufträge`) | 256 | further ones wait (18.9) |
| request line | 8 KiB | 414 |
| headers | 64 KiB and 100 lines | 431 |
| time for request line and headers | 10 s | 408, closed |
| reading the body, writing the answer | 30 s without progress | `Zeitüberschreitung` in the Steuerung, closed |
| idle connection | 60 s | closed |

A new connection that has not sent a byte yet does not count as idle, because its request may be on the way; after the time for the headers it is closed without an answer. If an idle connection is closed to make room while the next request is on its way, the Auftraggeber sees `VerbindungGetrennt`, unless it may repeat the request (not for `POST` and `PATCH`). HTTP/1.1 cannot avoid this, HTTP/2 can (18.9).

The header limits also apply to the answers an `HttpAuftraggeber` reads. The size of a body is limited by `LeseAlles`.

### 11.4 Ending

- `Schließen()` accepts nothing more and disconnects everything at once; running calls report `Geschlossen`. The Steuerung itself may call it, so it does not wait.
- `Beenden(frist)` accepts nothing more, closes idle connections and lets running requests finish until the deadline; then it acts like `Schließen()` and reports `Zeitüberschreitung`.
- `Bediene` returns only when no Steuerung is running any more. Afterwards shared data may be freed.

---

## 12. Errors and strict reading

No new cases in `Kern/Fehler`:

| Event | Error |
|---|---|
| resolving, connecting, deadline, abort | as in `std/netz` |
| connection breaks before the headers are complete | `VerbindungGetrennt` |
| body ends too early | `UnerwartetesEnde` |
| protocol violated | `UngültigesFormat` |
| headers too large, body beyond the limit of `LeseAlles` | `PufferVoll` |
| eleventh redirect, redirect from `https` to `http` | `Nachricht(…)` |

Rejected: a case `ZuVieleWeiterleitungen` (the only one just for HTTP); a separate `HttpFehler` (does not fit `oder_ergo` in routines that return `Fehler`).

If two programs read the same message differently, a second request can be smuggled in. Therefore nothing is guessed. The Auftragnehmer answers 400 and disconnects, the Auftraggeber reports `UngültigesFormat` and disconnects, on:

- `Content-Length` together with `Transfer-Encoding`
- several different `Content-Length`, anything but digits, overflow
- a `Transfer-Encoding` other than exactly `chunked` (the Auftragnehmer answers 501)
- line ends without `\r`, white space before the colon, folded headers
- a missing or repeated `Host` in HTTP/1.1
- broken chunk sizes
- in the target: a wrong percent code, `#`, non-ASCII bytes, or an absolute address whose host is not that of `Host`

The Auftragnehmer answers `CONNECT` with 501 and an `Expect` other than `100-continue` with 417. After its last answer it waits up to 2 s for the other side to close, so that the answer is not lost.

Chunk extensions and headers after the body are read and dropped, within the limits. HTTP/1.0 is understood without keep-alive and chunked. The Auftragnehmer answers other versions with 505.

---

## 13. Issues and acceptance for stage 2

| Issue | Content | Waits for |
|---|---|---|
| `sss-knhy.5` | `Entpackleser` in `std/zlib` (implemented) | |
| `sss-knhy.2` | `Webadresse`, headers, strict reading, `HttpAuftraggeber`, abort in `std/netz` (implemented) | `sss-knhy.5` |
| `sss-knhy.6` | `HttpAuftragnehmer` (implemented) | `sss-knhy.2` |
| `sss-knhy.7` | umlauts in host names (IDNA, Punycode; implemented, section 16) | `sss-knhy.2` |

Tests use the loopback interface and port 0 only, and pass on Windows and Linux, natively and in the VM. The `HttpAuftraggeber` is tested against prepared answers from a `TcpLauscher`, also broken ones, which our own `HttpAuftragnehmer` never sends; likewise the `HttpAuftragnehmer` against prepared requests over a `TcpVerbindung`. Afterwards both are tested against each other.

---

## 14. TLS (`std/tls`, `https`)

### 14.1 Interface

```sss
v |= TlsVerbindung/Verbinden("example.org"; 443; frist) oder_ergo.
v |= TlsVerbindung/Über(tcp; "example.org"; frist; { /wurzeln = pem }) oder_ergo.
auftraggeber |= HttpAuftraggeber/Neu({ /wurzeln = pem }) oder_ergo.
```

- `TlsVerbindung` implements `Verbindung`. Deadlines, copies, closing from another thread, one reader beside one writer: everything as in section 2 and 3.
- The deadline covers resolving, connecting and the handshake. Afterwards the connection has none.
- `Über` encrypts an existing connection (`STARTTLS`). The TCP connection then belongs to it: its copies read and write encrypted, and closing one closes all. If the handshake fails, it is closed. A second `Über` is `BereitsVorhanden`.
- TLS 1.2 and 1.3. No client certificates. ALPN exists for `std/http` only (18.3).

### 14.2 Where it comes from

| System | Library | Missing |
|---|---|---|
| Windows | SChannel, from Windows 10 1809; TLS 1.3 from Windows 11 | |
| Linux | OpenSSL 1.1.1 or 3 and later, loaded with `dlopen` on first use | `NichtUnterstützt` |
| browser | none | `NichtUnterstützt` |

Rejected: linking OpenSSL (every program with `std/http` would need it to start, and version 1.1 and 3 have different names); an implementation of our own; shipping a library.

### 14.3 Certificates

- Always checked before the first byte of the program goes out: validity, chain to a trusted root, name or IP address, purpose. **There is no way to switch it off.** Whoever has certificates of their own passes the root as PEM, per connection or per `HttpAuftraggeber`, in addition to the roots of the system. A self-signed certificate may be passed itself.
- `ZertifikatAbgelehnt | Zertifikatmangel` in `Kern/Fehler` with `Abgelaufen` (also: not valid yet), `FalscherName`, `UnbekannterAussteller`, `Sonstiges`.
- **Revocation (CRL, OCSP) is not checked**, as in Go. It would need further connections, and what to do when they fail has no good answer.

Rejected: a switch to skip the check (stays in programs after testing); one error without a reason; a callback that decides (every program would decide differently, mostly wrong).

### 14.4 End of the connection

`Schließen` and `SchreibenBeenden` say goodbye (`close_notify`). `Schließen` spends at most 100 ms on it and skips it if a writer is stuck. Then it ends its own direction and discards what still arrives until the other side ends too, for at most another 100 ms and 64 KiB: closing while something is unread or on its way makes the system reset the connection, and the other side loses what it has not read yet. With TLS 1.3 this is the normal case, because the server sends session tickets after the handshake. Whoever must be sure that everything arrived calls `SchreibenBeenden` and reads to the end. If the other side ends without it, `LeseRoh` reports `UnerwartetesEnde`, because an attacker may have cut the rest off. For HTTP this matters only for bodies without a length; with `Content-Length` or `chunked` the end is known.

### 14.5 Inside

- TLS is a layer (`NetzAufsatz`) on the slot of the TCP connection, not a type around it. That is why handles, deadlines and waking exist only once, and `std/http` keeps using `TcpVerbindung`.
- The system libraries work in memory only; `std/netz` sends and receives. One lock guards the library's session, never while waiting.
- What is encrypted counts as written. If the deadline expires while it is being sent, the rest stays and the next call sends it first; otherwise the other side could not decrypt anything any more.
- Reading can produce something to send (new keys in TLS 1.3). The reader sends it if nobody is writing, otherwise the writer takes it along.
- SChannel resumes the last session with the same name and then offers only its version. A host that has moved from only 1.2 to only 1.3 rejects that or hangs up; the attempt after it offers everything again. So whoever connects itself (`TlsVerbindung/Verbinden`, `HttpAuftraggeber`) tries a second time on a new TCP connection, within the same deadline, but only if our ClientHello did not offer 1.3 although an earlier one did (`TlsAuftraggeber/Merke`). Any other failure is reported at once. `Über` gets a finished connection and cannot repeat it.

### 14.6 Tests

Loopback and port 0 only, against the accepting side of section 15, with both versions. `t/stdlib/tls_gegenseite.sss` adds what a program cannot do: break off without a goodbye, send garbage, demand new keys. `s/tls_zertifikate.sh` creates the certificates and keys in `t/stdlib/tls`, valid until 2099. Without OpenSSL the tests say so and skip that part.

The tests take TLS 1.3 first, because most of them use `Über`, which cannot repeat a rejected resumption (14.5). `Umstellung` in `t/stdlib/https_auftragnehmer.sss` tests the change from 1.2 to 1.3.

### 14.7 Issues

| Issue | Content |
|---|---|
| `sss-knhy.3` | `std/tls`, `https` in the `HttpAuftraggeber` (implemented) |
| `sss-knhy.8` | the accepting side, `https` in the `HttpAuftragnehmer` (implemented, section 15) |

## 15. TLS for the accepting side

### 15.1 Interface

```sss
ausweis |= TlsAusweis/Neu(kette; schlüssel) oder_ergo.             ## two PEM texts
v |= TlsVerbindung/Annehmen(tcp; ausweise; frist) oder_ergo.       ## in the thread of the connection
auftragnehmer |= HttpAuftragnehmer/Lauschen(8443; /Überall; {}; ausweise) oder_ergo.
auftragnehmer/SetzeAusweise(neue) oder_ergo.
```

- `kette` starts with the own certificate, followed by the intermediate ones. `schlüssel` is PKCS#8, PKCS#1 or SEC 1, RSA or ECDSA, without a password. Both may be the same text.
- `UngültigesFormat`: not readable; `UngültigesArgument`: key and certificate do not belong together; `NichtUnterstützt`: password or unknown algorithm.
- `TlsAusweis` is a handle. Freeing it does not end connections, each of them holds what it needs. The Auftragnehmer holds its own reference as well.
- `SetzeAusweise` exchanges all of them at once. If it fails, the old ones stay. The program decides when to read new files.
- The handshake runs in the thread of the connection and takes at most `kopfzeit`. Whoever connects without encryption is disconnected. `auftrag/IstVerschlüsselt()` tells the Steuerung; an absolute target must have the matching scheme.

Rejected: PKCS#12 (nobody gets their certificate that way outside Windows); watching the files (the library cannot know when both have been written); a `TlsLauscher` (the handshake would block accepting, or it would need threads of its own).

### 15.2 Several certificates

The names come from the certificates themselves (`subjectAltName`, not `CN`). An exact name goes before a wildcard, a wildcard stands for exactly one label. Without a name, or with one that nobody has, the first certificate is used, as in Go and nginx.

`std/tls` reads the name from the ClientHello itself and only then starts the engine. SChannel offers no callback for this, and so both systems behave the same. Whatever is malformed there is left to the engine, which rejects it.

### 15.3 The key on Windows

SChannel does its work in another process and only finds keys in the key store, so one in memory is refused (`SEC_E_NO_CREDENTIALS`). Therefore:

- `Neu` stores the key for the user as `SSS-TLS-<computer>-<process>-<start of the process>-<number>`, and freeing deletes it. Windows refuses with a sharing violation while someone else is reading the file, for example another program looking through the store (6 of 1500 with two such programs), so deleting is tried again, up to 50 times.
- The first `TlsAusweis` of a process deletes the keys of processes that are gone. Process number and start time together are unique; when in doubt, and for other computers (roaming profiles), the key stays.
- Intermediate certificates lie in a store in memory next to the own one and are sent along with `SCH_CRED_MEMORY_STORE_CERT`. Nothing is written to the certificate stores of the user.

On Linux everything stays in memory.

---

## 16. Host names outside ASCII (`std/idna`)

Decided and implemented on 2026-12-30 (`sss-knhy.7`).

- **Rules:** UTS #46 with Unicode 17, nontransitional (`ß` stays `ß`), with the checks for joiners (RFC 5892) and right-to-left scripts (RFC 5893) and the lengths of the DNS. In ASCII only letters, digits and hyphens are valid.
- **Two deviations from the strictest profile:** hyphens may stand anywhere (`r3---sn-x` exists), and a dot for the root may end the name.
- **Where:** `Auflösen`, `Verbinden` and `TlsVerbindung/Über` convert the name themselves, so the same name works everywhere and means the same on every system. Windows would convert it in its own resolver, glibc would not. The certificate is compared with the ASCII form.
- **A name that is already ASCII is passed on unchanged**, also with an underscore or invalid Punycode. Local names need not follow the rules of the internet.
- **`Webadresse/Lese`** checks the name after the conversion: `１２７.1` in wide digits is rejected like `127.1`, and characters that would turn into `/` are invalid. `rechner` keeps the spelling of the text, only what is sent is ASCII.
- **Size:** the tables take 46 KB in every program that imports `std/netz`. A name is processed without memory from an allocator, except for the result, and a huge one fails before it costs time.

Rejected: the functions of the system (`IdnToAscii`, `libidn2`), because their versions of Unicode differ and Linux may not have one; converting only in `std/http`; checking for names that look alike (needs a policy, which belongs to the program that shows the name).

**Tests:** all samples of RFC 3492 and a selection of 328 of the 6389 official lines for UTS #46, with every kind of error in them. All lines are checked by hand with `node s/idna_tafeln.mjs <folder> --alle`.

---

## 17. WebSocket (`std/websocket`)

Decided and implemented on 2026-12-30 (`sss-knhy.9`, `d/std/websocket.sss`). RFC 6455, both sides, `ws` and `wss`.

### 17.1 Interface

```sss
## Auftraggeber
v |= WebsocketVerbindung/Verbinden("wss://example.org/chat"; frist) oder_ergo.
final v/Freigeben().
v/Sende("Hallo") oder_ergo.

## Auftragnehmer: a Steuerung that echoes
Echo || (auftrag | *HttpAuftrag) -> Fehler
{
    v |= WebsocketVerbindung/Annehmen(auftrag) oder_ergo.
    solange wahr
    {
        nachricht |= v/Lies() oder_ergo.
        weiche nachricht
        {
            /Text(t)      => { v/Sende(t) oder_ergo. }
            /Daten(bytes) => { v/Sende(bytes) oder_ergo. }
            /Ende(*; *)   => { ergo /KeinFehler. }
        }
    }
    unerreichbar.
}
```

- `WebsocketVerbindung` is a handle like `TcpVerbindung`: copies mean the same connection and may go to other threads, closing twice is harmless, later uses report `Geschlossen`.
- One thread reads, any number may send. A message goes out in one piece, never mixed with another.
- `WebsocketEinstellungen` is the last parameter of `Verbinden` and the second of `Annehmen`: `größte_nachricht` (1 MiB), `lebenszeichen` (30 s), `unterprotokolle` (none).

### 17.2 Reading

- `Lies()` waits for a whole message and returns `WebsocketNachricht`: `/Text(t)`, `/Daten(bytes)` or `/Ende(code; grund)`. A `weiche` has to handle the end, so nobody forgets it.
- If the other side breaks off without a goodbye, that is the error `VerbindungGetrennt`, not an end.
- The message belongs to the connection and is valid until the next `Lies`. Whoever needs it longer, or gives it to another thread, copies it.
- A message above `größte_nachricht` ends the connection with 1009, and `Lies` reports `PufferVoll`. Broken frames end it with 1002, text that is not UTF-8 with 1007; both are `UngültigesFormat`.

Rejected: the end as `EndeDerDatei` (a normal end would look like an error and travel upwards as one); memory of its own for each message (one allocation each, and a forgotten `Freigeben` is a leak); a stream per message (can be added later without breaking anything); the limit as a parameter of `Lies`.

### 17.3 Signs of life

`Lies` answers pings. After 30 s of silence it sends one itself; after another 30 s it reports `Zeitüberschreitung` and the connection is closed. There is no helper thread, so this only works while somebody reads. Without it a forgotten connection would occupy a place in the `HttpAuftragnehmer` for ever.

### 17.4 Closing

- `Schließen(code; grund)`, 1000 and empty by default, sends the goodbye and waits at most 2 s for that of the other side, as long as the `HttpAuftragnehmer` waits after its last answer. If another thread is in `Lies`, that one receives it. If the other side does not answer, that is `Zeitüberschreitung`; the connection is closed in any case.
- `Freigeben` without `Schließen` sends the goodbye but does not wait.
- When the Steuerung returns, the goodbye carries 1000, or 1011 if it returned an error.
- A code that must not be sent (1005, 1006, 1015, outside the ranges of the RFC) or a reason above 123 bytes is `UngültigesArgument`. If the other side names no code, `/Ende` carries 1005, as the RFC says.

Rejected: not waiting at all (the last messages may get lost); a deadline as a required parameter.

### 17.5 Accepting

- The connection lives in the Steuerung. When that returns, the library closes the connection, and copies elsewhere report `Geschlossen`. So the thread, the limit for connections and `Beenden` stay what they are. A WebSocket never counts as idle, it is not closed to make room.
- Whoever wants to check a login answers with 401 before calling `Annehmen`.
- If `Annehmen` fails, it has answered already, and `oder_ergo` is all the Steuerung needs: 400 and `UngültigesFormat` for something that is not a WebSocket request, 426 and `NichtUnterstützt` for another version, 403 and `ZugriffVerweigert` for a foreign origin.
- **Origin.** Every page a visitor opens may connect to any server, with the cookies of the visitor. So `Origin` must name the same host and port as `Host`. Further origins go into the third parameter, a `[]Text` such as `https://app.example.org`. Without `Origin` it is not a browser, and the connection is accepted.
- **Temporary memory.** `umgebung/temp_speicherwirt` is emptied when the Steuerung returns, which may take days here. So every `Lies` puts it back to where it was in `Annehmen`: what is older stays valid, what came since is gone. What is older but has grown since is gone too. This applies only while the arena of the `HttpAuftragnehmer` is the current one, so another thread or a `mit` block keeps its own.
- **`Beenden(frist)`** says goodbye with 1001 at once. A waiting `Lies` returns `/Ende(1001; …)`, a later one does so immediately, and the Steuerung comes to its end by itself. What still runs at the deadline is cut. `Schließen()` of the `HttpAuftragnehmer` cuts at once, as before.

Rejected: a connection that outlives the Steuerung (`Beenden`, limits and freeing would be up to the program); a contract with callbacks; only reporting the origin (whoever forgets the check has a hole that nobody notices); a required list of origins; emptying the arena completely (also takes what the Steuerung created before its loop); letting connections run until the deadline (one of them is enough for `Beenden` to always take the full time).

### 17.6 Connecting

- The short form takes `ws://` and `wss://`. The other one, `Verbinden(&auftraggeber; &anfrage; frist)`, takes an `HttpAuftraggeber` and an `HttpAnfrage` (`GET`, `http` or `https`). Headers, own roots, umlauts in the name and `Abbrechen` come with them.
- The deadline covers everything up to the answer. Afterwards the connection has none.
- An answer other than 101 is `VerbindungAbgelehnt`. Redirects are not followed, like in browsers. A 101 with a wrong key, or with a subprotocol nobody asked for, is `UngültigesFormat`.
- The library sets `Upgrade`, `Connection` and `Sec-WebSocket-*`; in the `HttpAnfrage` they are `UngültigesArgument`.
- The connection never comes from the store of the `HttpAuftraggeber` and never goes back there.

Rejected: settings with headers and roots of their own (repeats `HttpAnfrage` and cannot be aborted).

### 17.7 Subprotocols

Both sides name a list. The accepting side takes the first of its own that the other side offers; if there is none, the connection is made without. `Unterprotokoll()` tells which one applies, or is empty.

### 17.8 Not in the first version

- Compression (`permessage-deflate`). It is optional, costs memory for every connection, and needs a packer in `std/zlib` that works in pieces and protection against tiny messages that unpack to huge ones.
- A stream per message, a deadline for a single `Lies`, WebSocket over HTTP/2.
- The browser: `NichtUnterstützt`, like `std/netz` and `std/http`. Its own WebSocket has neither headers nor pings nor roots, so it would behave differently. It belongs together with HTTP over `fetch`.

### 17.9 Inside

- `std/http` gets an internal way to hand over a connection after 101, on both sides, together with the bytes that were read ahead. After that neither `Abschließen` nor the store touches it. A 101 that nobody asked for stays an error.
- `Beenden` must not send under the lock of the Auftragnehmer. It marks the connection and lets the reading deadline expire, which also wakes a call that waits already; `Lies` then says goodbye. `Lies` sets its own deadlines for the signs of life, so mark and deadline need one common lock.
- `Flexarenawirt` gets `Marke` and `ZurückAuf` like `Arenawirt`.
- The Auftraggeber masks each frame with bytes nobody can predict, as the RFC demands. `std/zufall` is not suitable. `netz_system.sss` gets the source of the system (`BCryptGenRandom`, `getrandom`), internal for now.
- SHA-1 and writing Base64 are needed for the handshake only and stay internal. SHA-1 protects nothing here, the RFC merely prescribes it.

### 17.10 Tests

Loopback and port 0 only, on Windows and Linux, natively and in the VM. Each side is tested against prepared bytes, also broken ones, then both against each other, with and without TLS: fragments with a ping in between, lengths at the borders 125, 126, 65535 and 65536, UTF-8 cut across fragments, several senders at once, silence, `Beenden` with waiting and busy Steuerungen, memory that stays constant over many messages. By hand also the Autobahn test suite against both sides.

Autobahn on 2026-12-30, native under Linux, without groups 12 and 13 (compression): 301 cases for each side, none failed. 294 are "OK" and 3 only informational. 6.4.1 to 6.4.4 are "NON-STRICT": text that is not UTF-8 is reported at the end of the message, not at the first wrong byte, which the RFC allows.

## 18. HTTP/2 (`std/http`)

RFC 9113 and RFC 7541. The point is many requests at once over one connection. Nothing changes for programs: `Hole`, `Sende` and `HttpAntwort` are the same, `antwort/Fassung()` tells which version it was.

### 18.1 What it covers

- **Both sides, in two issues.** `sss-knhy.4` is frames, HPACK, ALPN and the `HttpAuftraggeber`, `sss-knhy.10` the `HttpAuftragnehmer`. Rejected: the asking side only; everything in one issue.
- **Only with `https`, chosen by ALPN.** `http://` stays HTTP/1.1. Rejected: `h2c` on request; browsers do not speak it either, and it can be added later without breaking anything.
- **On by default.** `/NurHttp11` as the last parameter of `HttpAuftraggeber/Neu` and `HttpAuftragnehmer/Lauschen` switches it off. Rejected: no switch (some other sides have a broken HTTP/2, and nobody can fix that from here); off by default.
- WebSocket always takes a connection of its own with HTTP/1.1.

### 18.2 Connections and streams

- An exchange has either a TCP connection or a stream (`Http2Strom`) of a shared `Http2Verbindung`. The stream is the `LeserQuelle` behind the same `HttpEingang` and `HttpRumpf` as with HTTP/1.1.
- **No helper thread.** Whoever waits for something reads for everybody, hands out what arrives, and passes this role on when it has what it wants. So it also works in `#!`, and nothing runs that nobody started. The price: while nobody waits, nobody answers a `PING`, and a server that insists on one closes the connection. The next request then opens a new one. Rejected: a thread per connection, as in Go.
- Only one thread writes at a time, and it takes along everything that is pending. A writer that gets stuck looks every 100 ms for what has arrived; otherwise two sides that both only write would block each other forever.
- **Full.** If the other side allows no further stream (`MAX_CONCURRENT_STREAMS`), a further connection is opened. Rejected: waiting (a few long downloads would stop everything else). Several first requests at once may each open a connection; the ones nobody needs any more expire.
- Idle connections count together with those of HTTP/1.1: 2 per target, 100 in total, 90 seconds. After more than a second of rest the next request first looks for 10 ms whether the other side has left. With 1 ms a busy machine did not always get around to looking.
- **Deadline and abort** concern one stream. The others do not notice, and the connection stays. If a request reaches its deadline and nothing at all arrived on the connection in the meantime, it is probably dead and gets no new streams.
- Freeing an answer that was not read to its end sends `RST_STREAM` instead of closing the connection.

### 18.3 Repeating, and ALPN

- If the other side says explicitly that it did not process a request (`GOAWAY` with a smaller stream number, `REFUSED_STREAM`), it is sent once more on another connection, **with any method**, within the same deadline, as long as the body can be repeated. Without this assurance the rule of 10.1 holds. Rejected: only the rule of 10.1; a server that restarts would make `POST` fail although nothing has happened.
- `HTTP_1_1_REQUIRED` is such an assurance too; the second attempt then does not offer HTTP/2.
- ALPN has no public interface: `TlsVerschlüsseln` and `TlsAnnehmen` take the protocols, `TlsSpricht` asks for the result. The accepting side reads the ClientHello itself, chooses by its own order, and offers the system library exactly this one. So SChannel and OpenSSL behave the same, and without a match the connection continues without a protocol instead of failing.

### 18.4 HPACK (`std/hpack`)

- A module of its own, because it depends on nothing else and both sides need it.
- **Reading** supports everything, with a table of 4096 bytes. **Writing** uses only the fixed table and the Huffman code. That costs some bytes per request, but no shared state, and what is secret never ends up in a table from which it could be guessed. `Authorization`, `Cookie` and `Proxy-Authorization` are marked as never to be indexed.
- The Huffman code is canonical, so the lengths are enough; `#!` computes the rest.

### 18.5 Limits

These are the ones of the `HttpAuftraggeber`; 18.9 has those of the `HttpAuftragnehmer`.

| What | Value |
|---|---|
| window per stream | 1 MiB, refilled as the program reads |
| window per connection | 4 MiB, refilled at once, so that a slow reader does not stop the others |
| headers of an answer | 64 KiB and 100 lines, as with HTTP/1.1 |
| packed headers | 128 KiB in at most 1025 frames, otherwise the connection ends |
| frames | 16384 bytes in both directions |
| pending answers to `PING` and `SETTINGS` | 64 KiB, otherwise the connection ends |

### 18.6 Errors

- A violation that concerns the connection ends it with `GOAWAY`, and all its requests report `UngültigesFormat`. One that concerns a stream ends only that with `RST_STREAM`.
- Headers are read as strictly as with HTTP/1.1: exactly one `:status` and before everything else, names in lower case, no `Connection`, `Transfer-Encoding` and the like, no control characters, no 101.
- `RST_STREAM` before the headers is `VerbindungGetrennt`, during the body `UnerwartetesEnde`. An answer that was already complete stays valid.
- Trailers are checked and dropped, 1xx answers skipped.

### 18.7 Not in it

`h2c`, server push (switched off), priorities (RFC 9113 abolished them; what arrives is checked for its form and ignored), trailers for programs, WebSocket over HTTP/2 (a browser opens a connection of its own with HTTP/1.1 for it), a dynamic table for writing.

### 18.8 Tests

Loopback and port 0 only. `t/stdlib/http2_gegenseite.sss` plays the other side frame by frame, also with broken ones: `t/stdlib/http2.sss` for the protocol, `t/stdlib/http2_warten.sss` for several threads, deadlines, aborting, full and dead connections. The same split for the accepting side: `t/stdlib/http2_auftragnehmer.sss` and `t/stdlib/http2_auftragnehmer_warten.sss`, both with the Steuerung in `t/stdlib/http2_amt.sss`; the second also lets both sides of `std/http` talk to each other. `t/stdlib/hpack.sss` has the examples of the RFC.

By hand on 2026-12-31, Windows and Linux: against the HTTP/2 server of Node 26 (Windows only) with 16 threads and 1, 5 and 100 streams per connection, bodies of several megabytes in both directions, refused streams; and six public sites, all answered over HTTP/2.

The accepting side by hand on 2026-12-31: Node 26 (Windows, VM and native) and curl 8.5 (Linux) with bodies of 5 and 20 MB, up to 100 requests at once, aborted requests; and h2spec 2.6 with 144 of 146 cases. The other two want an error for a stream that depends on itself, that is, for the abolished priorities.

### 18.9 The accepting side

- **Threads.** The thread of a connection reads, and only it. Every running request has a thread of its own, which afterwards takes the next waiting one. Requests of one connection therefore run at once, and a slow Steuerung stops nobody. Rejected: one request after the other per connection (that would be HTTP/1.1 with extra steps); a fixed number of threads kept ready.
- **Two limits.** A connection may have 100 streams, and `HttpGrenzen/aufträge` (256) holds for all connections together. The first is announced, and beyond it a stream gets `REFUSED_STREAM`; beyond the second, requests wait in the order in which they came. It counts only HTTP/2, because with HTTP/1.1 `verbindungen` already limits the same. If no thread can be started but another one is running, the request waits for that one. The VM has room for about a hundred threads.
- **What counts as running** is the Steuerung, not the stream: Whoever aborts a request does not get its place back before the Steuerung has returned. In addition 200 more aborted than finished requests end the connection with `ENHANCE_YOUR_CALM`. Together this is the protection against Rapid Reset.
- **Windows.** 256 KiB per stream, refilled as the Steuerung reads, and 1 MiB per connection, refilled when the data has been read or thrown away. So the unread bodies of a connection never take more memory than that, however many streams it has.
- **Times.** `kopfzeit` runs until the other side has said hello and for every header block; `stillstand` holds for each stream; `ruhe` begins when the last stream is finished. An open stream keeps the connection.
- **The same Steuerung.** `:authority` arrives as `Host`, several `cookie` lines as one, and `Connection`, `Keep-Alive` and the like are left out of the answer. `Expect: 100-continue` is answered when the Steuerung begins to read. A body nobody read is dropped if little is missing, otherwise the stream ends with `RST_STREAM(NO_ERROR)` after the answer.
- **Failing.** If the Steuerung fails before the answer, it is a 500, in the middle of it `RST_STREAM(INTERNAL_ERROR)`, and only for this stream. A header that breaks the protocol, or a `content-length` that does not match, ends the stream; what is only a bad request (400, 414, 431, 501) gets its answer.
- **Ending.** `Beenden` sends `GOAWAY` with the last stream that is still being worked on, finishes these and closes. The other side may repeat everything after it with any method. The same happens when `ruhe` is over, and when an idle connection has to make room for a new one. That one must not wait for the other side to close, which may take 2 seconds, so the old connection gives up its place at once and ends beside the others. At most 32 (`HTTP_SCHEIDENDE`) may do so, otherwise `verbindungen` would limit nothing. A request that arrived just before the `GOAWAY` is still answered there. Beyond 32 an idle one is closed hard, as with HTTP/1.1.
- **Locks.** The lock of the `HttpBetrieb` comes before the one of the connection, never the other way round.
