# Concept: Networking (`std/netz`, `std/http`, TLS)

**Status:** Stage 1 implemented (`d/std/netz.sss`, `d/std/netz_system.sss`, `t/stdlib/netz.sss`, `t/stdlib/netz_warten.sss`). Stages 2 to 4 still have to be grilled.  
**Related Issues:** `sss-knhy` (epic), `sss-knhy.1` to `sss-knhy.4` (stages), `sss-k537` (super-contracts behind `*dyn`, blocks stage 1), `sss-sfsk` (fibers), `sss-t6k3` (stale `Datei` copies)  
**Depends On:** [allocator-and-io.md](allocator-and-io.md), [parallel-programming.md](parallel-programming.md), [contracts-impl-generics.md](contracts-impl-generics.md), [ffi.md](ffi.md)

---

## 1. Overview

The model is Go: calls simply wait, and there is no `async` and no callback. A server uses one thread per connection.

```sss
Netz || #import "std/netz.sss".

frist |= Frist/In(Zeitspanne/AusSekunden(10)).
v; fehler |= Netz/TcpVerbindung/Verbinden("example.org"; 443; frist).
final v/Freigeben().
v/SetzeFrist(frist).
```

Go additionally runs its goroutines on few threads and parks them while they wait. SSS has no such fibers yet; they are a separate epic (`sss-sfsk`). Code written against `std/netz` and `std/http` must not have to change when they arrive. Until then the limit is one thread per connection: hundreds of connections, not tens of thousands.

### 1.1 Stages

| Stage | Content |
|---|---|
| 1 | `std/netz.sss`: addresses, name resolution, TCP, UDP |
| 2 | `std/http.sss`: HTTP/1.1, first the client, then a simple server |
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

Rejected: methods `AlsLeser()` and `AlsSchreiber()` (works today, but every type repeats them and they would have to go again later); a generic parameter instead of `*dyn` (a client that mixes and reuses http and https connections needs one type at run time).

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

- Deliberately different from Go: without further information only the own computer can connect. A server in a container needs `/Überall`.
- Port 0 picks a free port; `l/Adresse()` tells which.
- `SO_REUSEADDR` is set on Linux, so a restarted server gets its port back at once. It is not set on Windows, where it would let other programs take over the port.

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

An unknown name is `NichtGefunden`, an expired deadline `Zeitüberschreitung`, everything rare `System(number)`. The error does not carry operation and address like Go's `OpError`; the caller knows them.

---

## 8. Acceptance for stage 1

- Tests use the loopback interface only (`127.0.0.1`, `::1`) and port 0, and pass on Windows and Linux, natively and in the VM.
- Covered: every case of section 7 that loopback can produce, expired and renewed deadlines, closing while another thread waits in `LeseRoh` and in `Annehmen`, use through a stale copy after the slot has been reused, orderly end and `SchreibenBeenden`, reading and writing at once from two threads.
- An example in `d/` with a small echo server and its client.
