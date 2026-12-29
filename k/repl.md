# Concept: REPL in the terminal

**Status:** Designed 2026-12-29, implemented  
**Related Issues:** `sss-5gf`

---

## 1. Decisions

| Question | Decision |
|---|---|
| What does Enter do? | It runs the input if the input is complete **and** the cursor is at its end. Otherwise it inserts a line break with indentation. Alt+Enter and Ctrl+J always insert one. The whole block stays editable until it runs. |
| How much colour? | The same as in the language server: names are coloured by meaning, not only by token. |
| History? | In a file, the last 1000 inputs. An input that starts with a space is not stored, `--ohne-verlauf` turns the file off. |
| Tab? | Indents by four spaces. Completion is a separate task. |

The editor only runs when input and output are a terminal. With a pipe, a file, or `TERM=dumb` the REPL reads line by line as before, so scripts see the same output.

---

## 2. Parts

- `q/bis/bs.h`: raw console mode, reading keys with a timeout, window size, state directory. Implemented for Windows and POSIX; WASM reports that there is no console.
- `q/dst/eingabe.c`: the multi-line editor. It takes bytes and returns events, and draws into a buffer. It knows neither the console nor SSS, so the tests drive it without a terminal.
- `q/spf/repl_farben.c`: colours for one input.
- `q/spf/repl_terminal.c`: the loop that connects them, and the history file.

---

## 3. Colours

- The lexer runs on every key press. It colours keywords, numbers, texts, comments and the bracket pair at the cursor.
- The semantic analysis runs in a background thread once typing pauses. It analyses the session together with the input, with open brackets closed provisionally. Until it is done, known names keep their colour and move along with the text.
- Analysing never runs the input and never changes the session. It may analyse imported modules in advance; running the input then uses the result.
- An `#erweiterung` is not loaded while it is being typed, because loading it runs foreign code.
- Only the 16 colours of the terminal are used, so its theme applies. `NO_COLOR` turns colours off.

---

## 4. History file

`%LOCALAPPDATA%\sss\verlauf` on Windows, otherwise `$XDG_STATE_HOME/sss/verlauf` or `~/.local/state/sss/verlauf`, readable only by the user. One input per line, with `\n` for a line break and `\\` for a backslash. Every input is appended at once, so several sessions can share the file. It is shortened on loading when it has grown to more than twice the limit.
