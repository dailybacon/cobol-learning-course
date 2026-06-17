# COBOL Learning Course

A hands-on, 24-lesson COBOL course you can run entirely on your own machine with
**[GnuCOBOL](https://gnucobol.sourceforge.io/)** — no mainframe required. Lessons build
from `DISPLAY "Hello, World"` up to multi-program batch systems with files, tables,
subprograms, embedded SQL, and reports.

## Prerequisites

- **GnuCOBOL** (`cobc`) 3.x — [install guide](https://gnucobol.sourceforge.io/)
- A terminal and a text editor

Verify your install:

```sh
cobc --version
```

## Compile & run

These lessons are **fixed-format** COBOL, so compile without `-free`:

```sh
cobc -x hello.cob -o hello      # -x builds an executable
./hello                         # run it  (.\hello.exe on Windows)
```

> A clean compile prints nothing — silence means success.

## How it's organized

Most lessons contain a **teaching file** (worked example) and a **`homework.cob`**
(your exercise). Work the teaching file first, then the homework.

| Lessons | Topic |
|---------|-------|
| 01–03 | Program structure, `DISPLAY`, variables & `PIC`, arithmetic & conditionals |
| 04–08 | `EVALUATE`, loops, paragraphs, string handling, tables (`OCCURS`) |
| 09–12 | Copybooks, sequential files, indexed files, sort/merge |
| 13–15 | Subprograms (`CALL`/`LINKAGE`), reports, error handling |
| 16–18 | Embedded SQL concepts, screen section (TUI), batch processing |
| 19–24 | Capstone projects (specs only, no starter code) |

### Starter skeletons

**Lessons 1–3 ship as blank skeletons** — the lesson notes and program structure are
there, but the logic is yours to write (look for `*> TODO` markers). Lessons 4–18 include
full reference code to study, and 19–24 are project briefs to build from scratch.

## A note on scope

This course teaches the **COBOL language**. It does *not* cover the mainframe environment
itself — JCL, real Db2/CICS, VSAM datasets, or z/OS. The embedded-SQL lesson (16)
demonstrates `EXEC SQL` *syntax* without a live database. For the real environment, pair
this with hands-on time on a z/OS system (e.g. IBM Z Xplore).

## License

Provided as-is for learning. Use it, fork it, break it.
