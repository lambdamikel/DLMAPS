# DLMAPS on Genera: Porting Notes

These notes record what it took to run DLMAPS on a Symbolics Lisp machine
(Genera 8.3 with CLIM 2.0) in December 2026, and what was learned on the way.
The machine was the [Symbolics XL1200 core](https://github.com/MiSTer-devel/Symbolics-XL1200_MiSTer)
for the MiSTer FPGA. The port was done with Claude Code (Claude Opus 5.5), which
drove the machine over the network.

DLMAPS contains MiDeLoRa, so it needed everything that
[MiDeLoRa's port](https://github.com/lambdamikel/MiDeLoRa/blob/main/GENERA.md)
needed. Its map viewer is a cousin of VISCO's, so the CLIM work-arounds of
[VISCO's port](https://github.com/lambdamikel/VISCO/blob/main/GENERA.md) apply
too. This file describes what DLMAPS needed beyond those two.

All Genera changes are behind `#+genera`, or in the Genera loader and
`src/genera-patches.lisp`, so Allegro, LispWorks and MCL see the original code.
The exceptions are the attribute lines (see below) and fixes for all Lisps:
MiDeLoRa's (its README, "Bug Fixes (2026)"), the duplicate `with-slots` names
(below), and one more in the prover that DLMAPS showed. Close Roles adds
assertions to the map's ABox; after a query had prepared the ABox for
retrieval, the next query then ran on an unprepared ABox and stopped with "ABox
... is not prepared!", because `reset-sat-status` (`prover/abox9.lisp`) didn't
clear `ready-for-retrieval`. It does now. (Close Roles before the first query,
as the README says, never met the bug.)

## What Works

- All 148 files compile and load. Loading the compiled system takes about ten
  minutes.
- `(dlmaps-demo)` opens the Map Viewer and the Result Inspector. "Load SQD Map"
  loads `va4.sqd` (about 50 minutes, see Speed), and the map viewer draws it.
- The queries `q1` to `q19` of `map-viewer/q-queries.lisp` give their answers
  in the Result Inspector: thumbnails, the answer's objects highlighted in the
  Map Viewer, and the query in words. Most took from seconds to six minutes;
  the ones that ask MiDeLoRa about the whole map take longer, and two need more
  memory than the MiSTer core has (see Memory):

  | Query | Asks for | Answers |
  |-------|----------|---------|
  | q1 | residential areas | 76 |
  | q2 | parks | 2 |
  | q3 | residential areas next to a green area | 42 |
  | q4 | parks with a pond or lake | 1 |
  | q5 | ... next to a green area with a pond or lake | 42 |
  | q6 | ... and next to a commercial area | 12 |
  | q7 | a stream from a residential area into a pond in a park | 2 |
  | q8 | residential areas at the motorway | 4 |
  | q9 | parks at the motorway with a water area | 1 |
  | q10 | parks with deciduous trees | 1 |
  | q11 | forests | 0 (va4 has none: OS key 4214, Laubwald, is only in `oejendorf.sqd`) |
  | q12 | residential areas with a public building, next to a meadow with a pond, all of whose neighbours are meadows or car parks | not finished (see Memory) |
  | q13 | residential areas with a pond or lake and a U-Bahn station within 100 m | 1 (but see below) |
  | q14 | residential areas with at least 8 objects inside and more than 50,000 m&sup2; | 5 (but see below) |
  | q15 | ... and less than 50,000 m&sup2; | the same 5 |
  | q16 | q7 again, with the geometric predicates `:touches`, `:crosses` and `:contains` instead of RCC relations | 2 |
  | q17 | residential areas not next to industry or commerce, with buildings, a pond, a church within 200 m and a U-Bahn station within 100 m | not run (see Memory) |
  | q18 | q1 again | 76 |
  | q19 | residential areas with a U-Bahn station within 100 m | 72 when stopped after ten minutes (but see below) |

  q13, q14, q15, q17 and q19 use both `?x` and `?*x`. In DLMAPS, `?*x` is an
  ABox variable and `?x` a map variable (`query/syntax25.lisp`), and the two
  are paired only on a hybrid map, where the map and the ABox are two layers.
  The map kind that the demo uses, `midelora-explicit-relations-map` (the
  default of `*kind-of-map*` in `map-viewer/map-viewer3.lisp`), is a spatial
  ABox instead: the map is MiDeLoRa's ABox, with no second layer. The hybrid
  kinds with MiDeLoRa are commented out in
  `spatial-substrate/spatial-substrate2.lisp`, and the hybrid kinds that remain
  use Racer, which needs a RacerPro server. So on this map a condition on `?x`
  doesn't restrict `?*x`, and these five queries don't give the answers they
  were written for:

  - q14 and q15: their description logic part,
    `(?*x (and wohngebiet (at-least 8 ntppi top)))`, has these 5 answers alone
    too, so neither area test removed anything. Over all 76 residential areas,
    `(?x (:satisfies (and (geometry::is-geom-polygon-p object)
    (> (geometry:calculate-area object) 50000))))` keeps all 76, the same test
    with `<` keeps all 76, and `(?x (:satisfies nil))` keeps none.
  - q19 didn't say that `?u-bahn-station` is a U-Bahn station, as q13 and q17
    do, and was stopped at 616 answers after two hours. It now has
    `(?*u-bahn-station u-bahn-station)`; but `va4.sqd` has only 2 U-Bahn
    stations, and q19 still had 72 answers after ten minutes.

  The queries put concepts and object types on `?*x`. On `?x` they fail:
  `(and (?*x u-bahn-station) (?x u-bahn-station))` stops with "No applicable
  method for GRAPH:MARKED-P", and so does the same query with `:u-bahn-station`
  on `?x`. (Also, the German text of q15 says 5000, the query 50000; and
  `calculate-area` returns a signed area, negative for a polygon whose points
  run clockwise.)

  The README's LispWorks screenshots agree where they show a count: q7 has
  two answers there too (`pics/dlmaps-1.png`, `pics/dlmaps-2.png`), and q3 and
  q5 fill a first page of 36 thumbnails and part of a second
  (`pics/dlmaps-5.png`, `pics/dlmaps-6.png`). q1 gave no answers at first: see
  "A slot named twice in `with-slots`".
- "Show Ontology" draws the geographic TBox in the DAG browser.

## Loading

`src/dlmaps-genera-sysdcl.lisp` takes the place of `dlmaps-sysdcl.lisp`. It
reads the `define-system` forms from `dlmaps-sysdcl.lisp` and
`query/queries-sysdcl.lisp` and the file list from `lracer/lracer-sysdcl.lisp`,
and compiles and loads the same 148 files in the same order, with
`src/genera-patches.lisp` first. It is MiDeLoRa's Genera loader with these
additions:

- More logical hosts: `DLMAPS`, `BASE`, `NRQL-DEV`, `NRQL`, `LRACER`, `DL-TEST`,
  `MAPS` and `DISS`, each translated to its directory below DLMAPS's (the
  loader's own: `>lispm>dlmaps>` after `genera-upload.sh`,
  `SYS:CONTRIBUTED;DLMAPS;` after restoring the distribution).
  `MAPS` is flat (any directory of it is the one `maps>` directory), and
  `DLMAPS:CODE;` is the top directory, as in `dlmaps-sysdcl.lisp`.
- `prover/midelora-lubm.lisp` set the translations of `DISS` to a directory of
  the original author's machine; on Genera the loader defines the host.
- The features of `(dlmaps)`: `:dlmaps :nrql-dev :midelora :lracer
  :owl-datatype-support :clim`. `:multiprocess-queries` is left out, so nRQL
  answers queries in the calling process.

`src/genera-upload.sh` copies the sources and the maps `small.sqd` and
`va4.sqd` over FTP; see the README.

## ANSI Common Lisp in Genera

### The attribute line

Genera reads a file in the syntax its attribute line (`-*- ... -*-`) names. A
line without `Syntax:`, or with `Syntax: Common-Lisp`, means Genera's older
Common Lisp (CLtL1), where `CL-USER` is a different package and `lambda`,
`defpackage` and much else differ. Most DLMAPS files already say `Syntax:
ANSI-Common-Lisp`; six didn't, and now do: `demo.lisp`,
`graph-visualizer/graph-visualizer3.lisp`, `query/nrql-version.lisp`,
`tools/grapher.lisp`, `prover/dl-benchmark-suite/dl-tests.lisp` and
`prover/dl-benchmark-suite/dlmaps-tests.lisp`. Other Lisps ignore the line.

### No `lambda` macro

Genera 8.3's ANSI Common Lisp has no `lambda` macro: `(lambda (x) ...)` outside
`function` is a call of the undefined function `FUTURE-COMMON-LISP:LAMBDA`.
`genera-patches.lisp` defines the macro the standard specifies.

### Constants

- The compiler loops forever on a `defconstant` whose value is a circular list
  (`+node-colors+` in the graph visualizer): it tries to make the value part of
  the compiled code. Such a constant is a `defparameter` on Genera.
- A constant whose value is a fresh object at compile time and at load time
  (a colour, a text style, a `gensym`) is "redefined" when the binary is
  loaded, and Genera asks about it, as in VISCO. These `defconstant`s are
  `defparameter`s on Genera, in `map-viewer3`, `map-colors`,
  `result-inspector2`, `browser3`, `graph-visualizer3`, `substrate7` and
  `reasoning`.

### `stream` is not a class

`(find-class 'stream)` is `NIL` on Genera: streams are flavors there, and
`stream` is a type but not a class. A method specialized on `stream`
(`draw-graph` in the graph visualizer) is specialized on `t` on Genera.

### Functions defined inside a `let`

Genera's `compile-file` doesn't compile a top-level `let` (or `flet`, or
`(funcall #'(lambda ...))`) that binds variables: it evaluates the form at load
time, with the interpreter. A `defun` inside such a form defines an interpreted
function. A test file showed it:

| Top-level form | Function compiled? |
|---|---|
| `(let ((x 1)) (defun f () x))` | no |
| `(progn (let ((z 3)) (defun f () z)))` | no |
| `(funcall #'(lambda () (let ((y 2)) (defun f () y))))` | no |
| `(let () (defun f () 5))` | yes |
| `(symbol-macrolet ((w nil)) (defun f () w))` | yes |
| `(defparameter *f* #'(lambda () 7))` | yes |

DLMAPS has three such definitions, and they are where the time goes when a
map is loaded: the RCC relation of two map objects,
`geometry::calculate-rcc-relation` (`geometry/relations.lisp`), and two rules
of the SQD parser (`sqd/def1.lisp`). Interpreted, loading `va4.sqd` was still
computing relations after 35 minutes, when it was stopped. On Genera:

- `calculate-rcc-relation` is in a `let` without bindings. The original binds
  `*use-memoization*` around the definition, which has no effect on the
  function.
- The parser rules bind `?st` and `?os2` with `symbol-macrolet` to `nil`
  instead of `let`. The outer variable is never assigned (a rule binds its own
  `?st` when the record has `ST=`), so it is always `nil` there too.

### Hex numbers

Genera reads a token that starts with a letter as a symbol even when
`*read-base*` is 16: `C8B0` is a symbol, `8B0` a number, unless
`si:*read-extended-ibase-unsigned-number*` is `t` (its default is `:single`).
The SQD map reader (`sqd/hex.lisp`) reads the coordinates in hex, so it binds
that variable.

### Stack frames, again

nRQL's query provers (`prover/abox-queries3.lisp`) are generated by
MiDeLoRa's `define-prover`, and one of them still didn't fit an Ivory frame of
96 words: the init code of CONCEPT-INSTANCES needed 113. Splitting off the
`:negative` branches as closures (as for MiDeLoRa's biggest provers) wasn't
enough here, because the variables sit in the `:positive` path of the rules.
`prover/abstractions.lisp` therefore can make each rule's code a closure of its
own (`*genera-init-closure-provers*`), which gets a frame of its own; it does
so for CONCEPT-INSTANCES and INDIVIDUAL-INSTANCE-P.

### A slot named twice in `with-slots`

The first query, `q1` ("all residential areas"), ran and returned no answers,
although MiDeLoRa found the 76 instances of WOHNGEBIET. nRQL's generated code
went through all 76 and called the success continuation for each, which never
recorded a binding. That continuation (`query-fn` of `nil` in
`query/compiler44.lisp`) starts with a `with-slots` that names `counter` twice.
Allegro and LispWorks accept that. Genera's compiler warns ("The name COUNTER
was used twice in the same SYMBOL-MACROLET form"), and the compiled code is
wrong: a small compiled `lambda` that names `counter` twice and then sets
`bindings-found-p` left that slot unset; the same `lambda` without the
duplicate set it.
The duplicate is gone now, on all Lisps, and so is a duplicate `substrate` in
`construct-result-tuple` (`query/tuple-construction12.lisp`) and in
`query/data-substrate7.lisp` (which DLMAPS doesn't load).

## CLIM

### The map viewer

The map viewer (`map-viewer/map-viewer3.lisp`) got VISCO's Genera changes:

- Its layout uses fractions only. A pane with a fixed height given a fraction
  forces the whole column to at least that height divided by the fraction, so
  the map kind selector keeps its own height. Genera's mouse documentation line
  takes the place of the pointer documentation pane.
- The dividers in the menu bar need distinct names that print as blanks.
- The map display and the overview are CLIM stream panes, without
  `:textcursor`.
- Genera's CLIM has no option menus: the map kinds are words to click
  (`completion` with `+textual-dialog-view+`), and the frame inherits the
  commands of `accept-values-pane` that make them clickable.
- `draw-pixmap*` draws nothing on Genera's CLIM port, so the overview pixmap is
  copied to the pane, and put back after a repaint (`genera-patches.lisp`).
- Genera's fonts have some sizes only; missing text styles get the font of the
  nearest size.
- On a black-and-white screen, coloured and grey text is drawn solid instead of
  as a stipple, so the key list is readable.
- The viewer and the result inspector run in processes of their own, with big
  stacks, so that the Listener stays usable.
- The inspector answers each query in another process (`tools::run`). nRQL's
  parser prints every query it parses. A Genera process without a window
  types into a background window and waits ("Output Hold") until someone
  selects that window with `Function 0 S`: a query stopped after its first
  result until then. So on Genera the query process discards its standard
  output. Errors still go to the debugger.
- Wait for one query to finish before starting the next. The inspector starts
  each query in a process of its own and doesn't stop a second one while the
  first runs, but MiDeLoRa's tableau keeps its state in globals (the current
  ABox and its choice point counter). Two queries proving at the same time
  failed with "NRQL RUNTIME ERROR: Register as expanded - no choice points
  for ..."; the same query alone gave its answer. The query processes are
  named `Process`: while one is in the process list, a query runs.

### The taxonomy browser

"Show Ontology" in the Query Processor draws the TBox taxonomy in the DAG
browser (`query/dag3.lisp`), which was LispWorks-only. On Genera it runs in a
process of its own like the other frames, and its options are words to click.
`tools/dag3.lisp` and `query/dag3.lisp` are copies of one file, and DLMAPS
loads both; only `query/dag3.lisp`, which loads last, defines the browser on
Genera. With both defining it, the frame defined again from the second file
kept its `generate-panes` method in the method list but never ran it: the frame
got no panes, and `enable-frame` failed in `move-sheet` on `nil`. Loading the
same file again fixed it; loading from the other file broke it.

### Files

Genera's CLIM has no file dialog. `file-selector` (`tools/gui-tools.lisp`)
offers a menu of the files of the wanted type in the directory, or asks for a
name when saving. It returns a namestring, as on Allegro and LispWorks: the map
loaders `intern` it to name the map.

## Speed

Loading `va4.sqd` (2,694 objects) takes about 48 minutes on the MiSTer core: a
minute and a half to read the file, the rest to compute the RCC relations
between the map's objects (`finalize` in
`spatial-substrate/spatial-substrate2.lisp`).
`one-part-is-inside-p*` bisects segments at their midpoints in exact rational
arithmetic, which is slow on an Ivory. After that, the queries take from
seconds to a few minutes each (see What Works); the first query of a kind takes
longer, while MiDeLoRa fills its caches.

## Memory

Compiling all of DLMAPS takes several boots: Genera's dynamic garbage collector
is off by default, and compiling MiDeLoRa's provers leaves millions of words
behind. The loader goes on where it stopped, because binaries persist. With
everything compiled, loading DLMAPS and its maps fits in one boot. Use `Start GC
:Ephemeral Yes :Dynamic No` after boot.

The ephemeral collector does most of the work. On a fresh boot, loading the
compiled system leaves 26.5 million words free; loading `va4.sqd` conses about
120 million words, of which all but 3 million are reclaimed, leaving 23.5
million for the queries. During the load Genera warns that the time for a
copying `Start GC :Immediately` is running out; that can be ignored. A long
session that also compiled several files ran out of address space during a
query ("Out of paging space": Lisp stops at the FEP), so compile in one boot
and query in the next.

The dynamic collector stays off, so whatever a query leaves in dynamic space
stays there until the next boot, also when the query is stopped. Most queries
take little. The ones that ask MiDeLoRa's tableau about the whole map take
millions of words:

- The first query after Close Roles checks the ABox again, now with an
  `at-most` restriction on every object: q18, which is q1, took 18 minutes
  and about 8 million words after Close Roles; q1 had taken seconds before.
- q14 took 25 minutes and 12 million words on a fresh map; q15 then took a
  minute, with MiDeLoRa's caches full.
- q12 took more than 7.5 million words in 15 minutes and wasn't finished when
  it was stopped. On a closed map, q14 took 7.4 million words in 4 minutes.

So q12 and q17, which need Close Roles, don't fit in the 23.5 million words
that a boot leaves after `va4.sqd`. A bigger paging file on the FEP would give
Genera more address space.

## Lessons

- An attribute line without `Syntax:` silently selects Genera's CLtL1 Common
  Lisp. A port to Genera should check every file's first line first.
- Genera's reader, compiler and CLOS each have corners where ANSI code from
  other Lisps fails: no `lambda` macro, letter-first hex tokens, no `stream`
  class, circular constants.

## Not Done Yet

- q12 and q17 on the MiSTer core: they need more memory than one boot leaves
  after `va4.sqd` (see Memory).
- A hybrid map with MiDeLoRa, which q13, q14, q15, q17 and q19 need (see What
  Works).
