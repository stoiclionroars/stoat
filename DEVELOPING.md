# Developing Stoat

## Build
Requires GHC 9.10 and cabal 3.16 (via ghcup), gcc, libgmp-dev.

    cabal build stoatc steer

Documentation (HTML from the Haddock comments; exported names only):

    cabal haddock --haddock-executables --haddock-output-dir=dist-newstyle/docs/public stoatc

Open `dist-newstyle/docs/public/stoatc/index.html` (the library modules; fixed path, independent of GHC and stoatc
versions).

Run without installing: `cabal run stoatc -- file.stoat`. To call `stoatc` from anywhere, either copy a
release build into a folder on your PATH:

    cabal install exe:stoatc --installdir="$HOME/.local/bin" --install-method=copy --overwrite-policy=always

or, while developing, link the latest build (breaks after `cabal clean` or a GHC upgrade):

    ln -s "$(cabal list-bin stoatc)" ~/.local/bin/stoatc
    ln -s "$(cabal list-bin steer)" ~/.local/bin/steer

`steer run file.stoat` compiles with stoatc and runs the program (stoatc = $STOATC if set, else from PATH).

## Pipeline
`stoatc file.stoat` runs pure phases, each in its own module under `stoatc/src/Stoat/`:

    source text -> Lexer -> tokens -> Parser -> Stoat AST (Syntax) -> Checker -> CodeGenerator -> C AST (CAST) -> CPrinter -> C text

The phases form the `stoatc` library (`stoatc/src/`); `Stoat.Compile.compileSource` chains them. `app/Main.hs`
is the IO shell (read the file, write the C, call gcc). The test suite imports the same library.

- **Diagnostic**: source positions and errors as data; every phase returns `Either Diagnostic`, stopping at the
  first error (v0).
- **Commands**: the table of commands (`#name` C templates, `:name` Stoat primitives): each row gives the
  argument kinds the Parser checks and the C headers and code CodeGenerator emits. A new command is one new row.
- **Checker**: every name is defined before use (E0010) and only once (E0011); returns () in v0.
- **CNames**: Stoat names -> C names (variables: `stoat_main_<name>`), so they never clash with C's own.
- **CAST / CPrinter**: our own model of the C we emit, printed with a `#line` directive before each statement,
  so gcc reports problems at `.stoat` lines. `#line` maps lines only: gcc's column and caret come from the C
  line, so they can point at the wrong place in the `.stoat` line.
- **app/Main.hs**: the only impure part: reads the file, runs the phases, writes `file.c` next to the source,
  calls `gcc -std=c23 -Wall -Wformat -Werror=format -o file file.c` (gcc checks printf formats, stoatc does
  not), and exits with gcc's exit code.

## Tests
Workflow: write the test, see it fail, write the code, see it pass.

    cabal test stoatc-test steer-test                      # unit specs: <tool>/test/<Module>Spec.hs
    STOATC="$(cabal list-bin stoatc)" STEER="$(cabal list-bin steer)" tests/golden/run.sh
                                                            # end to end: stoatc, gcc, the program; .out cases also via steer run

Golden cases are in `tests/golden/cases/`: `name.stoat` plus either `name.out` (expected program output)
or `name.err` (expected stoatc stderr, exit code 1), or `name.errgrep` (stoatc or gcc fails; each non-empty
line must appear in stderr as a fixed string; for gcc errors, whose wording changes between gcc versions).
Without STOATC/STEER, run.sh uses `stoatc`/`steer` from PATH. Run `cabal build stoatc steer` first: `cabal list-bin` only prints
the path, it does not build.
A new spec module goes in `test/Main.hs` and in `other-modules` of the tool's `.cabal` file (no hspec-discover).

## Statistics
At the end of each unit and before a commit:

    tools/stats.sh

Prints line counts (cloc: code, comment, blank per language) and unit-test coverage of the stoatc library
(HPC: expressions, alternatives, guards per module), and the path of the HTML coverage report. Needs `cloc`
(`sudo apt install cloc`). Read expressions and alternatives: the top-level figure counts derived instances
and record fields, so it stays low.

## Haskell extensions
Enabled for all modules in each `.cabal` file (`default-extensions`). Kept few; each one is explained here.
- **StrictData**: record fields are evaluated when the value is built, not later. Avoids memory piling up
  in unevaluated computations.
- **OverloadedRecordDot**: fields are read with a dot, `token.span.start.line`.
- **DuplicateRecordFields**: several records may use the same field name (`span` in `Token` and `Diagnostic`).
- **NoFieldSelectors**: fields do not become global functions, so a field name never clashes with another
  name (e.g. the standard function `span`).

## Naming
Full names; abbreviations only when widely known, always upper case (`AST`, `C`). No prefixes on fields or
constructors; a clash between modules is solved with a qualified import (`import qualified Stoat.CAST as C`).
Imports: a module that translates between two vocabularies qualifies both (`import qualified Stoat.Syntax as S`,
`Stoat.CAST as C` in CodeGenerator); container libraries are always qualified (`Map.lookup`); elsewhere, explicit
import lists.
