# Developing Stoat

## Build
Requires GHC 9.10 and cabal 3.16 (via ghcup), gcc, libgmp-dev.

    cabal build stoatc

Documentation (HTML from the Haddock comments; exported names only):

    cabal haddock --haddock-executables --haddock-output-dir=dist-newstyle/docs/public stoatc

Open `dist-newstyle/docs/public/stoatc/index.html` (the library modules; fixed path, independent of GHC and stoatc
versions).

Run without installing: `cabal run stoatc -- file.stoat`. To call `stoatc` from anywhere, either copy a
release build into a folder on your PATH:

    cabal install exe:stoatc --installdir="$HOME/.local/bin" --install-method=copy --overwrite-policy=always

or, while developing, link the latest build (breaks after `cabal clean` or a GHC upgrade):

    ln -s "$(cabal list-bin stoatc)" ~/.local/bin/stoatc

## Pipeline
`stoatc file.stoat` runs pure phases, each in its own module under `stoatc/src/Stoat/`:

    source text -> Lexer -> tokens -> Parser -> Stoat AST (Syntax) -> CodeGen -> C AST (CAST) -> CPrint -> C text

The phases form the `stoatc` library (`stoatc/src/`); `Stoat.Compile.compileSource` chains them. `app/Main.hs`
is the IO shell (read the file, write the C, call gcc). The test suite imports the same library.

- **Diagnostic**: source positions and errors as data; every phase returns `Either Diagnostic`, stopping at the
  first error (v0).
- **Commands**: the table of commands (`#name` C templates, `:name` Stoat primitives): each row gives the
  argument kinds the Parser checks and the C headers and code CodeGen emits. A new command is one new row.
- **CAST / CPrint**: our own model of the C we emit, printed with a `#line` directive before each statement,
  so gcc reports problems at `.stoat` lines.
- **app/Main.hs**: the only impure part: reads the file, runs the phases, writes `file.c` next to the source,
  calls `gcc -std=c23 -Wall -Wformat -o file file.c`, and exits with gcc's exit code.

## Tests
Workflow: write the test, see it fail, write the code, see it pass.

    cabal test stoatc-test                                  # unit specs: stoatc/test/Stoat/<Module>Spec.hs
    STOATC="$(cabal list-bin stoatc)" tests/golden/run.sh   # end to end: stoatc, gcc, run the program

Golden cases are in `tests/golden/cases/`: `name.stoat` plus either `name.out` (expected program output)
or `name.err` (expected stoatc stderr, exit code 1). Without STOATC, run.sh uses `stoatc` from PATH.
A new spec module goes in `test/Main.hs` and in `other-modules` of `stoatc.cabal` (no hspec-discover).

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
`Stoat.CAST as C` in CodeGen); container libraries are always qualified (`Map.lookup`); elsewhere, explicit
import lists.
