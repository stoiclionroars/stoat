# Developing Stoat

## Build
Requires GHC 9.10 and cabal 3.16 (via ghcup), gcc, libgmp-dev.

    cabal build stoatc

Documentation (HTML from the Haddock comments; exported names only):

    cabal haddock --haddock-executables --haddock-output-dir=dist-newstyle/docs/public stoatc

Open `dist-newstyle/docs/public/stoatc/stoatc/index.html` (fixed path, independent of GHC and stoatc versions).

Run without installing: `cabal run stoatc -- file.stoat`. To call `stoatc` from anywhere, either copy a
release build into a folder on your PATH:

    cabal install exe:stoatc --installdir="$HOME/.local/bin" --install-method=copy --overwrite-policy=always

or, while developing, link the latest build (breaks after `cabal clean` or a GHC upgrade):

    ln -s "$(cabal list-bin stoatc)" ~/.local/bin/stoatc

## Pipeline
`stoatc file.stoat` runs pure phases, each in its own module under `stoatc/src/Stoat/`:

    source text -> Lexer -> tokens -> Parser -> Stoat AST (Syntax) -> CodeGen -> C AST (CAST) -> CPrint -> C text

- **Diagnostic**: source positions and errors as data; every phase returns `Either Diagnostic`, stopping at the
  first error (v0).
- **CAST / CPrint**: our own model of the C we emit, printed with a `#line` directive before each statement,
  so gcc reports problems at `.stoat` lines.
- **app/Main.hs**: the only impure part: reads the file, runs the phases, writes `file.c` next to the source,
  calls `gcc -std=c23 -Wall -Wformat -o file file.c`, and exits with gcc's exit code.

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
