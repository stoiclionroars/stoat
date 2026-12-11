# Developing Stoat

## Build
Requires GHC 9.10 and cabal 3.16 (via ghcup), gcc, libgmp-dev.

    cabal build stoatc

Documentation (HTML from the Haddock comments; exported names only):

    cabal haddock --haddock-executables --haddock-output-dir=dist-newstyle/docs/public stoatc

Open `dist-newstyle/docs/public/stoatc/stoatc/index.html` (fixed path, independent of GHC and stoatc versions).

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
