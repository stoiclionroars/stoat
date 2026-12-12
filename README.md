<p align="center">
  <img src="docs/assets/stoat-mascot.png" alt="Stoat mascot" width="256">
</p>

# Stoat

Stoat is a programming language that transpiles to C23.

**Status:** early prototype (v0). `stoatc` compiles programs made of `let` and `#print`
to C and builds them with gcc. Syntax and features will change.

## Try it

Build the compiler as described in [DEVELOPING.md](DEVELOPING.md), then write `hello.stoat`:

    #print "Hello, World!"

Compile and run it:

    stoatc hello.stoat      # writes hello.c and builds the program hello
    ./hello                 # prints: Hello, World!

What v0 accepts, one statement per line:
- `let name = value`: a constant; the value is a string (`"Leone"`) or an i64 integer (`36`, `1_000`, `-5`).
- `#print "format", name, ...`: printf with the format and zero or more names defined by an earlier let;
  each print ends its own line. gcc checks the format: `%s` for strings, `%ld` for integers.

(`#name` is a command written as a C template; `#print` is the only one in v0.)
The text goes to C's `printf` as written: C escapes work (`\n`, `\t`, `\"`),
and a literal `%` must be written `%%`. Errors are reported like gcc's,
for example `hello.stoat:1:8: error[E0002]: unterminated string literal`.

## License

The compiler, tools and standard library are licensed under the
[Apache License 2.0](LICENSE) with the Runtime Library Exception: programs you
compile with Stoat, as binaries or as generated C, do not need to carry our
copyright notice. See [LICENSE](LICENSE) and [NOTICE](NOTICE).

The mascot image was generated with AI (ChatGPT).
