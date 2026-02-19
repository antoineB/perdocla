# Perdoc - OCaml Version

This is an OCaml conversion of the original Go perdoc project.

## Build Instructions

```bash
# Install dependencies
opam install . --deps-only

# Build
dune build

# Run
./_build/default/perdoc --help
```

## Features

- Document management with SQLite database
- File encryption/decryption
- Text extraction from documents
- Inverted index for search
- Command-line interface
- Modern concurrent programming with Eio

## Differences from Go Version

This OCaml version is a simplified conversion that maintains the same architecture but uses OCaml libraries:

- `eio` for modern concurrent I/O (replacing Lwt)
- `sqlite3` for database access
- `cmdliner` for CLI parsing
- `mirage-crypto` for encryption
- `yojson` for JSON handling

## Missing Features

Some features are simplified or not yet implemented:

- Advanced text extraction (OCR)
- Snowball stemming algorithms
- Some CLI options
- Error handling improvements

## License

Same as the original Go project.
