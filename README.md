# MDT -> HTML Compiler - IIT Delhi COL226

A **Standard ML** program that compiles a custom Markdown-table dialect (`.mdt`) into clean HTML. Coursework from **COL226 (Programming Languages)** at IIT Delhi.

## What it does

- Parses an MDT document (markdown-flavored tables + text)
- Emits corresponding HTML (`<table>`, rows, cells, basic structure)
- Ships with a suite of input/output pairs under the testcase files

## Run (SML/NJ or MLton)

```bash
# Example with SML/NJ
sml mdt2html.sml
# then convert a fixture, e.g. testcase_1.mdt -> HTML
```

Exact REPL entrypoints depend on how functions are bound at the bottom of `mdt2html.sml` - open the file and call the top-level convert function on a `.mdt` path.

## Why it's interesting

Functional compilers are a different sport: immutable ASTs, pattern matching, and total functions instead of ad-hoc string soup. This assignment is a compact demo of **lexing/parsing -> tree transform -> pretty-printed HTML** entirely in SML.

## Course

**COL226 - Programming Languages**, IIT Delhi

## License

Coursework / educational use.
