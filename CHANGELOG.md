# Changelog for `primordial`

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.0.0/),
and this project adheres to the
[Haskell Package Versioning Policy](https://pvp.haskell.org/).

## Unreleased

- Front end: layout-sensitive parser for the core syntax, fixity resolution,
  a round-tripping pretty-printer, and `primordial parse FILE [--ast]`.
- Swap `:` and `::`: `:` is now "has type" and `::` is list cons.
- Infix constructor declarations: `data L a = Nil | a :+ L a`.
- Multiple fixity declarations for an operator in one scope are an error.
- Fix parsing of type annotations in case guards: `y | p : Bool -> z`.
- Fix parsing time being quadratic in line length.
- Scope checking (`Primordial.Syntax.Scope`) and dependency analysis
  (`Primordial.Syntax.Deps`), and `primordial check FILE`.

## 0.1.0.0 - YYYY-MM-DD
- Type checker (`Primordial.Typecheck`): Hindley-Milner inference with
  let-polymorphism, algebraic data types, type synonyms, signatures (rigid
  type variables, polymorphic recursion) and annotations. `primordial check`
  now runs it; `--types` prints the inferred types.
- The built-in names now live in `Primordial.Syntax.Builtins`, with their types.
- Exhaustiveness checking (`Primordial.Typecheck.Exhaustive`) for `case`,
  multi-clause functions, lambda patterns and guards; `primordial check` runs it
  on programs that type check.
