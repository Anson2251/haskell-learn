# haskell-learn

Small exercises and experiments written while learning Haskell.

## Files

- `double.hs` — Basic introductory functions (`doubleUs`, `isOdd`).
- `chall1.hs` — Arithmetic expression AST with safe evaluation (`Either` error handling), constant folding / simplification, symbolic differentiation, and a built-in test harness.
- `boolean-expression-parser.hs` — Tokenizer, recursive-descent parser, and evaluator for boolean expressions (`NOT`, `AND`/`NAND`, `XOR`/`XNOR`, `OR`/`NOR`, parentheses, and variable bindings).

## Running

```sh
# Run the arithmetic expression exercise and its tests
runghc chall1.hs

# Load the boolean expression parser in GHCi
ghci boolean-expression-parser.hs
```
