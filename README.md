# hcc
Tiny lisp compiler for [hvm](https://github.com/alphaKAI/hvm)  

## Frontends

- `.lsp`: existing S-expression frontend
- `.kml`: OCaml-subset frontend (currently `let`, `let rec` for toplevel functions,
  `let ... in ...`, `fun`, `if`, function application, arithmetic/comparison operators,
  tuple literals `(a, b, ...)`, quoted symbols `'sym`, and explicit `()` zero-arg call syntax)

## LICENSE
Copyright (c) 2019-2020 Akihiro Shoji  
hcc is licensed under the MIT License.  
Please see `LICENSE` for details.  
