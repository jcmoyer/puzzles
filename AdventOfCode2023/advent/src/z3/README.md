# Partial bindings to Z3

These bindings are focused on supporting a subset of Z3 most often used for
Advent of Code:

- Int, BV, and Bool sorts
- Solver, Optimize

**Not production ready** - use at your own risk.

# Building

When building a project, link the z3 library as follows:

```
gprbuild ... -largs -lz3 -Lz3/bin
```

On Windows, you can link against the prebuilt Z3 library from
https://github.com/Z3Prover/z3/releases or one installed with msys2.
These bindings have been tested with `mingw-w64-ucrt-x86_64-z3
4.16.0-1`.
