### Building

```
# Debug:
$ gprbuild -j0 -largs -lz3

# Release (for benchmarking):
$ gprbuild -XBuild=Release -j0 -largs -lz3
```

### Testing

Create a directory called `test` and place inputs and outputs there.
Corresponding inputs and outputs should be named `YYYY-DD-input.txt`
and `YYYY-DD-output.txt` respectively.  Output files should contain
the part 1 and 2 answers on separate lines.

The following command will automatically build all solutions and run
tests against the data under `test`.  Solutions that are missing
either an input or output file will be skipped.

```
$ ../AdventOfCode2023/test-all.py
```
