# fortstore

A store for Fortran programs: values found by their hash, sorted maps of them, and names that change together or not at all. It works embedded in a program, without a server.
[fx](https://github.com/lazy-fortran/fx) and [dat](https://github.com/lazy-fortran/dat) will keep their data in it, and [FortOS](https://github.com/lazy-fortran/fortos) uses it instead of a file system.

State: the [format](FORMAT.md) is written and checked by a reader and writer in Python. The library in Fortran does not exist yet.

```sh
python3 test/format.py check              # needs the package cryptography
python3 test/format.py show test/example
```

| Next | |
|---|---|
| 1 | library: envelope in suite 1, packs, index, maps, changes. Used by fx for many small results |
| 2 | encryption, with fortcrypt |
| 3 | removal of values, pieces |
| 4 | several places |
