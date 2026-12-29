# fortstor

A store for Fortran programs: values found by their hash, sorted maps of them, and names that change together or not at all. It works embedded in a program, without a server.
[FortOS](https://github.com/lazy-fortran/fortos) keeps the files of its Linux programs in it, [fx](https://github.com/lazy-fortran/fx) and [dat](https://github.com/lazy-fortran/dat) will keep their data there.

[Storage](https://github.com/lazy-fortran/.github/blob/main/STORAGE.md) says what belongs here and what to its users, and compares related projects. Until December 2026 the library was called fortstore, and its format still carries this name.

State: the library works on a bare disk, always encrypted. Its bytes are defined in [FORMAT.md](FORMAT.md) and read by an independent program in Python.

| Module in `src` | |
|---|---|
| `store.f90` | names, changes, start records: `make_store`, `open_store`, `set_name`, `commit`, `sum_up` |
| `cleaning.f90` | gives back the place of what nothing leads to any more |
| `maps.f90`, `values.f90` | sorted maps and values, each found by its hash |
| `packs.f90`, `regions.f90` | where they stand on the disk, and the blocks read last |
| `key_pages.f90`, `argon2.f90` | the key under a password and a recovery key |
| `envelopes.f90`, `gcm.f90` | encryption |

It is written in [F1](https://github.com/lazy-fortran/ffc/blob/main/docs/f1.md) and has one store per program. The program supplies the module `store_disk` with the disk and random numbers,
[`test/disk_in_memory.f90`](test/disk_in_memory.f90) is an example. `processor_x86_64.a2` makes use of the instructions of the processor for encryption, `processor_none` does without.

```sh
make -j -O test     # needs gfortran, git, python3 with cryptography. Downloads FortOS at a fixed commit for F1
```

`make rescue` builds `build/rescue` for Linux. It copies the files of a stick or an image of one to a new folder, with the password or the recovery key and without
changing the disk. It also does so when start records and index files are lost.

```sh
build/rescue /dev/sdX              # the states of the files that are there
build/rescue /dev/sdX FOLDER       # copies the present one, or the one named behind FOLDER
```

The tests cut the power at random moments, also with a disk that writes in another order, and compare with the state that has to be there.
`make -j8 test-seeds SEEDS=1000` repeats this with other random numbers and names those that fail.

| Next | |
|---|---|
| 1 | reading and writing of folders and their history, today in the Linux layer of FortOS |
| 2 | a store in an ordinary folder on Linux, more than one store in a program, more than 1,000 names |
| 3 | compression, cutting of large files in machine language, since it limits saving to about 120 MB/s |
| 4 | several places |
