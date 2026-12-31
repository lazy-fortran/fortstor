# fortstor

A store for Fortran programs: values found by their hash, sorted maps of them, and names that change together or not at all. It works embedded in a program, without a server.
FortOS keeps the files of its Linux programs in it, [fortsched](https://github.com/lazy-fortran/fortsched) and [dat](https://github.com/lazy-fortran/dat) will keep their data there.

[DESIGN.md](DESIGN.md) says how it is built, in which order, and what is undecided. [Storage](https://github.com/lazy-fortran/.github/blob/main/STORAGE.md) says what belongs here and what to its users, and compares related projects. Until December 2026 library and format were called fortstore. The tag `fortstore-1` reads stores of that time.

State: the library works on a bare disk and in one file on Linux. A store is encrypted unless it is made with `without_key`. Its bytes are defined in [FORMAT.md](FORMAT.md) and read by an independent program in Python.

| Module in `src` | |
|---|---|
| `store.f90`, `names.f90` | names, changes, start records: `make_store`, `open_store`, `set_name`, `commit`, `sum_up` |
| `recovery.f90` | opens a store whose start records, index files or log are damaged |
| `folders.f90`, `states.f90` | folders of files as maps, entries found and changed by their path, the history of each hour and day |
| `cleaning.f90`, `marks.f90` | gives back the place of what nothing leads to any more |
| `maps.f90`, `values.f90` | sorted maps and values, each found by its hash |
| `layers.f90` | large maps with many changes at random keys |
| `sorted_runs.f90`, `merges.f90`, `index_files.f90` | the index on the disk, from a hash to its place |
| `packs.f90`, `regions.f90` | where packs stand on the disk |
| `frames.f90` | records that are compressed together. The program supplies the module `compression`: `src/system` has Zstandard, `fortos` none |
| `system/s3.f90` | objects in a bucket of an S3 server: read, write, remove, list |
| `blocks.f90`, `writing.f90` | reading and writing of envelopes, and the blocks read last |
| `key_pages.f90`, `argon2.f90` | the key under a password and a recovery key |
| `envelopes.f90`, `gcm.f90` | encryption |

Programs for Linux, macOS and Windows take it as a package of fpm and call `open_disk(path, size, is_done)` of [`store_disk`](src/system/store_file.f90) first.
[`app/stress.f90`](app/stress.f90) shows this and measures it: `fpm run --profile release -- FILE GIB write 1000000`.

The address of a bucket may name several gateways to it, and the next one is used if one does not answer. A program with several threads reads by [`cold_reads`](src/system/cold_reads.f90), so that nobody waits for the bucket with the lock of the store. Requests of which nobody waits for the answer spare the servers: at most 32 are on their way, half as many when an answer takes more than a second, and [slowly more](src/system/request_pace.f90) afterwards.

The core is written in [F1](https://github.com/lazy-fortran/ffc/blob/main/docs/f1.md) and has one store per program. FortOS supplies the module `store_disk` with the disk, random numbers and what happens to memory that the store needs no longer,
[`test/disk_in_memory.f90`](test/disk_in_memory.f90) is an example. `processor_x86_64.a2` makes use of the instructions of the processor for encryption, `processor_none` does without.

```sh
make -j -O test     # needs gfortran, fpm, git, python3 with cryptography. Downloads ffc at a fixed commit for F1
```

`make rescue` builds `build/rescue` for Linux. It copies the files of a stick or an image of one to a new folder, with the password or the recovery key and without
changing the disk. It also does so when start records and index files are lost.

```sh
build/rescue /dev/sdX              # the states of the files that are there
build/rescue /dev/sdX FOLDER       # copies the present one, or the one named behind FOLDER
```

The tests cut the power at random moments, also with a disk that writes in another order, and compare with the state that has to be there.
`make -j8 test-seeds SEEDS=1000` repeats this with other random numbers and names those that fail.
