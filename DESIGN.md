# Design of fortstor

fortstor keeps data: encrypted, with their history, on one disk or many. It is a library in Fortran, the same on Linux and in [FortOS](https://github.com/lazy-fortran/fortos).
This document says how it is built and what is undecided. [FORMAT.md](FORMAT.md) defines the bytes. [Storage](https://github.com/lazy-fortran/.github/blob/main/STORAGE.md) says how it fits to the other projects,
compares related systems and lists the dangers.

Its users: [fo](https://github.com/lazy-fortran/fo) builds and tests programs, [fortcache](https://github.com/lazy-fortran/fortcache) keeps results of compilers, [dat](https://github.com/lazy-fortran/dat) records
research results. `rescue` is our tool that copies files out of a damaged store.

State, December 2026: one vault on one bare disk works. What is marked *planned* does not exist.

## Idea

**Contents never change. Names point to them. Each vault keeps the order of its own changes.**

```text
put(bytes) -> hash      get(hash) -> bytes      read(name) -> hash      commit(names: old -> new), all or none
```

Snapshots, caches, copies and comparison follow from this. A feature that needs a fifth operation is redesigned.

## Words

| Word | Meaning | Example |
|---|---|---|
| **device** | where data lie | disk, folder, S3 bucket |
| **store** | everything together, on one or more devices | a stick |
| **vault** | separate area with its own key, rules and history. FORMAT.md calls it a domain | `private`, `work`, `build-cache` |
| **snapshot** | an earlier state of a vault under a name | `day-28` |
| content | bytes, found by their hash. FORMAT.md calls it a value | |
| name | points to a content and can change | `files` |
| map | sorted list of keys with contents. A folder is a map | |
| pack | sealed file with many contents, at most 64 MiB, never changed | |
| backend | the code for one kind of device | |

## Layers

```text
files, S3, NFS, git, SQL, search         each optional, keeps no data of its own
-----------------------------------------------------------------------------------
folders and snapshots                    names, rights, times, kept states
vault                                    names, log, key, rules
contents and maps                        pieces, hashes, index
packs                                    sealed with AES-256-GCM
-----------------------------------------------------------------------------------
devices                                  bare disk | folder | S3
```

A layer uses only those below it. A backend adds, reads, lists and removes packs, appends to a log, replaces a start record and
offers a lock, so that one writer at a time changes names. It knows neither keys nor names. S3 has a write on condition instead of the lock.

| Layer | State |
|---|---|
| packs, contents, maps, names, log, cleaning | work |
| folders, snapshots | work, but stand in the Linux layer of FortOS. They move here first |
| bare disk | works in FortOS. On Linux only the tool `rescue` reads it |
| folder, more than one device or vault, S3 | planned |

## Folders and snapshots

Three programs need folders: the Linux layer, the prompt of FortOS and dat. Today the Linux layer and `rescue` each read them by themselves.

| Moves to fortstor | Stays in the Linux layer |
|---|---|
| reading and writing the entries of a folder: kind, rights, time, size, content | inodes, open files, pages in memory |
| finding a path from the main folder | when to save, and how much at a time |
| keeping the last state of each hour and day, going back, dropping the older half on a full disk | the moment a program waits for `fsync` |

The bytes on the disk stay the same, so existing sticks go on working.

## Rules of a vault

One short list for each vault. What is not stated has the default.

| Rule | Default |
|---|---|
| copies | 1, or 2 on different disks as soon as there are two |
| snapshots | each hour for a day, each day for a month |
| deletion | current data by a person only. On a full disk the older half of the snapshots goes. In a cache everything may go, cheapest first |
| confirmed | when the data are on the disk. A cache does not wait |

Only the copies that can fail apart count. Two folders on one disk are one, and all disks of a storage network (SAN) are one.

## Undecided

Each point has a proposal. It is settled before the step that needs it, and changes of the format come before version 1 is final.

| Question | Why it is open | Proposal | Needed for |
|---|---|---|---|
| positions with several devices | the index holds the position of a pack on its one disk | everything above the devices names packs by hash. Each device keeps its own list from hash to position | second device |
| several vaults on a bare disk | there is one key and one log. Whoever has opened only one vault cannot see what the others need, and must not overwrite it | each region of 64 MiB belongs to one vault. The list of owners is sealed with the key of the store, not of a vault. A vault frees only its own regions | second vault |
| order of names with two disks | if first one disk runs alone and then the other, both have valid new changes | the log lies on both. If one is missing, the store only reads until a person decides to go on without it. If both went on alone, the one that returns becomes a snapshot, and nothing is joined silently | second device |
| password on Linux | several programs need the key, and nobody wants to type it for each | the store has one password and holds the keys of its vaults. A vault can have a password of its own as well. The key waits in the key ring of the login session. A cache has a key file | folder |
| cleaning while others write | a pack may go that a new change relies on | on one machine the writer checks its packs while it holds the lock and stores missing ones again, as FORMAT.md says | folder |
| cleaning with several machines | one removes while another, cut off, refers to the same content | a shared cache has no common log: each machine has a store of its own, cleans only that, and asks the others for what it lacks. For other data a last copy goes only with a connection to all that may write | shared cache |
| cutting of large files | the places are the same for everybody, so the sizes of packs, which are not secret, can reveal a known large file | a secret of the vault in the cutting | copy at a foreign provider |
| many small changes | each writes new nodes up to the root | measure databases and virtual machines before promising anything | block storage |

**Not possible by design**: one change across two vaults, and sharing equal contents between vaults, since that would reveal who has what. Moving a file between vaults stores it again.

## Order

| Step | Result | Done when |
|---|---|---|
| 1 | folders and snapshots in fortstor | the tests of FortOS pass unchanged, and an existing stick opens |
| 2 | FortOS asks for the password at the start and reaches files without Linux | files are listed, read and written at its prompt |
| 3 | store in a folder on Linux, as the cache of fortcache and fo | a build is not slower than with the store of [fx](https://github.com/lazy-fortran/fx), which is then deleted |
| 4 | cache shared by several machines | a result of one is used on another, and each works alone |
| 5 | dat keeps its runs here, encrypted copy off site as a second store that only receives | a restore from the copy gives the same hashes |
| 6 | several devices, then S3, NFS, search | somebody needs them |

A cache comes first on Linux because a loss there costs only computing time.

Limits of the program, not of the format, that step 3 removes: one store in a program and 1,000 names. Later follow compression, and cutting of large files in machine language, since it limits saving to about 120 MB/s.
