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
devices                                  bare disk | file | S3
```

A layer uses only those below it. A backend adds, reads, lists and removes packs, appends to a log, replaces a start record and
offers a lock, so that one writer at a time changes names. It knows neither keys nor names. S3 has a write on condition instead of the lock.

| Layer | State |
|---|---|
| packs, contents, maps, names, log, cleaning | work |
| folders, snapshots | work: entries by their path, history of each hour and day |
| bare disk | works in FortOS |
| one file on Linux | works, also after random kills |
| room given back to the file system, more than one device or vault, S3 | planned |

**One file instead of a folder of packs.** A bare disk and a file differ only in the module `store_disk`, so the order of writing, recovery and all tests are the same for both.
The file grows with its contents, and Linux, macOS and Windows can give the room of a free region in its middle back. A folder would need a second way to write, to clean and to recover.

## Folders and snapshots

Three programs need folders: the Linux layer, the prompt of FortOS and dat.

| In fortstor | Stays in the Linux layer |
|---|---|
| reading and writing the entries of a folder: kind, rights, time, size, content | inodes, open files, pages in memory |
| finding a path from the main folder | when to save, and how much at a time |
| keeping the last state of each hour and day, going back, dropping the older half on a full disk | the moment a program waits for `fsync` |

## Rules of a vault

One short list for each vault. What is not stated has the default.

| Rule | Default |
|---|---|
| copies | 1, or 2 on different disks as soon as there are two |
| snapshots | each hour for a day, each day for a month |
| deletion | current data by a person only. On a full disk the older half of the snapshots goes. In a cache everything may go, cheapest first |
| confirmed | when the data are on the disk. A cache does not wait |
| encryption | on. An open vault uses suite 1 of FORMAT.md, which only notices damage. Fixed when the vault is created |
| local room | no limit. With a limit and a second place, see [layers of devices](#layers-of-devices) |

Only the copies that can fail apart count. Two folders on one disk are one, and all disks of a storage network (SAN) are one.

## Layers of devices

*Planned.* A vault can lie on a fast device with little room and a slow one with much, such as a file on an SSD above object storage.

| Place | Holds |
|---|---|
| memory | blocks read recently, within a fixed budget |
| fast device | log, index, new packs and packs that are read often |
| slow device | every pack |

- A change is confirmed as soon as it is in the log on the fast device. Its pack is copied to the slow one afterwards.
- A pack leaves the fast device only as a whole, and only after its copy was read back and checked. Making room rewrites nothing.
- If the slow device does not answer, writing goes on until the room for packs without a copy is used up. Then it stops with an error and drops nothing.
- Every index can be made again from the packs. A program that is killed goes on from the log within seconds.

## Large vaults

The first large user has more than 100 million web pages, most of them a few KiB long.

| Need | Way |
|---|---|
| 10 billion contents in a vault | the index is a set of sorted runs on the disk that are merged in levels, see [Index](FORMAT.md#index) |
| many small contents | those stored together are compressed together with Zstandard from [fortzip](https://github.com/lazy-fortran/fortzip) in [frames](FORMAT.md#pack) of 32 KiB that can be read alone. The hash is that of the original bytes. What does not shrink stays as it is |
| many changes at random keys | [layers](FORMAT.md#map): recent changes are small maps of their own, which are joined later, so that a change does not rewrite a path from leaf to root |
| versions of an entry | keys that end with a time. Equal contents are stored once |
| maps that change all the time | their nodes lie in packs of their own, so that old ones go by whole packs and values stay where they are |
| room without rewriting | originals and results that can be computed again lie in separate packs. A full device drops whole packs of results, and originals that have a copy below |
| memory | the index stays on disk. Memory holds blocks read recently, the entries that no index file has yet and filters of the index files, all within a fixed budget |
| several stores | everything that belongs to an open store lies in one record, so that a program opens as many as it needs |
| deletion that has to be complete | a content removed for good leaves all packs on all devices within a time that the vault states |

*Done: index, compression, layers.* 9,000 web pages of 8.4 KiB on average shrink like this at level 3 of Zstandard:

| Compressed together | Factor |
|---|---|
| each page alone | 2.97 |
| 16 KiB | 3.15 |
| 32 KiB | 3.19 |
| 64 KiB | 3.23 |
| 1 MiB | 3.39 |

A million contents of 200 bytes, each under an address of 80 random letters in a layered map, confirmed 1000 at a time, with everything in the memory of Linux:

| | |
|---|---|
| storing content and address | 62 us |
| layers afterwards | 6 |
| finding a random address and reading its content | 0.8 ms |

A search looks through all layers until one has the key, so a key that is not there costs most. A filter for each layer, as the index files have, avoids this. It comes with the crawler, which asks for many addresses that nobody knows yet.

Each way is measured with 100 million entries before the format takes it in. The index with 100 million entries, without encryption, on an SSD:

| | |
|---|---|
| finding a content | 2.0 blocks of 64 KiB, 30 us if the system has them in memory |
| finding that there is none | 1.0 block, 16 us |
| opening and the first search | 26 ms |
| adding | 0.6 us for each entry, at most 0.8 s at once |
| bytes written | 4.0 times the 40 bytes of an entry |

Cleaning marks what is alive in a second index of the same kind, so it needs no more memory for many contents than for few. It empties a pack by the pack's own table. With a disk of 64 GB the library takes about 200 MB of memory, and 90 MB more once it cleans.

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
| 1 | folders and snapshots in fortstor | done |
| 2 | FortOS asks for the password at the start and reaches files without Linux | files are listed, read and written at its prompt |
| 3 | store in a file on Linux, open vaults, compression, 10 billion contents | 100 million web pages are stored and read back, random kills lose nothing confirmed, the start takes seconds |
| 4 | object storage as a second device below the file | the file stays within its limit, and a lost file is made again from the bucket |
| 5 | cache of fortcache and fo | a build is not slower than with the store of [fortsched](https://github.com/lazy-fortran/fortsched), which is then deleted |
| 6 | cache shared by several machines | a result of one is used on another, and each works alone |
| 7 | dat keeps its runs here, encrypted copy off site as a second store that only receives | a restore from the copy gives the same hashes |
| 8 | copies on several devices, adapters for S3 and NFS | somebody needs them |

Web pages come first on Linux because the original collection stays until the new one has proved itself.

**Two parts of the source.** The core has contents, maps, names, log and cleaning. It is written in the [Fortran of F1](https://github.com/lazy-fortran/ffc/blob/main/docs/f1.md) and also runs in FortOS. The devices for Linux, macOS and Windows and the
compression use fortstd and fortzip in full Fortran. A program without compression refuses a vault that has it.

Limits of the program, not of the format, that step 3 removes: one store in a program and 1,000 names, of which each can lead to a map of any size. Cleaning stops without a change if more than 262,144 folders wait to be read at once. Later follows cutting of large files in machine language, since it limits saving to about 120 MB/s.
