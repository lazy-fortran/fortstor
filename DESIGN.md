# Design of fortstor

fortstor keeps data: encrypted, with their history, on one disk or many. It is a library in Fortran, the same on Linux and in FortOS.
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
| room given back to the file system | works on Linux and macOS, not tested on Windows |
| a bucket below the file | works, see [layers of devices](#layers-of-devices) |
| more than one vault or disk | planned |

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
| local room | no limit. With a limit and a bucket, see [layers of devices](#layers-of-devices) |

Only the copies that can fail apart count. Two folders on one disk are one, and all disks of a storage network (SAN) are one.

## Layers of devices

A store can lie in a bucket of an S3 server, with a file of limited size on an SSD above it. This works below `store_disk`, so the rest of the store does not know of it.

| Place | Holds |
|---|---|
| memory | blocks read recently, within a fixed budget |
| file on the SSD | what is not uploaded yet, and the blocks of 64 KiB that are used most, whether of packs, index or maps |
| bucket | everything |

- **Writing.** A change is confirmed when it is on the SSD. A thread uploads the state of the disk at one moment when 16 MiB are new, or each minute. Others go on writing meanwhile.
- **Objects never change.** New bytes of a region become a new object of up to 32 MiB. Small ones at its end are joined with it, so that a region has at most 24. A [list](FORMAT.md#store-in-a-bucket) of all objects is replaced as a whole. The bucket holds a complete store at every moment, and a new computer opens it from there with an empty file.
- **A block leaves the SSD only after its object was read back and compared.** Before that, a note in a journal says where it is from now on. So a power cut can never make the store look for it in the wrong place.
- **Limit.** The file never grows beyond it. If everything in it still waits for the upload, writing waits too, and fails if the server does not answer. Nothing is dropped that has no copy.
- **One writer.** The list names the local device that wrote it. If another one has gone on with the bucket, the first stops uploading.

**What stays.** The original bytes cannot be computed again, so all of them are in the bucket, and only the time to fetch a block counts. It is the same for each block, so the number of uses decides. New blocks wait in a short queue and leave first unless they are used
again. Reading everything once, as a cleaning or a new search index does, therefore pushes out little that is used often. This is S3-FIFO, from
[Yang and others (2023)](https://doi.org/10.1145/3600006.3613147). Share of reads that have to fetch their block, in a simulation with made-up reads of 200,000 blocks:

| Reads | Room for | S3-FIFO | Least recently used |
|---|---|---|---|
| some blocks more often than others | 1 % | 53 % | 64 % |
| | 20 % | 24 % | 29 % |
| the same, and a third of the reads goes through all blocks in order | 1 % | 69 % | 79 % |
| | 20 % | 46 % | 53 % |
| the often used ones change all the time | 1 % | 66 % | 66 % |
| | 20 % | 33 % | 31 % |

- **Nobody waits for others.** The core serves one thread at a time. A read that needs the bucket therefore gives up, tells which parts are missing, and starts again when they were fetched at the same time over several connections, without the lock.

- **Quick starts.** An opening reads the start record, its list, the pages with packs, the log and the tables at the ends of the packs that the log names. These blocks stay on the SSD until the next start record, in at most a quarter of the file and 1 GiB.
  What is missing is fetched over all connections at once. A log names at most about 64 packs, so this does not grow with the store. Only the pages with packs do, by 48 bytes for each pack.

*Not done:* limits of speed, a second reader of the same bucket, and tests with real reads.

## Large vaults

The first large user has more than 100 million web pages, most of them a few KiB long.

| Need | Way |
|---|---|
| 10 billion contents in a vault | the index is a set of sorted runs on the disk that are merged in levels, see [Index](FORMAT.md#index) |
| many small contents | those stored together are compressed together with Zstandard from [fortzip](https://github.com/lazy-fortran/fortzip) in [frames](FORMAT.md#pack) of 8 KiB that can be read alone. The hash is that of the original bytes. What does not shrink stays as it is |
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

A search looks through all layers until one has the key, so a key that is not there costs most. The nodes of maps that searches need stay in memory. Blocks and frames have 8 KiB, because reading a small content reads one of each. With 60,000 contents of 3 KB in the memory of Linux, on a busy machine:

| Blocks / frames | Nodes in memory | Reading a content | A key that is not there |
|---|---|---|---|
| 64 / 32 KiB | no | 271 us | 127 us |
| 64 / 32 KiB | yes | 142 us | 28 us |
| 16 / 16 KiB | yes | 80 us | 26 us |
| 8 / 8 KiB | yes | 59 us | 28 us |

The file system below costs little unless changes are small. The store on a pair of SSDs, median of three runs with contents of 3 KB:

| | btrfs with compression | btrfs without copies on writing | bare device |
|---|---|---|---|
| storing, 1000 in a change | 39 us | 37 us | 36 us |
| storing, 10 in a change | 272 us | 231 us | 150 us |
| written for 9 MB in changes of 10 | 32 MB | 37 MB | 17 MB |
| reading from the SSD | 232 us | 223 us | 274 us |

Each way is measured with 100 million entries before the format takes it in. The index with 100 million entries, without encryption, on an SSD:

| | |
|---|---|
| finding a content, with blocks of 64 KiB | 2.0 blocks, 30 us if the system has them in memory |
| finding that there is none | 1.0 block, 16 us |
| opening and the first search | 26 ms |
| adding | 0.6 us for each entry, at most 0.8 s at once |
| bytes written | 4.0 times the 40 bytes of an entry |

Cleaning marks what is alive in a second index of the same kind, so it needs no more memory for many contents than for few. It empties a pack by the pack's own table. With a disk of 64 GB the library takes about 200 MB of memory, and 90 MB more once it cleans.

## Reasons for the format

[FORMAT.md](FORMAT.md) defines the bytes. This section says why they are arranged like this.

**One form for all.** A folder is a map from file name to content, a table one from key to row, an index one from column value to key, an array one from position to block, a disk one from
number to block, a cache of a compiler one from task to result. File systems and databases store the same thing. They became separate because a file of Unix is only a row of bytes: the system does not know
which bytes belong together, and a database had to add its own log, cache and locks above it.

What differs is the arrangement, and it follows from the device. The sensible size of a request is about delay times speed: 1 KB for RAM, 100 KB for an SSD, a few MB for a hard disk or S3,
many GB for tape. Programs do not see it.

**Written once.** Packs are written from beginning to end and never changed. The same unit suits SSD, hard disk and object storage. For tape, many packs form one file. A change of one or several names is one entry in a log. It is complete or did not happen. This is the only place where the order of writers matters. A crash can lose only what was not reported as permanent. On start, two alternating start records and the end of the log are read, not the whole disk.

**Encrypted from the first version**, including names, sizes of files and directories.

- Every block is checked when it is read. A changed, exchanged or missing block is an error and
  never false data.
- Equal content is stored once within a vault only. Between vaults, sharing would reveal who
  has the same data.

Speed on one core of a Ryzen 9 5950X, OpenSSL, in GB/s:

| Block | AES-256-XTS, as LUKS | AES-256-GCM, with check | SHA-256 |
|---|---|---|---|
| 512 bytes | 5.8 | 1.6 | 1.4 |
| 4 KB | 7.2 | 3.9 | 1.9 |
| 64 KB | 7.5 | 4.6 | 2.0 |

The store is therefore **not faster per byte**, because it checks what it reads. It is faster where it does less:

- **No queues.** dm-crypt hands a request to other threads up to four times. With requests of 4 KB on a disk in RAM,
  [Cloudflare](https://blog.cloudflare.com/speeding-up-linux-disk-encryption/) measured 294 MB/s against 2,250 MB/s without encryption, and 640 MB/s with the queues removed. Linux
  now has options for this. The store encrypts a whole block on the core that has the data in its cache, or gives large data to several cores.
- **Encryption at the border to the disk only.** Content in RAM is decrypted and checked once and then read without any work.
- **Few permanent writes.** Many small objects share one.
- **Safe numbers for GCM.** A block of a pack is written once, so the number that must never repeat with a key is its position. A system that changes sectors in place cannot do this.

### Lessons

| System | Taken over | Avoided |
|---|---|---|
| Unix file systems | names in directories, simple reading | changes in place, rights attached to paths, many small files |
| ZFS, Btrfs | checksums from top to bottom, atomic change, snapshots, parity over several disks | volumes, pools and dozens of settings |
| git, Venti | content as name, equal content once | one file per object, no plan for large data |
| S3 | whole objects, simple operations, any size | network request for each small object |
| B-tree databases | sorted access, transactions | random writes in place |
| log-structured databases (LSM) | sequential writing, merging in the background | unlimited merging during use: it gets a budget |
| Parquet, HDF5, Zarr | columns, blocks, minimum and maximum per block | another file format |
| archives with tape | few large files, fetching in advance | migration that programs notice only by hanging |
| Nix, Bazel | results named by their inputs | separate stores for programs, data and caches |
| IBM i, KeyKOS | memory and disk as one store | a store without visible cost of access |

## One store, many views

*The folder works, the other views are planned.*

File system, SQL database and key-value store solve the same tasks separately: bytes on disk, names, order of changes, finding, caching, copies. Here these are
solved once, and the known forms are views of the same data.

| View | Is | For |
|---|---|---|
| folder | list of names and hashes | people, old programs |
| table with SQL | records by column, with optional schema | evaluation, administration |
| key and document | sorted table of keys, values of any form | programs, settings |
| array | blocks with an index of positions. HDF5, NetCDF and Zarr stay as they are and get such an index beside them | simulation |
| text and meaning | word and vector index | people, agents |
| graph | table of relations: created from, calls, cites | origin of results, code |
| S3 | names and values over HTTP | other systems |
| log | values in order | messages, measurements |

A run is thus a folder with files, a row with parameters, a node in the graph of origin and a hit in the search, without a copy.
SQL and NoSQL are no longer a choice between systems. SQL is a language for questions, a schema a check that a
project switches on.

**Shared by all views**

- Values never change, so every layer from processor cache to tape is transparent for them. A cached value cannot be out of date.
- A change of several names is one entry in the log, hence a transaction, also across views: a file, its row and its relations appear together.
- An index is a **result**, computed from a named state of the data by a known program. It is stored, dated and
  computed again for changed pieces only, like compiled code. A lost index is no lost data.
- A query names the state it refers to and is therefore repeatable. Its result is a value and can be used again.

**What stays separate**

| Limit | Consequence |
|---|---|
| No arrangement of data is best for reading, for changing and for space at once ([RUM conjecture](https://openproceedings.org/2016/conf/edbt/paper-12.pdf), unproved) | rows, columns, sorted or hashed is chosen per table by the [cost model](https://github.com/lazy-fortran/dat/blob/main/MODEL.md#6-keep-recompute-protect). Two arrangements of the same table are two results |
| Many writers to the same record need one order | a service at one place orders them. Its speed is that of the link to it |
| Names can be out of date in a cache | the reader chooses `current` or `known` with its age |
| Bank bookings with thousands of writers | PostgreSQL as a program on the store, not a goal of our own |

The core stays small: values, maps, names with transactions. [FoundationDB](https://apple.github.io/foundationdb/layer-concept.html) divides in the same
way: a core with ordered keys and transactions, all data models and indices as layers above it. SQL and search are projects of their own above it.

## Search

*Planned.* A library of its own above fortstor.

Search serves people and language models alike. A model answers from what it is given, so finding the right passages, few and with their source, decides
the quality of the answer (retrieval-augmented generation, RAG).

```text
change -> cut -> describe -> indices          like compiling: only changed pieces, in the background
question -> filter by rights and columns -> words + vectors + relations -> merge -> rank -> passages with source
```

**Preparing**

1. **Cut along the structure**: section, table, procedure, record, message. For Fortran the tree of FortFront supplies procedures and calls. Pieces of equal length
   are the last resort.
2. **Describe the position**: each piece gets a short sentence about its document, for example "paper on X, section on transport".
3. **Five indices**: words, exact names, vectors for meaning, relations, columns such as time, project, machine.

**Asking**

- Rights come first: a search sees only what the asker has handles for. Indices and model states are shared within a domain only, because frequencies and
  response times would reveal other domains. Vectors reveal their text and are encrypted in the same domain.
- Words find names and numbers, vectors find other wording, relations find what belongs to a hit. The lists are merged, and a small model orders the
  best 150.
- One query combines all: "runs with B > 2 T whose notes mention islands" is a column, a relation and a word.
- The answer contains hash, position, age and origin of each passage, limited by a number of words that the asker states. *Stale* is marked, foreign
  text keeps its mark.
- An agent has four operations: `find`, `read`, `related`, `changed since`. It refines its question by itself. Small collections are read completely.

Measured by [Anthropic](https://www.anthropic.com/engineering/contextual-retrieval), share of questions whose passage is missing among the first 20:

| Method | Missing |
|---|---|
| vectors | 5.7 % |
| vectors with described position | 3.7 % |
| and words | 2.9 % |
| and ordering by a model | 1.9 % |

The same source advises giving collections below 200,000 tokens (word parts) to the model completely.

**Little code**

- **Vectors are compared completely at first.** A million vectors with 1,000 bytes each are 1 GB. At 100 GB/s from RAM, comparing all takes 10 ms. An approximate
  index follows only when a collection after filtering exceeds about ten million, and it is again a result.
- **A new language model** means a new index: its key is hash of the piece, model and cutting rule. It is computed in the background, and the name moves when it is
  complete. Until then the old one answers.
- **Repeated beginnings**: the internal state of a model after reading a text is a result with the key model and text. It is kept if computing it again costs more
  than storing it.
- **Models** are services at a place with rights. Confidential domains permit only local ones.

**No perfect search, but a measured one.** Each project has a list of real questions with their known passages. Share found, words used and time are a test that runs like others. A method stays only if
it improves them. Failed searches from daily use extend the list.

## Undecided

Each point has a proposal. It is settled before the step that needs it, and changes of the format come before the format is final.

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
| 4 | object storage as a second device below the file | done |
| 5 | cache of fortcache and fo | a build is not slower than with the store of [fortsched](https://github.com/lazy-fortran/fortsched), which is then deleted |
| 6 | cache shared by several machines | a result of one is used on another, and each works alone |
| 7 | dat keeps its runs here, encrypted copy off site as a second store that only receives | a restore from the copy gives the same hashes |
| 8 | copies on several devices, adapters for S3 and NFS | somebody needs them |

Web pages come first on Linux because the original collection stays until the new one has proved itself.

**Two parts of the source.** The core has contents, maps, names, log and cleaning. It is written in the [Fortran of F1](https://github.com/lazy-fortran/ffc/blob/main/docs/f1.md) and also runs in FortOS. The devices for Linux, macOS and Windows and the
compression use fortstd and fortzip in full Fortran. A program without compression refuses a vault that has it.

Limits of the program, not of the format, that step 3 removes: one store in a program and 1,000 names, of which each can lead to a map of any size. Cleaning stops without a change if more than 262,144 folders wait to be read at once. Later follows cutting of large files in machine language, since it limits saving to about 120 MB/s.
