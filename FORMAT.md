# Format of a store, version 2

A store keeps values, sorted maps of them, and names that change. This document defines its bytes. A program that follows it can read a store without this library.
[STORE.md of FortOS](https://github.com/lazy-fortran/fortos/blob/main/design/STORE.md) says why it is built this way.

State: draft. [`test/format.py`](test/format.py) writes and reads this format and made the [example](#example). It also reads what the library writes on a bare disk.

| Requirement | Met by |
|---|---|
| A power cut loses only what was not confirmed | [order of writing](#order-of-writing), [start](#start) |
| Several names change together or not at all | one [change](#change) in the log |
| Equal parts are stored once | [pieces](#values-and-pieces) cut by content, [maps](#map) whose nodes depend on the content only |
| Damage is noticed, never returned as data | a check for each block of 8 KiB |
| Encryption covers everything except sizes and times of files | one [envelope](#envelope) for all parts |
| A removed key differs from one that never existed | entry `removed` in maps and changes |
| Simple to read | integers of 8 bytes, one way for each thing |

## Versions

| Version | Blocks | Frames | Written by |
|---|---|---|---|
| 2 | 8 KiB | 8 KiB | the library since pull request 25 |
| 1 | 64 KiB | none, later 32 KiB | drafts up to pull request 23 |

The library reads and writes version 2 only. `find_version` tells which one a disk has, so that a program can say why it does not open. For a short time, in pull request 24, stores with blocks of 8 KiB also said version 1.

## Notation

- All numbers are integers of 8 bytes, lowest byte first, from 0 to 2^63 - 1, unless another size is given.
- A *hash* is a SHA-256, 32 bytes. In file names it is written in 64 lower-case hexadecimal digits.
- Positions count from 0. Sorted means ascending by unsigned bytes, a shorter text before its continuations.
- Unused bytes are 0. A reader refuses numbers of kinds, suites and versions that it does not know.

## Files

```text
format                      text: "fortstor 2" and a line feed
lock                        empty, locked by whoever adds a change
domains/ID/start.0, start.1 the two start records
domains/ID/log/NUMBER       changes, the file is named by its first one, 20 decimal digits
domains/ID/index/HASH       index files, lists of them and pages with packs
packs/HASH                  packs of all domains, named by the hash of the whole file
new/NAME                    files that are being written, deleted by whoever finds them without a lock
```

A domain is a project, a person or a job with a key of its own. Its `ID` has 16 hexadecimal digits and is random. Every pack belongs to one domain.
In S3 the same names are keys. On a bare disk envelopes have [addresses](#bare-disk). Only the lowest module differs.

## Envelope

Every pack, index file, list, page with packs, change and start record is an envelope: 128 bytes of header, then the content in blocks. The file or the place in the log ends at a multiple of 4096 bytes,
so that writing one envelope never touches another. A disk may still write only a part of these 4096 bytes. The tags notice that.

| Bytes | Header |
|---|---|
| 0-7 | `fstor 2` and a line feed, where 2 is the version of the format |
| 8-15 | kind: 1 pack, 2 index, 3 change, 4 start, 6 list, 7 page with packs |
| 16-23 | suite |
| 24-31 | size of the content `N` |
| 32-63 | salt, random for each envelope |
| 64-95 | key check |
| 96-127 | 0 |

A stored block has 8,192 bytes, of which the last 16 are its tag. Block 0 lies behind the header, so it has 8,048 bytes of content and all others 8,176.
The last block is shorter: its tag follows the content directly.

```text
position p of the content     block                              place in the file
p < 8048                      0                                  128 + p
otherwise                     b = 1 + (p - 8048) / 8176          8192 b + mod(p - 8048, 8176)
```

So all blocks start at a multiple of 8 KiB, and an envelope of 8192 blocks has exactly 64 MiB, the largest size.

| Suite | Block | Tag |
|---|---|---|
| 1 | as it is | first 16 bytes of the SHA-256 of header, number of the block, content |
| 2 | AES-256-GCM, nonce: number of the block in 8 bytes, then 4 bytes 0. The header is authenticated with it | that of GCM |

Key and key check are the 64 bytes of HKDF-SHA-256 ([RFC 5869](https://www.rfc-editor.org/rfc/rfc5869)) with the key of the domain as input, the salt, and the text `fortstor 2` as info.
Suite 1 takes 32 zero bytes as the key of the domain.

- **No nonce repeats**, because every envelope has its own salt and so its own key. An interrupted envelope is never continued but written again with a new salt.
- **The key check** tells a wrong key from damage and binds the envelope to one key.
- **Suite 1 has no secrets.** It notices mistakes and faults, no attacker, since anyone can compute its tags and key check. It is for caches and tests. A domain with a key refuses envelopes of suite 1.
- **Size and kind** are readable, and with them how much changes when. Content, names, hashes and sizes of single values are not.

## Values and pieces

A value is a sequence of bytes, and its name is their hash. Up to 1 MiB it is one record. A larger one is cut into pieces, and its record is the list of them,
each with hash (32 bytes) and size. Pieces are values themselves. If there is only one piece, the value is this piece and has no list.

A piece ends after its byte number `i`, counted from 1, at the first place where

```text
i >= 262144 and h < 2^44,   or i = 4194304,   or the value ends

h = 0 at the start of the piece,   h = mod(2 h + t(byte), 2^64) for each byte
t(byte) = first 8 bytes of the SHA-256 of this one byte, as a number from 0 to 2^64 - 1
```

For a signed integer of 64 bits `h < 2^44` is `ishft(h, -44) == 0`. A byte leaves `h` after 64 steps, so an insertion moves only the borders near it. Pieces have about 1.1 MiB on average.
Another way of cutting is no error for a reader, it only finds fewer equal parts.

The hash of the whole value is computed when it is stored and compared again when the whole value is read. A part is covered by the tags of its blocks.

## Pack

A pack holds either values or nodes of maps and lists of layers. These die much sooner than values, and with packs of their own whole packs become free.

The content of a pack are frames one after another, then the table, the number of the last change before the pack, the number of bytes in the records of all frames and the number of entries. The number of bytes is larger by 2^30 if they are nodes, here and wherever the size of the records is told.

**Frame.** It starts at a multiple of 8 with the size of its records and the size they have in the pack, 4 bytes each. If both are equal, the records follow as they are, otherwise as one frame of Zstandard
([RFC 8878](https://www.rfc-editor.org/rfc/rfc8878)). The records stand one after another, each starting at a multiple of 8. A frame ends with the record that reaches 8 KiB, so small values are compressed together and a reader needs only one frame for each.

| Bytes | Entry of a table |
|---|---|
| 0-31 | hash of the value |
| 32-39 | kind: 1 the bytes themselves, 2 list of pieces |
| 40-47 | place |

| Bits | Place |
|---|---|
| 0-25 | size of the record |
| 26-38 | its position in the records of the frame, divided by 8 |
| 39-61 | position of the frame in the content of the pack, divided by 8 |

A pack is written once and never changed. After a [cleaning](#removal-of-values) old packs may still hold copies of values. The copy in the pack with the largest number of a change is the present one.

## Index

The index leads from the hash of a value to its place. It is a set of *runs*. A run is a list of entries sorted by hash, cut into index files. An entry has 40 bytes:

| Bytes | Entry |
|---|---|
| 0-23 | the first 24 bytes of the hash |
| 24-31 | number of the pack times 8 plus kind. 0: the value is gone |
| 32-39 | place, as in the table of a [pack](#pack) |

Entries are sorted by their bytes 0-7, 8-15 and 16-23 as three numbers without sign.

**Index file.** Its content has three parts:

1. the `n` entries, 201 in the first block of the envelope and 204 in each other one. In all blocks but the last with entries, 8 bytes with 0 follow them in the first and 16 in the others,
2. for each block with entries bytes 0-7 of its first entry,
3. the filter, `w` = `n / 8` rounded up words of 8 bytes.

For an entry with the numbers `h1, h2, h3` the word `(h2 / 2) mod w` of the filter has the bits `h3 mod 64`, `h3 / 2^6 mod 64`, `h3 / 2^12 mod 64` and `h3 / 2^18 mod 64`. A value whose bits are not all there is not in the file.
About 2 of 100 other hashes pass. The last two parts stay in memory, about 1 byte for each entry, and a search reads one block of the file.

**Levels.** There are 12 levels with at most 8 runs each, numbered from the oldest. New entries make a run on level 1. Four runs of a level are merged into one, which becomes the newest of the next level, or the oldest of its own if it
has at most `1024 * 4^level` entries. So an entry is written about once for each level. A merge goes in steps that write one file each and can stop between any two. While it runs, entries up to the *bound* count in the new run and the others in the four
old ones. A search goes through the levels from 1 on, in each from the newest run to the oldest, and the first entry counts.

**List.** The [start record](#start) names an envelope that names all others of the index. Its content is the number of bytes of part 1, part 1, the number of bytes of part 2, part 2.

Part 1 has 48 bytes for each level: the number of runs, 1 if runs 1 to 4 are being merged, entries that are still to be merged now, and the bound (24 bytes). Then follow 9 runs for each level, of which the last is the new one of a merge. A run is the
number of its files and for each file hash, address, number of entries and the first 24 bytes of the last hash (72 bytes).

Part 2 has hash and address of each page with packs (40 bytes). A page has 1024 entries of 48 bytes, the last one may have fewer: hash of the pack, its address, size of its content (4 bytes), size of its records (4 bytes). Pack `p` is entry `p - 1` counted over all pages. Size 0: there is no such pack.

The whole index can be made again from the packs.

## Map

A map has keys of 1 to 1024 bytes, sorted. It is a tree, and each node is a value.

```text
level of the node             0 for leaves
number of entries
for each entry:
    size of the key           4 bytes
    kind                      4 bytes: 0 removed, 1 inline, 2 hash, 3 node below
    size of what follows the key       8 bytes
    key
    inline: the value,   hash: hash and size of the value,   removed: number of the change and time,
    node below: its hash and the number of entries in all leaves under it
```

- A value of up to 128 bytes is always inline, a larger one always a hash.
- The key of an entry above the leaves is the last key of the node below.
- **Node borders follow from the keys.** Let `z` be the number of zero bits at the start of the SHA-256 of a key, highest bit of its first byte first. On level `l` a node ends after
  an entry whose key has `z >= 7 (l + 1)`, as soon as it has 64 KiB, and at the end of the map. Nodes have at most 128 entries on average.
- Levels are added until one has a single node. That is the root, and its hash is the name of the map. The empty map is a leaf without entries.

So two maps with the same entries are the same value, in whatever order they came about. Two maps are compared by descending only where hashes differ.

**Layers.** A large map whose entries change at random keys is a value with a list of maps, the newest one first, at most 40. For each it has the hash of the map and the number of its entries (40 bytes).
The first map that has a key says what it leads to, and `removed` there means that it leads to nothing. When the maps before one have as many entries together as it has, a writer joins them all into one.
In doing so it drops what an older one of them says about the same key, and `removed` if no older map is left.

`removed` appears in maps that are joined with others: in the map of names, and in a map of changes to another one. It remains until all places know it.

## Folder

A folder of files is a map from names to entries. A folder in it is a map of its own, so a change makes new nodes only on the way up to the root, and equal folders are stored once.

| Bytes | What follows the key |
|---|---|
| 0-7 | type and rights as `st_mode` of [inode(7)](https://man7.org/linux/man-pages/man7/inode.7.html) |
| 8-15 | time of the last change in nanoseconds since 1970 |
| 16-23 | size in bytes, 0 for a folder. For a device its number |
| 24- | inline: the bytes themselves, if there are at most 72. Otherwise the kind is hash, and here is the hash of the content or of the map of the folder |

The bytes of a symbolic link are its target.

## Change

A change is one envelope in the log. Its number is one more than that of the change before. Its content has at most 1 MiB, larger values belong into packs.

| Bytes | Content |
|---|---|
| 0-7 | number |
| 8-15 | time in nanoseconds since 1970, UTC |
| 16-47 | key check of the change before, 0 for the first one |
| 48-55 | 1 if everything it needs was permanent before it, otherwise 0 |
| 56-63 | number of items |

The items follow, each starting at a multiple of 8 with its kind and the size of the rest:

| Kind | Rest |
|---|---|
| 1 value | the bytes. Small values need no pack at first |
| 2 pack is there | hash of the pack, its address, size of its content (4 bytes), size of its records (4 bytes). All values of the changes before that are in no pack are in those that this change names |
| 3 pack is gone | hash of the pack |
| 4 name | one entry in the form of a map. Inline: kind of what it names (8 bytes: 1 value, 2 map, 3 [folder](#folder), 4 [layers](#map)) and hash. `removed`: nothing follows the key |
| 5 the log goes on | [address](#bare-disk) of the next change, only on a bare disk |
| 6 list | hash of a value and its list of pieces |
| 7 node | the bytes, as of a value |

A change is valid if all its tags are right, its number follows and it names the change before. It takes effect as a whole.

## Start

There are two start records of at most 4096 bytes. A new one is written to one place and, when it is safe there, to the other. The valid one with the larger number counts. They lie apart, since one fault of a disk can take neighbours.

| Bytes | Content |
|---|---|
| 0-7 | number of the last change that is contained |
| 8-39 | key check of this change |
| 40-71 | root of the map of names |
| 72-79 | address of the next change, 0 for files |
| 80-95 | end of the last pack with values and of the last other envelope, 0 for files |
| 96-103 | address of the [list](#index) |
| 104-111 | size of its content |
| 112-143 | hash of the list |
| 144-151 | number of the start record, the same at both places |
| 152-159 | end of the last pack with nodes, 0 for files |

The state is this one and the later changes in the log. If the numbers at the two places differ, one was lost. Then the next change writes both again, because it may rely on packs that only the newer one names.
The map of names has the entries of the changes with kind 4, each followed by number and time of the change.

A start record is due when the log behind it has 32 MiB or 131,072 values, so that opening is quick. A change with more than 262,144 new values or 1000 new packs does not go to the log. It is the new start record.

## Order of writing

A change that shall survive a power cut:

1. Write the pack in `new`, sync the file, rename it to its hash, sync the folder.
2. Take the lock. Read the changes that others have added. If a pack is gone that the new change relies on, give the lock back and store its values again.
3. Check the conditions, for instance that a name still has its old value. Add the change at the next multiple of 4096 bytes, sync the log, release the lock. The sync covers the changes before it too, also those of others.

Only now is it confirmed. A cache leaves out the syncs and writes 0 into bytes 48-55. After a power cut its last changes and any of its values may be missing, and then they are computed again.

A new start record: write the nodes of the map of names, index files, pages and the list, sync them, overwrite one place, sync, write another list, sync, overwrite the other place, sync. The next change begins a new log file. A log file is deleted when neither of the
two start records needs it.

Reading takes no lock. If a file is gone, the reader reads the start record again.

## After a crash

1. Take the start record with the larger number that is valid.
2. Read the log from there. The first change that is not valid is the end. If a valid one with a larger number and 1 in bytes 48-55 follows at a later multiple of 4096, the log is damaged, and that is an error.
   With 0 there the disk may have written it before the lost one, and it is lost too.
   The next writer takes the lock and cuts the log off at its end.
3. Delete what lies in `new`, and packs that neither an index file nor a change names. Such a pack is never read, even if it is valid.

If both start records are damaged, the index files are made again from the tables of the packs, and the names from the logs that still exist and the last map of names that a person chooses. A second store holds both and is the better way.

Damage of the last change alone looks like a power cut, so this change is lost without an error. Only a second place tells the difference.

## Removal of values

Whatever a name leads to is kept. A pack with little of this is copied into a new one without the rest. Then one change says that the new pack is there and the old one gone. The file is
deleted when neither start record nor any later change in the logs needs it.

## Bare disk

A single file on another system has the same bytes as a disk. The disk is divided into regions of 64 MiB, without a table of them. In a region envelopes stand one after another at multiples of 4096, and their headers give their sizes, so a region can be scanned.
A new envelope goes behind the last one if it fits, otherwise into a free region. A region is free if nothing in it is needed by a start record, an index file or the log. It may still have old envelopes, which nobody names.

The *address* of an envelope is its first byte, counted from the start of the store, which is a multiple of 64 MiB. Where the hash is the name of a file, the address is 0.

**Start records.** They lie at the start of regions 0 and 1. Behind each, at byte 4096 of the region, stands the same [key page](#key-page). The rest of these two regions is unused.
A store on a bare disk has one domain.

**Copy of the start record.** Each start record is written among the packs as well, before its own place. Nothing names this copy. If both places are damaged, a search of the whole disk
finds it, and with it the names that have not changed since.

**Log.** The start record names the place of the next change. The log goes on in another region only together with a start record: when half of a region is full, a change with a single item of kind 5 names a free region,
then the new start record names it too. So whoever has to use the older record still finds the way.

- Old changes in a reused region have smaller numbers and other key checks, so a region needs no clearing.
- If the change of kind 5 is torn, the log ends before it, and the next writer writes it again.
- Each change is confirmed before the next one begins. So the search for a later valid change after a crash may end 2 MiB behind the end of the log.

### Key page

4096 bytes: the text `fstkeys1`, the number of locks (8 bytes), and from byte 128 the locks, each with 128 bytes. Each lock holds the key of the domain, sealed under another secret.

| Bytes | Lock |
|---|---|
| 0-7 | kind: 1 password, 2 recovery key |
| 8-15 | passes of Argon2id ([RFC 9106](https://www.rfc-editor.org/rfc/rfc9106)) |
| 16-23 | its memory in KiB |
| 24-39 | salt |
| 40-51 | nonce |
| 52-63 | 0 |
| 64-111 | the key and its tag: AES-256-GCM with the 32 bytes of Argon2id, one lane, for the secret. Bytes 0-63 are authenticated with it |

A store without a key uses suite 1, and both key pages are zeros.

The recovery key has 32 letters of `0123456789abcdefghjkmnpqrstvwxyz`, which are 160 random bits.

## Store in a bucket

The bytes of a [bare disk](#bare-disk) in objects, whose names begin with a prefix that the user chooses.

An object holds bytes of one region that follow one another, and never changes. Its name is its number in 16 hexadecimal digits: 22 random bits of the local device that wrote it, then 40 bits that count.

The object `now` is the list. It tells one state of the disk and is replaced as a whole. All numbers have 8 bytes:

| Bytes | Content |
|---|---|
| 0-7 | `fslayer1` |
| 8-15 | random number of the local device that wrote it |
| 16-23 | the next number that counts |
| 24-31 | bytes of the middle part |
| middle part | for each region with content: its number, its length in bytes, the number of its pieces, and for each piece where it begins in the region and the number of its object |
| last 32 | SHA-256 of all before |

A piece ends where the next one begins, the last one at the length of the region. Its object may be longer, and then the rest is not used. What no piece holds is 0. Objects that the list does not name are left from an upload that was cut off.

## Example

`test/example` has two domains with the same content, one in suite 1 and one in suite 2 with the 32 bytes 0, 1, ..., 31 as its key.

```text
$ test/format.py show test/example
domain 0000000000000001, change 2
greeting: removed by change 2
note: value 8454f1ad... 'A small value lies in the log.'
project: map 6efb3fc1fdfd136ac7375e8baebad5523f7b9c6c6c4c4469e50f29add503fe5f
    hello.txt: 'Hello, store'
    large.txt: value ba6ab297dbb2bcbc66d54fb768e01920acb58b5552455834f4563807cbd46efb 300 bytes
```

`test/format.py check` writes the example again and compares all bytes. It also changes bytes, exchanges blocks, tears the last change of a log in all kinds of ways
and compares what a reader finds. Measured there:

| | |
|---|---|
| 24 MiB of random bytes | 23 pieces, 1.04 MiB on average |
| 8 bytes inserted in the middle | 1 new piece |
| map of 200,000 entries | 3 levels, 131 entries in a leaf on average, largest node 60 KB |
| 11 changed entries in it | 19 new nodes of 1,543 |

## Open

- Measure sizes of blocks, pieces and nodes with real data before the format is fixed.
- The key of a domain under a security key or a chip, and in a store of files.
- Proof that a store was not set back to an older state: the latest number, signed, at a second place.
- Values above 1.6 TB, whose list of pieces does not fit into one pack.
- The hash of one large value uses one core, about 2 GB/s.
- Several places: home of a name, branches, copies and parity of packs.
