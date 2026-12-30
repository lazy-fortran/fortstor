#!/usr/bin/env python3
"""Reads, writes and checks stores by FORMAT.md, without the library.

format.py check           checks of the format itself, a few seconds
format.py example FOLDER  writes the example, always with the same bytes
format.py show FOLDER     reads a store without a key and prints its names
format.py disk FILE       checks the store on a bare disk that test/image.f90 of the library wrote
format.py stress FILE LENGTH  checks an open store in a file that app/stress.f90 wrote with contents of this length
format.py rescue FILE PROGRAM  lets tools/rescue.f90 copy the folders of that store, as it is and damaged
"""
import hashlib
import hmac
import os
import random
import struct
import subprocess
import sys
import tempfile

PACK, INDEX, CHANGE, START, LIST, PACKS = 1, 2, 3, 4, 6, 7
BYTES, PIECES = 1, 2
REMOVED, INLINE, HASH, BELOW = 0, 1, 2, 3
BLOCK, HEADER, TAG, PAGE, REGION = 8192, 128, 16, 4096, 1 << 26
FIRST = BLOCK - HEADER - TAG
OTHER = BLOCK - TAG


class Damaged(Exception):
    pass


def sha(content):
    return hashlib.sha256(content).digest()


def numbers(*values):
    return struct.pack(f"<{len(values)}q", *values)


def number(content, position):
    value = struct.unpack_from("<q", content, position)[0]
    if value < 0:
        raise Damaged("negative number")
    return value


def fill(content, unit):
    return content + bytes(-len(content) % unit)


# Envelope

def keys(domain_key, salt):
    """HKDF of RFC 5869: 32 bytes of key and 32 bytes of key check."""
    secret = hmac.new(salt, domain_key or bytes(32), "sha256").digest()
    first = hmac.new(secret, b"fortstor 2\x01", "sha256").digest()
    return first, hmac.new(secret, first + b"fortstor 2\x02", "sha256").digest()


def cipher(key):
    from cryptography.hazmat.primitives.ciphers.aead import AESGCM
    return AESGCM(key)


def seal(kind, content, domain_key, salt):
    suite = 2 if domain_key else 1
    key, check = keys(domain_key, salt)
    header = b"fstor 2\n" + numbers(kind, suite, len(content)) + salt + check + bytes(32)
    stored, position, block = [header], 0, 0
    while position < len(content) or block == 0:
        part = content[position:position + (OTHER if block else FIRST)]
        if suite == 2:
            stored.append(cipher(key).encrypt(numbers(block) + bytes(4), part, header))
        else:
            stored.append(part + sha(header + numbers(block) + part)[:TAG])
        position += len(part)
        block += 1
    assert block <= 1024
    return fill(b"".join(stored), PAGE)


class Envelope:
    """Reads any part of the content and only the blocks that hold it."""

    def __init__(self, file, domain_key, kind, start=0):
        self.file, self.start = file, start
        file.seek(start)
        self.header = file.read(HEADER)
        if len(self.header) < HEADER or self.header[:8] != b"fstor 2\n" or self.header[96:] != bytes(32):
            raise Damaged("no envelope")
        self.suite, self.size = number(self.header, 16), number(self.header, 24)
        self.key, self.check = keys(domain_key, self.header[32:64])
        if number(self.header, 8) != kind or self.suite != (2 if domain_key else 1) or self.header[64:96] != self.check:
            raise Damaged("another kind, suite or key")
        if self.size > FIRST + (REGION // BLOCK - 1) * OTHER:
            raise Damaged("too large")
        self.end = (self.place(self.size - 1)[1] + 1 if self.size else start + HEADER) + TAG
        self.end += (start - self.end) % PAGE

    def place(self, p):
        """Number of the block and place in the file, as in FORMAT.md."""
        if p < FIRST:
            return 0, self.start + HEADER + p
        b = 1 + (p - FIRST) // OTHER
        return b, self.start + BLOCK * b + (p - FIRST) % OTHER

    def read(self, position=0, size=None):
        size = self.size - position if size is None else size
        if position + size > self.size:
            raise Damaged("beyond the end")
        parts = []
        block = self.place(position)[0]
        last = self.place(max(position, position + size - 1))[0]
        for b in range(block, last + 1):
            first = 0 if b == 0 else FIRST + (b - 1) * OTHER
            length = min(self.size - first, OTHER if b else FIRST)
            self.file.seek(self.place(first)[1])
            stored = self.file.read(length + TAG)
            if len(stored) < length + TAG:
                raise Damaged("cut off")
            if self.suite == 2:
                from cryptography.exceptions import InvalidTag
                try:
                    content = cipher(self.key).decrypt(numbers(b) + bytes(4), stored, self.header)
                except InvalidTag:
                    raise Damaged(f"block {b}") from None
            else:
                content = stored[:-TAG]
                if sha(self.header + numbers(b) + content)[:TAG] != stored[-TAG:]:
                    raise Damaged(f"block {b}")
            parts.append(content[max(0, position - first):position + size - first])
        return b"".join(parts)


# Pieces

GEAR = [int.from_bytes(sha(bytes([byte]))[:8], "little") for byte in range(256)]


def pieces(value):
    if len(value) <= 1048576:
        return [value]
    found, start = [], 0
    while start < len(value):
        end = min(start + 4194304, len(value))
        cut, h = end, 0
        # the bytes before have left h when a border becomes possible
        for i in range(start + 262144 - 64, end):
            h = (2 * h + GEAR[value[i]]) & 0xFFFFFFFFFFFFFFFF
            if h < 1 << 44 and i + 1 - start >= 262144:
                cut = i + 1
                break
        found.append(value[start:cut])
        start = cut
    return found


# Map

def zeros(key):
    return 256 - int.from_bytes(sha(key), "big").bit_length()


def entry(key, kind, rest):
    return struct.pack("<iiq", len(key), kind, len(rest)) + key + rest


FULL_NODE = 65536


def make_map(entries, put):
    """entries: key -> (kind, rest). put stores a node. Returns the hash of the root."""
    row = [(key, kind, rest, 1) for key, (kind, rest) in sorted(entries.items())]
    level = 0
    while True:
        nodes, node, size = [], [], 16
        for item in row:
            node.append(item)
            size += len(entry(*item[:3]))
            if zeros(item[0]) >= 7 * (level + 1) or size >= FULL_NODE:
                nodes.append(node)
                node, size = [], 16
        if node or not nodes:
            nodes.append(node)
        above = []
        for node in nodes:
            content = numbers(level, len(node)) + b"".join(entry(*item[:3]) for item in node)
            count = sum(item[3] for item in node)
            above.append((node[-1][0] if node else b"", BELOW, put(content) + numbers(count), count))
        if len(nodes) == 1:
            return above[0][2][:32]
        row, level = above, level + 1


def find_in_layers(layers, key, get):
    """kind and rest of an entry in a list of maps, of which the first that has the key counts, or None"""
    for k in range(0, len(layers), 40):
        name, level = layers[k:k + 32], 1
        while level:
            node = get(name)
            level, position, found = number(node, 0), 16, None
            while position < len(node) and (found is None or found[0] < key):
                *found, position = read_entry(node, position)
            if found is None or found[0] < key:
                break
            name = found[2][:32]
        else:
            if found[0] == key:
                return None if found[1] == REMOVED else (found[1], found[2])
    return None


def read_entry(content, position):
    size, kind, rest = struct.unpack_from("<iiq", content, position)
    position += 16
    if size < 1 or rest < 0 or position + size + rest > len(content):
        raise Damaged("entry")
    return content[position:position + size], kind, content[position + size:position + size + rest], position + size + rest


def read_map(root, get):
    content = get(root)
    level, n = number(content, 0), number(content, 8)
    position, last = 16, b""
    for _ in range(n):
        key, kind, rest, position = read_entry(content, position)
        if key <= last or (kind == BELOW) != (level > 0):
            raise Damaged("order of a map")
        last = key
        if kind == BELOW:
            yield from read_map(rest[:32], get)
        else:
            yield key, kind, rest


# Pack and index

FRAME = 8192                  # a frame ends with the record that reaches it


def make_pack(records, count, holds_nodes):
    """records: hash -> (kind, bytes). count: number of the last change. Returns content, number of bytes in frames, hash -> (place, kind).
    The frames are not compressed, so that the bytes do not depend on a version of Zstandard"""
    content, frame, places, total = b"", b"", {}, 0
    for k, (name, (kind, record)) in enumerate(records.items()):
        places[name] = len(record) | len(frame) // 8 << 26 | len(content) // 8 << 39, kind
        frame = fill(frame + record, 8)
        if len(frame) >= FRAME or k == len(records) - 1:
            content += struct.pack("<II", len(frame), len(frame)) + frame
            total += len(frame)
            frame = b""
    table = b"".join(name + numbers(kind, place) for name, (place, kind) in places.items())
    total |= holds_nodes << 30
    return content + table + numbers(count, total, len(places)), total, places


def read_table(pack):
    """hash, place, kind of each record"""
    n = number(pack.read(pack.size - 8, 8), 0)
    if 48 * n + 24 > pack.size:
        raise Damaged("table")
    table = pack.read(pack.size - 24 - 48 * n, 48 * n)
    return [(table[k:k + 32], number(table, k + 40), number(table, k + 32)) for k in range(0, 48 * n, 48)]


def read_record(pack, place):
    size, inner, start = place & (1 << 26) - 1, (place >> 26 & 8191) * 8, (place >> 39) * 8
    records, stored = struct.unpack("<II", pack.read(start, 8))
    frame = pack.read(start + 8, stored)
    if stored != records:
        from compression import zstd
        try:
            frame = zstd.decompress(frame)
        except zstd.ZstdError as error:
            raise Damaged("frame") from error
    if len(frame) != records or inner + size > records:
        raise Damaged("frame")
    return frame[inner:inner + size]


LINE, IN_FIRST, IN_OTHER, LEVELS, RUNS, WIDTH = 40, 201, 204, 12, 9, 4


def order(name):
    """Entries are sorted by these three numbers without sign."""
    return struct.unpack("<QQQ", name[:24])


def place_of(n):
    """of entry n from 0"""
    if n < IN_FIRST:
        return LINE * n
    block, k = divmod(n - IN_FIRST, IN_OTHER)
    return FIRST + OTHER * block + LINE * k


def block_starts(n):
    """numbers of the entries that begin a block"""
    return [0, *range(IN_FIRST, n, IN_OTHER)]


def filter_place(name, n):
    _, second, third = order(name)
    return (second >> 1) % -(-n // 8), sum({1 << (third >> 6 * i & 63) for i in range(4)})


def make_index(entries):
    """entries: hash -> (number of the pack, place, kind). Returns the content of one file and its last hash"""
    names = sorted(entries, key=order)
    words = [0] * -(-len(names) // 8)
    for name in names:
        word, bits = filter_place(name, len(names))
        words[word] |= bits
    head = b"".join(names[k][:8] for k in block_starts(len(names))) + struct.pack(f"<{len(words)}Q", *words)
    lines = [name[:24] + numbers(8 * pack + kind, place) for name in names for pack, place, kind in [entries[name]]]
    content = b""
    for k in range(len(lines)):
        content = content.ljust(place_of(k), b"\0") + lines[k]
    return content + head, names[-1][:24]


def find_in_file(index, n, name):
    """Number of the pack, place and kind, None, or False if the entry says that the value is gone"""
    starts, head = block_starts(n), place_of(n - 1) + LINE
    if index.size != head + 8 * (len(starts) + -(-n // 8)):
        raise Damaged("size of an index file")
    word, bits = filter_place(name, n)
    is_possible = int.from_bytes(index.read(head + 8 * (len(starts) + word), 8), "little") & bits == bits
    low, high = 0, n
    while low < high:
        middle = (low + high) // 2
        line = index.read(place_of(middle), LINE)
        if line[:24] == name[:24]:
            if not is_possible or middle in starts and index.read(head + 8 * starts.index(middle), 8) != line[:8]:
                raise Damaged("head of an index file")
            place, where = number(line, 24), number(line, 32)
            return (place >> 3, where, place & 7) if place else False
        if order(line) < order(name):
            low = middle + 1
        else:
            high = middle
    return None


class Index:
    """The list of index files that a start record names, and the pages with the packs"""

    def __init__(self, content, open_envelope):
        self.open = open_envelope
        n = number(content, 0)
        runs, pages = content[8:8 + n], content[16 + n:]
        if number(content, 8 + n) != len(pages) or len(pages) % 40:
            raise Damaged("list")
        self.levels = [struct.unpack_from("<qqq", runs, 48 * k) + (runs[48 * k + 24:48 * k + 48],) for k in range(LEVELS)]
        self.runs, position = [], 48 * LEVELS
        for _ in range(LEVELS * RUNS):
            count, position = number(runs, position), position + 8
            self.runs.append([runs[p:p + 72] for p in range(position, position + 72 * count, 72)])
            position += 72 * count
        if position != n:
            raise Damaged("list of runs")
        self.packs = b"".join(open_envelope(pages[k:k + 32], number(pages, k + 32), PACKS).read() for k in range(0, len(pages), 40))

    def find(self, name):
        """hash and address of the pack, place, kind, or None"""
        for level, (count, is_merging, _, bound) in enumerate(self.levels):
            for k in reversed(range(count)):
                if is_merging and k < WIDTH and order(name) <= order(bound):
                    if k < WIDTH - 1:
                        break
                    k = RUNS - 1
                files = [line for line in self.runs[level * RUNS + k] if order(line[48:72]) >= order(name)]
                if not files:
                    continue
                index = self.open(files[0][:32], number(files[0], 32), INDEX)
                found = find_in_file(index, number(files[0], 40), name)
                if found is False:
                    return None
                if found:
                    pack = self.packs[48 * found[0] - 48:48 * found[0]]
                    return pack[:32], number(pack, 32), *found[1:]
        return None


def make_list(entries, packs, write):
    """packs: hash, address, sizes. write stores an envelope and returns its hash and address"""
    files = b""
    if entries:
        content, last = make_index(entries)
        name, address = write(INDEX, content)
        files = name + numbers(address, len(entries)) + last
    runs = numbers(int(bool(entries)), 0, 0, 0, 0, 0) + bytes(48 * (LEVELS - 1))
    runs += numbers(len(files) // 72) + files + bytes(8 * (LEVELS * RUNS - 1))
    pages = b""
    for k in range(0, len(packs), 1024):
        page = b"".join(name + numbers(address, size) for name, address, size in packs[k:k + 1024])
        name, address = write(PACKS, page)
        pages += name + numbers(address)
    return numbers(len(runs)) + runs + numbers(len(pages)) + pages


# Change and start

def make_change(count, time, before, permanent, items):
    content = numbers(count, time) + before + numbers(permanent, len(items))
    for kind, rest in items:
        content = fill(content + numbers(kind, len(rest)) + rest, 8)
    return content


def read_change(content):
    count, time = number(content, 0), number(content, 8)
    items, position = [], 64
    for _ in range(number(content, 56)):
        kind, size = number(content, position), number(content, position + 8)
        if kind not in (1, 2, 3, 4, 5, 6) or position + 16 + size > len(content):
            raise Damaged("item of a change")
        items.append((kind, content[position + 16:position + 16 + size]))
        position += 16 + size + -size % 8
    return count, time, content[16:48], items, number(content, 48)


def read_log(file, domain_key, count, before):
    """The valid changes after number count. An error if a confirmed one follows the first that is not valid."""
    file.seek(0, 2)
    size, position, found, broken = file.tell(), 0, [], False
    while position < size:
        try:
            envelope = Envelope(file, domain_key, CHANGE, position)
            change = read_change(envelope.read())
        except (Damaged, struct.error):
            broken, position = True, position + PAGE
            continue
        if change[0] > count + len(found):
            if broken or change[0] != count + len(found) + 1 or change[2] != before:
                if change[4]:
                    raise Damaged(f"log before change {change[0]}")
                broken, position = True, envelope.end
                continue
            found.append(change)
            before = envelope.check
        elif change[0] == count and envelope.check != before:
            raise Damaged("log and start record do not belong together")
        position = envelope.end
    return found, before


class Pieces:
    def __init__(self, record):
        self.list = record


def open_lock(file, kind, secret):
    """The key of the domain from one of the two key pages."""
    from cryptography.hazmat.primitives.kdf.argon2 import Argon2id
    file.seek(PAGE)
    page = file.read(PAGE)
    assert page[:8] == b"fstkeys1"
    lock = page[128 * kind:128 * kind + 128]
    assert number(lock, 0) == kind
    strong = Argon2id(salt=lock[24:40], length=32, iterations=number(lock, 8), lanes=1, memory_cost=number(lock, 16)).derive(secret)
    return cipher(strong).decrypt(lock[40:52], lock[64:112], lock[:64])


class Store:
    """The state of one domain."""

    def __init__(self, folder, domain, domain_key=None):
        self.folder, self.key, self.found = folder, domain_key, {}
        self.home = f"{folder}/domains/{domain}"
        with open(f"{folder}/format", "rb") as file:
            assert file.read() == b"fortstor 2\n"
        starts = []
        for place in 0, 1:
            try:
                starts.append(self.open(f"{self.home}/start.{place}", START).read())
            except (Damaged, FileNotFoundError):
                pass
        if not starts:
            raise Damaged("both start records")
        start = max(starts, key=lambda content: number(content, 144))
        self.count, self.check, root = number(start, 0), start[8:40], start[40:72]
        self.index = Index(self.open_index(start[112:144], 0, LIST).read(), self.open_index)
        self.names = {key: (kind, rest) for key, kind, rest in read_map(root, self.get)}
        # a log file is named by its first change
        logs = sorted(os.listdir(f"{self.home}/log"))
        for k, log in enumerate(logs):
            if k + 1 < len(logs) and int(logs[k + 1]) <= self.count + 1:
                continue
            with open(f"{self.home}/log/{log}", "rb") as file:
                changes, self.check = read_log(file, domain_key, self.count, self.check)
            for change in changes:
                self.apply(*change)

    def apply(self, count, time, _, items, __):
        self.count = count
        for kind, rest in items:
            if kind in (1, 7):
                self.found[sha(rest)] = rest
            elif kind == 2:
                pack = self.open_pack(rest[:32], number(rest, 32))
                if pack.size != number(rest, 40) & 0xFFFFFFFF:
                    raise Damaged("size of a pack")
                for name, *place in read_table(pack):
                    self.found[name] = (pack, *place)
            elif kind == 6:
                self.found[rest[:32]] = Pieces(rest[32:])
            elif kind == 4:
                key, kind_of_entry, value, _ = read_entry(rest, 0)
                self.names[key] = kind_of_entry, value + numbers(count, time)

    def open(self, path, kind):
        return Envelope(open(path, "rb"), self.key, kind)

    def open_index(self, name, address, kind):
        assert address == 0
        return self.open(f"{self.home}/index/{name.hex()}", kind)

    def open_pack(self, name, address):
        assert address == 0
        return self.open(f"{self.folder}/packs/{name.hex()}", PACK)

    def get(self, name):
        found = self.found.get(name)
        if found is None:
            line = self.index.find(name)
            if line is None:
                raise KeyError(name.hex())
            found = self.open_pack(line[0], line[1]), *line[2:]
        if isinstance(found, bytes):
            return found
        if isinstance(found, Pieces):
            record, kind = found.list, PIECES
        else:
            pack, place, kind = found
            record = read_record(pack, place)
        if kind == PIECES:
            record = b"".join(self.get(record[k:k + 32]) for k in range(0, len(record), 40))
        if sha(record) != name:
            raise Damaged("value " + name.hex())
        return record


class Disk(Store):
    """A store on a bare disk or in one file. An open one has no password."""

    def __init__(self, file, password=None):
        self.file, self.found, self.names = file, {}, {}
        file.seek(PAGE)
        assert (file.read(PAGE) == bytes(PAGE)) == (password is None)
        self.key = open_lock(file, 1, password) if password else None
        starts = []
        for place in 0, REGION:
            try:
                starts.append(Envelope(file, self.key, START, place).read())
            except Damaged:
                pass
        self.are_equal = len(starts) == 2 and number(starts[0], 144) == number(starts[1], 144)
        start = max(starts, key=lambda content: number(content, 144))
        self.count, self.check, root, position = number(start, 0), start[8:40], start[40:72], number(start, 72)
        self.index = Index(self.open_index(start[112:144], number(start, 96), LIST).read(), self.open_index)
        self.names = {key: (kind, rest) for key, kind, rest in read_map(root, self.get)}
        while True:
            try:
                envelope = Envelope(file, self.key, CHANGE, position)
                count, time, before, items, _ = read_change(envelope.read())
            except (Damaged, struct.error):
                return
            if count != self.count + 1 or before != self.check:
                return
            self.check, position = envelope.check, envelope.end
            self.apply(count, time, before, items, _)
            for kind, rest in items:
                if kind == 5:
                    position = number(rest, 0)

    def open_index(self, name, address, kind):
        envelope = Envelope(self.file, self.key, kind, address)
        self.file.seek(address)
        assert sha(self.file.read(envelope.end - address)) == name
        return envelope

    def open_pack(self, name, address):
        return self.open_index(name, address, PACK)


# Writing, as far as the example and the checks need it

class Writer:
    def __init__(self, folder, domain, domain_key=None, seed=None):
        self.folder, self.key, self.seed, self.salts = folder, domain_key, seed, 0
        self.home = f"{folder}/domains/{domain}"
        for name in "packs", "new", f"domains/{domain}/log", f"domains/{domain}/index":
            os.makedirs(f"{folder}/{name}", exist_ok=True)
        for name, content in ("format", b"fortstor 2\n"), ("lock", b""):
            with open(f"{folder}/{name}", "wb") as file:
                file.write(content)
        self.records, self.packs, self.entries, self.names, self.starts, self.nodes = {}, [], {}, {}, 0, set()
        self.count, self.check, self.log = 0, bytes(32), 1

    def seal(self, kind, content):
        self.salts += 1
        salt = os.urandom(32) if self.seed is None else sha(self.seed + numbers(self.salts))
        return seal(kind, content, self.key, salt)

    def put(self, value):
        name = sha(value)
        parts = pieces(value)
        if len(parts) > 1:
            for part in parts:
                self.records[sha(part)] = BYTES, part
            self.records[name] = PIECES, b"".join(sha(part) + numbers(len(part)) for part in parts)
        else:
            self.records[name] = BYTES, value
        return name

    def put_node(self, value):
        name = self.put(value)
        self.nodes.add(name)
        return name

    def pack(self):
        """Writes all records, values and nodes apart. Returns the items that name the packs"""
        nodes = {name: self.records.pop(name) for name in self.nodes if name in self.records}
        values, self.records = self.records, {}
        return [(2, self.write_pack(records, records is nodes)) for records in (values, nodes) if records]

    def write_pack(self, records, holds_nodes):
        content, total, places = make_pack(records, self.count, holds_nodes)
        stored = self.seal(PACK, content)
        name = sha(stored)
        with open(f"{self.folder}/packs/{name.hex()}", "wb") as file:
            file.write(stored)
        self.packs.append((name, 0, len(content) | total << 32))
        self.entries.update({record: (len(self.packs), *place) for record, place in places.items()})
        return name + numbers(0, len(content) | total << 32)

    def write_index(self, kind, content):
        stored = self.seal(kind, content)
        name = sha(stored)
        with open(f"{self.home}/index/{name.hex()}", "wb") as file:
            file.write(stored)
        return name, 0

    def change(self, items, time, permanent=1):
        self.count += 1
        content = make_change(self.count, time, self.check, permanent, items)
        assert len(content) <= 1 << 20
        stored = self.seal(CHANGE, content)
        self.check = stored[64:96]
        with open(f"{self.home}/log/{self.log:020}", "ab") as file:
            file.write(stored)
        for kind, rest in items:
            if kind == 4:
                key, kind_of_entry, value, _ = read_entry(rest, 0)
                self.names[key] = kind_of_entry, value + numbers(self.count, time)

    def start(self):
        """Both start records"""
        root = make_map(self.names, self.put_node)
        self.pack()
        self.starts += 1
        for place in 0, 1:
            content = make_list(self.entries, self.packs, self.write_index)
            name, _ = self.write_index(LIST, content)
            start = numbers(self.count) + self.check + root + numbers(0, 0, 0, 0, len(content)) + name + numbers(self.starts, 0)
            stored = self.seal(START, start)
            assert len(stored) == PAGE
            with open(f"{self.home}/start.{place}", "wb") as file:
                file.write(stored)
        self.log = self.count + 1


def name_is(key, kind, value):
    return 4, entry(key, INLINE, numbers(kind) + value)


def name_is_gone(key):
    return 4, entry(key, REMOVED, b"")


YEAR_2027 = 1798761600 * 10**9
EXAMPLE_KEY = bytes(range(32))


def example(folder):
    for domain, key in ("0000000000000001", None), ("0000000000000002", EXAMPLE_KEY):
        w = Writer(folder, domain, key, seed=domain.encode())
        w.start()
        hello = w.put(b"Hello, store\n")
        folder_map = make_map({b"hello.txt": (INLINE, b"Hello, store\n"),
                               b"large.txt": (HASH, w.put(b"0123456789" * 30) + numbers(300))}, w.put_node)
        w.change([*w.pack(), name_is(b"greeting", 1, hello), name_is(b"project", 2, folder_map)], YEAR_2027)
        w.start()
        w.change([(1, b"A small value lies in the log.\n"), name_is(b"note", 1, sha(b"A small value lies in the log.\n")),
                  name_is_gone(b"greeting")], YEAR_2027 + 10**9)


def show(folder, domain, key=None):
    store = Store(folder, domain, key)
    lines = [f"domain {domain}, change {store.count}"]
    for name, (kind, rest) in sorted(store.names.items()):
        if kind == REMOVED:
            lines.append(f"{name.decode()}: removed by change {number(rest, 0)}")
        elif number(rest, 0) == 1:
            lines.append(f"{name.decode()}: value {rest[8:40].hex()} {store.get(rest[8:40])[:40]!r}")
        else:
            lines.append(f"{name.decode()}: map {rest[8:40].hex()}")
            for key_of_entry, kind, inner in read_map(rest[8:40], store.get):
                lines.append(f"    {key_of_entry.decode()}: " + (repr(inner) if kind == INLINE else f"value {inner[:32].hex()} {number(inner, 32)} bytes"))
    return "\n".join(lines)


# Checks

def check(what, is_right):
    print("ok  " if is_right else "FAIL", what, flush=True)
    check.failed += not is_right


check.failed = 0


def is_refused(action):
    try:
        action()
    except (Damaged, struct.error):
        return True
    return False


def check_envelope(work):
    rnd = random.Random(1)
    for key in None, EXAMPLE_KEY:
        suite = f"suite {2 if key else 1}: "
        good = True
        for size in 0, 1, FIRST - 1, FIRST, FIRST + 1, FIRST + OTHER, FIRST + OTHER + 1, 300000:
            content = rnd.randbytes(size)
            stored = seal(PACK, content, key, rnd.randbytes(32))
            with open(f"{work}/e", "wb") as file:
                file.write(stored)
            with open(f"{work}/e", "rb") as file:
                e = Envelope(file, key, PACK)
                good &= e.read() == content and e.end == len(stored) and len(stored) % PAGE == 0
                for _ in range(20):
                    a = rnd.randint(0, size)
                    n = rnd.randint(0, size - a)
                    good &= e.read(a, n) == content[a:a + n]
        check(suite + "sizes at the borders of blocks, whole and in parts", good)
        used = HEADER + 300000 + 37 * TAG

        def refused(changed, other_key=key):
            with open(f"{work}/e", "wb") as file:
                file.write(changed)
            with open(f"{work}/e", "rb") as file:
                return is_refused(lambda: Envelope(file, other_key, PACK).read())
        places = list(range(HEADER)) + rnd.sample(range(HEADER, used), 300) + [used - 1]
        check(suite + "every changed byte is noticed",
              all(refused(stored[:k] + bytes([stored[k] ^ 1 << rnd.randrange(8)]) + stored[k + 1:]) for k in places))
        two, three = BLOCK, 2 * BLOCK
        check(suite + "exchanged blocks are noticed", refused(stored[:two] + stored[three:three + BLOCK] + stored[two:three] + stored[three + BLOCK:]))
        check(suite + "a lost end is noticed", refused(stored[:3 * BLOCK]))
        check(suite + "another key or suite is noticed", refused(stored, bytes(32)) if key else refused(stored, EXAMPLE_KEY))


def check_pieces():
    value = random.Random(2).randbytes(24 << 20)
    parts = pieces(value)
    sizes = [len(part) for part in parts]
    print(f"     {len(parts)} pieces of {sum(sizes) / len(sizes) / 2**20:.2f} MiB on average, {min(sizes[:-1])} to {max(sizes)} bytes")
    check("pieces give the value again and keep their limits", b"".join(parts) == value and min(sizes[:-1]) >= 262144 and max(sizes) <= 4194304)
    known = {sha(part) for part in parts}
    new = [part for part in pieces(value[:9000000] + b"inserted" + value[9000000:]) if sha(part) not in known]
    check(f"an insertion makes few new pieces: {len(new)}", 1 <= len(new) <= 4)


def check_map():
    rnd = random.Random(3)
    entries = {f"key {k:07}".encode(): (INLINE, sha(numbers(k))) for k in range(200000)}

    def build(entries):
        nodes = {}

        def put(content):
            nodes[sha(content)] = content
            return sha(content)
        return make_map(entries, put), nodes
    root, nodes = build(entries)
    leaves = [n for n in nodes.values() if number(n, 0) == 0]
    print(f"     {len(leaves)} leaves of {200000 / len(leaves):.0f} entries, largest node {max(map(len, nodes.values()))} bytes, "
          f"{1 + max(number(n, 0) for n in nodes.values())} levels")
    check("a map is read as it was written", {k: (kind, rest) for k, kind, rest in read_map(root, nodes.get)} == entries)
    changed = dict(entries)
    for k in rnd.sample(range(200000), 10):
        del changed[f"key {k:07}".encode()]
    changed[b"key 0100000 and a half"] = INLINE, b"new"
    _, after = build(changed)
    new = len(after.keys() - nodes.keys())
    check(f"11 changes make few new nodes: {new} of {len(after)}", new <= 11 * 3 + 5)
    check("the empty map", list(read_map(*(lambda r, n: (r, n.get))(*build({})))) == [])


def check_index(work):
    rnd = random.Random(4)
    for n in 1, 201, 202, 405, 406, 20000:
        entries = {sha(numbers(n, k)): (k % 5 + 1, k << 26 | k % 99, BYTES) for k in range(n)}
        with open(f"{work}/i", "wb") as file:
            file.write(seal(INDEX, make_index(entries)[0], None, bytes(32)))
        with open(f"{work}/i", "rb") as file:
            index = Envelope(file, None, INDEX)
            good = all(find_in_file(index, n, name) == entries[name] for name in rnd.sample(sorted(entries), min(n, 300)))
            check(f"an index file with {n} entries finds each value", good)
            check("and no other", all(find_in_file(index, n, rnd.randbytes(32)) is None for _ in range(100)))


def check_log(work):
    """A power cut can leave any part of the last change, in any mixture of pages."""
    rnd = random.Random(5)
    for key in None, EXAMPLE_KEY:
        folder = f"{work}/log{bool(key)}"
        w = Writer(folder, "0" * 16, key)
        w.start()
        for k in range(1, 5):
            w.change([(1, bytes([k]) * 5000 * k), name_is(b"last", 1, sha(bytes([k]) * 5000 * k)), name_is(b"%d" % k, 1, sha(b"x"))], k)
        path = f"{w.home}/log/{1:020}"
        with open(path, "rb") as file:
            whole = file.read()
        begins, position = [], 0
        while position < len(whole):
            begins.append(position)
            with open(path, "rb") as file:
                position = Envelope(file, key, CHANGE, position).end

        def state(content):
            with open(path, "wb") as file:
                file.write(content)
            store = Store(folder, "0" * 16, key)
            names = {b"last", *(b"%d" % k for k in range(1, store.count + 1))} if store.count else set()
            assert store.names.keys() == names, "a change took effect in part"
            return store.count
        last = begins[-1]
        good = state(whole) == 4
        for size in [*range(last, len(whole), 1111)]:
            good &= state(whole[:size]) == 3
        for _ in range(30):
            pages = [whole[p:p + PAGE] for p in range(last, len(whole), PAGE)]
            for k in rnd.sample(range(len(pages)), rnd.randint(1, len(pages))):
                pages[k] = rnd.choice([bytes(PAGE), rnd.randbytes(PAGE)])
            good &= state(whole[:last] + b"".join(pages)) == 3
        check(f"suite {2 if key else 1}: a torn change counts as a whole or not at all", good)
        flipped = bytes([whole[begins[2] + 200] ^ 1])
        torn = whole[:begins[2] + 200] + flipped + whole[begins[2] + 201:]
        check(f"suite {2 if key else 1}: damage before a confirmed change is an error", is_refused(lambda: state(torn)))
        # a cache does not sync: the disk may write its changes in another order
        os.remove(path)
        w.count, w.check = 0, bytes(32)
        for k in range(1, 5):
            w.change([(1, b"y"), name_is(b"last", 1, sha(b"y")), name_is(b"%d" % k, 1, sha(b"y"))], k, permanent=int(k < 3))
        with open(path, "rb") as file:
            whole = file.read()
        check(f"suite {2 if key else 1}: a lost change of a cache before a valid one of it ends the log",
              state(whole) == 4 and state(whole[:2 * PAGE] + bytes(PAGE) + whole[3 * PAGE:]) == 2)
        check(f"suite {2 if key else 1}: but not one before a confirmed change", is_refused(lambda: state(bytes(PAGE) + whole[PAGE:])))


def check_start(work):
    folder = f"{work}/start"
    w = Writer(folder, "0" * 16)
    w.start()
    large = random.Random(6).randbytes(3 << 20)
    w.change([name_is(b"a", 1, w.put(large)), *w.pack()], 1)
    w.start()
    w.change([name_is_gone(b"a")], 2)
    store = Store(folder, "0" * 16)
    check("a removed name is told from one that never was", store.names[b"a"] == (REMOVED, numbers(2, 2)) and b"b" not in store.names)
    check("a value in pieces", store.get(sha(large)) == large)
    path = f"{w.home}/start."
    with open(path + "1", "wb") as file:
        file.write(bytes(PAGE))
    check("after a damaged start record the other one and the logs give the same state", Store(folder, "0" * 16).names == store.names)
    os.remove(path + "0")
    check("without any it is an error", is_refused(lambda: Store(folder, "0" * 16)))


def check_example():
    here = os.path.dirname(os.path.abspath(__file__))
    with tempfile.TemporaryDirectory() as folder:
        example(folder)
        same = True
        for parent, _, names in os.walk(folder):
            for name in names:
                path = os.path.join(parent, name)
                with open(path, "rb") as a, open(f"{here}/example/{os.path.relpath(path, folder)}", "rb") as b:
                    same &= a.read() == b.read()
        check("the example has the bytes that this program writes", same)
    shown = [show(f"{here}/example", "0000000000000001"), show(f"{here}/example", "0000000000000002", EXAMPLE_KEY)]
    check("both domains of the example say the same", shown[0].split("\n")[1:] == shown[1].split("\n")[1:])


def fill_disk(path, disk):
    with open(path, "rb") as file:
        while head := file.read(16):
            place, length = struct.unpack("<qq", head)
            disk.seek(place)
            disk.write(file.read(length))
    disk.truncate(603979776)
    disk.flush()


def sequence(count):
    values, x = bytearray(), 1
    for _ in range(count):
        x = x * 48271 % 2147483647
        values.append(x // 8 % 256)
    return bytes(values)


def check_rescue(path, program, work):
    disk = f"{work}/disk"
    with open(disk, "w+b") as file:
        fill_disk(path, file)
    folders = {"f%04d" % k for k in range(1, 1201)}
    for state in "intact", "without start records":
        if state != "intact":
            with open(disk, "r+b") as file:
                for place in 0, REGION:
                    file.seek(place)
                    file.write(bytes(PAGE))
        goal = f"{work}/{state}"
        run = subprocess.run([program, disk, goal, "f"], input=b"pppp\n", capture_output=True, check=False)
        check(f"{state}: rescued", run.returncode == 0)
        if run.returncode != 0:
            print(run.stderr.decode(errors="replace")[-2000:])
            continue
        check(f"{state}: names", set(os.listdir(goal)) == folders | {"a", "b", "l"})
        check(f"{state}: link", os.readlink(f"{goal}/l") == "a")
        check(f"{state}: modes", [os.stat(f"{goal}/{n}").st_mode for n in ("a", "b", "f0001")] == [0o100644, 0o100750, 0o40700])
        with open(f"{goal}/a", "rb") as small, open(f"{goal}/b", "rb") as large:
            check(f"{state}: files", small.read() == b"xxxxx" and large.read() == sequence(600000))
        inner = set()
        for name in folders:
            for file in os.listdir(f"{goal}/{name}"):
                with open(f"{goal}/{name}/{file}", "rb") as content:
                    inner.add((file, content.read()))
        check(f"{state}: files in folders", inner == {("n", b"xxxxx")} and all(len(os.listdir(f"{goal}/{n}")) == 1 for n in folders))


def check_disk(path, disk):
    """The store of test/image.f90: values of these sizes, which are the starts of one sequence, and a map."""
    fill_disk(path, disk)
    values = sequence(9000000)
    store = Disk(disk, b"pppp")
    check("both start records say the same", store.are_equal)
    check("the recovery key opens the same store", open_lock(disk, 2, b"r" * 32) == store.key)
    for k, size in enumerate((0, 70000, 600000, 9000000)):
        kind, rest = store.names[b"n%d" % (k + 1)]
        check(f"value of {size} bytes", kind == INLINE and number(rest, 0) == 1 and store.get(rest[8:40]) == values[:size])
    content = values
    _, rest = store.names[b"n4"]
    parts = [sha(part) for part in pieces(content)]
    stored = store.found.get(rest[8:40])
    record = stored.list if isinstance(stored, Pieces) else read_record(*stored[:2])
    check(f"{len(parts)} pieces end where the format says", len(parts) > 1 and [record[k:k + 32] for k in range(0, len(record), 40)] == parts)
    _, rest = store.names[b"nm"]
    entries = {b"n%04d" % k + b"-" * (k % 7 * 150): (INLINE, numbers(k)) for k in range(1, 3001)}
    check("map", {key: (kind, value) for key, kind, value in read_map(rest[8:40], store.get)} == entries)
    check("the same map has the same hash", make_map(entries, sha) == rest[8:40])


def stress_content(i, length):
    """What app/stress.f90 writes as its content i."""
    def turn(x):
        x ^= x << 13 & 0xFFFFFFFFFFFFFFFF
        x ^= x >> 7
        return x ^ x << 17 & 0xFFFFFFFFFFFFFFFF
    x = turn(turn(turn(i ^ 0x5555555555555555)))
    size, numbers_ = length // 2 + (x >> 8) % (length + 1), []
    for _ in range(0, size, 16):
        x = turn(x)
        numbers_.append(x)
    letters = struct.pack(f"<{len(numbers_)}Q", *numbers_).hex().translate(str.maketrans("0123456789abcdef", "etaoinshrdlucmf "))
    return letters.encode()[:size]


def check_stress(path, length):
    """An open store in a file, written by app/stress.f90 and perhaps killed while it did."""
    with open(path, "rb") as file:
        store = Disk(file)
        count = number(store.get(store.names[b"count"][1][8:40]), 0) if store.names else 0
        chosen = sorted({1 + int.from_bytes(sha(numbers(k)), "little") % count for k in range(300)} | set(range(max(1, count - 50), count + 1))) if count else []
        wrong, layers = 0, store.get(store.names[b"pages"][1][8:40]) if store.names else b""
        for i in chosen:
            content = stress_content(i, length)
            try:
                wrong += store.get(sha(content)) != content
                wrong += find_in_layers(layers, content[:80], store.get) != (HASH, sha(content) + numbers(len(content)))
            except (Damaged, KeyError):
                wrong += 1
        check(f"{len(chosen)} of {count} contents and their addresses in {len(layers) // 40} layers", count > 0 and wrong == 0)


if __name__ == "__main__":
    if sys.argv[1:] == ["check"]:
        with tempfile.TemporaryDirectory() as work:
            check_envelope(work)
            check_pieces()
            check_map()
            check_index(work)
            check_log(work)
            check_start(work)
            check_example()
        sys.exit(check.failed > 0)
    elif len(sys.argv) == 3 and sys.argv[1] == "example":
        example(sys.argv[2])
    elif len(sys.argv) == 3 and sys.argv[1] == "show":
        for domain in sorted(os.listdir(f"{sys.argv[2]}/domains")):
            print(show(sys.argv[2], domain) if domain != "0000000000000002" else show(sys.argv[2], domain, EXAMPLE_KEY))
    elif len(sys.argv) == 3 and sys.argv[1] == "disk":
        with tempfile.TemporaryFile() as disk:
            check_disk(sys.argv[2], disk)
        sys.exit(check.failed > 0)
    elif len(sys.argv) == 4 and sys.argv[1] == "stress":
        check_stress(sys.argv[2], int(sys.argv[3]))
        sys.exit(check.failed > 0)
    elif len(sys.argv) == 4 and sys.argv[1] == "rescue":
        with tempfile.TemporaryDirectory() as work:
            check_rescue(sys.argv[2], sys.argv[3], work)
        sys.exit(check.failed > 0)
    else:
        sys.exit(__doc__)
