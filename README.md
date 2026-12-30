# sml-sqlite

[![CI](https://github.com/sjqtentacles/sml-sqlite/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-sqlite/actions/workflows/ci.yml)

Pure [Standard ML](https://en.wikipedia.org/wiki/Standard_ML) reader for the
**SQLite database file format** — with **zero dependencies**. It parses a real,
`sqlite3`-produced `.db` file (no FFI, no C library) and answers a small subset
of SQL over it. Builds and tests cleanly under both [MLton](http://mlton.org/)
and [Poly/ML](https://www.polyml.org/).

## Overview

[SQLite](https://www.sqlite.org/fileformat2.html) stores an entire database in
one file with a well-documented on-disk format. This library implements the
read path of that format, from the ground up:

- **Database header** — the 100-byte file header, including the magic string
  `SQLite format 3\0`, the page size, and the text encoding.
- **SQLite native varint** — a 1-to-9 byte **big-endian** variable-length
  integer where the high bit of each byte signals continuation and the 9th
  byte (if present) contributes all 8 of its bits. This is SQLite's *own*
  format and is **not** protobuf LEB128; it is implemented here from scratch.
- **Table b-tree pages** — leaf (`0x0d`) and interior (`0x05`) table pages: the
  page header, the cell-pointer array, and recursive traversal of interior
  pages down to the leaves.
- **Record (serial type) codec** — `NULL`, `int8/16/24/32/48/64` (big-endian
  two's complement), the constant integers `0` and `1`, IEEE-754 `float64`,
  `blob`, and `text`.
- **Schema & affinity** — the `sqlite_master` catalogue is read to discover
  tables, their root pages, and their `CREATE TABLE` text; column affinity is
  applied when decoding rows. The `CREATE TABLE` text is tokenised, so
  comments, quoted names and table-level constraints are understood, and a row
  written before `ALTER TABLE ... ADD COLUMN` gets the column's `DEFAULT`.
  Affinity matters: SQLite stores `3.0` in a `REAL`
  column as the integer `3`, and an `INTEGER PRIMARY KEY` column is stored as
  `NULL` with the value taken from the row's `rowid`. Both are handled.

Bytes are read with `BinIO`/`Word8Vector`; integers that may exceed 32 bits
(varints, rowids, 64-bit serial types) use `IntInf`/`LargeInt`, and bit work
goes through `Word`/`Word8`.

## Scope

This is a focused, honest subset — the priority is correctly decoding a real
single-file database, not reimplementing all of SQLite:

- **Reads**: table b-tree leaf/interior pages, the full record codec, UTF-8
  text (encoding 1).
- **`query`** understands `SELECT * FROM t` and `SELECT c1, c2 FROM t`
  (case-insensitive keywords, optional trailing `;`, column projection and
  reordering). No `WHERE`, `JOIN`, ordering, or aggregates: any further clause
  raises `Db`. Names ignore ASCII case and may be quoted.
- **`exec`** is an *in-memory* statement executor for `CREATE TABLE` and
  `INSERT ... VALUES (...)`. A duplicate table, an unknown column or the wrong
  number of values raises `Db`. It mutates the model and returns a new `db` so
  that writes round-trip back through this library's own reader. It does **not**
  serialise to SQLite file bytes — there is no byte-level *writer*.
- **Not handled**: index b-trees, overflow pages (large rows), the freelist,
  WAL/journal files, and non-UTF-8 encodings. Opening a UTF-16 database raises
  `Db`. Virtual tables, `WITHOUT ROWID` tables, `VIRTUAL` generated columns and
  tables with a row that spills onto an overflow page do not stop a file from
  opening, but querying one raises `Db`.

## Install

Using [smlpkg](https://github.com/diku-dk/smlpkg):

```sh
smlpkg add github.com/sjqtentacles/sml-sqlite
smlpkg sync
```

Then add the library to your MLB file:

```
$(SML_LIB)/basis/basis.mlb
lib/github.com/sjqtentacles/sml-sqlite/sources.mlb
```

## Usage

```sml
(* open a real .db file produced by the sqlite3 CLI *)
val db = Db.openFile "test/fixtures/users.db"

val () = print (Int.toString (Db.pageSize db) ^ "\n")        (* 512 *)
val cols = Db.columns db "users"                             (* ["id","name","score"] *)

(* SELECT * FROM users  ->  a list of rows (each a value list) *)
val rows = Db.query db "SELECT * FROM users"
(* [ [Int 1, Text "alice", Real 1.5],
     [Int 2, Text "bob",   Real 2.25],
     [Int 3, Text "carol", Real 3.0] ] *)

(* projection / reordering *)
val r2 = Db.query db "SELECT score, id FROM users"

(* the in-memory writer model: build a table and read it back *)
val mdb = Db.exec (Db.exec Db.empty
            "CREATE TABLE pets (id INTEGER, name TEXT, weight REAL)")
            "INSERT INTO pets VALUES (1, 'rex', 12.5)"
val pets = Db.query mdb "SELECT * FROM pets"                  (* [[Int 1, Text "rex", Real 12.5]] *)
```

The signature exposes:

```sml
signature DB =
sig
  datatype value =
      Null
    | Int  of LargeInt.int
    | Real of real
    | Text of string
    | Blob of Word8Vector.vector
  type row = value list
  type db
  exception Db of string

  val openFile  : string -> db
  val openBytes : Word8Vector.vector -> db
  val empty     : db
  val pageSize  : db -> int
  val tables    : db -> string list
  val columns   : db -> string -> string list
  val query     : db -> string -> row list
  val exec      : db -> string -> db

  structure Varint :
  sig
    val encode : IntInf.int -> Word8Vector.vector
    val decode : Word8Vector.vector * int -> IntInf.int * int
  end
end
```

`Db` is raised (with a message) on a malformed, truncated or unsupported file, an
unknown table/column, or an unparseable statement.

### The SQLite varint

SQLite's varint is a big-endian, self-delimiting integer of 1 to 9 bytes:

- For the first 8 bytes, the low 7 bits carry data, most-significant group
  first, and the high bit (`0x80`) means "another byte follows".
- If a 9th byte is reached, **all 8** of its bits are data (so a full 64-bit
  value always fits in 9 bytes).

```sml
Db.Varint.encode 0        (* [0x00] *)
Db.Varint.encode 127      (* [0x7F] *)
Db.Varint.encode 128      (* [0x81, 0x00] *)
Db.Varint.encode 16384    (* [0x81, 0x80, 0x00] *)
(* 2^64 - 1 -> nine 0xFF bytes; 2^56 -> 0x80 0xC0 80 80 80 80 80 80 00 *)
```

These vectors are checked in the test suite against bytes produced by the real
`sqlite3` CLI (for example, a row inserted with `rowid = 2^56` stores exactly
`80 C0 80 80 80 80 80 80 00` on disk).

## Example

`make example` runs [`examples/demo.sml`](examples/demo.sml), which reads the
checked-in fixture and exercises the codecs.

Running `make example` prints:

```
SQLite native varint (big-endian, high-bit = continuation):
             0 = 00
             1 = 01
           127 = 7F
           128 = 8100
           300 = 822C
         16384 = 818000
  72057594037927936 = 80C080808080808000
  18446744073709551615 = FFFFFFFFFFFFFFFFFF

Reading test/fixtures/users.db:
  page size : 512
  tables    : users
  columns   : id, name, score

  SELECT * FROM users
  1 | 'alice' | 1.50
  2 | 'bob' | 2.25
  3 | 'carol' | 3.00

  SELECT name, score FROM users
  'alice' | 1.50
  'bob' | 2.25
  'carol' | 3.00

In-memory exec (CREATE TABLE + INSERT), read back by query:
  SELECT * FROM pets
  1 | 'rex' | 12.50
  2 | 'milo' | 4.00
```

## Testing

The suite follows strict TDD: the signature and reference vectors were written
before the implementation. The fixtures under [`test/fixtures/`](test/fixtures)
are **real databases produced by the `sqlite3` CLI** and committed to the repo,
so the tests read the on-disk bytes and never need `sqlite3` at test time. They
were created with:

```sh
sqlite3 test/fixtures/users.db \
  "PRAGMA page_size=512; CREATE TABLE users(id INTEGER, name TEXT, score REAL);
   INSERT INTO users VALUES(1,'alice',1.5),(2,'bob',2.25),(3,'carol',3.0);"
```

`schema.db`, `quoted.db`, `overflow.db`, `utf16.db`, `virtual.db` and
`partial.db` were written by SQLite 3.51.2 (through Python's `sqlite3` module), also with `page_size=512`,
from this SQL:

```sql
-- schema.db
CREATE TABLE kv(key TEXT, value TEXT);
INSERT INTO kv VALUES('a','b');
CREATE TABLE negid(id INTEGER PRIMARY KEY, n);
INSERT INTO negid VALUES(-9223372036854775808,4),(-1,5),(9223372036854775807,6);
CREATE TABLE aff(x REAL CONSTRAINT pos CHECK (x>0), y REAL REFERENCES points(z) ON DELETE SET DEFAULT, z INTEGER);
INSERT INTO aff VALUES(3.0,4.0,5);
CREATE TABLE key1(id INTEGER, name TEXT, PRIMARY KEY(id));
INSERT INTO key1 VALUES(7,'a');
CREATE TABLE key2(id INTEGER PRIMARY  
  KEY, name TEXT);
INSERT INTO key2 VALUES(8,'b');
CREATE TABLE key3(id INTEGER PRIMARY KEY DESC, name TEXT);
INSERT INTO key3 VALUES(NULL,'c');
CREATE TABLE key4(id INTEGER, name TEXT, PRIMARY KEY(id, name));
INSERT INTO key4 VALUES(NULL,'d');
CREATE TABLE gen(a INTEGER, v INTEGER AS (a+1), s INTEGER GENERATED ALWAYS AS (a*2) STORED, b REAL);
INSERT INTO gen(a,b) VALUES(3,4.0);
CREATE TABLE dflt(a INTEGER);
INSERT INTO dflt VALUES(1);
ALTER TABLE dflt ADD COLUMN c INTEGER DEFAULT 7;
ALTER TABLE dflt ADD COLUMN d TEXT DEFAULT 'it''s';
ALTER TABLE dflt ADD COLUMN e REAL DEFAULT -2;
ALTER TABLE dflt ADD COLUMN f TEXT DEFAULT 1.50;
ALTER TABLE dflt ADD COLUMN g DEFAULT (x'00FF');
ALTER TABLE dflt ADD COLUMN h;
INSERT INTO dflt VALUES(2,NULL,'z',1.5,'q',NULL,9);

-- quoted.db
CREATE TABLE odd(
  -- the id
  id INTEGER PRIMARY KEY, /* a, b */
  "first name" TEXT DEFAULT 'x,(y',
  [b,c] REAL);
INSERT INTO odd VALUES(1,'a',2.0);

-- overflow.db (the second row spills; 'a' x 440 stands for 440 letters)
CREATE TABLE t(a TEXT);
INSERT INTO t VALUES('a' x 440), ('b' x 478);

-- utf16.db
PRAGMA encoding='UTF-16le';
CREATE TABLE t(a TEXT);
INSERT INTO t VALUES('hi');

-- virtual.db
CREATE TABLE t(a REAL);
INSERT INTO t VALUES(3.0);
CREATE VIRTUAL TABLE f USING fts5(body);
INSERT INTO f VALUES('hello');

-- partial.db (two of its four tables cannot be decoded)
CREATE TABLE ok(a INTEGER);
INSERT INTO ok VALUES(1);
CREATE TABLE spill(a TEXT);
INSERT INTO spill VALUES('a' x 440), ('b' x 478);
CREATE TABLE odd(a INTEGER);
INSERT INTO odd VALUES(1);
ALTER TABLE odd ADD COLUMN c INTEGER DEFAULT (CAST('5' AS INTEGER));
CREATE TABLE zero(a INTEGER);
INSERT INTO zero VALUES(1);
ALTER TABLE zero ADD COLUMN r REAL DEFAULT -0.0;
```

Coverage includes hand-checked SQLite varint vectors and round trips (including
the 9-byte boundary and `2^64 - 1`), the file header and page size, the full
serial-type codec (`int8/16/24/32/48/64`, `float64`, `blob`, `text`, `NULL`),
`INTEGER PRIMARY KEY` rowid aliasing, `REAL`-affinity integer storage, interior
b-tree traversal across a multi-page (200-row) table, `CREATE TABLE` forms,
unsupported and corrupt files, SQL projection, rejected SQL, and the in-memory
`exec` round-trip.

```sh
make test        # MLton
make test-poly   # Poly/ML
```

Both compilers report `137 passed, 0 failed`, with byte-identical output.

## Layout

```
lib/github.com/sjqtentacles/sml-sqlite/
  sqlite.sig      signature DB
  sqlite.sml      structure Db :> DB (header, varint, b-tree, record codec, SQL)
  sources.mlb     library sources
test/             harness + tests + checked-in .db fixtures
examples/demo.sml deterministic demo
```

## License

MIT.
