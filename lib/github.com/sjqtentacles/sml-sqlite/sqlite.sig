(* sqlite.sig - a pure-SML reader for the SQLite database file format.

   This library parses a real, sqlite3-produced ".db" file (the on-disk
   format: 100-byte header, page size, table b-tree pages, the record
   "serial type" codec, and SQLite's native varint) and answers a small
   subset of SQL over it.

   Scope (see README for the full statement):
     - Reads table b-tree pages (leaf 0x0d and interior 0x05); index pages
       are not handled, and querying a table with a row that spills onto
       overflow pages raises [Db].
     - Text encoding is UTF-8 (encoding 1); a UTF-16 database raises [Db].
     - Virtual and WITHOUT ROWID tables are listed, but querying one raises
       [Db], as does selecting a VIRTUAL generated column.
     - [query] understands `SELECT * FROM t` and `SELECT a, b FROM t`, and
       raises [Db] on any further clause.
     - Table and column names compare without regard to ASCII case.
     - [exec] is an in-memory statement executor (CREATE TABLE / INSERT)
       that mutates the model and returns a new [db]; it does NOT serialise
       back to SQLite file bytes. It exists so writes round-trip through this
       library's own reader. *)
signature DB =
sig
  (* A single decoded column value, mirroring SQLite's storage classes. *)
  datatype value =
      Null
    | Int  of LargeInt.int
    | Real of real
    | Text of string
    | Blob of Word8Vector.vector

  type row = value list

  (* An opened database: a page size plus the decoded tables. *)
  type db

  (* Raised on a malformed/unsupported file or an unparseable statement,
     with a human-readable explanation. *)
  exception Db of string

  (* Open and fully parse a .db file from disk. *)
  val openFile  : string -> db

  (* Open and fully parse an in-memory image of a .db file. *)
  val openBytes : Word8Vector.vector -> db

  (* An empty in-memory database (no tables) for use with [exec]. *)
  val empty     : db

  (* The database page size in bytes (4096 for [empty]/in-memory dbs). *)
  val pageSize  : db -> int

  (* The names of the user tables, in catalogue order. *)
  val tables    : db -> string list

  (* The column names of a table (raises [Db] if the table is unknown). *)
  val columns   : db -> string -> string list

  (* Run a SELECT.  Supported: `SELECT * FROM t` and `SELECT c1, c2 FROM t`
     (case-insensitive keywords, optional trailing `;`). *)
  val query     : db -> string -> row list

  (* Execute one simple statement against the in-memory model, returning the
     updated database.  Supported: `CREATE TABLE [IF NOT EXISTS] t (col TYPE,
     ...)` and `INSERT INTO t [ (cols) ] VALUES (lit, ...), ...`.  Raises [Db]
     if the table already exists, a column is unknown, or a row has the wrong
     number of values. *)
  val exec      : db -> string -> db

  (* The SQLite native varint codec, exposed for testing.  [encode] takes a
     value in [0, 2^64) (negatives are reinterpreted as unsigned 64-bit) and
     returns its 1..9 byte big-endian encoding.  [decode] reads from the
     given offset and returns the value plus the number of bytes consumed;
     it raises [Db] if the varint runs past the end of the vector. *)
  structure Varint :
  sig
    val encode : IntInf.int -> Word8Vector.vector
    val decode : Word8Vector.vector * int -> IntInf.int * int
  end
end
