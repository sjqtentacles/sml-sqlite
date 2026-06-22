structure Tests =
struct
  open Harness

  (* ---------------------------------------------------------------- *)
  (* helpers                                                          *)
  (* ---------------------------------------------------------------- *)

  fun bytes (xs : int list) : Word8Vector.vector =
    Word8Vector.fromList (List.map Word8.fromInt xs)

  fun vecToInts (v : Word8Vector.vector) : int list =
    Word8Vector.foldr (fn (b, acc) => Word8.toInt b :: acc) [] v

  fun checkBytes name (expected, actual) =
    if expected = actual then check name true
    else
      let fun show v = "[" ^ String.concatWith ","
                         (List.map Int.toString (vecToInts v)) ^ "]"
      in print ("    expected " ^ show expected ^ " but got "
                ^ show actual ^ "\n"); check name false
      end

  (* value / row comparison (reals with an epsilon) *)
  fun realClose (a, b) = Real.abs (a - b) < 1.0E~9
  fun valueEq (Db.Null, Db.Null)       = true
    | valueEq (Db.Int a,  Db.Int b)    = a = b
    | valueEq (Db.Real a, Db.Real b)   = realClose (a, b)
    | valueEq (Db.Text a, Db.Text b)   = a = b
    | valueEq (Db.Blob a, Db.Blob b)   = a = b
    | valueEq _                        = false
  fun rowEq (a, b) = length a = length b andalso ListPair.allEq valueEq (a, b)
  fun rowsEq (a, b) = length a = length b andalso ListPair.allEq rowEq (a, b)

  fun valueToString Db.Null      = "Null"
    | valueToString (Db.Int n)   = "Int " ^ LargeInt.toString n
    | valueToString (Db.Real r)  = "Real " ^ Real.toString r
    | valueToString (Db.Text s)  = "Text \"" ^ s ^ "\""
    | valueToString (Db.Blob v)  =
        "Blob [" ^ String.concatWith "," (List.map Int.toString (vecToInts v)) ^ "]"
  fun rowToString r = "[" ^ String.concatWith ", " (List.map valueToString r) ^ "]"
  fun rowsToString rs = "[" ^ String.concatWith "; " (List.map rowToString rs) ^ "]"

  fun checkRows name (expected, actual) =
    if rowsEq (expected, actual) then check name true
    else (print ("    expected " ^ rowsToString expected ^ "\n"
                 ^ "    but got  " ^ rowsToString actual ^ "\n");
          check name false)

  fun blob xs = Db.Blob (bytes xs)

  (* ---------------------------------------------------------------- *)
  fun runAll () =
    let
      (* =============================================================
         SQLite native varint (1..9 byte big-endian, high-bit = more)
         ============================================================= *)
      val () = section "sqlite varint - hand-checked vectors"

      fun encInt (n : int) = Db.Varint.encode (IntInf.fromInt n)
      val () = checkBytes "encode 0      -> [0x00]"        (bytes [0x00], encInt 0)
      val () = checkBytes "encode 1      -> [0x01]"        (bytes [0x01], encInt 1)
      val () = checkBytes "encode 127    -> [0x7F]"        (bytes [0x7F], encInt 127)
      val () = checkBytes "encode 128    -> [0x81,0x00]"   (bytes [0x81, 0x00], encInt 128)
      val () = checkBytes "encode 0x4000 -> [0x81,0x80,0x00]"
                 (bytes [0x81, 0x80, 0x00], encInt 16384)
      val () = checkBytes "encode 300    -> [0x82,0x2C]"   (bytes [0x82, 0x2C], encInt 300)
      (* 9-byte form: unsigned 0xFFFFFFFFFFFFFFFF -> nine 0xFF bytes *)
      val u64max = IntInf.- (IntInf.<< (1, 0w64), 1)
      val () = checkBytes "encode 2^64-1 -> nine 0xFF"
                 (bytes [0xFF,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF],
                  Db.Varint.encode u64max)
      (* 2^56 is the smallest value that needs the 9-byte form.  Per SQLite's
         putVarint: p[8]=v&0xff; v>>=8; for i=7..0 p[i]=(v&0x7f)|0x80; v>>=7.
         For 2^56 that yields 0x80 0xC0 then six 0x80 then 0x00. *)
      val () = checkBytes "encode 2^56   -> 9 bytes (boundary)"
                 (bytes [0x80,0xC0,0x80,0x80,0x80,0x80,0x80,0x80,0x00],
                  Db.Varint.encode (IntInf.<< (1, 0w56)))

      val () = section "sqlite varint - decode"
      fun decVal v = #1 (Db.Varint.decode (v, 0))
      fun decLen v = #2 (Db.Varint.decode (v, 0))
      val () = checkBool "decode [0x00] value"   (true, decVal (bytes [0x00]) = 0)
      val () = checkBool "decode [0x7F] value"   (true, decVal (bytes [0x7F]) = 127)
      val () = checkBool "decode [0x81,0x00]"    (true, decVal (bytes [0x81,0x00]) = 128)
      val () = checkInt  "decode [0x81,0x00] len" (2, decLen (bytes [0x81,0x00]))
      val () = checkBool "decode [0x81,0x80,0x00]" (true, decVal (bytes [0x81,0x80,0x00]) = 16384)
      val () = checkBool "decode nine 0xFF -> 2^64-1"
                 (true, decVal (bytes [0xFF,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF]) = u64max)
      val () = checkInt  "decode nine 0xFF len" (9,
                 decLen (bytes [0xFF,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF,0xFF]))
      (* decode reads from an arbitrary offset and stops at its own end *)
      val () = checkBool "decode value at pos 2 = 128"
                 (true, #1 (Db.Varint.decode (bytes [0xFF,0xFF,0x81,0x00], 2)) = 128)

      val () = section "sqlite varint - round trips"
      fun roundTrip n =
        let val v = Db.Varint.encode (IntInf.fromInt n)
            val (d, _) = Db.Varint.decode (v, 0)
        in check ("round-trip " ^ Int.toString n) (d = IntInf.fromInt n) end
      val () = List.app roundTrip
                 [0, 1, 2, 127, 128, 129, 255, 256, 16383, 16384, 16385,
                  2097151, 2097152, 1000000, 123456789]
      val () = check "round-trip 2^60"
                 (let val n = IntInf.<< (1, 0w60)
                      val (d, _) = Db.Varint.decode (Db.Varint.encode n, 0)
                  in d = n end)
      val () = check "round-trip 2^64-1"
                 (let val (d, _) = Db.Varint.decode (Db.Varint.encode u64max, 0)
                  in d = u64max end)

      (* =============================================================
         Reading a real sqlite3-produced file: users.db
         CREATE TABLE users(id INTEGER, name TEXT, score REAL)
         INSERT (1,'alice',1.5),(2,'bob',2.25),(3,'carol',3.0)
         ============================================================= *)
      val () = section "openFile users.db - header & schema"
      val udb = Db.openFile "test/fixtures/users.db"
      val () = checkInt "users.db page size = 512" (512, Db.pageSize udb)
      val () = checkStringList "users.db tables" (["users"], Db.tables udb)
      val () = checkStringList "users columns"
                 (["id", "name", "score"], Db.columns udb "users")

      val () = section "query users.db"
      val () = checkRows "SELECT * FROM users"
                 ([ [Db.Int 1, Db.Text "alice", Db.Real 1.5],
                    [Db.Int 2, Db.Text "bob",   Db.Real 2.25],
                    [Db.Int 3, Db.Text "carol", Db.Real 3.0] ],
                  Db.query udb "SELECT * FROM users")
      val () = checkRows "SELECT name FROM users"
                 ([ [Db.Text "alice"], [Db.Text "bob"], [Db.Text "carol"] ],
                  Db.query udb "SELECT name FROM users")
      val () = checkRows "SELECT score, id FROM users (projection/reorder)"
                 ([ [Db.Real 1.5,  Db.Int 1],
                    [Db.Real 2.25, Db.Int 2],
                    [Db.Real 3.0,  Db.Int 3] ],
                  Db.query udb "SELECT score, id FROM users")
      (* case-insensitive keywords + trailing semicolon *)
      val () = checkRows "select * from users; (lowercase + ;)"
                 (Db.query udb "SELECT * FROM users",
                  Db.query udb "select * from users;")

      (* =============================================================
         types.db: serial-type coverage + rowid-alias + blobs + NULL
         CREATE TABLE t(id INTEGER PRIMARY KEY, n INTEGER, data BLOB, note TEXT)
         ============================================================= *)
      val () = section "query types.db - serial types"
      val tdb = Db.openFile "test/fixtures/types.db"
      val () = checkStringList "types columns"
                 (["id", "n", "data", "note"], Db.columns tdb "t")
      val () = checkRows "SELECT * FROM t"
                 ([ [Db.Int 1, Db.Int 256,          blob [0xDE,0xAD,0xBE,0xEF], Db.Text "hi"],
                    [Db.Int 2, Db.Int (~42),        Db.Null,                    Db.Text "world"],
                    [Db.Int 3, Db.Int 100000000000, blob [0x00],                Db.Text ""] ],
                  Db.query tdb "SELECT * FROM t")

      (* =============================================================
         big.db: 200 rows, page_size 512 -> multi-page b-tree with an
         INTERIOR root page (0x05).  Exercises tree traversal.
         ============================================================= *)
      val () = section "query big.db - interior b-tree traversal"
      val bdb = Db.openFile "test/fixtures/big.db"
      val bigRows = Db.query bdb "SELECT * FROM nums"
      val () = checkInt "big.db row count = 200" (200, length bigRows)
      val () = checkRows "big.db first row"
                 ([[Db.Int 1, Db.Text "row1"]], [List.hd bigRows])
      val () = checkRows "big.db row 100"
                 ([[Db.Int 100, Db.Text "row100"]], [List.nth (bigRows, 99)])
      val () = checkRows "big.db last row"
                 ([[Db.Int 200, Db.Text "row200"]], [List.last bigRows])
      val () = check "big.db keys are 1..200 in order"
                 (List.tabulate (200, fn i => i + 1)
                  = List.map (fn (Db.Int n :: _) => LargeInt.toInt n | _ => ~1) bigRows)

      (* =============================================================
         exec: in-memory writer model round-trips through our reader.
         ============================================================= *)
      val () = section "exec - in-memory round-trip"
      val db0 = Db.empty
      val db1 = Db.exec db0 "CREATE TABLE pets (id INTEGER, name TEXT, weight REAL)"
      val db2 = Db.exec db1 "INSERT INTO pets VALUES (1, 'rex', 12.5)"
      val db3 = Db.exec db2 "INSERT INTO pets VALUES (2, 'milo', 4.0)"
      val () = checkStringList "exec tables" (["pets"], Db.tables db3)
      val () = checkStringList "exec columns" (["id","name","weight"], Db.columns db3 "pets")
      val () = checkRows "exec SELECT * FROM pets"
                 ([ [Db.Int 1, Db.Text "rex",  Db.Real 12.5],
                    [Db.Int 2, Db.Text "milo", Db.Real 4.0] ],
                  Db.query db3 "SELECT * FROM pets")
      val () = checkRows "exec projection SELECT name FROM pets"
                 ([ [Db.Text "rex"], [Db.Text "milo"] ],
                  Db.query db3 "SELECT name FROM pets")
      (* NULL, negative ints, blobs through the writer model *)
      val db4 = Db.exec db3 "CREATE TABLE misc (a INTEGER, b BLOB, c TEXT)"
      val db5 = Db.exec db4 "INSERT INTO misc VALUES (-7, x'00FF', NULL)"
      val () = checkRows "exec NULL/blob/negative round-trip"
                 ([ [Db.Int (~7), blob [0x00, 0xFF], Db.Null] ],
                  Db.query db5 "SELECT * FROM misc")

      val () = section "errors"
      val () = checkRaises "openFile on missing file raises"
                 (fn () => Db.openFile "test/fixtures/does-not-exist.db")
      val () = checkRaises "query unknown table raises"
                 (fn () => Db.query udb "SELECT * FROM nope")
      val () = checkRaises "query unknown column raises"
                 (fn () => Db.query udb "SELECT bogus FROM users")
    in () end

  fun run () = (reset (); runAll (); Harness.run ())
end
