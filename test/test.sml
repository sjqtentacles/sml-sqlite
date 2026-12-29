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

      (* raises [Db] specifically: a raw Subscript or Overflow, or a value,
         is a failure *)
      fun checkDb name thunk =
        check name ((ignore (thunk ()); false) handle Db.Db _ => true | _ => false)

      (* =============================================================
         schema.db, quoted.db: one table per schema form (SQL in the README)
         ============================================================= *)
      val () = section "schema.db - CREATE TABLE forms"
      fun fileCheck file (table, cols, rows) =
        let
          val sdb = Db.openFile ("test/fixtures/" ^ file)
        in
          checkStringList (table ^ " columns") (cols, Db.columns sdb table);
          checkRows (table ^ " rows") (rows, Db.query sdb ("SELECT * FROM " ^ table))
        end
        handle Db.Db m => check (table ^ ": " ^ m) false
      val sdbCheck = fileCheck "schema.db"
      val min64 = ~ (IntInf.<< (1, 0w63))
      val () = sdbCheck ("kv", ["key", "value"], [[Db.Text "a", Db.Text "b"]])
      val () = sdbCheck ("negid", ["id", "n"],
                 [[Db.Int min64, Db.Int 4], [Db.Int ~1, Db.Int 5],
                  [Db.Int (~1 - min64), Db.Int 6]])
      val () = sdbCheck ("aff", ["x", "y", "z"], [[Db.Real 3.0, Db.Real 4.0, Db.Int 5]])
      val () = sdbCheck ("key1", ["id", "name"], [[Db.Int 7, Db.Text "a"]])
      val () = sdbCheck ("key2", ["id", "name"], [[Db.Int 8, Db.Text "b"]])
      (* neither of these keys aliases the rowid, so NULL is the real value *)
      val () = sdbCheck ("key3", ["id", "name"], [[Db.Null, Db.Text "c"]])
      val () = sdbCheck ("key4", ["id", "name"], [[Db.Null, Db.Text "d"]])
      val () = fileCheck "quoted.db" ("odd", ["id", "first name", "b,c"],
                 [[Db.Int 1, Db.Text "a", Db.Real 2.0]])
      (* the first row predates every column but [a] *)
      val () = sdbCheck ("dflt", ["a", "c", "d", "e", "f", "g", "h"],
                 [[Db.Int 1, Db.Int 7, Db.Text "it's", Db.Real ~2.0, Db.Text "1.50",
                   blob [0x00, 0xFF], Db.Null],
                  [Db.Int 2, Db.Null, Db.Text "z", Db.Real 1.5, Db.Text "q",
                   Db.Null, Db.Int 9]])
      fun sdbQuery q () = Db.query (Db.openFile "test/fixtures/schema.db") q
      fun checkQuery name (rows, q) =
        checkRows name (rows, sdbQuery q () handle Db.Db m => [[Db.Text ("Db: " ^ m)]])
      val () = checkRows "quoted names in SELECT"
                 ([[Db.Real 2.0, Db.Text "a"]],
                  Db.query (Db.openFile "test/fixtures/quoted.db")
                    "SELECT [b,c], \"first name\" FROM `odd`" handle Db.Db _ => [])
      val () = checkQuery "columns after a virtual one"
                 ([[Db.Int 3, Db.Int 6, Db.Real 4.0]], "SELECT a, s, b FROM gen")
      val () = checkDb "a virtual column raises Db" (sdbQuery "SELECT v FROM gen")
      val () = checkDb "SELECT * over a virtual column raises Db" (sdbQuery "SELECT * FROM gen")

      val () = section "files outside the supported subset"
      val () = checkDb "overflow row low on its page raises Db"
                 (fn () => Db.query (Db.openFile "test/fixtures/overflow.db") "SELECT * FROM t")
      val () = checkDb "UTF-16 database raises Db"
                 (fn () => Db.openFile "test/fixtures/utf16.db")
      fun vdb () = Db.openFile "test/fixtures/virtual.db"
      val () = checkRows "ordinary table beside a virtual one"
                 ([[Db.Real 3.0]],
                  Db.query (vdb ()) "SELECT * FROM t" handle _ => [])
      val () = check "virtual table is listed"
                 (List.exists (fn t => t = "f") (Db.tables (vdb ())) handle _ => false)
      val () = checkDb "querying a virtual table raises Db"
                 (fn () => Db.query (vdb ()) "SELECT * FROM f")
      val () = checkDb "querying a WITHOUT ROWID table raises Db"
                 (fn () => Db.query (vdb ()) "SELECT * FROM f_config" before ignore (Db.tables (vdb ())))

      (* a table that cannot be decoded does not take the others with it *)
      fun partial q () = Db.query (Db.openFile "test/fixtures/partial.db") q
      val () = checkRows "table beside undecodable ones"
                 ([[Db.Int 1]], partial "SELECT * FROM ok" () handle _ => [])
      val () = checkStringList "undecodable tables keep their columns"
                 (["a", "c"], Db.columns (Db.openFile "test/fixtures/partial.db") "odd"
                              handle _ => [])
      val () = checkDb "table with an overflow row raises Db when queried"
                 (partial "SELECT * FROM spill")
      val () = checkDb "table needing an unsupported DEFAULT raises Db when queried"
                 (partial "SELECT * FROM odd")
      val () = check "a REAL column's DEFAULT -0.0 reads as positive zero"
                 ((case partial "SELECT r FROM zero" () of
                       [[Db.Real r]] => Real.== (r, 0.0) andalso not (Real.signBit r)
                     | _ => false) handle _ => false)

      val () = section "corrupt files raise Db"
      val slurp = fn path =>
        let val ins = BinIO.openIn path
            val v = BinIO.inputAll ins
        in BinIO.closeIn ins; v end
      val bigImage = slurp "test/fixtures/big.db"
      fun patch edits =
        Word8Vector.mapi
          (fn (i, b) => case List.find (fn (j, _) => i = j) edits of
                            SOME (_, x) => Word8.fromInt x | NONE => b)
          bigImage
      fun badOpen name v = checkDb name (fn () => Db.openBytes v)
      fun byte i = Word8.toInt (Word8Vector.sub (bigImage, i))
      val () = badOpen "magic followed by zeros"
                 (Word8Vector.concat [Byte.stringToBytes "SQLite format 3\^@",
                                      Word8Vector.tabulate (84, fn _ => 0w0)])
      val () = badOpen "99-byte file" (Word8Vector.tabulate (99, fn _ => 0w0))
      val () = badOpen "header only"
                 (Word8VectorSlice.vector (Word8VectorSlice.slice (bigImage, 0, SOME 100)))
      val () = badOpen "truncated in the middle"
                 (Word8VectorSlice.vector (Word8VectorSlice.slice (bigImage, 0, SOME 1000)))
      val () = badOpen "page size 513" (patch [(16, 2), (17, 1)])
      (* page 2 is the interior root of [nums]; its right-child pointer is at
         offset 8 of the page *)
      val () = checkInt "page 2 is interior" (5, byte 512)
      val right = 512 + 8
      val () = badOpen "interior page that is its own child"
                 (patch [(right, 0), (right + 1, 0), (right + 2, 0), (right + 3, 2)])
      val () = badOpen "child page 0"
                 (patch [(right, 0), (right + 1, 0), (right + 2, 0), (right + 3, 0)])
      val () = badOpen "child page 2^32-1"
                 (patch [(right, 255), (right + 1, 255), (right + 2, 255), (right + 3, 255)])
      (* first schema cell: overwrite its payload length with 2^64-1 *)
      val cell = byte 108 * 256 + byte 109
      val () = badOpen "payload length 2^64-1"
                 (patch (List.tabulate (9, fn i => (cell + i, 255))))
      val () = checkDb "varint decode past the end"
                 (fn () => Db.Varint.decode (bytes [0x81], 0))
      val () = checkDb "varint decode at a negative offset"
                 (fn () => Db.Varint.decode (bytes [0x81], ~1))

      val () = section "query - strict parsing"
      fun badQuery q = checkDb q (fn () => Db.query udb q)
      val () = List.app badQuery
                 ["SELECT * FROM users LIMIT 1", "SELECT * FROM users ORDER BY name",
                  "SELECT * FROM users WHERE name IS NULL", "SELECT * FROM users, t2",
                  "SELECT id name FROM users", "SELECT FROM users", "SELECT id, FROM users",
                  "SELECT , id FROM users", "SELECT * FROM", "SELECT * ; FROM users",
                  "SELECT * FROM users; SELECT * FROM users"]
      val () = checkRows "names ignore ASCII case, comments are skipped"
                 ([[Db.Text "alice"], [Db.Text "bob"], [Db.Text "carol"]],
                  Db.query udb "SELECT NAME -- c\n FROM /* t */ Users;" handle Db.Db _ => [])
      val () = checkStringList "columns ignores case"
                 (["id", "name", "score"], Db.columns udb "USERS" handle Db.Db _ => [])

      val () = section "exec - strict parsing"
      fun badExec s = checkDb s (fn () => Db.exec db5 s)
      val () = List.app badExec
                 ["INSERT INTO pets (nme) VALUES ('x')", "INSERT INTO pets VALUES (1)",
                  "INSERT INTO pets VALUES (1, 'a', 2.0, 3)",
                  "INSERT INTO pets (id, name) VALUES (1)",
                  "INSERT INTO pets VALUES (1, 'a', 2.0),",
                  "INSERT INTO pets (id) VALUES (1,)", "INSERT INTO pets (id) VALUES ()",
                  "INSERT INTO misc VALUES (1-2, NULL, NULL)",
                  "INSERT INTO misc VALUES (12.5.7, NULL, NULL)",
                  "INSERT INTO misc VALUES (1e, NULL, NULL)",
                  "INSERT INTO misc VALUES (1e+, NULL, NULL)",
                  "INSERT INTO misc VALUES (- -1, NULL, NULL)",
                  "INSERT INTO misc VALUES (12ab, NULL, NULL)",
                  "CREATE TABLE pets (id INTEGER)", "CREATE TABLE PETS (id INTEGER)",
                  "CREATE TABLE t2 (a INTEGER,)", "CREATE TABLE t2 ()",
                  "CREATE TABLE t2 AS SELECT 1"]
      fun execRows stmts q =
        Db.query (List.foldl (fn (s, d) => Db.exec d s) db5 stmts) q
        handle Db.Db m => [[Db.Text ("Db: " ^ m)]]
      val () = checkRows "INSERT with a column list in any case"
                 ([[Db.Null, Db.Text "x", Db.Real 3.0]],
                  List.drop (execRows ["INSERT INTO Pets (WEIGHT, name) VALUES (3, 'x')"]
                               "SELECT * FROM pets", 2)
                  handle Subscript => [])
      val () = checkRows "number forms"
                 ([[Db.Real 5.0, Db.Real 0.5, Db.Real ~150.0], [Db.Int 6, Db.Int ~5, Db.Int 16],
                   [Db.Int min64, Db.Real 0.0, Db.Real 0.0]],
                  execRows ["CREATE TABLE n (a, b, c)",
                            "INSERT INTO n VALUES (5., .5, -1.5E+2), (+6, - 5, 0x10), \
                            \(-9223372036854775808, 1e-99999999999, 0e99999999999)"]
                    "SELECT * FROM n")
      val () = check "real literal too large is infinity"
                 (case execRows ["CREATE TABLE n (a)", "INSERT INTO n VALUES (1e99999999999)"]
                         "SELECT a FROM n" of
                      [[Db.Real r]] => Real.== (r, Real.posInf) | _ => false)
      (* Poly/ML 5.9.2 reads these decimals as half their value. *)
      val () = check "reals that are powers of two"
                 (case execRows ["CREATE TABLE n (a, b, c)",
                                 "INSERT INTO n VALUES (9223372036854775808, 2.220446049250313e-16, \
                                 \-9223372036854775808.0)"]
                         "SELECT * FROM n" of
                      [[Db.Real a, Db.Real b, Db.Real c]] =>
                        Real.== (a, Math.pow (2.0, 63.0)) andalso Real.== (b, Math.pow (2.0, ~52.0))
                        andalso Real.== (c, ~ (Math.pow (2.0, 63.0)))
                    | _ => false)
      val db6 = Db.exec Db.empty "CREATE TABLE IF NOT EXISTS pets (id INTEGER)"
      val () = checkStringList "IF NOT EXISTS creates" (["pets"], Db.tables db6)
      val () = checkStringList "IF NOT EXISTS keeps an existing table"
                 (["id"], let val d = Db.exec db6 "CREATE TABLE IF NOT EXISTS Pets (a TEXT)"
                          in if Db.tables d = ["pets"] then Db.columns d "pets" else [] end)
    in () end

  fun run () = (reset (); runAll (); Harness.run ())
end
