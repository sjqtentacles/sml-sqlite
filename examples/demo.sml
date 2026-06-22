(* demo.sml - read a real sqlite3-produced database file, show the SQLite
   native varint encoding of a few values, run a couple of SELECTs, and build
   a small in-memory table with exec.  Deterministic: identical stdout on every
   run and on both compilers. *)

(* forced-decimal real formatter: always a decimal point, '-' for negatives *)
fun fmtReal n r =
  let val s = Real.fmt (StringCvt.FIX (SOME n)) r
  in if String.isPrefix "~" s then "-" ^ String.extract (s, 1, NONE) else s end

fun fixSign s = if String.isPrefix "~" s then "-" ^ String.extract (s, 1, NONE) else s

fun hexByte b =
  let val h = Int.fmt StringCvt.HEX (Word8.toInt b)
  in (if String.size h < 2 then "0" else "") ^ h end

fun hexVec v = String.concat (List.map hexByte (Word8Vector.foldr (op ::) [] v))

fun showValue Db.Null      = "NULL"
  | showValue (Db.Int n)   = fixSign (LargeInt.toString n)
  | showValue (Db.Real r)  = fmtReal 2 r
  | showValue (Db.Text s)  = "'" ^ s ^ "'"
  | showValue (Db.Blob v)  = "x'" ^ hexVec v ^ "'"

fun showRow r = String.concatWith " | " (List.map showValue r)

fun printRows rows = List.app (fn r => print ("  " ^ showRow r ^ "\n")) rows

val () = print "SQLite native varint (big-endian, high-bit = continuation):\n"
val () =
  List.app
    (fn n => print ("  " ^ StringCvt.padLeft #" " 12 (IntInf.toString n) ^ " = "
                    ^ hexVec (Db.Varint.encode n) ^ "\n"))
    [0, 1, 127, 128, 300, 16384, 72057594037927936, IntInf.- (IntInf.<< (1, 0w64), 1)]

val () = print "\nReading test/fixtures/users.db:\n"
val db = Db.openFile "test/fixtures/users.db"
val () = print ("  page size : " ^ Int.toString (Db.pageSize db) ^ "\n")
val () = print ("  tables    : " ^ String.concatWith ", " (Db.tables db) ^ "\n")
val () = print ("  columns   : " ^ String.concatWith ", " (Db.columns db "users") ^ "\n")

val () = print "\n  SELECT * FROM users\n"
val () = printRows (Db.query db "SELECT * FROM users")

val () = print "\n  SELECT name, score FROM users\n"
val () = printRows (Db.query db "SELECT name, score FROM users")

val () = print "\nIn-memory exec (CREATE TABLE + INSERT), read back by query:\n"
val mdb0 = Db.empty
val mdb1 = Db.exec mdb0 "CREATE TABLE pets (id INTEGER, name TEXT, weight REAL)"
val mdb2 = Db.exec mdb1 "INSERT INTO pets VALUES (1, 'rex', 12.5)"
val mdb3 = Db.exec mdb2 "INSERT INTO pets VALUES (2, 'milo', 4.0)"
val () = print "  SELECT * FROM pets\n"
val () = printRows (Db.query mdb3 "SELECT * FROM pets")
