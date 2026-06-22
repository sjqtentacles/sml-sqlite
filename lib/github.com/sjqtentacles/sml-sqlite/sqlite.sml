(* sqlite.sml — a pure-SML reader for the SQLite database file format.

   Implements, against the real on-disk format:
     - the 100-byte database header and page size,
     - SQLite's NATIVE varint (1..9 byte big-endian, high bit = continuation;
       the 9th byte contributes all 8 bits — this is NOT protobuf LEB128),
     - the record codec (serial types: NULL, int8/16/24/32/48/64, the constant
       integers 0 and 1, float64, blob, text),
     - table b-tree pages (leaf 0x0d and interior 0x05),
     - reading the sqlite_master schema and decoding rows with column affinity
       (notably REAL affinity, since sqlite stores e.g. 3.0 as an integer),
     - a tiny SQL subset (SELECT ... FROM, plus an in-memory CREATE/INSERT). *)
structure Db :> DB =
struct
  datatype value =
      Null
    | Int  of LargeInt.int
    | Real of real
    | Text of string
    | Blob of Word8Vector.vector

  type row = value list

  exception Db of string

  fun isNull Null = true | isNull _ = false

  (* =================================================================
     SQLite native varint
     ================================================================= *)
  structure Varint =
  struct
    val two56 = IntInf.<< (1, 0w56)
    val two64 = IntInf.<< (1, 0w64)

    (* decode the varint starting at offset [start]; returns (value, #bytes) *)
    fun decode (v, start) =
      let
        fun loop (i, acc, n) =
          let val byte = Word8.toInt (Word8Vector.sub (v, i)) in
            if n = 8 then
              (* 9th byte: all 8 bits are used *)
              (IntInf.orb (IntInf.<< (acc, 0w8), IntInf.fromInt byte), 9)
            else if byte < 128 then
              (IntInf.orb (IntInf.<< (acc, 0w7), IntInf.fromInt byte), n + 1)
            else
              loop (i + 1,
                    IntInf.orb (IntInf.<< (acc, 0w7), IntInf.fromInt (byte - 128)),
                    n + 1)
          end
      in loop (start, 0, 0) end

    (* encode [value] (in [0,2^64); negatives are reinterpreted as unsigned) *)
    fun encode value =
      let
        val u = if value < 0 then value + two64 else value
      in
        if u < 0 orelse u >= two64 then raise Db "varint value out of 64-bit range"
        else if u >= two56 then
          (* 9-byte form: 8 groups of 7 bits (continuation set) + low 8 bits *)
          let
            val low8 = Word8.fromInt (IntInf.toInt (u mod 256))
            val hi = u div 256
            fun grp k = IntInf.toInt ((hi div (IntInf.<< (1, Word.fromInt (k * 7)))) mod 128)
            val hibytes = List.tabulate (8, fn idx => Word8.fromInt (128 + grp (7 - idx)))
          in Word8Vector.fromList (hibytes @ [low8]) end
        else
          (* 1..8 byte form: big-endian 7-bit groups, continuation on all but last *)
          let
            fun groups w = if w < 128 then [IntInf.toInt w]
                           else groups (w div 128) @ [IntInf.toInt (w mod 128)]
            fun setCont [] = []
              | setCont [x] = [Word8.fromInt x]
              | setCont (x :: xs) = Word8.fromInt (x + 128) :: setCont xs
          in Word8Vector.fromList (setCont (groups u)) end
      end
  end

  (* =================================================================
     Raw byte readers (big-endian)
     ================================================================= *)
  fun u8 (v, i) = Word8.toInt (Word8Vector.sub (v, i))
  fun u16 (v, i) = u8 (v, i) * 256 + u8 (v, i + 1)

  fun readUIntBE (v, pos, n) =
    let fun loop (i, acc) =
          if i = n then acc
          else loop (i + 1, acc * 256 + IntInf.fromInt (u8 (v, pos + i)))
    in loop (0, 0) end

  fun u32 (v, i) = IntInf.toInt (readUIntBE (v, i, 4))

  fun readIntBE (v, pos, n) =
    let
      val u = readUIntBE (v, pos, n)
      val signBit = IntInf.<< (1, Word.fromInt (n * 8 - 1))
    in if u >= signBit then u - IntInf.<< (1, Word.fromInt (n * 8)) else u end

  fun sliceBytes (v, pos, len) =
    Word8VectorSlice.vector (Word8VectorSlice.slice (v, pos, SOME len))

  (* IEEE-754 binary64, big-endian, 8 bytes *)
  fun decodeFloat64 (v, pos) =
    let
      val u = readUIntBE (v, pos, 8)
      val p52 = IntInf.<< (1, 0w52)
      val p63 = IntInf.<< (1, 0w63)
      val sign = u div p63
      val expBits = IntInf.toInt ((u div p52) mod 2048)
      val frac = u mod p52
    in
      if expBits = 2047 then
        (if frac = 0 then (if sign = 1 then Real.negInf else Real.posInf)
         else Real.posInf - Real.posInf (* NaN *))
      else
        let
          val (manI, e) = if expBits = 0 then (frac, ~1074)
                          else (frac + p52, expBits - 1075)
          val r = Real.fromManExp {man = Real.fromLargeInt manI, exp = e}
        in if sign = 1 then ~r else r end
    end

  (* =================================================================
     Record (serial type) codec
     ================================================================= *)
  fun serialSize st =
    case IntInf.toInt st of
        0 => 0 | 1 => 1 | 2 => 2 | 3 => 3 | 4 => 4 | 5 => 6 | 6 => 8
      | 7 => 8 | 8 => 0 | 9 => 0
      | 10 => raise Db "reserved serial type 10"
      | 11 => raise Db "reserved serial type 11"
      | n => (n - 12) div 2

  fun decodeValue (v, pos, st) =
    case IntInf.toInt st of
        0 => Null
      | 1 => Int (readIntBE (v, pos, 1))
      | 2 => Int (readIntBE (v, pos, 2))
      | 3 => Int (readIntBE (v, pos, 3))
      | 4 => Int (readIntBE (v, pos, 4))
      | 5 => Int (readIntBE (v, pos, 6))
      | 6 => Int (readIntBE (v, pos, 8))
      | 7 => Real (decodeFloat64 (v, pos))
      | 8 => Int 0
      | 9 => Int 1
      | 10 => raise Db "reserved serial type 10"
      | 11 => raise Db "reserved serial type 11"
      | n => if n mod 2 = 0
             then Blob (sliceBytes (v, pos, (n - 12) div 2))
             else Text (Byte.bytesToString (sliceBytes (v, pos, (n - 13) div 2)))

  (* parse a record beginning at [recStart]; returns the raw column values *)
  fun parseRecord (v, recStart) =
    let
      val (hdrLenI, hn) = Varint.decode (v, recStart)
      val hdrEnd = recStart + IntInf.toInt hdrLenI
      fun readTypes (pos, acc) =
        if pos >= hdrEnd then List.rev acc
        else let val (st, k) = Varint.decode (v, pos)
             in readTypes (pos + k, st :: acc) end
      val types = readTypes (recStart + hn, [])
      fun readBodies (_, [], acc) = List.rev acc
        | readBodies (pos, st :: rest, acc) =
            readBodies (pos + serialSize st, rest, decodeValue (v, pos, st) :: acc)
    in readBodies (hdrEnd, types, []) end

  (* =================================================================
     Table b-tree traversal: collect (rowid, rawValues) for every leaf cell
     ================================================================= *)
  fun collectTable (v, pageSz, pageNo) =
    let
      val base = (pageNo - 1) * pageSz
      val hdr = base + (if pageNo = 1 then 100 else 0)
      val ptype = u8 (v, hdr)
      val nCells = u16 (v, hdr + 3)
      val interior = (ptype = 0x05 orelse ptype = 0x02)
      val cellPtrBase = hdr + (if interior then 12 else 8)
      fun cellPtr i = base + u16 (v, cellPtrBase + i * 2)
    in
      case ptype of
          0x0d =>
            List.tabulate (nCells, fn i =>
              let
                val off = cellPtr i
                val (payloadLen, n1) = Varint.decode (v, off)
                val (rowid, n2) = Varint.decode (v, off + n1)
                val recStart = off + n1 + n2
                val () = if recStart + IntInf.toInt payloadLen > base + pageSz
                         then raise Db "record spans overflow pages (unsupported)"
                         else ()
              in (rowid, parseRecord (v, recStart)) end)
        | 0x05 =>
            let
              val children = List.tabulate (nCells, fn i => u32 (v, cellPtr i))
              val rightChild = u32 (v, hdr + 8)
            in
              List.concat
                (List.map (fn c => collectTable (v, pageSz, c)) (children @ [rightChild]))
            end
        | _ => raise Db ("unsupported b-tree page type 0x" ^ Int.fmt StringCvt.HEX ptype)
    end

  (* =================================================================
     Column affinity + CREATE-statement column parsing
     ================================================================= *)
  datatype affinity = AffInt | AffText | AffBlob | AffReal | AffNumeric
  type colInfo = { name : string, affinity : affinity, rowidAlias : bool }

  fun contains sub s = String.isSubstring sub s
  val upper = String.map Char.toUpper

  fun trim s =
    Substring.string (Substring.dropr Char.isSpace
                      (Substring.dropl Char.isSpace (Substring.full s)))

  fun indexWhere pred s =
    let
      val n = String.size s
      fun go i = if i >= n then NONE
                 else if pred (String.sub (s, i)) then SOME i else go (i + 1)
    in go 0 end

  fun firstToken s =
    let val s = trim s
    in case indexWhere Char.isSpace s of NONE => s | SOME i => String.substring (s, 0, i) end

  fun stripQuotes s =
    let
      val s = trim s
      val n = String.size s
    in
      if n >= 2 then
        let val a = String.sub (s, 0) and b = String.sub (s, n - 1) in
          if (a = #"\"" andalso b = #"\"") orelse (a = #"`" andalso b = #"`")
             orelse (a = #"[" andalso b = #"]") orelse (a = #"'" andalso b = #"'")
          then String.substring (s, 1, n - 2) else s
        end
      else s
    end

  fun affinityOf typeStr =
    let val t = upper typeStr in
      if contains "INT" t then AffInt
      else if contains "CHAR" t orelse contains "CLOB" t orelse contains "TEXT" t then AffText
      else if contains "BLOB" t orelse trim t = "" then AffBlob
      else if contains "REAL" t orelse contains "FLOA" t orelse contains "DOUB" t then AffReal
      else AffNumeric
    end

  (* the substring between the first '(' and its matching ')' *)
  fun betweenParens s =
    let
      val n = String.size s
      fun findOpen i = if i >= n then raise Db "CREATE TABLE: no column list"
                       else if String.sub (s, i) = #"(" then i else findOpen (i + 1)
      val openi = findOpen 0
      fun findClose (i, depth) =
        if i >= n then raise Db "CREATE TABLE: unbalanced parentheses"
        else case String.sub (s, i) of
                 #"(" => findClose (i + 1, depth + 1)
               | #")" => if depth = 1 then i else findClose (i + 1, depth - 1)
               | _ => findClose (i + 1, depth)
      val closei = findClose (openi, 0)
    in String.substring (s, openi + 1, closei - openi - 1) end

  (* split on top-level commas (ignoring commas nested in parentheses) *)
  fun splitTopCommas s =
    let
      val n = String.size s
      fun loop (i, depth, start, acc) =
        if i >= n then List.rev (String.substring (s, start, i - start) :: acc)
        else case String.sub (s, i) of
                 #"(" => loop (i + 1, depth + 1, start, acc)
               | #")" => loop (i + 1, depth - 1, start, acc)
               | #"," => if depth = 0
                         then loop (i + 1, depth, i + 1,
                                    String.substring (s, start, i - start) :: acc)
                         else loop (i + 1, depth, start, acc)
               | _ => loop (i + 1, depth, start, acc)
    in loop (0, 0, 0, []) end

  fun isConstraintKeyword w =
    let val u = upper w in
      u = "PRIMARY" orelse u = "UNIQUE" orelse u = "CHECK" orelse u = "FOREIGN"
      orelse u = "CONSTRAINT" orelse u = "KEY"
    end

  fun parseColumns sql =
    let
      val defs = splitTopCommas (betweenParens sql)
      fun toCol piece =
        let
          val p = trim piece
          val (name, rest) =
            case indexWhere Char.isSpace p of
                NONE => (p, "")
              | SOME i => (String.substring (p, 0, i),
                           trim (String.substring (p, i + 1, String.size p - i - 1)))
          val aff = affinityOf rest
          val typeTok = upper (firstToken rest)
          val rowidAlias = (typeTok = "INTEGER") andalso contains "PRIMARY KEY" (upper rest)
        in { name = stripQuotes name, affinity = aff, rowidAlias = rowidAlias } end
    in
      List.mapPartial
        (fn piece => if isConstraintKeyword (firstToken (trim piece)) then NONE
                     else SOME (toCol piece))
        defs
    end

  (* convert a raw value to its affinity-adjusted form *)
  fun applyAffinity (aff, v) =
    case (aff, v) of (AffReal, Int n) => Real (Real.fromLargeInt n) | _ => v

  fun applyCol ({ affinity, rowidAlias, ... } : colInfo, rowid, raw) =
    if rowidAlias andalso isNull raw then Int rowid
    else applyAffinity (affinity, raw)

  fun buildRow (cols, rowid, raws) =
    let
      fun go ([], _) = []
        | go (c :: cs, []) = applyCol (c, rowid, Null) :: go (cs, [])
        | go (c :: cs, r :: rs) = applyCol (c, rowid, r) :: go (cs, rs)
    in go (cols, raws) end

  (* =================================================================
     The database model
     ================================================================= *)
  type tableData = { name : string, columns : colInfo list, rows : row list }
  type db = { pageSize : int, tables : tableData list }

  val magic = "SQLite format 3\^@"

  fun checkMagic v =
    if Word8Vector.length v < 100 then raise Db "file too small to be a SQLite database"
    else if Byte.bytesToString (sliceBytes (v, 0, 16)) = magic then ()
    else raise Db "not a SQLite 3 database (bad magic header)"

  fun textOf (Text s) = s | textOf _ = raise Db "schema: expected text value"
  fun intOf  (Int n)  = n | intOf  _ = raise Db "schema: expected integer value"

  (* sqlite_master columns: type, name, tbl_name, rootpage, sql *)
  fun parseSchema (v, pageSz) =
    List.mapPartial
      (fn (_, typ :: name :: _ :: rootp :: sql :: _) =>
            (case typ of
                 Text "table" => SOME (textOf name, IntInf.toInt (intOf rootp), textOf sql)
               | _ => NONE)
        | _ => NONE)
      (collectTable (v, pageSz, 1))

  fun openBytes v =
    let
      val () = checkMagic v
      val pageSz = let val ps = u16 (v, 16) in if ps = 1 then 65536 else ps end
      val tables =
        List.map
          (fn (name, rootpage, sql) =>
             let
               val cols = parseColumns sql
               val rows = List.map (fn (rowid, raws) => buildRow (cols, rowid, raws))
                                   (collectTable (v, pageSz, rootpage))
             in { name = name, columns = cols, rows = rows } end)
          (parseSchema (v, pageSz))
    in { pageSize = pageSz, tables = tables } end

  fun openFile path =
    let
      val ins = BinIO.openIn path
      val data = BinIO.inputAll ins
      val () = BinIO.closeIn ins
    in openBytes data end

  val empty : db = { pageSize = 4096, tables = [] }

  fun pageSize (db : db) = #pageSize db
  fun tables (db : db) = List.map #name (#tables db)

  fun findTable (db : db) name =
    case List.find (fn t => #name t = name) (#tables db) of
        SOME t => t
      | NONE => raise Db ("no such table: " ^ name)

  fun columns db name = List.map #name (#columns (findTable db name))

  (* =================================================================
     SQL tokenizer (shared by query and exec)
     ================================================================= *)
  datatype token =
      TWord of string
    | TStr of string
    | TBlob of Word8Vector.vector
    | TNum of string
    | TStar | TComma | TLParen | TRParen | TSemi

  fun tokenize s =
    let
      val n = String.size s
      fun peek i = if i < n then SOME (String.sub (s, i)) else NONE
      fun isIdent c = Char.isAlphaNum c orelse c = #"_"
      fun hexv ch =
        if ch >= #"0" andalso ch <= #"9" then Char.ord ch - Char.ord #"0"
        else if ch >= #"a" andalso ch <= #"f" then Char.ord ch - Char.ord #"a" + 10
        else if ch >= #"A" andalso ch <= #"F" then Char.ord ch - Char.ord #"A" + 10
        else raise Db "bad hex digit in blob literal"
      fun lexStr (i, acc) =
        case peek i of
            NONE => raise Db "unterminated string literal"
          | SOME #"'" => (case peek (i + 1) of
                              SOME #"'" => lexStr (i + 2, #"'" :: acc)
                            | _ => (String.implode (List.rev acc), i + 1))
          | SOME c => lexStr (i + 1, c :: acc)
      fun lexBlob (i, acc) =
        case peek i of
            SOME #"'" => (List.rev acc, i + 1)
          | SOME h1 => (case peek (i + 1) of
                            SOME h2 => lexBlob (i + 2,
                                         Word8.fromInt (hexv h1 * 16 + hexv h2) :: acc)
                          | NONE => raise Db "unterminated blob literal")
          | NONE => raise Db "unterminated blob literal"
      fun loop (i, acc) =
        case peek i of
            NONE => List.rev acc
          | SOME c =>
              if Char.isSpace c then loop (i + 1, acc)
              else if c = #"," then loop (i + 1, TComma :: acc)
              else if c = #"*" then loop (i + 1, TStar :: acc)
              else if c = #"(" then loop (i + 1, TLParen :: acc)
              else if c = #")" then loop (i + 1, TRParen :: acc)
              else if c = #";" then loop (i + 1, TSemi :: acc)
              else if c = #"'" then
                let val (str, j) = lexStr (i + 1, []) in loop (j, TStr str :: acc) end
              else if (c = #"x" orelse c = #"X") andalso peek (i + 1) = SOME #"'" then
                let val (bs, j) = lexBlob (i + 2, [])
                in loop (j, TBlob (Word8Vector.fromList bs) :: acc) end
              else if Char.isDigit c orelse c = #"-" orelse c = #"+" orelse c = #"." then
                let
                  fun lexNum (k, acc2) =
                    case peek k of
                        SOME c2 => if Char.isDigit c2 orelse c2 = #"." orelse c2 = #"e"
                                      orelse c2 = #"E" orelse c2 = #"-" orelse c2 = #"+"
                                   then lexNum (k + 1, c2 :: acc2)
                                   else (String.implode (List.rev acc2), k)
                      | NONE => (String.implode (List.rev acc2), k)
                  val (num, j) = lexNum (i, [])
                in loop (j, TNum num :: acc) end
              else if isIdent c then
                let
                  fun lexWord (k, acc2) =
                    case peek k of
                        SOME c2 => if isIdent c2 then lexWord (k + 1, c2 :: acc2)
                                   else (String.implode (List.rev acc2), k)
                      | NONE => (String.implode (List.rev acc2), k)
                  val (w, j) = lexWord (i, [])
                in loop (j, TWord w :: acc) end
              else raise Db ("unexpected character in SQL: " ^ String.str c)
    in loop (0, []) end

  fun tokUpper (TWord w) = upper w | tokUpper _ = ""
  fun dropSemi toks = List.filter (fn TSemi => false | _ => true) toks

  (* given tokens beginning with '(', return (insideTokens, tokensAfter ')') *)
  fun takeParen (TLParen :: ts) =
        let
          fun go (_, _, []) = raise Db "unbalanced parentheses in SQL"
            | go (depth, acc, t :: rest) =
                (case t of
                     TLParen => go (depth + 1, t :: acc, rest)
                   | TRParen => if depth = 0 then (List.rev acc, rest)
                                else go (depth - 1, t :: acc, rest)
                   | _ => go (depth, t :: acc, rest))
        in go (0, [], ts) end
    | takeParen _ = raise Db "expected '('"

  (* =================================================================
     query: SELECT * FROM t | SELECT c1, c2 FROM t
     ================================================================= *)
  datatype sel = SelAll | SelCols of string list

  fun parseSelect raw =
    let val toks = dropSemi (tokenize raw) in
      case toks of
          [] => raise Db "empty query"
        | (first :: rest) =>
            if tokUpper first <> "SELECT" then raise Db "only SELECT queries are supported"
            else
              let
                fun splitFrom (_, []) = raise Db "expected FROM in SELECT"
                  | splitFrom (acc, t :: ts) =
                      if tokUpper t = "FROM" then (List.rev acc, ts)
                      else splitFrom (t :: acc, ts)
                val (colToks, tblToks) = splitFrom ([], rest)
                val sel =
                  case colToks of
                      [TStar] => SelAll
                    | _ => SelCols (List.mapPartial
                                      (fn TWord w => SOME w
                                        | TComma => NONE
                                        | _ => raise Db "malformed column list") colToks)
                val table =
                  case tblToks of
                      (TWord t :: _) => t
                    | _ => raise Db "expected table name after FROM"
              in (sel, table) end
    end

  fun query db raw =
    let
      val (sel, tblName) = parseSelect raw
      val t = findTable db tblName
      val colNames = List.map #name (#columns t)
      fun colIndex name =
        let
          fun go (_, []) = raise Db ("no such column: " ^ name)
            | go (i, c :: cs) = if c = name then i else go (i + 1, cs)
        in go (0, colNames) end
    in
      case sel of
          SelAll => #rows t
        | SelCols names =>
            let val idxs = List.map colIndex names
            in List.map (fn r => List.map (fn i => List.nth (r, i)) idxs) (#rows t) end
    end

  (* =================================================================
     exec: in-memory CREATE TABLE / INSERT (model only — no byte writer)
     ================================================================= *)
  fun numToValue s =
    if CharVector.exists (fn c => c = #"." orelse c = #"e" orelse c = #"E") s then
      (case Real.fromString s of SOME r => Real r | NONE => raise Db ("bad number: " ^ s))
    else
      (case IntInf.fromString s of SOME n => Int n | NONE => raise Db ("bad integer: " ^ s))

  fun tokToValue (TNum s)  = numToValue s
    | tokToValue (TStr s)  = Text s
    | tokToValue (TBlob b) = Blob b
    | tokToValue (TWord w) = if upper w = "NULL" then Null
                             else raise Db ("unexpected token in VALUES: " ^ w)
    | tokToValue _         = raise Db "unexpected token in VALUES"

  (* each comma-separated entry must be a single literal token *)
  fun parseValueList inside =
    let
      fun group (acc, []) = List.rev acc
        | group (acc, TComma :: _) = raise Db "empty value in VALUES list"
        | group (acc, tk :: TComma :: rest) = group (tokToValue tk :: acc, rest)
        | group (acc, [tk]) = List.rev (tokToValue tk :: acc)
        | group (_, _) = raise Db "malformed VALUES list"
    in group ([], inside) end

  fun execCreate (db : db, raw, toks) =
    let
      val name = case toks of (_ :: _ :: TWord nm :: _) => nm
                            | _ => raise Db "malformed CREATE TABLE"
      val cols = parseColumns raw
    in
      { pageSize = #pageSize db,
        tables = #tables db @ [{ name = name, columns = cols, rows = [] }] }
    end

  fun execInsert (db : db, toks) =
    let
      val rest0 = case toks of
                      (i :: into :: r) =>
                        if upper (case i of TWord w => w | _ => "") = "INSERT"
                           andalso tokUpper into = "INTO" then r
                        else raise Db "malformed INSERT"
                    | _ => raise Db "malformed INSERT"
      val (name, rest1) = case rest0 of (TWord nm :: r) => (nm, r)
                                      | _ => raise Db "expected table name in INSERT"
      val (explicitCols, rest2) =
        case rest1 of
            (TLParen :: _) =>
              let val (inside, after) = takeParen rest1
              in (SOME (List.mapPartial (fn TWord w => SOME w | TComma => NONE
                                          | _ => raise Db "bad column list") inside),
                  after)
              end
          | _ => (NONE, rest1)
      val rest3 = case rest2 of (v :: r) => if tokUpper v = "VALUES" then r
                                            else raise Db "expected VALUES"
                              | _ => raise Db "expected VALUES"
      fun parseTuples [] = []
        | parseTuples (ts as (TLParen :: _)) =
            let
              val (inside, after) = takeParen ts
              val vals = parseValueList inside
            in vals :: (case after of
                            (TComma :: r) => parseTuples r
                          | [] => []
                          | _ => raise Db "trailing tokens after VALUES tuple")
            end
        | parseTuples _ = raise Db "expected '(' after VALUES"
      val tuples = parseTuples rest3
      val t = findTable db name
      val cols = #columns t
      fun buildInsertRow vals =
        case explicitCols of
            NONE =>
              let
                fun go ([], _) = []
                  | go (c :: cs, []) = applyAffinity (#affinity c, Null) :: go (cs, [])
                  | go (c :: cs, x :: xs) = applyAffinity (#affinity c, x) :: go (cs, xs)
              in go (cols, vals) end
          | SOME names =>
              let
                val pairs = ListPair.zip (names, vals)
                fun valueFor cn = case List.find (fn (n, _) => n = cn) pairs of
                                      SOME (_, x) => x | NONE => Null
              in List.map (fn c => applyAffinity (#affinity c, valueFor (#name c))) cols end
      val newRows = #rows t @ List.map buildInsertRow tuples
      val newTable = { name = #name t, columns = cols, rows = newRows }
    in
      { pageSize = #pageSize db,
        tables = List.map (fn tt => if #name tt = name then newTable else tt) (#tables db) }
    end

  fun exec db raw =
    let val toks = dropSemi (tokenize raw) in
      case toks of
          (c1 :: c2 :: _) =>
            if tokUpper c1 = "CREATE" andalso tokUpper c2 = "TABLE" then execCreate (db, raw, toks)
            else if tokUpper c1 = "INSERT" then execInsert (db, toks)
            else raise Db "unsupported statement (only CREATE TABLE / INSERT)"
        | _ => raise Db "unsupported statement"
    end
end
