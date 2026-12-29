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

  (* Internal: a well-formed table this reader cannot decode.  It makes that
     one table unreadable and never leaves [openBytes]. *)
  exception Unsupported of string

  fun isNull Null = true | isNull _ = false

  (* every byte of a file is read through here, so running off the end of a
     truncated or corrupt image is a [Db], never a raw Subscript *)
  fun byteAt (v, i) =
    if i < 0 orelse i >= Word8Vector.length v
    then raise Db ("truncated or corrupt: read past the end at offset " ^ Int.toString i)
    else Word8Vector.sub (v, i)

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
          let val byte = Word8.toInt (byteAt (v, i)) in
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
  fun u8 (v, i) = Word8.toInt (byteAt (v, i))
  fun u16 (v, i) = u8 (v, i) * 256 + u8 (v, i + 1)

  fun readUIntBE (v, pos, n) =
    let fun loop (i, acc) =
          if i = n then acc
          else loop (i + 1, acc * 256 + IntInf.fromInt (u8 (v, pos + i)))
    in loop (0, 0) end

  (* unsigned; kept as IntInf because it may not fit a 32-bit int *)
  fun u32 (v, i) = readUIntBE (v, i, 4)

  fun readIntBE (v, pos, n) =
    let
      val u = readUIntBE (v, pos, n)
      val signBit = IntInf.<< (1, Word.fromInt (n * 8 - 1))
    in if u >= signBit then u - IntInf.<< (1, Word.fromInt (n * 8)) else u end

  fun sliceBytes (v, pos, len) =
    if pos < 0 orelse len < 0 orelse len > Word8Vector.length v - pos
    then raise Db ("truncated or corrupt: value past the end at offset " ^ Int.toString pos)
    else Word8VectorSlice.vector (Word8VectorSlice.slice (v, pos, SOME len))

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

  (* parse the [payloadLen]-byte record beginning at [recStart]; returns the
     raw column values.  Lengths are checked against the payload before they
     are narrowed to int, since a corrupt varint can be as large as 2^64-1. *)
  fun parseRecord (v, recStart, payloadLen) =
    let
      val recEnd = recStart + payloadLen
      val (hdrLenI, hn) = Varint.decode (v, recStart)
      val () = if hdrLenI < IntInf.fromInt hn orelse hdrLenI > IntInf.fromInt payloadLen
               then raise Db "corrupt record: bad header length" else ()
      val hdrEnd = recStart + IntInf.toInt hdrLenI
      fun readTypes (pos, acc) =
        if pos = hdrEnd then List.rev acc
        else if pos > hdrEnd then raise Db "corrupt record: serial type overruns the header"
        else let val (st, k) = Varint.decode (v, pos)
             in
               if st > 2 * IntInf.fromInt payloadLen + 13
               then raise Db "corrupt record: value longer than its payload"
               else readTypes (pos + k, st :: acc)
             end
      val types = readTypes (recStart + hn, [])
      fun readBodies (_, [], acc) = List.rev acc
        | readBodies (pos, st :: rest, acc) =
            let val next = pos + serialSize st
            in
              if next > recEnd then raise Db "corrupt record: value longer than its payload"
              else readBodies (next, rest, decodeValue (v, pos, st) :: acc)
            end
    in readBodies (hdrEnd, types, []) end

  (* =================================================================
     Table b-tree traversal: collect (rowid, rawValues) for every leaf cell
     ================================================================= *)

  (* The file image with its page geometry.  [usable] is the page size less
     the reserved bytes at the end of each page (header offset 20).  [seen]
     marks the pages already visited: each belongs to exactly one place in one
     tree, so meeting one twice means a corrupt (possibly cyclic) file. *)
  type image = { v : Word8Vector.vector, pageSz : int, usable : int,
                 seen : bool Array.array }

  (* rowids are stored as varints but are 64-bit two's complement *)
  val two63 = IntInf.<< (1, 0w63)
  fun toSigned64 n = if n >= two63 then n - Varint.two64 else n

  fun collectTable (img as { v, pageSz, usable, seen } : image, pageNoI) =
    let
      val () = if pageNoI < 1 orelse pageNoI >= IntInf.fromInt (Array.length seen)
               then raise Db ("corrupt: page number " ^ IntInf.toString pageNoI
                              ^ " is outside the file")
               else ()
      val pageNo = IntInf.toInt pageNoI
      val () = if Array.sub (seen, pageNo)
               then raise Db ("corrupt: page " ^ Int.toString pageNo
                              ^ " is referenced more than once")
               else Array.update (seen, pageNo, true)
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
                (* a table-leaf payload spills when it exceeds usable - 35,
                   wherever on the page the cell happens to sit *)
                val () = if payloadLen > IntInf.fromInt (usable - 35)
                         then raise Unsupported "record spans overflow pages (unsupported)"
                         else ()
                val len = IntInf.toInt payloadLen
                val () = if recStart + len > base + usable
                         then raise Db "corrupt: cell runs past the end of its page"
                         else ()
              in (toSigned64 rowid, parseRecord (v, recStart, len)) end)
        | 0x05 =>
            let
              val children = List.tabulate (nCells, fn i => u32 (v, cellPtr i))
              val rightChild = u32 (v, hdr + 8)
            in
              List.concat
                (List.map (fn c => collectTable (img, c)) (children @ [rightChild]))
            end
        | _ => raise Db ("unsupported b-tree page type 0x" ^ Int.fmt StringCvt.HEX ptype)
    end

  (* SQL identifiers compare without regard to ASCII case *)
  val upper = String.map Char.toUpper
  fun sameName (a : string) b = upper a = upper b

  (* =================================================================
     Numeric literals
     ================================================================= *)

  (* Real.fromString, but right on Poly/ML 5.9.2 for arm64 too: that returns
     half the value of many decimals that round to a power of two, such as
     2.220446049250313E~16 or 9223372036854775808.0. Text cut to 3 significant
     digits is not misread and is at most 1% low, which is enough to tell. Where
     Real.fromString is right this changes nothing. *)
  fun realFromString s =
    case Real.fromString s of
      NONE => NONE
    | SOME r =>
        if not (Real.== (Real.abs (#man (Real.toManExp r)), 0.5)) then SOME r
        else
          let
            fun cut (_, []) = []
              | cut (n, c :: cs) =
                  if c = #"e" orelse c = #"E" then c :: cs
                  else if not (Char.isDigit c) orelse (n = 0 andalso c = #"0")
                  then c :: cut (n, cs)
                  else (if n < 3 then c else #"0") :: cut (n + 1, cs)
          in
            case Real.fromString (String.implode (cut (0, String.explode s))) of
              SOME low => if Real.abs low > 1.5 * Real.abs r then SOME (2.0 * r) else SOME r
            | NONE => SOME r
          end

  (* The value of [neg] applied to an unsigned SQL numeric literal, or NONE
     unless the whole of [s] is one: digits with an optional fraction and
     exponent, or 0x hex.  As in SQLite, an integer outside the signed 64-bit
     range becomes a real. *)
  fun numberValue (neg, s) =
    let
      fun digits ss = Substring.splitl Char.isDigit ss
      val n = String.size s
      fun signed r = if neg then ~r else r
      (* digits ip.fp times 10^e; the exponent is clamped first so that
         Real.fromString never sees one it cannot represent *)
      fun realOf (ip, fp, e) =
        let
          val ds = ip ^ fp
          val sig' = Substring.string (Substring.dropl (fn c => c = #"0") (Substring.full ds))
          val point = IntInf.fromInt (String.size ip - (String.size ds - String.size sig')) + e
        in
          if sig' = "" orelse point < ~330 then SOME (Real (signed 0.0))
          else if point > 310 then SOME (Real (signed Real.posInf))
          else Option.map (fn r => Real (signed r))
                 (realFromString ("0." ^ sig' ^ "E" ^ IntInf.toString point))
        end
      fun decimal () =
        let
          val (ip, r1) = digits (Substring.full s)
          val (isReal, fp, r2) =
            case Substring.getc r1 of
                SOME (#".", r) => let val (f, r') = digits r in (true, f, r') end
              | _ => (false, Substring.full "", r1)
          val (ip, fp) = (Substring.string ip, Substring.string fp)
          fun exponent r =
            let
              val (eneg, r') = case Substring.getc r of
                                   SOME (#"-", r') => (true, r')
                                 | SOME (#"+", r') => (false, r')
                                 | _ => (false, r)
              val (ds, rest) = digits r'
            in
              if Substring.isEmpty ds orelse not (Substring.isEmpty rest) then NONE
              else Option.map (fn e => if eneg then ~e else e)
                              (IntInf.fromString (Substring.string ds))
            end
        in
          if ip = "" andalso fp = "" then NONE
          else
            case Substring.getc r2 of
                NONE =>
                  if isReal then realOf (ip, fp, 0)
                  else
                    (case IntInf.fromString ip of
                         NONE => NONE
                       | SOME m =>
                           let val m = if neg then ~m else m
                           in if m >= ~two63 andalso m < two63 then SOME (Int m)
                              else realOf (ip, "", 0) end)
              | SOME (c, r) =>
                  if c = #"e" orelse c = #"E"
                  then Option.mapPartial (fn e => realOf (ip, fp, e)) (exponent r)
                  else NONE
        end
      fun hex () =
        let
          val ds = Substring.string (Substring.dropl (fn c => c = #"0") (Substring.extract (s, 2, NONE)))
        in
          if n = 2 orelse not (CharVector.all Char.isHexDigit (String.extract (s, 2, NONE)))
             orelse String.size ds > 16 then NONE
          else
            let
              fun hexv c = Char.ord (Char.toUpper c) - (if Char.isDigit c then 48 else 55)
              val u = CharVector.foldl (fn (c, a) => a * 16 + IntInf.fromInt (hexv c)) 0 ds
              val m = toSigned64 u
            in SOME (Int (if neg then toSigned64 ((~m) mod Varint.two64) else m)) end
        end
    in
      if String.isPrefix "0x" s orelse String.isPrefix "0X" s then hex () else decimal ()
    end

  (* =================================================================
     SQL tokenizer (shared by the schema parser, query and exec)
     ================================================================= *)
  datatype token =
      TWord of string                 (* bare word: keyword or identifier *)
    | TId of string                   (* quoted identifier, quotes removed *)
    | TStr of string
    | TBlob of Word8Vector.vector
    | TNum of string                  (* unsigned lexeme, not yet validated *)
    | TStar | TComma | TLParen | TRParen | TSemi
    | TOp of char                     (* any other character *)

  fun tokenize s =
    let
      val n = String.size s
      fun peek i = if i < n then SOME (String.sub (s, i)) else NONE
      fun isIdent c = Char.isAlphaNum c orelse c = #"_" orelse c = #"$" orelse Char.ord c >= 128
      fun hexv ch =
        if ch >= #"0" andalso ch <= #"9" then Char.ord ch - Char.ord #"0"
        else if ch >= #"a" andalso ch <= #"f" then Char.ord ch - Char.ord #"a" + 10
        else if ch >= #"A" andalso ch <= #"F" then Char.ord ch - Char.ord #"A" + 10
        else raise Db "bad hex digit in blob literal"
      (* text up to the closing quote [q]; a doubled quote stands for itself *)
      fun lexQuoted (q, what) start =
        let
          fun go (i, acc) =
            case peek i of
                NONE => raise Db ("unterminated " ^ what)
              | SOME c =>
                  if c <> q then go (i + 1, c :: acc)
                  else if q <> #"]" andalso peek (i + 1) = SOME q then go (i + 2, q :: acc)
                  else (String.implode (List.rev acc), i + 1)
        in go (start, []) end
      fun lexBlob (i, acc) =
        case peek i of
            SOME #"'" => (List.rev acc, i + 1)
          | SOME h1 => (case peek (i + 1) of
                            SOME h2 => lexBlob (i + 2,
                                         Word8.fromInt (hexv h1 * 16 + hexv h2) :: acc)
                          | NONE => raise Db "unterminated blob literal")
          | NONE => raise Db "unterminated blob literal"
      fun skipLine i = case peek i of
                           NONE => i | SOME #"\n" => i + 1 | _ => skipLine (i + 1)
      fun skipBlock i =
        if i >= n then n
        else if peek i = SOME #"*" andalso peek (i + 1) = SOME #"/" then i + 2
        else skipBlock (i + 1)
      fun lexWhile (i, p) =
        let fun go k = case peek k of SOME c => if p (k, c) then go (k + 1) else k | NONE => k
            val j = go i
        in (String.substring (s, i, j - i), j) end
      (* the longest run that could belong to one number, so that something
         like 12.5.7 is rejected whole rather than cut to a valid prefix *)
      fun lexNum i =
        let
          val hex = peek i = SOME #"0"
                    andalso (peek (i + 1) = SOME #"x" orelse peek (i + 1) = SOME #"X")
          fun expSign (k, c) =
            (c = #"-" orelse c = #"+") andalso not hex andalso k > i
            andalso (String.sub (s, k - 1) = #"e" orelse String.sub (s, k - 1) = #"E")
        in lexWhile (i, fn (k, c) => isIdent c orelse c = #"." orelse expSign (k, c)) end
      fun startsNum (i, c) =
        Char.isDigit c
        orelse (c = #"." andalso (case peek (i + 1) of SOME d => Char.isDigit d | NONE => false))
      fun loop (i, acc) =
        case peek i of
            NONE => List.rev acc
          | SOME c =>
              if Char.isSpace c then loop (i + 1, acc)
              else if c = #"-" andalso peek (i + 1) = SOME #"-" then loop (skipLine (i + 2), acc)
              else if c = #"/" andalso peek (i + 1) = SOME #"*" then loop (skipBlock (i + 2), acc)
              else if c = #"," then loop (i + 1, TComma :: acc)
              else if c = #"*" then loop (i + 1, TStar :: acc)
              else if c = #"(" then loop (i + 1, TLParen :: acc)
              else if c = #")" then loop (i + 1, TRParen :: acc)
              else if c = #";" then loop (i + 1, TSemi :: acc)
              else if c = #"'" then
                let val (str, j) = lexQuoted (c, "string literal") (i + 1)
                in loop (j, TStr str :: acc) end
              else if c = #"\"" orelse c = #"`" orelse c = #"[" then
                let val (id, j) = lexQuoted (if c = #"[" then #"]" else c, "quoted identifier")
                                            (i + 1)
                in loop (j, TId id :: acc) end
              else if (c = #"x" orelse c = #"X") andalso peek (i + 1) = SOME #"'" then
                let val (bs, j) = lexBlob (i + 2, [])
                in loop (j, TBlob (Word8Vector.fromList bs) :: acc) end
              else if startsNum (i, c) then
                let val (num, j) = lexNum i in loop (j, TNum num :: acc) end
              else if isIdent c then
                let val (w, j) = lexWhile (i, isIdent o #2) in loop (j, TWord w :: acc) end
              else loop (i + 1, TOp c :: acc)
    in loop (0, []) end

  fun tokUpper (TWord w) = upper w | tokUpper _ = ""

  (* the tokens of a single statement, without its optional final semicolon *)
  fun statement raw =
    let
      val toks = case List.rev (tokenize raw) of TSemi :: ts => List.rev ts | ts => List.rev ts
    in
      if List.exists (fn TSemi => true | _ => false) toks
      then raise Db "expected a single SQL statement" else toks
    end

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

  (* split on top-level commas; [] for no tokens at all, and otherwise each
     piece, which may be empty when a comma is misplaced *)
  fun splitCommas [] = []
    | splitCommas toks =
        let
          fun go (_, cur, acc, []) = List.rev (List.rev cur :: acc)
            | go (depth, cur, acc, t :: ts) =
                (case t of
                     TLParen => go (depth + 1, t :: cur, acc, ts)
                   | TRParen => go (depth - 1, t :: cur, acc, ts)
                   | TComma => if depth = 0 then go (depth, [], List.rev cur :: acc, ts)
                               else go (depth, t :: cur, acc, ts)
                   | _ => go (depth, t :: cur, acc, ts))
        in go (0, [], [], toks) end

  (* a comma-separated, non-empty list of column names *)
  fun nameList toks =
    case List.map (fn [TWord w] => w | [TId w] => w | _ => raise Db "malformed column list")
                  (splitCommas toks) of
        [] => raise Db "empty column list"
      | names => names

  (* =================================================================
     Column affinity + CREATE TABLE parsing
     ================================================================= *)
  datatype affinity = AffInt | AffText | AffBlob | AffReal | AffNumeric

  (* [default] is what a record written before the column was added stands
     for: NULL without a DEFAULT clause, NONE if the clause is not a constant
     this reader evaluates.  A [virtual] column is computed by SQLite on read
     and has no stored value; [generated] covers STORED ones as well. *)
  type colInfo = { name : string, affinity : affinity, rowidAlias : bool,
                   default : value option, generated : bool, virtual : bool }

  fun contains sub s = String.isSubstring sub s

  fun affinityOf typeStr =
    let val t = upper typeStr in
      if contains "INT" t then AffInt
      else if contains "CHAR" t orelse contains "CLOB" t orelse contains "TEXT" t then AffText
      else if contains "BLOB" t orelse t = "" then AffBlob
      else if contains "REAL" t orelse contains "FLOA" t orelse contains "DOUB" t then AffReal
      else AffNumeric
    end

  (* a value of a DEFAULT clause under its column's affinity; [text] is how a
     numeric literal was spelled, which is what a TEXT column receives *)
  fun defaultValue (aff, v, text) =
    let
      fun integral (Real r) =
            if Real.abs r < 9.2E18 then
              let val n = Real.toLargeInt IEEEReal.TO_ZERO r
              in if Real.== (Real.fromLargeInt n, r) then Int n else Real r end
            else Real r
        | integral v = v
      fun numeric (Text s) =
            let
              val ss = Substring.dropr Char.isSpace (Substring.dropl Char.isSpace (Substring.full s))
              val (neg, digits) = case Substring.getc ss of
                                      SOME (#"-", r) => (true, r)
                                    | SOME (#"+", r) => (false, r)
                                    | _ => (false, ss)
              val digits = Substring.string digits
            in
              (* unlike a literal, text in hex is not a number *)
              if CharVector.exists (fn c => c = #"x" orelse c = #"X") digits then Text s
              else getOpt (numberValue (neg, digits), Text s)
            end
        | numeric v = v
    in
      case aff of
          AffText => (case v of
                          Int n => Text ((if n < 0 then "-" else "")
                                         ^ LargeInt.toString (LargeInt.abs n))
                        | Real _ => Text text
                        | _ => v)
        | AffBlob => v
          (* SQLite drops the sign of a zero here *)
        | AffReal => (case numeric v of
                          Int n => Real (Real.fromLargeInt n)
                        | Real r => Real (if Real.== (r, 0.0) then 0.0 else r)
                        | v' => v')
        | _ => integral (numeric v)
    end

  (* the constant at the head of the tokens following DEFAULT *)
  fun parseDefault (aff, toks) =
    let
      fun number (neg, s) =
        Option.map (fn v => defaultValue (aff, v, (if neg then "-" else "") ^ s))
                   (numberValue (neg, s))
      fun const v = SOME (defaultValue (aff, v, ""))
      fun word w = case upper w of
                       "NULL" => SOME Null
                     | "TRUE" => const (Int 1)
                     | "FALSE" => const (Int 0)
                     | _ => NONE
      fun literal [TNum s] = number (false, s)
        | literal [TOp #"-", TNum s] = number (true, s)
        | literal [TOp #"+", TNum s] = number (false, s)
        | literal [TStr s] = const (Text s)
        | literal [TBlob b] = SOME (Blob b)
        | literal [TWord w] = word w
        | literal (ts as TLParen :: _) =
            (case takeParen ts of (inside, []) => literal inside | _ => NONE)
        | literal _ = NONE
      fun current w = String.isPrefix "CURRENT_" (upper w)
    in
      case toks of
          TLParen :: _ => literal (#1 (takeParen toks))
        | TOp c :: t :: _ => literal [TOp c, t]
          (* outside parentheses a bare or quoted identifier is a string *)
        | TId s :: _ => const (Text s)
        | TWord w :: _ => (case word w of
                               NONE => if current w then NONE else const (Text w)
                             | v => v)
        | t :: _ => literal [t]
        | [] => raise Db "CREATE TABLE: DEFAULT without a value"
    end

  (* one column definition; also says whether it declares the PRIMARY KEY in a
     form that can alias the rowid (by an old quirk, DESC here cannot) *)
  fun parseColumn strict toks =
    let
      fun ident (TWord w) = SOME w
        | ident (TId w) = SOME w
        | ident (TStr w) = SOME w
        | ident _ = NONE
      val (name, rest) =
        case toks of
            t :: ts => (case ident t of SOME w => (w, ts)
                                      | NONE => raise Db "CREATE TABLE: expected a column name")
          | [] => raise Db "CREATE TABLE: empty column definition"
      fun endsType (t :: ts) =
            List.exists (fn k => k = tokUpper t)
              ["CONSTRAINT", "PRIMARY", "NOT", "NULL", "UNIQUE", "CHECK", "DEFAULT",
               "COLLATE", "REFERENCES", "AS"]
            orelse (tokUpper t = "GENERATED"
                    andalso (case ts of a :: _ => tokUpper a = "ALWAYS" | [] => false))
        | endsType [] = true
      (* the type name: words, then optionally (n) or (n, m) *)
      fun typeName (ts, acc) =
        if endsType ts then (List.rev acc, false, ts)
        else case ts of
                 t :: ts' => (case ident t of
                                  SOME w => typeName (ts', w :: acc)
                                | NONE => (case t of
                                               TLParen => (List.rev acc, true, #2 (takeParen ts))
                                             | _ => (List.rev acc, false, ts)))
               | [] => (List.rev acc, false, [])
      val (typeWords, sized, constraints) = typeName (rest, [])
      val aff = case (strict, List.map upper typeWords) of
                    (true, ["ANY"]) => AffBlob      (* STRICT tables: stored as given *)
                  | _ => affinityOf (String.concatWith " " typeWords)
      fun scan (ts, st as { pk, default, generated, virtual }) =
        case ts of
            [] => st
          | TLParen :: _ => scan (#2 (takeParen ts), st)
          | t :: rest =>
              (case tokUpper t of
                   (* each of these is followed by a name or action, which
                      must not be taken for a constraint: ON DELETE SET DEFAULT *)
                   "CONSTRAINT" => skipOne (rest, st)
                 | "COLLATE" => skipOne (rest, st)
                 | "REFERENCES" => skipOne (rest, st)
                 | "SET" => skipOne (rest, st)
                 | "PRIMARY" =>
                     let val desc = case rest of _ :: d :: _ => tokUpper d = "DESC" | _ => false
                     in scan (rest, { pk = not desc, default = default,
                                      generated = generated, virtual = virtual }) end
                 | "DEFAULT" =>
                     (case rest of
                          TLParen :: _ => scan (rest, withDefault (st, rest))
                        | TOp _ :: _ :: after => scan (after, withDefault (st, rest))
                        | _ => skipOne (rest, withDefault (st, rest)))
                 | "AS" =>
                     let
                       val (_, after) = takeParen rest
                       val stored = case after of s :: _ => tokUpper s = "STORED" | [] => false
                     in scan (after, { pk = pk, default = default,
                                       generated = true, virtual = not stored }) end
                 | _ => scan (rest, st))
      and skipOne ([], st) = st
        | skipOne (_ :: ts, st) = scan (ts, st)
      and withDefault ({ pk, generated, virtual, ... }, ts) =
            { pk = pk, default = parseDefault (aff, ts), generated = generated, virtual = virtual }
      val { pk, default, generated, virtual } =
        scan (constraints, { pk = false, default = SOME Null, generated = false, virtual = false })
      (* only a column declared exactly INTEGER can alias the rowid *)
      val isInteger = not sized andalso (case typeWords of [w] => sameName w "INTEGER" | _ => false)
    in
      { name = name, affinity = aff, isInteger = isInteger, pk = pk,
        default = default, generated = generated, virtual = virtual }
    end

  fun isTableConstraint piece =
    case piece of
        t :: _ => List.exists (fn k => k = tokUpper t)
                    ["CONSTRAINT", "PRIMARY", "UNIQUE", "CHECK", "FOREIGN"]
      | [] => false

  (* the column named by a single-column PRIMARY KEY(...) table constraint.
     The comma between table constraints is optional, hence the scan. *)
  fun tableKey toks =
    case toks of
        [] => NONE
      | TLParen :: _ => tableKey (#2 (takeParen toks))
      | t :: rest =>
          (case (tokUpper t, rest) of
               ("PRIMARY", _ :: (ts as TLParen :: _)) =>
                 let
                   fun first (TWord w :: _) = SOME w
                     | first (TId w :: _) = SOME w
                     | first (TStr w :: _) = SOME w
                     | first (TLParen :: ts) = first ts
                     | first _ = NONE
                 in case splitCommas (#1 (takeParen ts)) of [c] => first c | _ => NONE end
             | _ => tableKey rest)

  (* CREATE TABLE [IF NOT EXISTS] name (columns and constraints) [options] *)
  fun parseCreate toks =
    let
      fun isWords (ts, ks) =
        List.length ts >= List.length ks
        andalso ListPair.all (fn (t, k) => tokUpper t = k) (ts, ks)
      val afterTable = if isWords (toks, ["CREATE", "TABLE"]) then List.drop (toks, 2)
                       else raise Db "malformed CREATE TABLE"
      val ifNotExists = isWords (afterTable, ["IF", "NOT", "EXISTS"])
      val (name, body) =
        case if ifNotExists then List.drop (afterTable, 3) else afterTable of
            TWord w :: (ts as TLParen :: _) => (w, ts)
          | TId w :: (ts as TLParen :: _) => (w, ts)
          | TStr w :: (ts as TLParen :: _) => (w, ts)
          | _ => raise Db "malformed CREATE TABLE"
      val (inside, after) = takeParen body
      val options =
        List.map (fn [a, b] => if isWords ([a, b], ["WITHOUT", "ROWID"]) then "WITHOUT ROWID"
                               else raise Db "unsupported CREATE TABLE option"
                   | [a] => if tokUpper a = "STRICT" then "STRICT"
                            else raise Db "unsupported CREATE TABLE option"
                   | _ => raise Db "unsupported CREATE TABLE option")
                 (splitCommas after)
      fun has opt = List.exists (fn opt' => opt' = opt) options
      val withoutRowid = has "WITHOUT ROWID"
      val (constraints, defs) = List.partition isTableConstraint (splitCommas inside)
      val key = List.mapPartial tableKey constraints
      fun toCol { name, affinity, isInteger, pk, default, generated, virtual } : colInfo =
        { name = name, affinity = affinity, default = default,
          generated = generated, virtual = virtual,
          rowidAlias = isInteger andalso not withoutRowid
                       andalso (pk orelse List.exists (sameName name) key) }
    in
      { name = name, ifNotExists = ifNotExists, withoutRowid = withoutRowid,
        columns = case defs of [] => raise Db "CREATE TABLE: no columns"
                             | _ => List.map (toCol o parseColumn (has "STRICT")) defs }
    end

  (* convert a raw value to its affinity-adjusted form *)
  fun applyAffinity (aff, v) =
    case (aff, v) of (AffReal, Int n) => Real (Real.fromLargeInt n) | _ => v

  fun applyCol ({ affinity, rowidAlias, ... } : colInfo, rowid, raw) =
    if rowidAlias andalso isNull raw then Int rowid
    else applyAffinity (affinity, raw)

  (* pair a record's values with the columns.  Virtual columns are not in the
     record (their Null is a placeholder that [query] refuses to return), and
     a record that ends early predates the remaining columns. *)
  fun buildRow (cols : colInfo list, rowid, raws) =
    let
      fun go ([], _) = []
        | go (c :: cs, raws) =
            if #virtual c then Null :: go (cs, raws)
            else
              case raws of
                  r :: rs => applyCol (c, rowid, r) :: go (cs, rs)
                | [] =>
                    (case #default c of
                         SOME d => applyCol (c, rowid, d) :: go (cs, [])
                       | NONE => raise Unsupported ("unsupported DEFAULT on column " ^ #name c))
    in go (cols, raws) end

  (* =================================================================
     The database model
     ================================================================= *)
  (* [unreadable] explains why a table in the catalogue has no decoded rows *)
  type tableData = { name : string, columns : colInfo list, rows : row list,
                     unreadable : string option }
  type db = { pageSize : int, tables : tableData list }

  val magic = "SQLite format 3\^@"

  fun checkMagic v =
    if Word8Vector.length v < 100 then raise Db "file too small to be a SQLite database"
    else if Byte.bytesToString (sliceBytes (v, 0, 16)) = magic then ()
    else raise Db "not a SQLite 3 database (bad magic header)"

  fun textOf (Text s) = s | textOf _ = raise Db "schema: expected text value"
  fun intOf  (Int n)  = n | intOf  _ = raise Db "schema: expected integer value"

  (* sqlite_master columns: type, name, tbl_name, rootpage, sql.  A virtual
     table has no b-tree of its own: its rootpage is 0 or NULL. *)
  fun parseSchema img =
    List.mapPartial
      (fn (_, typ :: name :: _ :: rootp :: sql :: _) =>
            (case typ of
                 Text "table" =>
                   SOME (textOf name,
                         case rootp of
                             Null => NONE
                           | _ => let val p = intOf rootp in if p = 0 then NONE else SOME p end,
                         sql)
               | _ => NONE)
        | _ => NONE)
      (collectTable (img, 1) handle Unsupported why => raise Db ("schema: " ^ why))

  fun openImage v : image =
    let
      val () = checkMagic v
      val pageSz = let val ps = u16 (v, 16) in if ps = 1 then 65536 else ps end
      val () = if List.exists (fn p => p = pageSz)
                    [512, 1024, 2048, 4096, 8192, 16384, 32768, 65536] then ()
               else raise Db ("invalid page size " ^ Int.toString pageSz)
      val usable = pageSz - u8 (v, 20)
      val () = if usable < 480 then raise Db "invalid reserved space per page" else ()
      (* 1 = UTF-8; 0 is an empty database whose encoding is not chosen yet *)
      val () = if u32 (v, 56) <= 1 then ()
               else raise Db "unsupported text encoding (only UTF-8 is supported)"
      val pages = (Word8Vector.length v - 1) div pageSz + 1
    in { v = v, pageSz = pageSz, usable = usable, seen = Array.array (pages + 1, false) } end

  fun openBytes v =
    let
      val img = openImage v
      fun table (name, NONE, _) : tableData =
            { name = name, columns = [], rows = [],
              unreadable = SOME ("virtual table (unsupported): " ^ name) }
        | table (name, SOME rootpage, sql) =
            let val { columns, withoutRowid, ... } = parseCreate (statement (textOf sql))
            in
              if withoutRowid
              then { name = name, columns = columns, rows = [],
                     unreadable = SOME ("WITHOUT ROWID table (unsupported): " ^ name) }
              else { name = name, columns = columns, unreadable = NONE,
                     rows = List.map (fn (rowid, raws) => buildRow (columns, rowid, raws))
                                     (collectTable (img, rootpage)) }
                   handle Unsupported why =>
                     { name = name, columns = columns, rows = [],
                       unreadable = SOME (why ^ ": " ^ name) }
            end
    in { pageSize = #pageSz img, tables = List.map table (parseSchema img) } end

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
    case List.find (fn t => sameName (#name t) name) (#tables db) of
        SOME t => t
      | NONE => raise Db ("no such table: " ^ name)

  fun columns db name =
    let val t = findTable db name
    in case (#columns t, #unreadable t) of
           ([], SOME why) => raise Db why
         | (cols, _) => List.map #name cols
    end

  (* [findTable] for a statement that touches the rows *)
  fun readableTable db name =
    let val t = findTable db name
    in case #unreadable t of SOME why => raise Db why | NONE => t end


  (* =================================================================
     query: SELECT * FROM t | SELECT c1, c2 FROM t
     ================================================================= *)
  datatype sel = SelAll | SelCols of string list

  fun parseSelect raw =
    case statement raw of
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
              val sel = case colToks of [TStar] => SelAll | _ => SelCols (nameList colToks)
              val table =
                case tblToks of
                    [TWord t] => t
                  | [TId t] => t
                  | (TWord _ :: _) => raise Db "unsupported clause after the table name"
                  | (TId _ :: _) => raise Db "unsupported clause after the table name"
                  | _ => raise Db "expected table name after FROM"
            in (sel, table) end

  fun query db raw =
    let
      val (sel, tblName) = parseSelect raw
      val t = readableTable db tblName
      fun colIndex name =
        let
          fun go (_, []) = raise Db ("no such column: " ^ name)
            | go (i, c :: cs) = if sameName (#name c) name then (stored c; i) else go (i + 1, cs)
        in go (0, #columns t) end
      and stored (c : colInfo) =
        if #virtual c
        then raise Db ("virtual generated column (unsupported): " ^ #name c) else ()
    in
      case sel of
          SelAll => (List.app stored (#columns t); #rows t)
        | SelCols names =>
            let val idxs = List.map colIndex names
            in List.map (fn r => List.map (fn i => List.nth (r, i)) idxs) (#rows t) end
    end

  (* =================================================================
     exec: in-memory CREATE TABLE / INSERT (model only — no byte writer)
     ================================================================= *)
  fun numToValue (neg, s) =
    case numberValue (neg, s) of SOME v => v | NONE => raise Db ("bad number: " ^ s)

  (* each comma-separated entry must be a single literal *)
  fun parseValue toks =
    case toks of
        [TNum s] => numToValue (false, s)
      | [TOp #"-", TNum s] => numToValue (true, s)
      | [TOp #"+", TNum s] => numToValue (false, s)
      | [TStr s] => Text s
      | [TBlob b] => Blob b
      | [TWord w] => if upper w = "NULL" then Null
                     else raise Db ("unexpected token in VALUES: " ^ w)
      | [] => raise Db "empty value in VALUES list"
      | _ => raise Db "malformed VALUES list"

  fun parseValueList inside = List.map parseValue (splitCommas inside)

  fun execCreate (db : db, toks) : db =
    let
      val { name, ifNotExists, columns, ... } = parseCreate toks
    in
      if List.exists (fn t => sameName (#name t) name) (#tables db) then
        (if ifNotExists then db else raise Db ("table already exists: " ^ name))
      else
        { pageSize = #pageSize db,
          tables = #tables db @ [{ name = name, columns = columns, rows = [], unreadable = NONE }] }
    end

  fun execInsert (db : db, toks) : db =
    let
      val rest0 = case toks of
                      (i :: into :: r) =>
                        if tokUpper i = "INSERT" andalso tokUpper into = "INTO" then r
                        else raise Db "malformed INSERT"
                    | _ => raise Db "malformed INSERT"
      val (name, rest1) = case rest0 of (TWord nm :: r) => (nm, r)
                                      | (TId nm :: r) => (nm, r)
                                      | _ => raise Db "expected table name in INSERT"
      val (explicitCols, rest2) =
        case rest1 of
            (TLParen :: _) => let val (inside, after) = takeParen rest1
                              in (SOME (nameList inside), after) end
          | _ => (NONE, rest1)
      val rest3 = case rest2 of (v :: r) => if tokUpper v = "VALUES" then r
                                            else raise Db "expected VALUES"
                              | _ => raise Db "expected VALUES"
      fun parseTuples (ts as (TLParen :: _)) =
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
      val t = readableTable db name
      val cols = #columns t
      val () = if List.exists #generated cols
               then raise Db ("INSERT into a table with generated columns (unsupported): " ^ name)
               else ()
      val names = getOpt (explicitCols, List.map #name cols)
      val () = List.app
                 (fn n => if List.exists (fn c => sameName (#name c) n) cols then ()
                          else raise Db ("table " ^ name ^ " has no column named " ^ n))
                 names
      fun buildInsertRow vals =
        if List.length vals <> List.length names
        then raise Db (Int.toString (List.length vals) ^ " values for "
                       ^ Int.toString (List.length names) ^ " columns")
        else
          let
            val pairs = ListPair.zip (names, vals)
            (* as in SQLite, the first mention of a repeated column wins *)
            fun valueFor cn = case List.find (fn (n, _) => sameName n cn) pairs of
                                  SOME (_, x) => x | NONE => Null
          in List.map (fn c => applyAffinity (#affinity c, valueFor (#name c))) cols end
      val newRows = #rows t @ List.map buildInsertRow tuples
      val newTable = { name = #name t, columns = cols, rows = newRows, unreadable = NONE }
    in
      { pageSize = #pageSize db,
        tables = List.map (fn tt => if #name tt = #name t then newTable else tt) (#tables db) }
    end

  fun exec db raw =
    let val toks = statement raw in
      case toks of
          (c1 :: c2 :: _) =>
            if tokUpper c1 = "CREATE" andalso tokUpper c2 = "TABLE" then execCreate (db, toks)
            else if tokUpper c1 = "INSERT" then execInsert (db, toks)
            else raise Db "unsupported statement (only CREATE TABLE / INSERT)"
        | _ => raise Db "unsupported statement"
    end
end
