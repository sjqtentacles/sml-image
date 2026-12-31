(* support.sml -- shared helpers for image tests. *)

structure Support =
struct
  structure I = Image

  fun dataEq (a : Word8Vector.vector, b : Word8Vector.vector) =
    Word8Vector.length a = Word8Vector.length b
    andalso Word8Vector.foldli
              (fn (i, x, ok) => ok andalso Word8Vector.sub (b, i) = x) true a

  (* compare a decoded image's pixels to a flat expected RGBA8 vector *)
  fun checkImage name (w, h, expected) (img : I.image) =
    let
      val { width, height, data } = img
      val ok = width = w andalso height = h andalso dataEq (expected, data)
    in
      if ok then Harness.check name true
      else
        ( Harness.check name false
        ; print ("       dims " ^ Int.toString width ^ "x" ^ Int.toString height
                 ^ " (want " ^ Int.toString w ^ "x" ^ Int.toString h ^ "), "
                 ^ "len " ^ Int.toString (Word8Vector.length data)
                 ^ " vs " ^ Int.toString (Word8Vector.length expected) ^ "\n") )
    end

  fun checkData name (expected, actual) =
    Harness.check name (dataEq (expected, actual))

  (* The thunk must raise `Image` itself, not Subscript/Size/Overflow/Inflate. *)
  fun checkImageExn name thunk =
    Harness.check name
      ((ignore (thunk ()); false) handle I.Image _ => true | _ => false)

  val bytes = Word8Vector.fromList
  val text = Byte.stringToBytes
  fun slice (v, i, n) = Word8VectorSlice.vector (Word8VectorSlice.slice (v, i, n))

  fun px (r, g, b, a) = { r = Word8.fromInt r, g = Word8.fromInt g,
                          b = Word8.fromInt b, a = Word8.fromInt a } : I.rgba8

  fun sameImage (a : I.image, b : I.image) =
    #width a = #width b andalso #height a = #height b
    andalso dataEq (#data a, #data b)

  (* "0A1F" -> bytes *)
  fun fromHex s =
    let
      fun digit i =
        let val c = String.sub (s, i)
        in if Char.isDigit c then Char.ord c - Char.ord #"0"
           else Char.ord (Char.toUpper c) - Char.ord #"A" + 10
        end
    in
      Word8Vector.fromList
        (List.tabulate (String.size s div 2,
                        fn i => Word8.fromInt (digit (2 * i) * 16 + digit (2 * i + 1))))
    end

  (* --- building PNG files chunk by chunk --- *)

  fun be32 n = bytes [Word8.fromInt (n div 16777216), Word8.fromInt (n div 65536 mod 256),
                      Word8.fromInt (n div 256 mod 256), Word8.fromInt (n mod 256)]
  fun be32w (w : Word32.word) =
    let fun b s = Word8.fromInt (Word32.toInt (Word32.andb (Word32.>> (w, s), 0wxFF)))
    in bytes [b 0w24, b 0w16, b 0w8, b 0w0] end
  fun pngChunk (typ, payload) =
    let val body = Word8Vector.concat [text typ, payload]
    in Word8Vector.concat [be32 (Word8Vector.length payload), body,
                           be32w (Inflate.crc32 body)]
    end
  val pngSig = bytes [0wx89,0wx50,0wx4E,0wx47,0wx0D,0wx0A,0wx1A,0wx0A]
  val pngEnd = pngChunk ("IEND", bytes [])
  (* the signature, the given chunks, then IEND *)
  fun pngFile chunks = Word8Vector.concat (pngSig :: chunks @ [pngEnd])
  fun pngIhdr (w, h, depth, colorType, interlace) =
    pngChunk ("IHDR", Word8Vector.concat
                        [be32 w, be32 h, bytes [depth, colorType, 0w0, 0w0, interlace]])
  (* a zlib stream holding `raw` in one stored block (under 65536 bytes) *)
  fun zlibStored raw =
    let val n = Word8Vector.length raw
        fun le16 k = [Word8.fromInt (k mod 256), Word8.fromInt (k div 256)]
    in Word8Vector.concat
         [bytes ([0wx78, 0wx01, 0w1] @ le16 n @ le16 (65535 - n)), raw,
          be32w (Inflate.adler32 raw)]
    end
  (* IDAT from the filtered scanlines, given as a byte list *)
  fun pngIdat raw = pngChunk ("IDAT", zlibStored (bytes raw))

  (* Rewrite the CRC of every chunk so that damage inside a chunk reaches the
     decoder proper instead of stopping at the CRC check. Stops at the first
     chunk whose length does not fit. *)
  fun pngFixCrcs v =
    let
      val n = Word8Vector.length v
      val a = Word8Array.array (n, 0w0)
      val () = Word8Array.copyVec { src = v, dst = a, di = 0 }
      fun go pos =
        if pos + 12 > n then ()
        else
          let
            fun b i = Word32.fromInt (Word8.toInt (Word8Vector.sub (v, pos + i)))
            val len = Word32.<< (b 0, 0w24) + Word32.<< (b 1, 0w16) + Word32.<< (b 2, 0w8) + b 3
          in
            if len > Word32.fromInt (n - pos - 12) then ()
            else
              let val l = Word32.toInt len
                  val crc = be32w (Inflate.crc32 (slice (v, pos + 4, SOME (l + 4))))
              in Word8Array.copyVec { src = crc, dst = a, di = pos + 8 + l };
                 go (pos + 12 + l)
              end
          end
      val () = if n >= 8 then go 8 else ()
    in Word8Array.vector a end

  (* --- deterministic pseudo-random data (the seed is an input) --- *)

  fun lcgBytes (seed : Word32.word) n =
    let
      fun go (0, _, acc) = List.rev acc
        | go (k, s, acc) =
            let val s' = s * 0w1103515245 + 0w12345
            in go (k - 1, s',
                   Word8.fromInt (Word32.toInt (Word32.andb (Word32.>> (s', 0w16), 0wxFF)))
                   :: acc)
            end
    in Word8Vector.fromList (go (n, seed, [])) end

  fun lcgImage seed (w, h) : I.image =
    { width = w, height = h, data = lcgBytes seed (4 * w * h) }

  (* the same image with every alpha set to 255 *)
  fun opaque ({ width, height, data } : I.image) : I.image =
    { width = width, height = height,
      data = Word8Vector.mapi (fn (i, b) => if i mod 4 = 3 then 0wxFF else b) data }

  (* Every single-byte change of `v` (three variants per position, skipping
     positions where `skip` holds) must make `decode` either succeed or raise
     `Image`: nothing else may escape. Returns the number of offenders. *)
  fun mutationEscapes decode skip v =
    let
      fun try (i, f) =
        let val m = Word8Vector.mapi (fn (j, b) => if i = j then f b else b) v
        in (ignore (decode m); 0) handle I.Image _ => 0 | _ => 1 end
      fun go (i, bad) =
        if i >= Word8Vector.length v then bad
        else if skip i then go (i + 1, bad)
        else go (i + 1, bad + try (i, fn b => Word8.xorb (b, 0w1))
                            + try (i, fn b => Word8.xorb (b, 0wx80))
                            + try (i, fn _ => 0wxFF))
    in go (0, 0) end

  (* Every proper prefix must raise `Image`; with `mayDecode` a prefix may
     also decode (a BMP may lack the padding of its last row). Returns the
     number of offenders. *)
  fun prefixEscapes mayDecode decode v =
    let
      fun go (n, bad) =
        if n >= Word8Vector.length v then bad
        else go (n + 1,
                 bad + ((ignore (decode (slice (v, 0, SOME n))); if mayDecode then 0 else 1)
                        handle I.Image _ => 0 | _ => 1))
    in go (0, 0) end
end
