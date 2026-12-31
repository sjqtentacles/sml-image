(* test_edge.sml -- degenerate sizes and malformed inputs raise Image cleanly. *)

structure EdgeTests =
struct
  structure I = Image
  open Support

  fun px (r,g,b,a) = { r=Word8.fromInt r, g=Word8.fromInt g,
                       b=Word8.fromInt b, a=Word8.fromInt a } : I.rgba8

  fun truncEnd (v, n) =
    Word8VectorSlice.vector
      (Word8VectorSlice.slice (v, 0, SOME (Word8Vector.length v - n)))

  fun run () =
    let
      val _ = Harness.section "degenerate dimensions"
      val one = I.fill (1,1) (px (5,6,7,8))
      val () = Harness.check "1x1 PNG round-trip"
                 (I.getPixel (I.decodePng (I.encodePng one)) (0,0) = px (5,6,7,8))
      val () = Harness.check "1x1 BMP round-trip"
                 (I.getPixel (I.decodeBmp (I.encodeBmp one)) (0,0) = px (5,6,7,8))
      val zeroW = I.fill (0, 3) (px (0,0,0,255))
      val () = Harness.check "0-width image has empty data"
                 (Word8Vector.length (#data zeroW) = 0)
      (* zero is an invalid IHDR width or height in the PNG specification *)
      val () = checkImageExn "encodePng rejects a 0-dim image"
                 (fn () => I.encodePng zeroW)
      val () = Harness.check "BMP round-trip of 0-dim image"
                 (let val d = I.decodeBmp (I.encodeBmp zeroW)
                  in #width d = 0 andalso #height d = 3 end)
      val () = checkImageExn "fill 65536x65536"
                 (fn () => I.fill (65536, 65536) (px (0,0,0,0)))

      val _ = Harness.section "out-of-range pixel access"
      val () = checkImageExn "getPixel beyond width"
                 (fn () => I.getPixel one (1, 0))
      val () = checkImageExn "getPixel negative"
                 (fn () => I.getPixel one (~1, 0))
      val short = { width = 1, height = 1, data = bytes [] } : I.image
      val () = checkImageExn "getPixel on data of the wrong length"
                 (fn () => I.getPixel short (0, 0))
      val () = checkImageExn "setPixel on data of the wrong length"
                 (fn () => I.setPixel short (0, 0) (px (0,0,0,0)))
      val () = checkImageExn "getPixel when 4*width*height exceeds int"
                 (fn () => I.getPixel { width = 65536, height = 65536, data = bytes [] } (0, 0))

      val _ = Harness.section "malformed PNG"
      val () = checkImageExn "bad PNG signature"
                 (fn () => I.decodePng (Word8Vector.fromList [0w0,0w1,0w2,0w3,0w4,0w5,0w6,0w7,0w8]))
      val () = checkImageExn "truncated PNG (no IEND)"
                 (fn () => I.decodePng (truncEnd (Fixtures.png_rgba_none, 12)))
      val () = checkImageExn "corrupt IDAT zlib (bad adler)"
                 (fn () =>
                    let
                      val v = Fixtures.png_rgba_none
                      val n = Word8Vector.length v
                      (* byte 40 is the last letter of the chunk type "IDAT": the
                         chunk CRC no longer matches. Damage inside the zlib
                         data is tested below ("wrong Adler-32 ..."). *)
                      val corrupt =
                        Word8Vector.mapi
                          (fn (i, b) => if i = 40 then b + 0w1 else b) v
                    in I.decodePng corrupt end)

      val _ = Harness.section "PNG chunk checks"
      val png = Fixtures.png_rgba_none    (* IHDR at 8, IDAT at 33, IEND at 80 *)
      val head = slice (png, 0, SOME 8)
      val iend = slice (png, Word8Vector.length png - 12, NONE)
      fun be n = bytes [Word8.fromInt (n div 16777216), Word8.fromInt (n div 65536 mod 256),
                        Word8.fromInt (n div 256 mod 256), Word8.fromInt (n mod 256)]
      fun crcOf v =
        let val c = Inflate.crc32 v
            fun b s = Word8.fromInt (Word32.toInt (Word32.andb (Word32.>> (c, s), 0wxFF)))
        in bytes [b 0w24, b 0w16, b 0w8, b 0w0] end
      fun chunk (typ, payload) =
        let val body = Word8Vector.concat [text typ, payload]
        in Word8Vector.concat [be (Word8Vector.length payload), body, crcOf body] end
      fun rebuild chunks = I.decodePng (Word8Vector.concat (head :: chunks @ [iend]))
      fun ihdr (w, h) = chunk ("IHDR", Word8Vector.concat [w, h, bytes [0w8,0w6,0w0,0w0,0w0]])
      val idatData = slice (png, 41, SOME 35)
      val idat = chunk ("IDAT", idatData)
      val okHdr = ihdr (be 3, be 2)
      val () = checkImage "rebuilt file decodes"
                 (Fixtures.width, Fixtures.height, Fixtures.expected)
                 (rebuild [okHdr, idat])
      fun flip i = Word8Vector.mapi (fn (j, b) => if i = j then b + 0w1 else b)
      val () = checkImageExn "wrong IHDR CRC" (fn () => I.decodePng (flip 29 png))
      val () = checkImageExn "wrong IDAT CRC" (fn () => I.decodePng (flip 76 png))
      val () = checkImageExn "wrong CRC on an ignored chunk"
                 (fn () => rebuild [okHdr, flip 9 (chunk ("tEXt", text "a\000b")), idat])
      val () = checkImageExn "file cut inside IDAT"
                 (fn () => I.decodePng (truncEnd (png, 20)))
      val () = checkImageExn "wrong Adler-32 behind a valid CRC"
                 (fn () => rebuild [okHdr, chunk ("IDAT", flip 34 idatData)])
      val () = checkImageExn "zlib preset-dictionary stub"
                 (fn () => rebuild [okHdr, chunk ("IDAT", bytes [0wx78,0wx20,0w0,0w0,0w0,0w0])])
      val () = checkImageExn "no IDAT" (fn () => rebuild [okHdr])
      val () = checkImageExn "short IHDR"
                 (fn () => rebuild [chunk ("IHDR", bytes [0w0,0w0,0w0,0w1]), idat])
      val () = checkImageExn "chunk length 2^32-1"
                 (fn () => rebuild [okHdr, bytes [0wxFF,0wxFF,0wxFF,0wxFF], text "IDAT"])
      val () = checkImageExn "chunk length 2^31-1"
                 (fn () => rebuild [okHdr, bytes [0wx7F,0wxFF,0wxFF,0wxFF], text "IDAT"])
      val () = checkImageExn "zero width" (fn () => rebuild [ihdr (be 0, be 2), idat])
      val () = checkImageExn "zero height" (fn () => rebuild [ihdr (be 3, be 0), idat])
      val () = checkImageExn "65536x65536"
                 (fn () => rebuild [ihdr (be 65536, be 65536), idat])
      val () = checkImageExn "width 2^32-1"
                 (fn () => rebuild [ihdr (bytes [0wxFF,0wxFF,0wxFF,0wxFF], be 1), idat])

      val _ = Harness.section "malformed BMP / TGA"
      val () = checkImageExn "bad BMP magic"
                 (fn () => I.decodeBmp (Word8Vector.fromList [0w0,0w0,0w0,0w0]))
      val () = checkImageExn "TGA RLE type unsupported"
                 (fn () =>
                    let val v = I.encodeTga one
                    in I.decodeTga (Word8Vector.mapi
                         (fn (i,b) => if i = 2 then 0w10 (* RLE truecolor *) else b) v)
                    end)

      val _ = Harness.section "out-of-range PNM header field"
      (* A header dimension/maxval outside the fixed 32-bit `int` range must
         fail with the documented `Image` exception on every compiler -- never
         `Overflow`, which MLton's 32-bit `Int.fromString` raises past 2^31
         while Poly/ML's 63-bit int silently accepts it.  This keeps decoding
         identical (and total) under both compilers. *)
      fun raisesImage thunk =
        (ignore (thunk ()); false)
          handle I.Image _ => true | _ => false
      val () = Harness.check "12-digit width -> Image"
                 (raisesImage (fn () =>
                    I.decodePnm (Byte.stringToBytes "P6 999999999999 1 255 ")))
      val () = Harness.check "width 2147483648 (2^31) -> Image"
                 (raisesImage (fn () =>
                    I.decodePnm (Byte.stringToBytes "P6 2147483648 1 255 ")))
      val () = Harness.check "12-digit maxval -> Image"
                 (raisesImage (fn () =>
                    I.decodePnm (Byte.stringToBytes "P6 1 1 999999999999 ")))

      val _ = Harness.section "format detection"
      val () = Harness.check "detect returns NONE on garbage"
                 (I.detect (Word8Vector.fromList [0w0, 0w1]) = NONE)
      val () = Harness.check "detect returns NONE on empty input"
                 (I.detect (bytes []) = NONE)
      val () = checkImageExn "decode of unrecognized bytes"
                 (fn () => I.decode (bytes [0w0, 0w1]))
      val () = checkImageExn "decode of empty input" (fn () => I.decode (bytes []))
    in () end
end
