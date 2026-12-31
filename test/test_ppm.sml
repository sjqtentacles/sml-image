(* test_ppm.sml -- Netpbm encode/decode and ASCII/binary parsing. *)

structure PpmTests =
struct
  structure I = Image
  open Support

  fun px (r,g,b,a) = { r=Word8.fromInt r, g=Word8.fromInt g,
                       b=Word8.fromInt b, a=Word8.fromInt a } : I.rgba8

  fun run () =
    let
      val _ = Harness.section "Netpbm round-trip"
      val img = I.setPixel (I.fill (2,2) (px (10,20,30,255))) (1,1) (px (200,100,50,255))
      val back = I.decodePnm (I.encodePpm img)
      val () = Harness.check "P6 encode->decode preserves opaque pixels"
                 (I.getPixel back (1,1) = px (200,100,50,255)
                  andalso I.getPixel back (0,0) = px (10,20,30,255))

      val _ = Harness.section "ASCII P3 parsing"
      val p3 = Byte.stringToBytes "P3\n# a comment\n1 1\n255\n10 20 30\n"
      val a = I.getPixel (I.decodePnm p3) (0,0)
      val () = Harness.check "P3 with comment parses rgb"
                 (a = px (10,20,30,255))

      val _ = Harness.section "binary P6 parsing"
      val p6 = Word8Vector.concat
                 [ Byte.stringToBytes "P6 1 1 255 ",
                   Word8Vector.fromList [0w1, 0w2, 0w3] ]
      val () = Harness.check "P6 raw bytes parse"
                 (I.getPixel (I.decodePnm p6) (0,0) = px (1,2,3,255))

      val _ = Harness.section "PGM (grayscale)"
      val p5 = Word8Vector.concat
                 [ Byte.stringToBytes "P5 2 1 255 ", Word8Vector.fromList [0w64, 0w200] ]
      val g = I.decodePnm p5
      val () = Harness.check "P5 gray expands to r=g=b"
                 (I.getPixel g (0,0) = px (64,64,64,255)
                  andalso I.getPixel g (1,0) = px (200,200,200,255))

      val _ = Harness.section "Netpbm malformed headers and samples"
      fun rejects name s = checkImageExn name (fn () => I.decodePnm (text s))
      val () = rejects "negative width" "P6 -1 1 255 "
      val () = rejects "SML-style negative width" "P6 ~1 1 255 "
      val () = rejects "digits followed by a letter" "P3 1x 1 255 1 2 3"
      val () = rejects "sample above maxval" "P3 1 1 255 256 0 0"
      val () = rejects "negative sample" "P3 1 1 255 0 0 -1"
      val () = rejects "too few ASCII samples" "P3 1 1 255 1 2"
      val () = rejects "too few binary samples" "P6 1 1 255 \001\002"
      val () = rejects "P6 65536x65536" "P6 65536 65536 255 "
      val () = rejects "P3 20000x20000 without samples" "P3 20000 20000 255 1 2 3"
      val () = rejects "unknown magic P9" "P9 1 1 255 \001\002\003"
      val () = rejects "bitmap magic P1" "P1 1 1 255 1 1 1"
      val () = Harness.check "sample equal to maxval"
                 (I.getPixel (I.decodePnm (text "P2 1 1 255 255")) (0,0)
                  = px (255,255,255,255))
      val () = Harness.check "comment directly after a number (ASCII)"
                 (I.getPixel (I.decodePnm (text "P3 1#w h\n1 255#max\n1 2 3")) (0,0)
                  = px (1,2,3,255))
      val () = Harness.check "comment directly after maxval (binary)"
                 (I.getPixel (I.decodePnm (text "P6 1 1 255#a b\n\001\002\003")) (0,0)
                  = px (1,2,3,255))

      val _ = Harness.section "encodePgm / encodePpm bytes"
      (* luma (77 r + 150 g + 29 b) div 256: red 255 -> 76, (10,20,30) -> 18 *)
      val two = I.make (2, 1, bytes [0w255,0w0,0w0,0w7, 0w10,0w20,0w30,0w255])
      val () = checkData "encodePgm: header and luma bytes"
                 (Word8Vector.concat [text "P5\n2 1\n255\n", bytes [0w76, 0w18]],
                  I.encodePgm two)
      val () = checkData "encodePpm: header and RGB bytes, alpha dropped"
                 (Word8Vector.concat [text "P6\n2 1\n255\n",
                                      bytes [0w255,0w0,0w0, 0w10,0w20,0w30]],
                  I.encodePpm two)
      val () = checkData "encodePgm: white stays 255, black 0, pure green 149, pure blue 28"
                 (Word8Vector.concat [text "P5\n4 1\n255\n", bytes [0w255, 0w0, 0w149, 0w28]],
                  I.encodePgm (I.make (4, 1, bytes [0w255,0w255,0w255,0w0, 0w0,0w0,0w0,0w255,
                                                    0w0,0w255,0w0,0w255, 0w0,0w0,0w255,0w255])))
      val () = checkImage "decodePnm (encodePgm img) is gray and opaque"
                 (2, 1, bytes [0w76,0w76,0w76,0w255, 0w18,0w18,0w18,0w255])
                 (I.decodePnm (I.encodePgm two))
      val () = checkData "encodePgm of a 0x2 image is the header alone"
                 (text "P5\n0 2\n255\n", I.encodePgm (I.fill (0, 2) (px (1,2,3,4))))
      val () = Harness.check "0x2 PPM round-trips its dimensions"
                 (let val d = I.decodePnm (I.encodePpm (I.fill (0, 2) (px (1,2,3,4))))
                  in #width d = 0 andalso #height d = 2 end)

      val _ = Harness.section "ASCII P2 / P3 rasters"
      val () = checkImage "P2 3x2"
                 (3, 2, bytes [0w0,0w0,0w0,0w255, 0w7,0w7,0w7,0w255, 0w255,0w255,0w255,0w255,
                               0w100,0w100,0w100,0w255, 0w1,0w1,0w1,0w255, 0w9,0w9,0w9,0w255])
                 (I.decodePnm (text "P2\n3 2\n255\n0 7 255\n100 1 9\n"))
      val () = checkImage "P3 2x2 with mixed whitespace"
                 (2, 2, bytes [0w1,0w2,0w3,0w255, 0w4,0w5,0w6,0w255,
                               0w7,0w8,0w9,0w255, 0w10,0w11,0w12,0w255])
                 (I.decodePnm (text "P3 2 2 255\n1 2 3\t4 5 6\r\n7 8 9 10\n11 12"))
      val () = Harness.check "P2 and P5 of the same samples decode alike"
                 (sameImage (I.decodePnm (text "P2 2 1 255 65 66"),
                             I.decodePnm (text "P5 2 1 255 AB")))
      val () = Harness.check "P3 and P6 of the same samples decode alike"
                 (sameImage (I.decodePnm (text "P3 1 1 255 65 66 67"),
                             I.decodePnm (text "P6 1 1 255 ABC")))

      val _ = Harness.section "Netpbm detect and dispatch"
      val () = Harness.check "detect P2, P3, P5, P6"
                 (List.all (fn s => I.detect (text s) = SOME I.PNM) ["P2", "P3", "P5", "P6"])
      val () = Harness.check "detect on encodePpm and encodePgm output"
                 (I.detect (I.encodePpm two) = SOME I.PNM
                  andalso I.detect (I.encodePgm two) = SOME I.PNM)
      val () = Harness.check "detect rejects P0 and P7"
                 (I.detect (text "P0") = NONE andalso I.detect (text "P7") = NONE)
      val () = checkImage "decode dispatches to PNM"
                 (1, 1, bytes [0w1,0w2,0w3,0w255])
                 (I.decode (text "P3 1 1 255 1 2 3"))
    in () end
end
