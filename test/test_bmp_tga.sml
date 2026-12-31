(* test_bmp_tga.sml -- BMP and TGA decode/encode, padding, and origin/flip. *)

structure BmpTgaTests =
struct
  structure I = Image
  open Support

  fun px (r,g,b,a) = { r=Word8.fromInt r, g=Word8.fromInt g,
                       b=Word8.fromInt b, a=Word8.fromInt a } : I.rgba8

  (* a 3x2 image whose row width (3) forces BMP's 4-byte row padding for 24-bit,
     and exercises non-trivial pixel placement. *)
  fun sample () =
    let
      val img0 = I.fill (3,2) (px (0,0,0,255))
      val img1 = I.setPixel img0 (0,0) (px (10,20,30,255))
      val img2 = I.setPixel img1 (2,0) (px (40,50,60,255))
      val img3 = I.setPixel img2 (0,1) (px (70,80,90,255))
    in I.setPixel img3 (2,1) (px (100,110,120,128)) end

  fun run () =
    let
      val img = sample ()

      val _ = Harness.section "BMP"
      val bmp = I.decodeBmp (I.encodeBmp img)
      val () = Harness.check "BMP 32-bit round-trip (top-down)"
                 (I.getPixel bmp (0,0) = px (10,20,30,255)
                  andalso I.getPixel bmp (2,0) = px (40,50,60,255)
                  andalso I.getPixel bmp (0,1) = px (70,80,90,255)
                  andalso I.getPixel bmp (2,1) = px (100,110,120,128))
      val () = Harness.check "BMP detect" (I.detect (I.encodeBmp img) = SOME I.BMP)

      val _ = Harness.section "TGA"
      val tga = I.decodeTga (I.encodeTga img)
      val () = Harness.check "TGA 32-bit truecolor round-trip"
                 (I.getPixel tga (0,0) = px (10,20,30,255)
                  andalso I.getPixel tga (2,1) = px (100,110,120,128))
      val () = Harness.check "TGA descriptor declares 8 alpha bits, top origin"
                 (Word8Vector.sub (I.encodeTga img, 17) = 0wx28)
      fun tgaHeader (wLo, wHi, hLo, hHi) =
        bytes [0w0,0w0,0w2,0w0,0w0,0w0,0w0,0w0,0w0,0w0,0w0,0w0,
               wLo,wHi,hLo,hHi,0w32,0w32]
      val () = checkImageExn "TGA 65535x65535 header only"
                 (fn () => I.decodeTga (tgaHeader (0wxFF,0wxFF,0wxFF,0wxFF)))
      val () = checkImageExn "TGA truncated"
                 (fn () => I.decodeTga (tgaHeader (0w2,0w0,0w2,0w0)))
      val () = checkImageExn "encodeTga width 65536"
                 (fn () => I.encodeTga (I.fill (65536,1) (px (0,0,0,0))))
      val () = Harness.check "encodeTga width 65535"
                 (#width (I.decodeTga (I.encodeTga (I.fill (65535,1) (px (0,0,0,0))))) = 65535)

      val _ = Harness.section "BMP alpha"
      (* 40-byte BITMAPINFOHEADER; `rest` is everything after it. *)
      fun le n = [Word8.fromInt (n mod 256), Word8.fromInt (n div 256 mod 256),
                  Word8.fromInt (n div 65536 mod 256), 0w0]
      fun bmpFile (w, h, bpp, comp, off, rest) =
        bytes ([0wx42,0wx4D] @ le 0 @ le 0 @ le off @ le 40 @ w @ h
               @ [0w1,0w0,bpp,0w0] @ le comp @ le 0 @ le 0 @ le 0 @ le 0 @ le 0
               @ rest)
      fun at img x = I.getPixel img (x, 0)
      val x1 = I.decodeBmp (bmpFile (le 1, le 1, 0w32, 0, 54, [0w30,0w20,0w10,0w0]))
      val () = Harness.check "32-bit BI_RGB with unused fourth byte is opaque"
                 (at x1 0 = px (10,20,30,255))
      val x2 = I.decodeBmp (bmpFile (le 2, le 1, 0w32, 0, 54,
                                     [0w30,0w20,0w10,0w0, 0w60,0w50,0w40,0w7]))
      val () = Harness.check "32-bit BI_RGB with any fourth byte set keeps alpha"
                 (at x2 0 = px (10,20,30,0) andalso at x2 1 = px (40,50,60,7))
      (* masks in R,G,B order: here R is the low byte, unlike BI_RGB *)
      val rgbx = [0wxFF,0w0,0w0,0w0, 0w0,0wxFF,0w0,0w0, 0w0,0w0,0wxFF,0w0]
      val () = Harness.check "BI_BITFIELDS byte order comes from the masks"
                 (at (I.decodeBmp (bmpFile (le 1, le 1, 0w32, 3, 66,
                                            rgbx @ [0w10,0w20,0w30,0w0]))) 0
                  = px (10,20,30,255))
      (* 10-bit R, 10-bit G, 5-bit B: 0x3FF -> 255, 0x200 -> 128, 0x1F -> 255 *)
      val wide = [0wxFF,0w3,0w0,0w0, 0w0,0wxFC,0wx0F,0w0, 0w0,0w0,0wxF0,0w1]
      val () = Harness.check "BI_BITFIELDS wide and narrow masks scale to 8 bits"
                 (at (I.decodeBmp (bmpFile (le 1, le 1, 0w32, 3, 66,
                                            wide @ [0wxFF,0w3,0wxF8,0w1]))) 0
                  = px (255,128,255,255))
      val () = checkImageExn "BI_BITFIELDS with a mask that has a hole"
                 (fn () => I.decodeBmp (bmpFile (le 1, le 1, 0w32, 3, 66,
                    [0w5,0w0,0w0,0w0, 0w0,0wxFF,0w0,0w0, 0w0,0w0,0wxFF,0w0]
                    @ [0w1,0w2,0w3,0w0])))
      val clear = I.fill (2,2) (px (1,2,3,0))
      val () = checkImage "fully transparent image round-trips"
                 (2, 2, #data clear) (I.decodeBmp (I.encodeBmp clear))
      val enc = I.encodeBmp img
      val () = checkData "encodeBmp: V4 header, BI_BITFIELDS, alpha mask"
                 (bytes [0w108,0w0,0w0,0w0, 0w3,0w0,0w0,0w0, 0w0,0w0,0w0,0wxFF],
                  Word8Vector.concat [slice (enc, 14, SOME 4), slice (enc, 30, SOME 4),
                                      slice (enc, 66, SOME 4)])
      (* the whole file: 14-byte file header, BITMAPINFOHEADER, BGRA pixels *)
      val () = checkData "encodeBmp: opaque image has a plain 40-byte header"
                 (bytes ([0wx42,0wx4D] @ le 62 @ le 0 @ le 54
                         @ le 40 @ le 2 @ [0wxFF,0wxFF,0wxFF,0wxFF]
                         @ [0w1,0w0,0w32,0w0] @ le 0 @ le 8 @ le 2835 @ le 2835
                         @ le 0 @ le 0
                         @ [0w30,0w20,0w10,0wxFF, 0w30,0w20,0w10,0wxFF]),
                  I.encodeBmp (I.fill (2,1) (px (10,20,30,255))))
      val () = Harness.check "encodeBmp: one translucent pixel selects the V4 header"
                 (Word8Vector.sub (I.encodeBmp (I.setPixel (I.fill (2,2) (px (1,2,3,255)))
                                                  (1,1) (px (1,2,3,254))), 14)
                  = 0w108)

      val _ = Harness.section "BMP dimensions"
      val big = [0w0,0w0,0w0,0wx40]          (* 2^30 *)
      val neg = [0wxFF,0wxFF,0wxFF,0wxFF]    (* -1 *)
      val minInt = [0w0,0w0,0w0,0wx80]       (* -2^31 *)
      fun rejects name (w, h) =
        checkImageExn name (fn () => I.decodeBmp (bmpFile (w, h, 0w32, 0, 54, [])))
      val () = rejects "BMP width 2^30" (big, le 1)
      val () = rejects "BMP width 2^30, height 0" (big, le 0)
      val () = rejects "BMP width -1" (neg, le 1)
      val () = rejects "BMP height -2^31" (le 1, minInt)
      val () = rejects "BMP without pixel data" (le 1, le 1)
      val () = Harness.check "24-bit BMP without padding on the last row"
                 (at (I.decodeBmp (bmpFile (le 1, le 1, 0w24, 0, 54, [0w3,0w2,0w1]))) 0
                  = px (1,2,3,255))

      val _ = Harness.section "24-bit BMP rows"
      (* 3 pixels = 9 bytes, padded to 12; the padding bytes are not zero *)
      val rowLow = [0w3,0w2,0w1, 0w6,0w5,0w4, 0w9,0w8,0w7, 0wxEE,0wxEE,0wxEE]
      val rowHigh = [0w30,0w20,0w10, 0w60,0w50,0w40, 0w90,0w80,0w70, 0wxEE,0wxEE,0wxEE]
      val want32 = bytes [0w10,0w20,0w30,0w255, 0w40,0w50,0w60,0w255, 0w70,0w80,0w90,0w255,
                          0w1,0w2,0w3,0w255, 0w4,0w5,0w6,0w255, 0w7,0w8,0w9,0w255]
      val bottomUp = bmpFile (le 3, le 2, 0w24, 0, 54, rowLow @ rowHigh)
      val () = checkImage "24-bit bottom-up 3x2: last row of the file is the top"
                 (3, 2, want32) (I.decodeBmp bottomUp)
      val () = checkImage "24-bit top-down 3x2 (height -2)"
                 (3, 2, want32)
                 (I.decodeBmp (bmpFile (le 3, [0wxFE,0wxFF,0wxFF,0wxFF], 0w24, 0, 54,
                                        rowHigh @ rowLow)))
      val () = checkImageExn "24-bit 3x2 with the second row missing"
                 (fn () => I.decodeBmp (bmpFile (le 3, le 2, 0w24, 0, 54, rowLow)))
      val () = checkImage "pixel data offset beyond the header is honoured"
                 (1, 1, bytes [0w1,0w2,0w3,0w255])
                 (I.decodeBmp (bmpFile (le 1, le 1, 0w24, 0, 58, [0w9,0w9,0w9,0w9, 0w3,0w2,0w1,0w0])))
      val () = checkImage "decode dispatches to BMP" (3, 2, want32) (I.decode bottomUp)

      val _ = Harness.section "TGA origin and depth"
      fun tga (idLen, bpp, desc, body) =
        bytes ([idLen,0w0,0w2,0w0,0w0,0w0,0w0,0w0,0w0,0w0,0w0,0w0, 0w2,0w0,0w2,0w0, bpp, desc]
               @ body)
      (* BGR, four pixels in file order *)
      val body24 = [0w3,0w2,0w1, 0w6,0w5,0w4, 0w9,0w8,0w7, 0w12,0w11,0w10]
      val topFirst = bytes [0w1,0w2,0w3,0w255, 0w4,0w5,0w6,0w255,
                            0w7,0w8,0w9,0w255, 0w10,0w11,0w12,0w255]
      val bottomFirst = bytes [0w7,0w8,0w9,0w255, 0w10,0w11,0w12,0w255,
                               0w1,0w2,0w3,0w255, 0w4,0w5,0w6,0w255]
      val () = checkImage "24-bit, bottom-left origin (descriptor 0x00): rows flip"
                 (2, 2, bottomFirst) (I.decodeTga (tga (0w0, 0w24, 0wx00, body24)))
      val () = checkImage "24-bit, top-left origin (descriptor 0x20)"
                 (2, 2, topFirst) (I.decodeTga (tga (0w0, 0w24, 0wx20, body24)))
      val body32 = [0w3,0w2,0w1,0w100, 0w6,0w5,0w4,0w101, 0w9,0w8,0w7,0w102, 0w12,0w11,0w10,0w103]
      val () = checkImage "32-bit, bottom-left origin keeps alpha with its pixel"
                 (2, 2, bytes [0w7,0w8,0w9,0w102, 0w10,0w11,0w12,0w103,
                               0w1,0w2,0w3,0w100, 0w4,0w5,0w6,0w101])
                 (I.decodeTga (tga (0w0, 0w32, 0wx08, body32)))
      val () = checkImage "the image ID field is skipped"
                 (2, 2, topFirst)
                 (I.decodeTga (tga (0w3, 0w24, 0wx20, [0wxAA,0wxBB,0wxCC] @ body24)))
      val () = checkImageExn "24-bit body one byte short"
                 (fn () => I.decodeTga (tga (0w0, 0w24, 0wx20, List.take (body24, 11))))
      val () = checkImageExn "16 bits per pixel"
                 (fn () => I.decodeTga (tga (0w0, 0w16, 0wx20, body24)))
      val () = checkImageExn "colour-mapped file"
                 (fn () => I.decodeTga (Word8Vector.mapi (fn (i, b) => if i = 1 then 0w1 else b)
                                          (tga (0w0, 0w24, 0wx20, body24))))
      val () = Harness.check "detect TGA (hand-built and encoder output)"
                 (I.detect (tga (0w0, 0w24, 0wx00, body24)) = SOME I.TGA
                  andalso I.detect (I.encodeTga img) = SOME I.TGA)
      val () = Harness.check "detect needs the whole 18-byte TGA header"
                 (I.detect (slice (tga (0w0, 0w24, 0wx00, body24), 0, SOME 17)) = NONE)
      val () = checkImage "decode dispatches to TGA"
                 (2, 2, bottomFirst) (I.decode (tga (0w0, 0w24, 0wx00, body24)))
      val () = Harness.check "0x0 TGA round-trips"
                 (let val d = I.decodeTga (I.encodeTga (I.fill (0, 0) (px (0,0,0,0))))
                  in #width d = 0 andalso #height d = 0 end)
    in () end
end
