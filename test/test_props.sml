(* test_props.sml -- round-trip laws over generated images (the seed is an
   input), stored-block boundaries of the PNG encoder, and size limits. *)

structure PropTests =
struct
  structure I = Image
  open Support

  val sizes = [(1,1), (1,7), (7,1), (2,2), (5,4), (16,9), (33,3)]
  val seeds = [0w1, 0w2, 0w12345] : Word32.word list

  (* `law img` must hold for every seed and size *)
  fun forAll name law =
    Harness.check name
      (List.all (fn seed => List.all (fn wh => law (lcgImage seed wh)) sizes) seeds)

  (* luma of encodePgm, computed here from the documented weights *)
  fun lumaImage ({ width, height, data } : I.image) : I.image =
    { width = width, height = height,
      data = Word8Vector.tabulate (Word8Vector.length data,
               fn k =>
                 if k mod 4 = 3 then 0wxFF
                 else
                   let val p = k - k mod 4
                       fun c i = Word8.toInt (Word8Vector.sub (data, p + i))
                   in Word8.fromInt ((77 * c 0 + 150 * c 1 + 29 * c 2) div 256) end) }

  fun run () =
    let
      val _ = Harness.section "round-trip laws (3 seeds x 7 sizes)"
      val () = forAll "decodePng (encodePng img) = img"
                 (fn img => sameImage (img, I.decodePng (I.encodePng img)))
      val () = forAll "decodeBmp (encodeBmp img) = img"
                 (fn img => sameImage (img, I.decodeBmp (I.encodeBmp img)))
      val () = forAll "decodeTga (encodeTga img) = img"
                 (fn img => sameImage (img, I.decodeTga (I.encodeTga img)))
      val () = forAll "decodePnm (encodePpm img) = img made opaque"
                 (fn img => sameImage (opaque img, I.decodePnm (I.encodePpm img)))
      val () = forAll "decodeBmp (encodeBmp24 img) = img made opaque"
                 (fn img => sameImage (opaque img, I.decodeBmp (I.encodeBmp24 img)))
      val () = forAll "decodePnm (encodePgm img) = luma (77, 150, 29) / 256"
                 (fn img => sameImage (lumaImage img, I.decodePnm (I.encodePgm img)))
      val () = forAll "decode sniffs the output of every encoder"
                 (fn img =>
                    sameImage (img, I.decode (I.encodePng img))
                    andalso sameImage (img, I.decode (I.encodeBmp img))
                    andalso sameImage (img, I.decode (I.encodeTga img))
                    andalso sameImage (opaque img, I.decode (I.encodePpm img))
                    andalso sameImage (opaque img, I.decode (I.encodeBmp24 img)))
      val () = forAll "detect names the format of every encoder"
                 (fn img =>
                    I.detect (I.encodePng img) = SOME I.PNG
                    andalso I.detect (I.encodeBmp img) = SOME I.BMP
                    andalso I.detect (I.encodeBmp24 img) = SOME I.BMP
                    andalso I.detect (I.encodeTga img) = SOME I.TGA
                    andalso I.detect (I.encodePpm img) = SOME I.PNM
                    andalso I.detect (I.encodePgm img) = SOME I.PNM)
      val () = forAll "encoding is a function of the pixels (same bytes twice)"
                 (fn img => dataEq (I.encodePng img, I.encodePng (I.mapPixels (fn (_, p) => p) img)))
      val () = forAll "mapPixels and foldPixels agree with getPixel"
                 (fn img =>
                    sameImage (img, I.tabulate (#width img, #height img) (I.getPixel img))
                    andalso I.foldPixels (fn (xy, p, ok) => ok andalso I.getPixel img xy = p)
                              true img)

      val _ = Harness.section "PNG encoder: stored-block boundaries"
      (* 64 pixels wide: 257 bytes per scanline. 255 rows fill one stored block
         exactly (65535 bytes); 256 and 257 rows need a second one. *)
      fun blocks h =
        let val img = lcgImage 0w77 (64, h)
            val png = I.encodePng img
            (* IDAT payload starts at 41: zlib header, then the first block *)
            val first = Word8Vector.sub (png, 43)
            val len = Word8.toInt (Word8Vector.sub (png, 44))
                      + 256 * Word8.toInt (Word8Vector.sub (png, 45))
            val idatLen = Word8Vector.length png - 41 - 4 - 12
            val raw = Inflate.zlib (slice (png, 41, SOME idatLen))
        in (first, len, Word8Vector.length raw, sameImage (img, I.decodePng png)) end
      val () = Harness.check "64x255: one final block of 65535 bytes"
                 (blocks 255 = (0w1, 65535, 65535, true))
      val () = Harness.check "64x256: a full block, then a second one"
                 (blocks 256 = (0w0, 65535, 65792, true))
      val () = Harness.check "64x257: a full block, then a second one"
                 (blocks 257 = (0w0, 65535, 66049, true))
      val () = Harness.check "the IDAT of encodePng inflates to filter-0 scanlines"
                 (let val img = lcgImage 0w3 (3, 2)
                      val png = I.encodePng img
                      val raw = Inflate.zlib (slice (png, 41, SOME (Word8Vector.length png - 57)))
                      val d = #data img
                  in dataEq (raw, Word8Vector.concat
                                    [bytes [0w0], slice (d, 0, SOME 12),
                                     bytes [0w0], slice (d, 12, SOME 12)])
                  end)

      val _ = Harness.section "declared sizes of 2^31-1 and 2^31"
      val maxInt = [0wx7F,0wxFF,0wxFF,0wxFF]
      val pow31 = [0wx80,0w0,0w0,0w0]
      fun pngSized (w, h) =
        pngFile [pngChunk ("IHDR", bytes (w @ h @ [0w8,0w6,0w0,0w0,0w0])),
                 pngIdat [0w0, 0w1,0w2,0w3,0w4]]
      val one = [0w0,0w0,0w0,0w1]
      val () = checkImageExn "PNG width 2^31-1" (fn () => I.decodePng (pngSized (maxInt, one)))
      val () = checkImageExn "PNG width 2^31" (fn () => I.decodePng (pngSized (pow31, one)))
      val () = checkImageExn "PNG height 2^31-1" (fn () => I.decodePng (pngSized (one, maxInt)))
      val () = checkImageExn "PNG height 2^31" (fn () => I.decodePng (pngSized (one, pow31)))
      val () = checkImageExn "PNG 2^29 x 1 (RGBA data of 2^31 bytes)"
                 (fn () => I.decodePng (pngSized ([0wx20,0w0,0w0,0w0], one)))
      (* 16-bit RGBA: the filtered data would exceed 2^31-1 before the RGBA8 does *)
      val () = checkImageExn "PNG 16-bit RGBA 2^28 x 1"
                 (fn () => I.decodePng (pngFile
                    [pngChunk ("IHDR", bytes ([0wx10,0w0,0w0,0w0] @ one @ [0w16,0w6,0w0,0w0,0w0])),
                     pngIdat [0w0, 0w1,0w2,0w3,0w4]]))
      fun bmpSized (w, h, bpp) =
        bytes ([0wx42,0wx4D, 0w0,0w0,0w0,0w0, 0w0,0w0,0w0,0w0, 0w54,0w0,0w0,0w0,
                0w40,0w0,0w0,0w0] @ List.rev w @ List.rev h
               @ [0w1,0w0, bpp,0w0] @ List.tabulate (24, fn _ => 0w0))
      val () = checkImageExn "BMP width 2^31-1"
                 (fn () => I.decodeBmp (bmpSized (maxInt, one, 0w24)))
      val () = checkImageExn "BMP width 2^31"
                 (fn () => I.decodeBmp (bmpSized (pow31, one, 0w24)))
      val () = checkImageExn "BMP height 2^31-1"
                 (fn () => I.decodeBmp (bmpSized (one, maxInt, 0w24)))
      val () = checkImageExn "BMP height 2^31 (top-down, magnitude 2^31)"
                 (fn () => I.decodeBmp (bmpSized (one, pow31, 0w24)))
      val () = checkImageExn "BMP 1-bit width 2^29-1 without data"
                 (fn () => I.decodeBmp (bmpSized ([0wx1F,0wxFF,0wxFF,0wxFF], one, 0w1)))
      val () = checkImageExn "BMP 4-bit width 2^29-1 without data"
                 (fn () => I.decodeBmp (bmpSized ([0wx1F,0wxFF,0wxFF,0wxFF], one, 0w4)))
      val () = checkImageExn "BMP 8-bit with header size 2^31-1"
                 (fn () => I.decodeBmp
                    (* pixel offset 0, so that the size check passes first *)
                    (Word8Vector.mapi (fn (i, b) => if i = 17 then 0wx7F
                                                    else if i >= 14 andalso i < 17 then 0wxFF
                                                    else if i = 10 then 0w0
                                                    else b)
                       (bmpSized (one, one, 0w8))))
      val () = checkImageExn "BMP 16-bit width 2^29-1 without data"
                 (fn () => I.decodeBmp (bmpSized ([0wx1F,0wxFF,0wxFF,0wxFF], one, 0w16)))
      val () = checkImageExn "PNM width 2^31-1"
                 (fn () => I.decodePnm (text "P6 2147483647 1 255 "))
      val () = checkImageExn "PNM height 2^31-1"
                 (fn () => I.decodePnm (text "P5 1 2147483647 255 "))
      val () = checkImageExn "PNM height 2^31"
                 (fn () => I.decodePnm (text "P5 1 2147483648 255 "))
      val () = checkImageExn "PNM 2^29 x 1"
                 (fn () => I.decodePnm (text "P5 536870912 1 255 "))
      val () = checkImageExn "TGA 65535x65535, 24-bit, header only"
                 (fn () => I.decodeTga (bytes [0w0,0w0,0w2,0w0,0w0,0w0,0w0,0w0,0w0,0w0,0w0,0w0,
                                               0wxFF,0wxFF,0wxFF,0wxFF,0w24,0w0]))
      val () = checkImageExn "fill 2^29 x 1" (fn () => I.fill (536870912, 1) (px (0,0,0,0)))
    in () end
end
