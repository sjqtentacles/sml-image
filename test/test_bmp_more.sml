(* test_bmp_more.sml -- BMP decoding beyond 24/32-bit: palettes, 16-bit,
   run-length data, header sizes; and the 24-bit encoder. *)

structure BmpMoreTests =
struct
  structure I = Image
  open Support

  fun le16 n = [Word8.fromInt (n mod 256), Word8.fromInt (n div 256 mod 256)]
  fun le32 n = le16 (n mod 65536) @ le16 (n div 65536)
  fun w8 l = List.map Word8.fromInt l

  (* file header + 40-byte info header + the rest (palette and pixel data);
     `off` is the pixel data offset *)
  fun bmp { w, h, bpp, comp, used, off } rest =
    bytes ([0wx42,0wx4D] @ le32 0 @ le32 0 @ le32 off
           @ le32 40 @ w @ h @ le16 1 @ le16 bpp @ le32 comp @ le32 0
           @ le32 2835 @ le32 2835 @ le32 used @ le32 0 @ rest)

  (* gray palette: entry i is (i*step, i*step, i*step) *)
  fun grayPal (n, step) =
    List.concat (List.tabulate (n, fn i => w8 [i * step, i * step, i * step, 0]))

  fun grayRow l = List.concat (List.map (fn g => w8 [g, g, g, 255]) l)

  fun run () =
    let
      val _ = Harness.section "BMP fixtures (each also read by Pillow)"
      val () = List.app
                 (fn (name, w, h, want, file) =>
                    checkImage name (w, h, fromHex want) (I.decodeBmp (fromHex file)))
                 BmpFixtures.files
      val () = Harness.check "decode sniffs a palettised BMP"
                 (let val (_, w, h, want, file) = hd BmpFixtures.files
                  in sameImage (I.decode (fromHex file), I.make (w, h, fromHex want)) end)

      val _ = Harness.section "BMP run-length examples from the format documentation"
      (* BI_RLE8: 03 04 | 05 06 | 00 03 45 56 67 00 | 02 78 | 00 02 05 01 |
         02 78 | 00 00 | 09 1E | 00 01 *)
      val rle8 = w8 [0x03,0x04, 0x05,0x06, 0x00,0x03,0x45,0x56,0x67,0x00, 0x02,0x78,
                     0x00,0x02,0x05,0x01, 0x02,0x78, 0x00,0x00, 0x09,0x1E, 0x00,0x01]
      fun pad (l, n) = l @ List.tabulate (n - List.length l, fn _ => 0)
      val zeros = List.tabulate (20, fn _ => 0)
      val () = checkImage "RLE8: runs, literal run, delta, end of line, end of bitmap"
                 (20, 3, bytes (grayRow (pad ([0x1E,0x1E,0x1E,0x1E,0x1E,0x1E,0x1E,0x1E,0x1E], 20))
                               @ grayRow (List.tabulate (18, fn _ => 0) @ [0x78,0x78])
                               @ grayRow (pad ([4,4,4, 6,6,6,6,6, 0x45,0x56,0x67, 0x78,0x78], 20))))
                 (I.decodeBmp (bmp { w = le32 20, h = le32 3, bpp = 8, comp = 1, used = 0,
                                     off = 54 + 1024 } (grayPal (256, 1) @ rle8)))
      (* BI_RLE4: 03 04 | 05 06 | 00 06 45 56 67 00 | 04 78 | 00 02 05 01 |
         04 78 | 00 00 | 09 1E | 00 01 *)
      val rle4 = w8 [0x03,0x04, 0x05,0x06, 0x00,0x06,0x45,0x56,0x67,0x00, 0x04,0x78,
                     0x00,0x02,0x05,0x01, 0x04,0x78, 0x00,0x00, 0x09,0x1E, 0x00,0x01]
      fun x17 l = List.map (fn i => i * 17) l
      fun pad27 l = l @ List.tabulate (27 - List.length l, fn _ => 0)
      val () = checkImage "RLE4: the same commands with nibble pixels"
                 (27, 3, bytes (grayRow (x17 (pad27 [1,0xE,1,0xE,1,0xE,1,0xE,1]))
                               @ grayRow (x17 (List.tabulate (23, fn _ => 0) @ [7,8,7,8]))
                               @ grayRow (x17 (pad27 [0,4,0, 0,6,0,6,0, 4,5,5,6,6,7, 7,8,7,8]))))
                 (I.decodeBmp (bmp { w = le32 27, h = le32 3, bpp = 4, comp = 2, used = 0,
                                     off = 54 + 64 } (grayPal (16, 17) @ rle4)))

      val _ = Harness.section "BMP run-length edge cases"
      fun rleFile (w, h) data =
        bmp { w = le32 w, h = le32 h, bpp = 8, comp = 1, used = 4, off = 54 + 16 }
            (grayPal (4, 10) @ w8 data)
      val () = checkImage "a run past the right edge is clipped"
                 (3, 2, bytes (grayRow [20,20,20] @ grayRow [10,10,10]))
                 (I.decodeBmp (rleFile (3, 2) [9,1, 0,0, 3,2, 0,1]))
      val () = checkImage "end of bitmap early leaves index 0"
                 (3, 2, bytes (grayRow [0,0,0] @ grayRow [10,0,0]))
                 (I.decodeBmp (rleFile (3, 2) [1,1, 0,1]))
      val () = checkImage "no end-of-bitmap marker after the last row"
                 (2, 2, bytes (grayRow [20,20] @ grayRow [10,10]))
                 (I.decodeBmp (rleFile (2, 2) [2,1, 0,0, 2,2, 0,0]))
      val () = checkImage "data above the top row is ignored"
                 (2, 1, bytes (grayRow [10,10]))
                 (I.decodeBmp (rleFile (2, 1) [2,1, 0,0, 2,2, 0,0, 2,3, 0,1]))
      val () = checkImage "a delta past the top ends the image"
                 (2, 2, bytes (grayRow [0,0] @ grayRow [10,0]))
                 (I.decodeBmp (rleFile (2, 2) [1,1, 0,2,0,9, 2,3, 0,1]))
      val () = checkImage "0x0 run-length image" (0, 0, bytes [])
                 (I.decodeBmp (rleFile (0, 0) []))
      val () = checkImageExn "stream ends before the rows do"
                 (fn () => I.decodeBmp (rleFile (3, 2) [3,1, 0,0, 2,2]))
      val () = checkImageExn "stream ends inside a literal run"
                 (fn () => I.decodeBmp (rleFile (3, 2) [0,3, 1,2]))
      val () = checkImageExn "stream ends inside a delta"
                 (fn () => I.decodeBmp (rleFile (3, 2) [0,2, 1]))
      val () = checkImageExn "empty stream" (fn () => I.decodeBmp (rleFile (3, 2) []))
      val () = checkImageExn "run of an index beyond the palette"
                 (fn () => I.decodeBmp (rleFile (3, 1) [3,4, 0,1]))
      (* A run-length file need not hold its pixels, so a few bytes could
         declare gigabytes: more than 2^26 pixels is refused before anything
         is allocated. 8193 x 8192 = 2^26 + 8192. *)
      val () = checkImageExn "60-byte RLE8 file declaring 23170 x 23170"
                 (fn () => I.decodeBmp (rleFile (23170, 23170) [0,1]))
      val () = checkImageExn "RLE8 declaring 8193 x 8192 (just above 2^26 pixels)"
                 (fn () => I.decodeBmp (rleFile (8193, 8192) [0,1]))
      val () = checkImageExn "RLE4 declaring 8193 x 8192"
                 (fn () => I.decodeBmp
                    (bmp { w = le32 8193, h = le32 8192, bpp = 4, comp = 2, used = 4, off = 70 }
                         (grayPal (4, 10) @ w8 [0,1])))
      val () = Harness.check "RLE8 declaring 300 x 200 with no pixels decodes to index 0"
                 (let val i = I.decodeBmp (rleFile (300, 200) [0,1])
                  in #width i = 300 andalso #height i = 200
                     andalso I.getPixel i (299, 199) = px (0,0,0,255) end)
      val neg1 = w8 [0xFF,0xFF,0xFF,0xFF]
      val () = checkImageExn "run-length data in a top-down file"
                 (fn () => I.decodeBmp (bmp { w = le32 3, h = neg1, bpp = 8, comp = 1, used = 4,
                                              off = 70 } (grayPal (4, 10) @ w8 [3,1, 0,1])))
      val () = checkImageExn "BI_RLE8 with 4 bits per pixel"
                 (fn () => I.decodeBmp (bmp { w = le32 3, h = le32 1, bpp = 4, comp = 1, used = 4,
                                              off = 70 } (grayPal (4, 10) @ w8 [3,1, 0,1])))
      val () = checkImageExn "BI_RLE4 with 8 bits per pixel"
                 (fn () => I.decodeBmp (bmp { w = le32 3, h = le32 1, bpp = 8, comp = 2, used = 4,
                                              off = 70 } (grayPal (4, 10) @ w8 [3,1, 0,1])))

      val _ = Harness.section "BMP palettes and 16-bit: malformed files"
      fun pal8 (used, off) pixels =
        bmp { w = le32 2, h = le32 1, bpp = 8, comp = 0, used = used, off = off }
            (grayPal (4, 10) @ w8 pixels)
      val () = checkImage "8-bit, 4-entry palette"
                 (2, 1, bytes (grayRow [30, 10]))
                 (I.decodeBmp (pal8 (4, 70) [3,1,0,0]))
      val () = checkImageExn "index beyond biClrUsed"
                 (fn () => I.decodeBmp (pal8 (2, 70) [3,1,0,0]))
      val () = checkImageExn "index beyond a table cut short by the pixel offset"
                 (fn () => I.decodeBmp (pal8 (0, 70) [4,1,0,0]))
      val () = checkImage "biClrUsed above 256 is read as 256"
                 (2, 1, bytes (grayRow [30, 10]))
                 (I.decodeBmp (pal8 (1000, 70) [3,1,0,0]))
      val () = checkImageExn "palette runs past the end of the file"
                 (fn () => I.decodeBmp
                    (bmp { w = le32 0, h = le32 0, bpp = 8, comp = 0, used = 200, off = 0 }
                         (grayPal (4, 10))))
      val () = checkImageExn "8-bit pixel data missing"
                 (fn () => I.decodeBmp (pal8 (4, 70) [3]))
      val () = checkImageExn "1-bit pixel data missing"
                 (fn () => I.decodeBmp
                    (bmp { w = le32 9, h = le32 1, bpp = 1, comp = 0, used = 2, off = 62 }
                         (grayPal (2, 10) @ w8 [0xFF])))
      val () = checkImageExn "16-bit pixel data one byte short"
                 (fn () => I.decodeBmp
                    (bmp { w = le32 2, h = le32 1, bpp = 16, comp = 0, used = 0, off = 54 }
                         (w8 [1,2,3])))
      fun depth d = bmp { w = le32 1, h = le32 1, bpp = d, comp = 0, used = 0, off = 54 }
                        (w8 [0,0,0,0, 0,0,0,0])
      val () = checkImageExn "2 bits per pixel" (fn () => I.decodeBmp (depth 2))
      val () = checkImageExn "0 bits per pixel" (fn () => I.decodeBmp (depth 0))
      val () = checkImageExn "48 bits per pixel" (fn () => I.decodeBmp (depth 48))
      fun comp (c, d) = bmp { w = le32 1, h = le32 1, bpp = d, comp = c, used = 0, off = 54 }
                            (w8 [0,0,0,0, 0,0,0,0, 0,0,0,0, 0,0,0,0])
      val () = checkImageExn "BI_JPEG" (fn () => I.decodeBmp (comp (4, 24)))
      val () = checkImageExn "BI_BITFIELDS with 24 bits" (fn () => I.decodeBmp (comp (3, 24)))
      val () = checkImageExn "BI_BITFIELDS with 8 bits" (fn () => I.decodeBmp (comp (3, 8)))
      val () = checkImageExn "BI_RLE8 with 24 bits" (fn () => I.decodeBmp (comp (1, 24)))
      fun hdrSize n =
        Word8Vector.mapi (fn (i, b) => if i = 14 then Word8.fromInt n else b) (depth 24)
      val () = checkImageExn "header size 16" (fn () => I.decodeBmp (hdrSize 16))
      val () = checkImageExn "header size 0" (fn () => I.decodeBmp (hdrSize 0))
      val () = checkImageExn "core header in a 20-byte file"
                 (fn () => I.decodeBmp (slice (hdrSize 12, 0, SOME 20)))
      val () = checkImageExn "16-bit BI_BITFIELDS without room for the masks"
                 (fn () => I.decodeBmp (slice (comp (3, 16), 0, SOME 60)))
      (* 16-bit 5-5-5: the top bit is not alpha *)
      val () = checkImage "16-bit BI_RGB ignores bit 15"
                 (2, 1, bytes (w8 [255,0,0,255, 0,0,255,255]))
                 (I.decodeBmp (bmp { w = le32 2, h = le32 1, bpp = 16, comp = 0, used = 0, off = 54 }
                                    (w8 [0x00,0xFC, 0x1F,0x80])))
      (* 4-4-4-4 with an alpha mask in a 56-byte header *)
      val v3 = bytes ([0wx42,0wx4D] @ le32 0 @ le32 0 @ le32 70
                      @ le32 56 @ le32 1 @ le32 1 @ le16 1 @ le16 16 @ le32 3 @ le32 0
                      @ le32 0 @ le32 0 @ le32 0 @ le32 0
                      @ le32 0x0F00 @ le32 0x00F0 @ le32 0x000F @ le32 0xF000
                      @ w8 [0x21, 0x83])
      val () = checkImage "16-bit 4-4-4-4 with an alpha mask (56-byte header)"
                 (1, 1, bytes (w8 [3 * 17, 2 * 17, 1 * 17, 8 * 17]))
                 (I.decodeBmp v3)

      val _ = Harness.section "BMP robustness"
      fun file n = let val (_, _, _, _, f) = List.nth (BmpFixtures.files, n) in fromHex f end
      fun name n = #1 (List.nth (BmpFixtures.files, n))
      (* width and height bytes are left alone: a changed size is a valid,
         much larger image whose pixels a run-length file need not supply *)
      fun dims i = i >= 18 andalso i < 26
      val () = List.app
                 (fn n =>
                    Harness.checkInt (name n ^ ": a changed byte decodes or raises Image")
                      (0, mutationEscapes I.decodeBmp dims (file n)))
                 [0, 2, 3, 8, 13, 14, 18, 19, 21, 22]
      val () = List.app
                 (fn n =>
                    Harness.checkInt (name n ^ ": every prefix decodes or raises Image")
                      (0, prefixEscapes true I.decodeBmp (file n)))
                 [0, 3, 6, 13, 14]

      val _ = Harness.section "encodeBmp24"
      val img = I.make (2, 2, bytes (w8 [1,2,3,9, 4,5,6,255, 7,8,9,0, 10,11,12,128]))
      val () = checkData "2x2: whole file (bottom row first, BGR, two padding bytes)"
                 (bytes ([0wx42,0wx4D] @ le32 70 @ le32 0 @ le32 54
                         @ le32 40 @ le32 2 @ le32 2 @ le16 1 @ le16 24 @ le32 0 @ le32 16
                         @ le32 2835 @ le32 2835 @ le32 0 @ le32 0
                         @ w8 [9,8,7, 12,11,10, 0,0,  3,2,1, 6,5,4, 0,0]),
                  I.encodeBmp24 img)
      val () = checkImage "alpha is dropped: decoding gives an opaque image"
                 (2, 2, #data (opaque img)) (I.decodeBmp (I.encodeBmp24 img))
      val () = Harness.check "detect on encodeBmp24 output"
                 (I.detect (I.encodeBmp24 img) = SOME I.BMP)
      fun sizeOk w =
        let val src = lcgImage (Word32.fromInt (w + 100)) (w, 3)
            val out = I.encodeBmp24 src
        in Word8Vector.length out = 54 + ((3 * w + 3) div 4) * 4 * 3
           andalso sameImage (opaque src, I.decodeBmp out)
        end
      val () = Harness.check "widths 1 to 9 (every padding) round-trip"
                 (List.all sizeOk [1,2,3,4,5,6,7,8,9])
      val () = Harness.check "0x3 image: header only"
                 (let val out = I.encodeBmp24 (I.fill (0, 3) (px (0,0,0,0)))
                      val back = I.decodeBmp out
                  in Word8Vector.length out = 54 andalso #width back = 0 andalso #height back = 3 end)
      val () = Harness.check "3x0 image: header only"
                 (let val out = I.encodeBmp24 (I.fill (3, 0) (px (0,0,0,0)))
                      val back = I.decodeBmp out
                  in Word8Vector.length out = 54 andalso #width back = 3 andalso #height back = 0 end)
      val () = Harness.check "encodeBmp24 and encodeBmp agree on an opaque image"
                 (let val src = opaque (lcgImage 0w5 (7, 5))
                  in sameImage (I.decodeBmp (I.encodeBmp24 src), I.decodeBmp (I.encodeBmp src)) end)
    in () end
end
