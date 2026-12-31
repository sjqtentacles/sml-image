(* test_png_more.sml -- hand-built PNG files: chunk structure, palette and
   tRNS, bit depths 1/2/4/16, Adam7. Scanlines are written out literally and
   wrapped in a stored zlib block, so nothing here depends on the encoder. *)

structure PngMoreTests =
struct
  structure I = Image
  open Support

  (* a w x h image from a flat list of (r,g,b,a) *)
  fun rgba l = bytes (List.concat (List.map (fn (r, g, b, a) =>
                 [Word8.fromInt r, Word8.fromInt g, Word8.fromInt b, Word8.fromInt a]) l))
  fun gray g = (g, g, g, 255)

  fun run () =
    let
      (* 2x1 RGBA, the base for the structure tests *)
      val hdr = pngIhdr (2, 1, 0w8, 0w6, 0w0)
      val idat = pngIdat [0w0, 0w1,0w2,0w3,0w4, 0w5,0w6,0w7,0w8]
      val want = (2, 1, rgba [(1,2,3,4), (5,6,7,8)])
      fun ok name chunks = checkImage name want (I.decodePng (pngFile chunks))
      fun bad name chunks = checkImageExn name (fn () => I.decodePng (pngFile chunks))
      val textChunk = pngChunk ("tEXt", text "k\000v")

      val _ = Harness.section "PNG chunk structure"
      val () = ok "IHDR, IDAT, IEND" [hdr, idat]
      val () = ok "ancillary chunks before and after IDAT are skipped"
                 [hdr, textChunk, idat, pngChunk ("tIME", bytes [0w7,0wxD0,0w1,0w1,0w0,0w0,0w0])]
      val () = ok "unknown ancillary chunk (lowercase first letter) is skipped"
                 [hdr, pngChunk ("abCd", bytes [0w1,0w2,0w3]), idat]
      val () = bad "unknown critical chunk (uppercase first letter)"
                 [hdr, pngChunk ("ABCd", bytes [0w1,0w2,0w3]), idat]
      val () = bad "unknown critical chunk after IDAT" [hdr, idat, pngChunk ("XYZW", bytes [])]
      val () = bad "a chunk before IHDR" [textChunk, hdr, idat]
      val () = bad "IDAT before IHDR" [idat, hdr]
      val () = bad "two IHDR chunks" [hdr, hdr, idat]
      val () = bad "IHDR of 14 bytes"
                 [pngChunk ("IHDR", Word8Vector.concat
                    [be32 2, be32 1, bytes [0w8,0w6,0w0,0w0,0w0,0w0]]), idat]
      val () = checkImageExn "no chunks at all" (fn () => I.decodePng pngSig)
      val () = checkImageExn "IEND only" (fn () => I.decodePng (pngFile []))
      fun ihdrRaw l = pngChunk ("IHDR", Word8Vector.concat [be32 2, be32 1, bytes l])
      val () = bad "compression method 1" [ihdrRaw [0w8,0w6,0w1,0w0,0w0], idat]
      val () = bad "filter method 1" [ihdrRaw [0w8,0w6,0w0,0w1,0w0], idat]
      val () = bad "interlace method 2" [ihdrRaw [0w8,0w6,0w0,0w0,0w2], idat]
      (* the zlib stream cut into three IDAT chunks, one of them empty *)
      val z = zlibStored (bytes [0w0, 0w1,0w2,0w3,0w4, 0w5,0w6,0w7,0w8])
      val za = pngChunk ("IDAT", slice (z, 0, SOME 5))
      val zb = pngChunk ("IDAT", slice (z, 5, NONE))
      val () = ok "IDAT split in the middle of the stream" [hdr, za, zb]
      val () = ok "an empty IDAT between two others" [hdr, za, pngChunk ("IDAT", bytes []), zb]
      val () = bad "IDAT chunks separated by another chunk" [hdr, za, textChunk, zb]
      val () = checkImageExn "IEND with a payload"
                 (fn () => I.decodePng (Word8Vector.concat
                    [pngSig, hdr, idat, pngChunk ("IEND", bytes [0w0])]))
      val () = checkImage "bytes after IEND are ignored" want
                 (I.decodePng (Word8Vector.concat [pngFile [hdr, idat], text "trailing"]))
      val () = bad "filter type 5" [hdr, pngIdat [0w5, 0w1,0w2,0w3,0w4, 0w5,0w6,0w7,0w8]]
      val () = bad "one byte short" [hdr, pngIdat [0w0, 0w1,0w2,0w3,0w4, 0w5,0w6,0w7]]
      val () = ok "extra inflated bytes are ignored"
                 [hdr, pngIdat [0w0, 0w1,0w2,0w3,0w4, 0w5,0w6,0w7,0w8, 0w9,0w9]]

      val _ = Harness.section "PNG colour type and bit depth pairs"
      fun pair (ct, depth) =
        (ignore (I.decodePng (pngFile [pngIhdr (1, 1, depth, ct, 0w0),
                                       pngChunk ("PLTE", bytes [0w1,0w2,0w3]),
                                       pngIdat [0w0, 0w0,0w0,0w0,0w0,0w0,0w0,0w0,0w0]]));
         true) handle I.Image _ => false
      fun legal (ct, d) =
        case ct of
          0 => List.exists (fn x => x = d) [1,2,4,8,16]
        | 3 => List.exists (fn x => x = d) [1,2,4,8]
        | 2 => d = 8 orelse d = 16
        | 4 => d = 8 orelse d = 16
        | 6 => d = 8 orelse d = 16
        | _ => false
      (* every colour type 0..7 with every depth 0..17, 32, 255 *)
      val depths = List.tabulate (18, fn d => d) @ [32, 255]
      val wrong =
        List.filter (fn (ct, d) => pair (Word8.fromInt ct, Word8.fromInt d) <> legal (ct, d))
          (List.concat (List.map (fn ct => List.map (fn d => (ct, d)) depths)
                                 [0,1,2,3,4,5,6,7]))
      val () = Harness.checkInt "exactly the 15 legal pairs decode (160 tried)"
                 (0, List.length wrong)

      val _ = Harness.section "PNG palette (colour type 3)"
      val plte = pngChunk ("PLTE", bytes [0w10,0w20,0w30, 0w40,0w50,0w60, 0w70,0w80,0w90])
      val p8 = pngIhdr (3, 1, 0w8, 0w3, 0w0)
      val () = checkImage "8-bit indices"
                 (3, 1, rgba [(70,80,90,255), (10,20,30,255), (40,50,60,255)])
                 (I.decodePng (pngFile [p8, plte, pngIdat [0w0, 0w2,0w0,0w1]]))
      val () = checkImage "tRNS gives alpha per entry; missing entries are opaque"
                 (3, 1, rgba [(70,80,90,255), (10,20,30,0), (40,50,60,128)])
                 (I.decodePng (pngFile [p8, plte, pngChunk ("tRNS", bytes [0w0,0w128]),
                                        pngIdat [0w0, 0w2,0w0,0w1]]))
      val () = checkImage "1-bit indices, 10 pixels over two bytes"
                 (10, 1, rgba (List.map (fn i => if i = 1 then (40,50,60,255) else (10,20,30,255))
                                 [1,0,1,1,0,0,1,1,1,0]))
                 (I.decodePng (pngFile [pngIhdr (10, 1, 0w1, 0w3, 0w0), plte,
                                        pngIdat [0w0, 0wxB3, 0wx80]]))
      val () = checkImage "2-bit indices"
                 (3, 1, rgba [(10,20,30,255), (40,50,60,255), (70,80,90,255)])
                 (I.decodePng (pngFile [pngIhdr (3, 1, 0w2, 0w3, 0w0), plte,
                                        pngIdat [0w0, 0wx18]]))
      val () = checkImage "4-bit indices"
                 (3, 1, rgba [(70,80,90,255), (40,50,60,255), (10,20,30,255)])
                 (I.decodePng (pngFile [pngIhdr (3, 1, 0w4, 0w3, 0w0), plte,
                                        pngIdat [0w0, 0wx21, 0wx00]]))
      val () = bad "index beyond the palette (8-bit)" [p8, plte, pngIdat [0w0, 0w2,0w3,0w1]]
      val () = bad "index beyond the palette (2-bit)"
                 [pngIhdr (3, 1, 0w2, 0w3, 0w0), plte, pngIdat [0w0, 0wx1C]]
      val () = bad "palette image without PLTE" [p8, pngIdat [0w0, 0w0,0w0,0w0]]
      val () = bad "PLTE length not a multiple of 3"
                 [p8, pngChunk ("PLTE", bytes [0w1,0w2,0w3,0w4]), pngIdat [0w0, 0w0,0w0,0w0]]
      val () = bad "empty PLTE" [p8, pngChunk ("PLTE", bytes []), pngIdat [0w0, 0w0,0w0,0w0]]
      val () = bad "PLTE with 257 entries"
                 [p8, pngChunk ("PLTE", Word8Vector.tabulate (771, fn _ => 0w0)),
                  pngIdat [0w0, 0w0,0w0,0w0]]
      val () = checkImage "PLTE with 256 entries"
                 (3, 1, rgba [(255,0,0,255), (0,0,0,255), (254,0,0,255)])
                 (I.decodePng (pngFile [p8, pngChunk ("PLTE", Word8Vector.tabulate (768,
                                              fn i => if i mod 3 = 0 then Word8.fromInt (i div 3) else 0w0)),
                                        pngIdat [0w0, 0w255,0w0,0w254]]))
      val () = bad "two PLTE chunks" [p8, plte, plte, pngIdat [0w0, 0w0,0w0,0w0]]
      val () = bad "PLTE after IDAT" [p8, pngIdat [0w0, 0w0,0w0,0w0], plte]
      val () = bad "tRNS before PLTE"
                 [p8, pngChunk ("tRNS", bytes [0w0]), plte, pngIdat [0w0, 0w0,0w0,0w0]]
      val () = bad "tRNS after IDAT"
                 [p8, plte, pngIdat [0w0, 0w0,0w0,0w0], pngChunk ("tRNS", bytes [0w0])]
      val () = bad "two tRNS chunks"
                 [p8, plte, pngChunk ("tRNS", bytes [0w0]), pngChunk ("tRNS", bytes [0w0]),
                  pngIdat [0w0, 0w0,0w0,0w0]]
      val () = bad "tRNS with 257 entries"
                 [p8, plte, pngChunk ("tRNS", Word8Vector.tabulate (257, fn _ => 0w0)),
                  pngIdat [0w0, 0w0,0w0,0w0]]
      val () = checkImage "a PLTE in an RGB image is ignored"
                 (1, 1, rgba [(1,2,3,255)])
                 (I.decodePng (pngFile [pngIhdr (1, 1, 0w8, 0w2, 0w0), plte,
                                        pngIdat [0w0, 0w1,0w2,0w3]]))

      val _ = Harness.section "PNG tRNS colour key (grayscale and RGB)"
      val g8 = pngIhdr (3, 1, 0w8, 0w0, 0w0)
      val () = checkImage "8-bit gray: the keyed value becomes transparent"
                 (3, 1, rgba [(5,5,5,255), (7,7,7,0), (9,9,9,255)])
                 (I.decodePng (pngFile [g8, pngChunk ("tRNS", bytes [0w0,0w7]),
                                        pngIdat [0w0, 0w5,0w7,0w9]]))
      val () = checkImage "8-bit gray without tRNS stays opaque"
                 (3, 1, rgba [gray 5, gray 7, gray 9])
                 (I.decodePng (pngFile [g8, pngIdat [0w0, 0w5,0w7,0w9]]))
      val () = checkImage "8-bit RGB: only the exact colour matches"
                 (3, 1, rgba [(1,2,3,0), (1,2,4,255), (3,2,1,255)])
                 (I.decodePng (pngFile [pngIhdr (3, 1, 0w8, 0w2, 0w0),
                                        pngChunk ("tRNS", bytes [0w0,0w1,0w0,0w2,0w0,0w3]),
                                        pngIdat [0w0, 0w1,0w2,0w3, 0w1,0w2,0w4, 0w3,0w2,0w1]]))
      val () = checkImage "16-bit gray: both bytes of the key must match"
                 (3, 1, rgba [(0x12,0x12,0x12,0), (0x12,0x12,0x12,255), (0x34,0x34,0x34,255)])
                 (I.decodePng (pngFile [pngIhdr (3, 1, 0w16, 0w0, 0w0),
                                        pngChunk ("tRNS", bytes [0wx12,0wx34]),
                                        pngIdat [0w0, 0wx12,0wx34, 0wx12,0wx35, 0wx34,0wx12]]))
      val () = checkImage "16-bit RGB key"
                 (2, 1, rgba [(1,2,3,0), (1,2,3,255)])
                 (I.decodePng (pngFile [pngIhdr (2, 1, 0w16, 0w2, 0w0),
                                        pngChunk ("tRNS", bytes [0w1,0w9,0w2,0w9,0w3,0w9]),
                                        pngIdat [0w0, 0w1,0w9,0w2,0w9,0w3,0w9,
                                                      0w1,0w9,0w2,0w9,0w3,0w8]]))
      val () = checkImage "2-bit gray key"
                 (4, 1, rgba [gray 0, (85,85,85,0), gray 170, gray 255])
                 (I.decodePng (pngFile [pngIhdr (4, 1, 0w2, 0w0, 0w0),
                                        pngChunk ("tRNS", bytes [0w0,0w1]),
                                        pngIdat [0w0, 0wx1B]]))
      (* only the low `depth` bits of a key are used: 0x001A names sample 10
         at 4 bits, 0x0107 names 7 at 8 bits *)
      val () = checkImage "4-bit gray key with stray high bits"
                 (2, 1, rgba [(170,170,170,0), gray 17])
                 (I.decodePng (pngFile [pngIhdr (2, 1, 0w4, 0w0, 0w0),
                                        pngChunk ("tRNS", bytes [0w0,0wx1A]),
                                        pngIdat [0w0, 0wxA1]]))
      val () = checkImage "8-bit gray key with a non-zero high byte"
                 (2, 1, rgba [(7,7,7,0), gray 1])
                 (I.decodePng (pngFile [pngIhdr (2, 1, 0w8, 0w0, 0w0),
                                        pngChunk ("tRNS", bytes [0w1,0w7]),
                                        pngIdat [0w0, 0w7,0w1]]))
      val () = checkImage "8-bit RGB key with non-zero high bytes"
                 (2, 1, rgba [(1,2,3,0), (3,2,1,255)])
                 (I.decodePng (pngFile [pngIhdr (2, 1, 0w8, 0w2, 0w0),
                                        pngChunk ("tRNS", bytes [0w9,0w1,0w9,0w2,0w9,0w3]),
                                        pngIdat [0w0, 0w1,0w2,0w3, 0w3,0w2,0w1]]))
      val () = bad "gray tRNS of 3 bytes"
                 [g8, pngChunk ("tRNS", bytes [0w0,0w7,0w0]), pngIdat [0w0, 0w5,0w7,0w9]]
      val () = bad "RGB tRNS of 2 bytes"
                 [pngIhdr (1, 1, 0w8, 0w2, 0w0), pngChunk ("tRNS", bytes [0w0,0w7]),
                  pngIdat [0w0, 0w1,0w2,0w3]]
      val () = bad "PLTE of a bad length in an RGBA image"
                 [hdr, pngChunk ("PLTE", bytes [0w1,0w2,0w3,0w4]), idat]
      val () = ok "tRNS is ignored when there is an alpha channel"
                 [hdr, pngChunk ("tRNS", bytes [0w0,0w1,0w0,0w2,0w0,0w3]), idat]

      val _ = Harness.section "PNG bit depths 1, 2, 4 and 16"
      val () = checkImage "1-bit gray: 0 is black, 1 is white, MSB first"
                 (9, 1, rgba (List.map (fn b => gray (b * 255)) [1,0,0,0,0,0,0,1, 1]))
                 (I.decodePng (pngFile [pngIhdr (9, 1, 0w1, 0w0, 0w0),
                                        pngIdat [0w0, 0wx81, 0wx80]]))
      val () = checkImage "2-bit gray: 0, 85, 170, 255"
                 (5, 1, rgba (List.map gray [0, 85, 170, 255, 170]))
                 (I.decodePng (pngFile [pngIhdr (5, 1, 0w2, 0w0, 0w0),
                                        pngIdat [0w0, 0wx1B, 0wx80]]))
      val () = checkImage "4-bit gray: multiples of 17"
                 (3, 1, rgba (List.map gray [0, 17 * 10, 255]))
                 (I.decodePng (pngFile [pngIhdr (3, 1, 0w4, 0w0, 0w0),
                                        pngIdat [0w0, 0wx0A, 0wxF0]]))
      val () = checkImage "unused low bits of the last byte are ignored"
                 (1, 2, rgba [gray 255, gray 0])
                 (I.decodePng (pngFile [pngIhdr (1, 2, 0w1, 0w0, 0w0),
                                        pngIdat [0w0, 0wxFF, 0w0, 0wx7F]]))
      val () = checkImage "16-bit gray keeps the high byte"
                 (3, 1, rgba (List.map gray [0x12, 0xFF, 0x00]))
                 (I.decodePng (pngFile [pngIhdr (3, 1, 0w16, 0w0, 0w0),
                                        pngIdat [0w0, 0wx12,0wx34, 0wxFF,0wxFF, 0wx00,0wxFF]]))
      val () = checkImage "16-bit gray + alpha"
                 (1, 1, rgba [(0xAB,0xAB,0xAB,0x7F)])
                 (I.decodePng (pngFile [pngIhdr (1, 1, 0w16, 0w4, 0w0),
                                        pngIdat [0w0, 0wxAB,0wxCD, 0wx7F,0wxFF]]))
      val () = checkImage "16-bit RGB"
                 (1, 1, rgba [(1,2,3,255)])
                 (I.decodePng (pngFile [pngIhdr (1, 1, 0w16, 0w2, 0w0),
                                        pngIdat [0w0, 0w1,0w200, 0w2,0w201, 0w3,0w202]]))
      val () = checkImage "16-bit RGBA"
                 (1, 1, rgba [(1,2,3,4)])
                 (I.decodePng (pngFile [pngIhdr (1, 1, 0w16, 0w6, 0w0),
                                        pngIdat [0w0, 0w1,0w200, 0w2,0w201, 0w3,0w202, 0w4,0w203]]))
      (* Sub adds the byte two back in a 16-bit gray row: 0x1234, then
         0x12+0x01 and 0x34+0xFF (mod 256) = 0x1333 *)
      val () = checkImage "Sub filter steps by whole 16-bit samples"
                 (2, 1, rgba (List.map gray [0x12, 0x13]))
                 (I.decodePng (pngFile [pngIhdr (2, 1, 0w16, 0w0, 0w0),
                                        pngIdat [0w1, 0wx12,0wx34, 0wx01,0wxFF]]))
      (* below 8 bits the filters work on bytes: 0x50, then 0x50 + 0x5F = 0xAF *)
      val () = checkImage "Sub filter steps by one byte at 4 bits"
                 (4, 1, rgba (List.map gray [5 * 17, 0, 10 * 17, 255]))
                 (I.decodePng (pngFile [pngIhdr (4, 1, 0w4, 0w0, 0w0),
                                        pngIdat [0w1, 0wx50, 0wx5F]]))
      val () = checkImage "Up filter at 1 bit"
                 (8, 2, rgba (List.map (fn b => gray (b * 255))
                                [1,0,1,0,1,0,1,0,  1,0,1,0,1,0,1,1]))
                 (I.decodePng (pngFile [pngIhdr (8, 2, 0w1, 0w0, 0w0),
                                        pngIdat [0w0, 0wxAA, 0w2, 0wx01]]))
      val () = bad "9 pixels at 1 bit need two bytes per row"
                 [pngIhdr (9, 1, 0w1, 0w0, 0w0), pngIdat [0w0, 0wx81]]
      val () = bad "16-bit row one byte short"
                 [pngIhdr (2, 1, 0w16, 0w0, 0w0), pngIdat [0w0, 0w1,0w2,0w3]]

      val _ = Harness.section "PNG Adam7 interlace"
      (* 3x3 gray 1..9; passes hold: 1 | - | - | 3 | 7 9 | 2, 8 | 4 5 6 *)
      val () = checkImage "3x3: pixels reach their final positions"
                 (3, 3, rgba (List.map gray [1,2,3, 4,5,6, 7,8,9]))
                 (I.decodePng (pngFile [pngIhdr (3, 3, 0w8, 0w0, 0w1),
                                        pngIdat [0w0,0w1, 0w0,0w3, 0w0,0w7,0w9,
                                                 0w0,0w2, 0w0,0w8, 0w0,0w4,0w5,0w6]]))
      val () = checkImage "1x1: only the first pass exists"
                 (1, 1, rgba [(1,2,3,4)])
                 (I.decodePng (pngFile [pngIhdr (1, 1, 0w8, 0w6, 0w1),
                                        pngIdat [0w0, 0w1,0w2,0w3,0w4]]))
      (* 2x2: pass 1 = (0,0); pass 6 = (1,0); pass 7 = row 1 *)
      val () = checkImage "2x2"
                 (2, 2, rgba (List.map gray [10,20, 30,40]))
                 (I.decodePng (pngFile [pngIhdr (2, 2, 0w8, 0w0, 0w1),
                                        pngIdat [0w0,0w10, 0w0,0w20, 0w0,0w30,0w40]]))
      (* the Up filter of a pass's first row sees zeros, not the previous pass:
         pass 7 (row 1) uses Up and must give 30,40, not 30+10, 40+20 *)
      val () = checkImage "filters restart in every pass"
                 (2, 2, rgba (List.map gray [10,20, 30,40]))
                 (I.decodePng (pngFile [pngIhdr (2, 2, 0w8, 0w0, 0w1),
                                        pngIdat [0w0,0w10, 0w2,0w20, 0w2,0w30,0w40]]))
      (* 5x1 at 1 bit: pass 1 = x0; pass 2 = x4; pass 4 = x2; pass 6 = x1,x3 *)
      val () = checkImage "5x1 at 1 bit: each pass packs its own rows"
                 (5, 1, rgba (List.map (fn b => gray (b * 255)) [1,0,1,1,0]))
                 (I.decodePng (pngFile [pngIhdr (5, 1, 0w1, 0w0, 0w1),
                                        pngIdat [0w0,0wx80, 0w0,0wx00, 0w0,0wx80, 0w0,0wx40]]))
      val () = bad "interlaced data one pass short"
                 [pngIhdr (2, 2, 0w8, 0w0, 0w1), pngIdat [0w0,0w10, 0w0,0w20]]
      val () = bad "plain data given for an interlaced image"
                 [pngIhdr (3, 3, 0w8, 0w0, 0w1),
                  pngIdat [0w0,0w1,0w2,0w3, 0w0,0w4,0w5,0w6, 0w0,0w7,0w8]]
      (* an interlaced copy of a generated image, built here pass by pass *)
      val src = lcgImage 0w99 (11, 9)
      val passes = [(0,0,8,8), (4,0,8,8), (0,4,4,8), (2,0,4,4), (0,2,2,4), (1,0,2,2), (0,1,1,2)]
      fun passBytes (x0, y0, dx, dy) =
        let
          fun row y =
            if y >= 9 then []
            else
              let fun col x = if x >= 11 then []
                              else let val { r, g, b, a } = I.getPixel src (x, y)
                                   in r :: g :: b :: a :: col (x + dx) end
                  val line = col x0
              in (if List.null line then [] else 0w0 :: line) @ row (y + dy) end
        in row y0 end
      val () = Harness.check "11x9 RGBA rebuilt from its seven passes"
                 (sameImage (src, I.decodePng (pngFile
                    [pngIhdr (11, 9, 0w8, 0w6, 0w1),
                     pngIdat (List.concat (List.map passBytes passes))])))
    in () end
end
