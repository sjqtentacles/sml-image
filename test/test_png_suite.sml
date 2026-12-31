(* test_png_suite.sml -- PNG conformance: generated files for every colour
   type, bit depth and interlace method, each compared with the CRC-32 of its
   expected RGBA8 raster (see fixtures_png.sml). *)

structure PngConformanceTests =
struct
  structure I = Image
  open Support

  fun checkEntry (name, w, h, crc : Word32.word, hex) =
    let
      val file = fromHex hex
      val ok =
        (let val img = I.decodePng file
         in #width img = w andalso #height img = h
            andalso Inflate.crc32 (#data img) = crc
         end) handle _ => false
    in Harness.check name ok end

  fun run () =
    let
      val _ = Harness.section "PNG: every colour type and depth, plain and Adam7"
      val () = List.app checkEntry PngFixtures.made

      val _ = Harness.section "PNG: damaged conformance files"
      fun file name =
        case List.find (fn (n, _, _, _, _) => n = name) PngFixtures.made of
          SOME (_, _, _, _, hex) => fromHex hex
        | NONE => raise Fail ("no fixture " ^ name)
      fun robust name =
        ( Harness.checkInt (name ^ ": every prefix raises Image")
            (0, prefixEscapes false I.decodePng (file name))
        ; Harness.checkInt (name ^ ": a changed byte decodes or raises Image")
            (0, mutationEscapes I.decodePng (fn _ => false) (file name))
        (* the same with every chunk CRC repaired, so that the damage reaches
           the header checks, the inflater, the filters and the palette *)
        ; Harness.checkInt (name ^ ": the same behind valid CRCs")
            (0, mutationEscapes (I.decodePng o pngFixCrcs) (fn _ => false) (file name)) )
      val () = List.app robust
                 ["c0d01-7x5", "c3d02-7x5", "c2d08-7x5", "c0d16-7x5", "c0d02-6x5-trns",
                  "c3d04-13x11-adam7", "c6d16-13x11-adam7", "c2d08-9x9-adam7-trns",
                  "c3d08-6x5-trns", "c4d08-13x11-adam7"]
      val () = Harness.check "decode sniffs a palette file"
                 (sameImage (I.decode (file "c3d08-32x32"), I.decodePng (file "c3d08-32x32")))
      val () = Harness.checkInt "number of generated files" (122, List.length PngFixtures.made)
    in () end
end
