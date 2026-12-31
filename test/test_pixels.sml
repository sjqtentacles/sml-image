(* test_pixels.sml -- make, tabulate, setPixels, foldPixels, mapPixels, and
   the record-invariant checks of every encoder. *)

structure PixelTests =
struct
  structure I = Image
  open Support

  fun run () =
    let
      val _ = Harness.section "make"
      val d6 = bytes [0w1,0w2,0w3,0w4, 0w5,0w6,0w7,0w8]
      val () = Harness.check "make returns the record"
                 (I.make (2, 1, d6) = { width = 2, height = 1, data = d6 })
      val () = Harness.check "make 1x2 with the same data"
                 (I.getPixel (I.make (1, 2, d6)) (0, 1) = px (5,6,7,8))
      val () = Harness.check "make 0x5 with empty data"
                 (#height (I.make (0, 5, bytes [])) = 5)
      val () = Harness.check "make 0x0" (#width (I.make (0, 0, bytes [])) = 0)
      val () = checkImageExn "make: data too short" (fn () => I.make (2, 2, d6))
      val () = checkImageExn "make: data too long" (fn () => I.make (1, 1, d6))
      val () = checkImageExn "make: length not a multiple of 4"
                 (fn () => I.make (1, 1, bytes [0w1,0w2,0w3]))
      val () = checkImageExn "make: negative width" (fn () => I.make (~1, 1, bytes []))
      val () = checkImageExn "make: negative height" (fn () => I.make (1, ~1, bytes []))
      val () = checkImageExn "make: both negative (product positive)"
                 (fn () => I.make (~2, ~1, d6))
      val () = checkImageExn "make: 0 width with data" (fn () => I.make (0, 2, d6))
      val () = checkImageExn "make: 65536x65536 without data"
                 (fn () => I.make (65536, 65536, bytes []))
      (* a zero side must not hide a byte count that overflows 32-bit int *)
      val () = checkImageExn "make: 2^30-1 x 0" (fn () => I.make (1073741823, 0, bytes []))
      val () = checkImageExn "make: 0 x 2^30-1" (fn () => I.make (0, 1073741823, bytes []))
      val () = checkImageExn "make: 2^29 x 0" (fn () => I.make (536870912, 0, bytes []))
      val () = Harness.check "make: 2^29-1 x 0 is the largest empty image"
                 (#width (I.make (536870911, 0, bytes [])) = 536870911)

      val _ = Harness.section "tabulate"
      fun f (x, y) = px (x, y, x + 10 * y, 255 - x)
      val t = I.tabulate (3, 2) f
      val () = checkImage "tabulate 3x2 is row-major RGBA"
                 (3, 2, bytes [0w0,0w0,0w0,0w255,  0w1,0w0,0w1,0w254,  0w2,0w0,0w2,0w253,
                               0w0,0w1,0w10,0w255, 0w1,0w1,0w11,0w254, 0w2,0w1,0w12,0w253]) t
      val () = Harness.check "tabulate agrees with getPixel"
                 (I.getPixel t (2, 1) = f (2, 1) andalso I.getPixel t (0, 0) = f (0, 0))
      val calls = ref []
      val _ = I.tabulate (2, 3) (fn xy => (calls := xy :: !calls; px (0,0,0,0)))
      val () = Harness.check "tabulate calls f once per pixel, rows first"
                 (List.rev (!calls) = [(0,0),(1,0),(0,1),(1,1),(0,2),(1,2)])
      val count = ref 0
      fun counting _ = (count := !count + 1; px (1,2,3,4))
      val e1 = I.tabulate (0, 3) counting
      val e2 = I.tabulate (3, 0) counting
      val e3 = I.tabulate (0, 0) counting
      val () = Harness.check "tabulate with a zero side never calls f"
                 (!count = 0 andalso #width e1 = 0 andalso #height e1 = 3
                  andalso #width e2 = 3 andalso #height e2 = 0
                  andalso Word8Vector.length (#data e3) = 0)
      val () = Harness.check "tabulate of a constant equals fill"
                 (sameImage (I.tabulate (4, 3) (fn _ => px (9,8,7,6)),
                             I.fill (4, 3) (px (9,8,7,6))))
      val () = Harness.check "tabulate 1x1"
                 (#data (I.tabulate (1, 1) (fn _ => px (1,2,3,4))) = bytes [0w1,0w2,0w3,0w4])
      val () = checkImageExn "tabulate: negative width"
                 (fn () => I.tabulate (~1, 2) counting)
      val () = checkImageExn "tabulate: negative height"
                 (fn () => I.tabulate (2, ~1) counting)
      val () = checkImageExn "tabulate: 65536x65536"
                 (fn () => I.tabulate (65536, 65536) counting)
      val () = checkImageExn "tabulate: 2^29 x 1 (4*w*h = 2^31)"
                 (fn () => I.tabulate (536870912, 1) counting)
      val () = Harness.check "no call was made by the rejected sizes" (!count = 0)
      exception Stop
      val () = Harness.check "an exception from f passes through"
                 ((ignore (I.tabulate (2, 2) (fn _ => raise Stop)); false)
                  handle Stop => true)
      val big = I.tabulate (300, 200) (fn (x, y) => px (x mod 256, y, (x + y) mod 256, 255))
      val () = Harness.check "tabulate 300x200"
                 (I.getPixel big (299, 199) = px (43, 199, 242, 255)
                  andalso Word8Vector.length (#data big) = 240000)

      val _ = Harness.section "setPixels"
      val base = lcgImage 0w7 (4, 3)
      val ups = [((0,0), px (1,1,1,1)), ((3,2), px (2,2,2,2)), ((1,1), px (3,3,3,3)),
                 ((3,0), px (4,4,4,4))]
      (* reference: the same updates one at a time through setPixel *)
      fun oneByOne img l = List.foldl (fn ((xy, p), acc) => I.setPixel acc xy p) img l
      val () = Harness.check "setPixels equals repeated setPixel"
                 (sameImage (I.setPixels base ups, oneByOne base ups))
      val () = Harness.check "setPixels [] returns the same pixels"
                 (sameImage (I.setPixels base [], base))
      val twice = [((2,1), px (1,0,0,0)), ((2,1), px (2,0,0,0)), ((2,1), px (3,0,0,0))]
      val () = Harness.check "the last update of a pixel wins"
                 (I.getPixel (I.setPixels base twice) (2, 1) = px (3,0,0,0))
      val () = Harness.check "pixels that are not listed keep their value"
                 (I.getPixel (I.setPixels base ups) (2, 2) = I.getPixel base (2, 2))
      val keep = #data base
      val _ = I.setPixels base ups
      val () = Harness.check "the argument is not modified"
                 (dataEq (keep, #data base)
                  andalso I.getPixel base (0, 0) <> px (1,1,1,1))
      val () = checkImageExn "setPixels: x = width"
                 (fn () => I.setPixels base [((0,0), px (0,0,0,0)), ((4,0), px (0,0,0,0))])
      val () = checkImageExn "setPixels: y = height"
                 (fn () => I.setPixels base [((0,3), px (0,0,0,0))])
      val () = checkImageExn "setPixels: negative coordinate"
                 (fn () => I.setPixels base [((~1,0), px (0,0,0,0))])
      val () = checkImageExn "setPixels on an empty image"
                 (fn () => I.setPixels (I.fill (0, 0) (px (0,0,0,0))) [((0,0), px (0,0,0,0))])
      val broken = { width = 2, height = 2, data = bytes [0w1,0w2,0w3,0w4] } : I.image
      val () = checkImageExn "setPixels: data of the wrong length"
                 (fn () => I.setPixels broken [])
      val many = List.tabulate (20000, fn i => ((i mod 300, i mod 200), px (i mod 256, 0, 0, 255)))
      val () = Harness.check "20000 updates of a 300x200 image"
                 (I.getPixel (I.setPixels big many) (199, 199) = px (19999 mod 256, 0, 0, 255))

      val _ = Harness.section "foldPixels"
      val () = Harness.check "foldPixels visits coordinates in row-major order"
                 (List.rev (I.foldPixels (fn (xy, _, acc) => xy :: acc) [] (I.fill (2, 3) (px (0,0,0,0))))
                  = [(0,0),(1,0),(0,1),(1,1),(0,2),(1,2)])
      val () = Harness.check "foldPixels rebuilds the data"
                 (Word8Vector.fromList
                    (List.rev (I.foldPixels
                                 (fn (_, { r, g, b, a }, acc) => a :: b :: g :: r :: acc)
                                 [] base))
                  = #data base)
      val () = Harness.check "foldPixels passes the pixel at each coordinate"
                 (I.foldPixels (fn (xy, p, ok) => ok andalso I.getPixel base xy = p) true base)
      (* reference sum straight from the byte vector *)
      val redSum = Word8Vector.foldli
                     (fn (i, b, s) => if i mod 4 = 0 then s + Word8.toInt b else s) 0 (#data base)
      val () = Harness.checkInt "foldPixels sums a channel"
                 (redSum, I.foldPixels (fn (_, { r, ... }, s) => s + Word8.toInt r) 0 base)
      val () = Harness.checkInt "foldPixels on a 0x4 image returns the start value"
                 (42, I.foldPixels (fn (_, _, s) => s + 1) 42 (I.fill (0, 4) (px (0,0,0,0))))
      val () = Harness.checkInt "foldPixels counts 300x200 pixels"
                 (60000, I.foldPixels (fn (_, _, s) => s + 1) 0 big)
      val () = checkImageExn "foldPixels: data of the wrong length"
                 (fn () => I.foldPixels (fn (_, _, s) => s + 1) 0 broken)

      val _ = Harness.section "mapPixels"
      val () = Harness.check "mapPixels with the identity"
                 (sameImage (I.mapPixels (fn (_, p) => p) base, base))
      fun invert (_, { r, g, b, a } : I.rgba8) =
        { r = 0w255 - r, g = 0w255 - g, b = 0w255 - b, a = a } : I.rgba8
      val inv = I.mapPixels invert base
      val () = Harness.check "mapPixels inverts every colour byte"
                 (dataEq (Word8Vector.mapi (fn (i, v) => if i mod 4 = 3 then v else 0w255 - v)
                            (#data base),
                          #data inv))
      val () = Harness.check "inverting twice gives the original"
                 (sameImage (I.mapPixels invert inv, base))
      val () = Harness.check "mapPixels passes the coordinates"
                 (sameImage (I.mapPixels (fn ((x, y), _) => px (x, y, 0, 0)) base,
                             I.tabulate (4, 3) (fn (x, y) => px (x, y, 0, 0))))
      val () = Harness.check "mapPixels keeps a 0x2 image"
                 (let val m = I.mapPixels invert (I.fill (0, 2) (px (0,0,0,0)))
                  in #width m = 0 andalso #height m = 2 end)
      val () = checkImageExn "mapPixels: data of the wrong length"
                 (fn () => I.mapPixels invert broken)
      val () = Harness.check "tabulate (getPixel img) copies an image"
                 (sameImage (I.tabulate (4, 3) (I.getPixel base), base))

      val _ = Harness.section "setPixel out of range"
      val one = I.fill (2, 2) (px (0,0,0,0))
      val () = checkImageExn "setPixel x = width" (fn () => I.setPixel one (2, 0) (px (1,1,1,1)))
      val () = checkImageExn "setPixel y = height" (fn () => I.setPixel one (0, 2) (px (1,1,1,1)))
      val () = checkImageExn "setPixel negative x" (fn () => I.setPixel one (~1, 0) (px (1,1,1,1)))
      val () = checkImageExn "setPixel negative y" (fn () => I.setPixel one (0, ~1) (px (1,1,1,1)))
      val () = checkImageExn "getPixel beyond width raises Image"
                 (fn () => I.getPixel one (2, 0))
      val () = checkImageExn "getPixel negative raises Image"
                 (fn () => I.getPixel one (0, ~1))

      val _ = Harness.section "encoders check the record"
      val neg = { width = ~1, height = ~4, data = bytes [0w1,0w2,0w3,0w4] } : I.image
      fun both name enc =
        ( checkImageExn (name ^ ": data of the wrong length") (fn () => enc broken)
        ; checkImageExn (name ^ ": negative dimensions") (fn () => enc neg) )
      val () = both "encodePpm" I.encodePpm
      val () = both "encodePgm" I.encodePgm
      val () = both "encodeBmp" I.encodeBmp
      val () = both "encodeBmp24" I.encodeBmp24
      val () = both "encodeTga" I.encodeTga
      val () = both "encodePng" I.encodePng
      (* width 2^30-1, height 0: 3*width and 4*width overflow a 32-bit int *)
      val wide = { width = 1073741823, height = 0, data = bytes [] } : I.image
      val tall = { width = 0, height = 1073741823, data = bytes [] } : I.image
      fun huge name enc =
        ( checkImageExn (name ^ ": 2^30-1 x 0") (fn () => enc wide)
        ; checkImageExn (name ^ ": 0 x 2^30-1") (fn () => enc tall) )
      val () = huge "encodeBmp24" I.encodeBmp24
      val () = huge "encodeBmp" I.encodeBmp
      val () = huge "encodePpm" I.encodePpm
      val () = huge "encodePgm" I.encodePgm
      val () = huge "encodeTga" I.encodeTga
      val () = huge "encodePng" I.encodePng
      val () = checkImageExn "mapPixels: 2^30-1 x 0"
                 (fn () => I.mapPixels (fn (_, p) => p) wide)
      val () = checkImageExn "foldPixels: 2^30-1 x 0"
                 (fn () => I.foldPixels (fn (_, _, n) => n + 1) 0 wide)
      val () = checkImageExn "setPixels: 2^30-1 x 0" (fn () => I.setPixels wide [])
      val () = Harness.check "encodeBmp24 of 2^29-1 x 0 is a bare header"
                 (Word8Vector.length
                    (I.encodeBmp24 { width = 536870911, height = 0, data = bytes [] }) = 54)
    in () end
end
