(* Dependency-free test runner for the Units structure.
 * Prints one line per assertion and exits non-zero if any assertion fails. *)

structure Tests =
struct

structure U = Units
structure Dim = U.Dim
structure Un = U.Units

val check = Harness.check

fun raisesDimension (thunk : unit -> 'a) : bool =
    (ignore (thunk ()); false) handle U.Dimension => true | _ => false

(* Real comparison with a small tolerance, to keep tests robust against the
 * last bit of floating-point rounding in derived units. *)
fun close (a, b) = Real.abs (a - b) < 1E~9

infix 6 ++ --
infix 7 ** //
val op ++ = U.+
val op -- = U.-
val op ** = U.*
val op // = U./

fun run () =
  let
    (* Dim algebra *)
    val () = check "dimensionless toString = 1"
                   (Dim.toString Dim.dimensionless = "1")
    val () = check "mass toString = kg" (Dim.toString Dim.mass = "kg")
    val () = check "length toString = m" (Dim.toString Dim.length = "m")
    val () = check "mul adds exponents (area)"
                   (Dim.toString (Dim.mul (Dim.length, Dim.length)) = "m^2")
    val () = check "div subtracts exponents (speed)"
                   (Dim.toString (Dim.div (Dim.length, Dim.time)) = "m s^-1")
    val () = check "inv negates exponents"
                   (Dim.toString (Dim.inv Dim.time) = "s^-1")
    val () = check "pow scales exponents"
                   (Dim.toString (Dim.pow (Dim.length, 3)) = "m^3")
    val () = check "pow 0 is dimensionless"
                   (Dim.equal (Dim.pow (Dim.mass, 0), Dim.dimensionless))
    val () = check "mul then div round-trips"
                   (Dim.equal (Dim.div (Dim.mul (Dim.length, Dim.time), Dim.time),
                               Dim.length))
    val () = check "newton dimension is kg m s^-2"
                   (Dim.toString (U.dim Un.newton) = "kg m s^-2")
    val () = check "joule dimension is kg m^2 s^-2"
                   (Dim.toString (U.dim Un.joule) = "kg m^2 s^-2")

    (* Construction / projection *)
    val () = check "scalar is dimensionless" (U.dimensionless (U.scalar 3.0))
    val () = check "scalar magnitude" (close (U.magnitude (U.scalar 3.0), 3.0))
    val () = check "metre not dimensionless" (not (U.dimensionless Un.metre))

    (* Same-dimension addition / subtraction *)
    val threeMetres = U.scale (3.0, Un.metre)
    val fourMetres  = U.scale (4.0, Un.metre)
    val () = check "3 m + 4 m = 7 m"
                   (close (U.magnitude (threeMetres ++ fourMetres), 7.0)
                    andalso Dim.equal (U.dim (threeMetres ++ fourMetres), Dim.length))
    val () = check "4 m - 3 m = 1 m"
                   (close (U.magnitude (fourMetres -- threeMetres), 1.0))

    (* Mismatched dimensions raise *)
    val oneSecond = U.scale (1.0, Un.second)
    val () = check "m + s raises Dimension"
                   (raisesDimension (fn () => threeMetres ++ oneSecond))
    val () = check "m - s raises Dimension"
                   (raisesDimension (fn () => threeMetres -- oneSecond))
    val () = check "equal across dims raises Dimension"
                   (raisesDimension (fn () => U.equal (threeMetres, oneSecond)))
    val () = check "compare across dims raises Dimension"
                   (raisesDimension (fn () => U.compare (threeMetres, oneSecond)))

    (* Multiplication / division build new dimensions *)
    val area = threeMetres ** fourMetres
    val () = check "3 m * 4 m = 12 m^2 (magnitude)"
                   (close (U.magnitude area, 12.0))
    val () = check "3 m * 4 m = 12 m^2 (dimension)"
                   (Dim.equal (U.dim area, Dim.pow (Dim.length, 2)))
    val speed = U.scale (10.0, Un.metre) // U.scale (2.0, Un.second)
    val () = check "10 m / 2 s = 5 m/s (magnitude)"
                   (close (U.magnitude speed, 5.0))
    val () = check "10 m / 2 s = 5 m/s (dimension)"
                   (Dim.toString (U.dim speed) = "m s^-1")

    (* Negation and power *)
    val () = check "negate magnitude"
                   (close (U.magnitude (U.~ threeMetres), ~3.0))
    val cube = U.pow (U.scale (2.0, Un.metre), 3)
    val () = check "(2 m)^3 = 8 m^3 (magnitude)" (close (U.magnitude cube, 8.0))
    val () = check "(2 m)^3 = 8 m^3 (dimension)"
                   (Dim.equal (U.dim cube, Dim.pow (Dim.length, 3)))
    val inverse = U.pow (U.scale (4.0, Un.second), ~1)
    val () = check "(4 s)^-1 = 0.25 s^-1 (magnitude)"
                   (close (U.magnitude inverse, 0.25))
    val () = check "(4 s)^-1 dimension is s^-1"
                   (Dim.toString (U.dim inverse) = "s^-1")

    (* equal / compare within a dimension *)
    val () = check "3 m equal 3 m" (U.equal (threeMetres, U.scale (3.0, Un.metre)))
    val () = check "3 m not equal 4 m" (not (U.equal (threeMetres, fourMetres)))
    val () = check "compare 3 m 4 m = LESS"
                   (U.compare (threeMetres, fourMetres) = LESS)
    val () = check "compare 4 m 3 m = GREATER"
                   (U.compare (fourMetres, threeMetres) = GREATER)

    (* A physics sanity check: F = m a, 2 kg * 9.81 m/s^2 ~ 19.62 N *)
    val accel = U.scale (9.81, Un.metre) // (oneSecond ** oneSecond)
    val force = U.scale (2.0, Un.kilogram) ** accel
    val () = check "F = m a has newton dimension"
                   (Dim.equal (U.dim force, U.dim Un.newton))
    val () = check "F = m a magnitude ~ 19.62"
                   (close (U.magnitude force, 19.62))

    (* Derived-unit identities *)
    val () = check "watt = joule / second (dimension)"
                   (Dim.equal (U.dim Un.watt, U.dim (Un.joule // Un.second)))
    val () = check "volt = watt / ampere (dimension)"
                   (Dim.equal (U.dim Un.volt, U.dim (Un.watt // Un.ampere)))
    val () = check "hertz = 1 / second (dimension)"
                   (Dim.toString (U.dim Un.hertz) = "s^-1")
    val () = check "coulomb = ampere second (dimension)"
                   (Dim.toString (U.dim Un.coulomb) = "s A")

    (* toString: literal expected strings, not a comparison against
       Real.toString -- that function is exactly what U.toString avoids,
       since it disagrees between MLton and Poly/ML (e.g. "3" vs "3.0"). *)
    val () = Harness.checkString "scalar toString has no unit"
                   ("2.5", U.toString (U.scalar 2.5))
    val () = Harness.checkString "quantity toString has unit suffix"
                   ("3 m", U.toString threeMetres)
    fun str name expected x =
      Harness.checkString ("toString " ^ name) (expected, U.toString (U.scalar x))
    val () = Harness.checkString "toString Avogadro constant"
                   ("6.02214076E23 mol^-1",
                    U.toString (U.scale (6.02214076E23, U.scalar 1.0 // Un.mole)))
    val () = Harness.checkString "toString Planck constant"
                   ("6.62607015E~34 kg m^2 s^-1",
                    U.toString (U.scale (6.62607015E~34, Un.joule ** Un.second)))
    val () = str "0" "0" 0.0
    val () = str "100" "100" 100.0
    val () = str "1234.5" "1234.5" 1234.5
    val () = str "~0.001" "~0.001" ~0.001
    val () = str "0.1 + 0.2" "0.30000000000000004" (0.1 + 0.2)
    val () = str "1E20 is the last fixed exponent" "100000000000000000000" 1E20
    val () = str "1E21 is scientific" "1E21" 1E21
    val () = str "1.25E~7 is the first fixed exponent" "0.000000125" 1.25E~7
    val () = str "1.25E~8 is scientific" "1.25E~8" 1.25E~8
    val () = str "~1E300" "~1E300" ~1E300
    val () = str "largest real" "1.7976931348623157E308" Real.maxFinite
    val () = str "smallest real" "5E~324" Real.minPos

    (* compare is total: NaN after every number *)
    val nan = U.scalar 0.0 // U.scalar 0.0
    fun cmp (a, b) = (case U.compare (a, b) of
                          LESS => "LESS" | EQUAL => "EQUAL" | GREATER => "GREATER")
                     handle _ => "raised"
    val () = Harness.checkString "compare NaN 1" ("GREATER", cmp (nan, U.scalar 1.0))
    val () = Harness.checkString "compare 1 NaN" ("LESS", cmp (U.scalar 1.0, nan))
    val () = Harness.checkString "compare NaN NaN" ("EQUAL", cmp (nan, nan))
    val () = Harness.checkString "compare NaN inf"
                   ("GREATER", cmp (nan, U.scalar Real.posInf))
    val () = check "compare NaN across dims raises Dimension"
                   (raisesDimension (fn () => U.compare (nan, oneSecond)))

    (* pow multiplies exactly like * *)
    val () = List.app (fn (name, x) =>
                 let val q = U.scale (x, Un.metre)
                 in check ("pow (" ^ name ^ " m, 2) = q * q") (U.equal (U.pow (q, 2), q ** q)) end)
                   [("1.509", 1.509), ("1.991", 1.991), ("3.018", 3.018)]
    fun powIs name (x, n, y) =
      check ("pow " ^ name) (Real.== (U.magnitude (U.pow (U.scalar x, n)), y))
    val () = powIs "x^0 = 1" (0.0, 0, 1.0)
    val () = powIs "(~2)^3" (~2.0, 3, ~8.0)
    val () = powIs "2^~2" (2.0, ~2, 0.25)
    val () = powIs "0^~1 = inf" (0.0, ~1, Real.posInf)
    val () = powIs "2^~1074 is the smallest real" (2.0, ~1074, Real.minPos)
    val () = powIs "0.5^~1023" (0.5, ~1023, 2.0 * U.magnitude (U.pow (U.scalar 2.0, 1022)))

    val () = powIs "3^~2 = 1/9" (3.0, ~2, 1.0 / 9.0)
    val () = powIs "(1E155)^~2 is subnormal, not 0" (1E155, ~2, 1E~310)
    val () = check "pow (q, 3) = q * q * q"
      (let val q = U.scale (1.509, Un.metre) in U.equal (U.pow (q, 3), q ** q ** q) end)
    (* exact values, computed with 60 decimal digits; 1.1 and 1.0000001 are the
       doubles nearest to those numbers *)
    fun powNear name (x, n, y) =
      check ("pow " ^ name)
        (Real.abs (U.magnitude (U.pow (U.scalar x, n)) / y - 1.0) < 4E~16)
    val () = powNear "1.1^64" (1.1, 64, 4.4579156845259257E2)
    val () = powNear "1.0000001^1000000000" (1.0000001, 1000000000, 2.6881038582144647E43)

    (* Unit conversion: convert (q, unit) re-expresses q in those units. *)
    val km = U.Prefix.kilo Un.metre
    val () = check "1 km = 1000 m"
                   (close (U.convert (km, Un.metre), 1000.0))
    val () = check "1000 m = 1 km"
                   (close (U.convert (U.scale (1000.0, Un.metre), km), 1.0))
    val () = check "1 hour = 3600 s"
                   (close (U.convert (Un.hour, Un.second), 3600.0))
    val () = check "60 min = 1 hour"
                   (close (U.convert (U.scale (60.0, Un.minute), Un.hour), 1.0))
    val () = check "convert metre in itself = 1"
                   (close (U.convert (Un.metre, Un.metre), 1.0))
    val () = check "convert m -> s raises Dimension"
                   (raisesDimension (fn () => U.convert (Un.metre, Un.second)))
    val () = check "convertOpt m -> s is NONE"
                   (case U.convertOpt (Un.metre, Un.second)
                      of NONE => true | SOME _ => false)
    val () = check "convertOpt km -> m is SOME 1000"
                   (case U.convertOpt (km, Un.metre)
                      of SOME v => close (v, 1000.0) | NONE => false)
    (* Round-trip: 5 km in m, then back to km. *)
    val fiveKm = U.scale (5.0, km)
    val () = check "convert round-trips within eps"
                   (close (U.convert (U.scale (U.convert (fiveKm, Un.metre),
                                               Un.metre), km), 5.0))

    (* SI prefixes scale magnitude, preserve dimension. *)
    val () = check "Prefix.kilo metre = 1000 m"
                   (close (U.magnitude km, 1000.0)
                    andalso Dim.equal (U.dim km, Dim.length))
    val () = check "Prefix.milli metre = 0.001 m"
                   (close (U.magnitude (U.Prefix.milli Un.metre), 0.001))
    val () = check "Prefix.micro second = 1e-6 s"
                   (close (U.magnitude (U.Prefix.micro Un.second), 1E~6))
    val () = check "kilo then milli round-trips"
                   (close (U.convert (U.Prefix.milli (U.Prefix.kilo Un.metre),
                                      Un.metre), 1.0))

    (* Poly/ML 5.9.2 reads these decimals as half their value. *)
    val () = Harness.checkString "toString 2^-52"
               ("2.220446049250313E~16", U.toString (U.scalar (Math.pow (2.0, ~52.0))))
    val () = Harness.checkString "toString 2^63"
               ("9223372036854776000", U.toString (U.scalar (Math.pow (2.0, 63.0))))

    (* Affine temperature scales. *)
    val () = check "0 degC = 273.15 K"
                   (close (U.magnitude (U.Temperature.fromCelsius 0.0), 273.15))
    val () = check "100 degC = 373.15 K"
                   (close (U.magnitude (U.Temperature.fromCelsius 100.0), 373.15))
    val () = check "toCelsius (fromCelsius 37) = 37"
                   (close (U.Temperature.toCelsius
                             (U.Temperature.fromCelsius 37.0), 37.0))
    val () = check "32 degF = 273.15 K (= 0 degC)"
                   (close (U.magnitude (U.Temperature.fromFahrenheit 32.0), 273.15))
    val () = check "212 degF = 373.15 K (= 100 degC)"
                   (close (U.magnitude (U.Temperature.fromFahrenheit 212.0), 373.15))
    val () = check "toFahrenheit (fromCelsius 100) = 212"
                   (close (U.Temperature.toFahrenheit
                             (U.Temperature.fromCelsius 100.0), 212.0))
    val () = check "fromCelsius carries temperature dimension"
                   (Dim.equal (U.dim (U.Temperature.fromCelsius 0.0),
                               Dim.temperature))
    val () = check "toCelsius of non-temperature raises Dimension"
                   (raisesDimension (fn () => U.Temperature.toCelsius threeMetres))
  in
    Harness.run ()
  end

end
