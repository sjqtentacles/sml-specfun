(* sml-specfun demo (`make example`)

   Prints a small reference table of the special functions at canonical points.
   Every printed real is formatted with `Real.fmt (StringCvt.FIX ...)`, which
   always emits a decimal point and a fixed number of fractional digits, so the
   output is byte-identical run to run and across MLton and Poly/ML (we never
   rely on `Real.toString`, whose formatting differs between the two). *)

structure S = Specfun

(* Canonical real formatter: fixed decimals, always a decimal point. *)
fun fmt k x = Real.fmt (StringCvt.FIX (SOME k)) x
fun line s = print (s ^ "\n")

(* Right-pad a label to a column width for a tidy table. *)
fun pad w s = if String.size s >= w then s else s ^ String.implode (List.tabulate (w - String.size s, fn _ => #" "))

fun row (label, value) = line ("  " ^ pad 26 label ^ " = " ^ value)

val () = line "=== sml-specfun demo ========================================="
val () = line ""
val () = line "Gamma family"
val () = row ("gamma(1/2)  [= sqrt pi]", fmt 12 (S.gamma 0.5))
val () = row ("gamma(5)    [= 4! = 24]", fmt 12 (S.gamma 5.0))
val () = row ("lgamma(100) [= ln 99!]",  fmt 12 (S.lgamma 100.0))
val () = row ("beta(2,3)   [= 1/12]",    fmt 12 (S.beta (2.0, 3.0)))
val () = row ("digamma(1)  [= -euler]",  fmt 12 (S.digamma 1.0))
val () = line ""
val () = line "Error functions"
val () = row ("erf(1)",                  fmt 12 (S.erf 1.0))
val () = row ("erfc(2)",                 fmt 12 (S.erfc 2.0))
val () = row ("erfc(5)  [far tail]",     fmt 15 (S.erfc 5.0))
val () = row ("erfInv(0.8427007929)",    fmt 12 (S.erfInv (S.erf 1.0)))
val () = line ""
val () = line "Regularized incomplete functions"
val () = row ("P(3,5)  lower gamma",     fmt 12 (S.gammaIncP (3.0, 5.0)))
val () = row ("Q(3,5)  upper gamma",     fmt 12 (S.gammaIncQ (3.0, 5.0)))
val () = row ("I_0.5(2,3) inc. beta",    fmt 12 (S.betaInc (2.0, 3.0, 0.5)))
val () = line ""
val () = line "============================================================="
