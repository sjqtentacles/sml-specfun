(* test_incomplete.sml -- regularized incomplete gamma (P/Q) and beta (I_x). *)

structure IncompleteTests =
struct
  open Support
  structure S = Specfun

  fun run () =
  let
    val () = Harness.section "gammaInc P/Q: closed forms for integer a"
    (* P(1,x) = 1 - e^-x,  Q(1,x) = e^-x *)
    val () = checkNear "P(1,1) = 1 - 1/e" (1.0 - Math.exp (~1.0), S.gammaIncP (1.0, 1.0))
    val () = checkNear "Q(1,1) = 1/e"     (Math.exp (~1.0), S.gammaIncQ (1.0, 1.0))
    (* P(2,2) = 1 - 3 e^-2 *)
    val () = checkNear "P(2,2) = 1 - 3 e^-2" (1.0 - 3.0 * Math.exp (~2.0), S.gammaIncP (2.0, 2.0))
    (* P(3,5) = 1 - e^-5 (1 + 5 + 25/2) *)
    val () = checkNear "P(3,5)" (1.0 - Math.exp (~5.0) * 18.5, S.gammaIncP (3.0, 5.0))
    val () = checkNear "Q(3,5)" (Math.exp (~5.0) * 18.5, S.gammaIncQ (3.0, 5.0))

    val () = Harness.section "gammaInc: P + Q = 1, and edges"
    val () = checkNear "P(2.5,3) + Q(2.5,3) = 1" (1.0, S.gammaIncP (2.5, 3.0) + S.gammaIncQ (2.5, 3.0))
    val () = checkNear "P(a,0) = 0"  (0.0, S.gammaIncP (3.0, 0.0))
    val () = checkNear "Q(a,0) = 1"  (1.0, S.gammaIncQ (3.0, 0.0))

    val () = Harness.section "gammaInc: erf cross-check  erf(x) = P(1/2, x^2)"
    val () = checkNear "P(1/2,1) = erf(1)"   (S.erf 1.0, S.gammaIncP (0.5, 1.0))
    val () = checkNear "P(1/2,4) = erf(2)"   (S.erf 2.0, S.gammaIncP (0.5, 4.0))

    val () = Harness.section "betaInc: closed forms & symmetry"
    val () = checkNear "I_x(1,1) = x"          (0.3, S.betaInc (1.0, 1.0, 0.3))
    val () = checkNear "I_0.5(2,3) = 0.6875"   (0.6875, S.betaInc (2.0, 3.0, 0.5))
    val () = checkNear "I_0.2(2,3) = 0.1808"   (0.1808, S.betaInc (2.0, 3.0, 0.2))
    (* I_x(1/2,1/2) = (2/pi) arcsin(sqrt x) ; at x=1/2 this is 1/2 *)
    val () = checkNear "I_0.5(1/2,1/2) = 0.5"  (0.5, S.betaInc (0.5, 0.5, 0.5))
    val () = checkNear "I_0.25(1/2,1/2)"       (2.0 / pi * Math.asin (Math.sqrt 0.25), S.betaInc (0.5, 0.5, 0.25))
    (* symmetry I_x(a,b) = 1 - I_{1-x}(b,a) *)
    val () = checkNear "betaInc symmetry" (1.0 - S.betaInc (5.0, 2.0, 0.7), S.betaInc (2.0, 5.0, 0.3))

    val () = Harness.section "betaInc: edges"
    val () = checkNear "I_0(a,b) = 0" (0.0, S.betaInc (2.0, 3.0, 0.0))
    val () = checkNear "I_1(a,b) = 1" (1.0, S.betaInc (2.0, 3.0, 1.0))

    (* The step count near x = a grows with sqrt a.  Tolerances allow for the
       rounding of  a ln x - x - lgamma a,  whose terms are about a ln a. *)
    val () = Harness.section "large shapes converge"
    val () = checkNearTol 1E~8 "P(3e4,3e4)" (0.5007677649187711, S.gammaIncP (3E4, 3E4))
    val () = checkNearTol 1E~8 "P(1e5,1e5)" (0.5004205221103652, S.gammaIncP (1E5, 1E5))
    val () = checkNearTol 1E~7 "P(1e6,1e6)" (0.5001329807608726, S.gammaIncP (1E6, 1E6))
    val () = checkNearTol 1E~8 "Q(1e5,1e5+2)" (0.49705638952154, S.gammaIncQ (1E5, 100002.0))
    val () = checkNearTol 1E~7 "Q(1e6,1e6+2)" (0.4990691360746197, S.gammaIncQ (1E6, 1000002.0))
    val () = checkNearTol 1E~3 "I_0.5(1e9,1e9) = 0.5" (0.5, S.betaInc (1E9, 1E9, 0.5))
    val () = Harness.check "NaN is returned, not iterated on"
      (Real.isNan (S.gammaIncP (2.0, Real.posInf - Real.posInf)))
    (* 1E15 needs more steps than the ceiling allows *)
    val () = Harness.check "P(1e15,1e15) raises NoConvergence"
      ((ignore (S.gammaIncP (1E15, 1E15)); false)
       handle S.NoConvergence => true | _ => false)

    val () = Harness.section "incomplete gamma: small and large shapes (values from mpmath)"
    val () = checkRel 2E~13 "gammaIncQ(1e-10,1.0)"
      (2.1938393441796778E~11, S.gammaIncQ (1E~10,1.0))
    val () = checkRel 2E~13 "gammaIncQ(1e-06,1.0)"
      (2.1938415887050922E~07, S.gammaIncQ (1E~06,1.0))
    val () = checkRel 2E~13 "gammaIncQ(1e-06,0.001)"
      (6.33152014144515E~06, S.gammaIncQ (1E~06,0.001))
    val () = checkRel 2E~13 "gammaIncQ(1e-06,1.09)"
      (1.89046323654834E~07, S.gammaIncQ (1E~06,1.09))
    val () = checkRel 2E~13 "gammaIncQ(1e-06,1.5)"
      (1.0001971577312673E~07, S.gammaIncQ (1E~06,1.5))
    val () = checkRel 2E~13 "gammaIncQ(0.19,0.5)"
      (0.11483073774391027, S.gammaIncQ (0.19,0.5))
    val () = checkRel 2E~13 "gammaIncQ(0.21,0.5)"
      (0.12764279214093244, S.gammaIncQ (0.21,0.5))
    val () = checkRel 2E~13 "gammaIncQ(0.5,0.5)"
      (0.3173105078629141, S.gammaIncQ (0.5,0.5))
    val () = checkRel 2E~13 "gammaIncQ(0.9,1.05)"
      (0.30785898793521704, S.gammaIncQ (0.9,1.05))
    val () = checkRel 2E~13 "gammaIncQ(0.01,1.099)"
      (0.0018832904825977412, S.gammaIncQ (0.01,1.099))
    val () = checkRel 2E~13 "gammaIncQ(1e-10,3.0)"
      (1.3048381096671611E~12, S.gammaIncQ (1E~10,3.0))
    val () = checkRel 2E~13 "gammaIncQ(20.0,25.0)"
      (0.1335748340856504, S.gammaIncQ (20.0,25.0))
    val () = checkRel 2E~13 "gammaIncQ(20.0,15.0)"
      (0.8752187849674752, S.gammaIncQ (20.0,15.0))
    val () = checkRel 2E~13 "gammaIncQ(100000.0,100000.0)"
      (0.4995794778896348, S.gammaIncQ (100000.0,100000.0))
    val () = checkRel 2E~13 "gammaIncQ(100.0,60.0)"
      (0.9999985184723673, S.gammaIncQ (100.0,60.0))
    val () = checkRel 2E~13 "gammaIncQ(30.0,80.0)"
      (4.903229555810753E~11, S.gammaIncQ (30.0,80.0))
    val () = checkRel 2E~13 "gammaIncQ(0.7,1e-09)"
      (0.9999994484196906, S.gammaIncQ (0.7,1E~09))
    val () = checkRel 2E~13 "gammaIncQ(1000000.0,1001000.0)"
      (0.15865521363165971, S.gammaIncQ (1000000.0,1001000.0))
    val () = checkRel 2E~13 "gammaIncP(1e-10,1.0)"
      (0.9999999999780617, S.gammaIncP (1E~10,1.0))
    val () = checkRel 2E~13 "gammaIncP(1e-06,1.0)"
      (0.9999997806158412, S.gammaIncP (1E~06,1.0))
    val () = checkRel 2E~13 "gammaIncP(1e-06,0.001)"
      (0.9999936684798586, S.gammaIncP (1E~06,0.001))
    val () = checkRel 2E~13 "gammaIncP(1e-06,1.09)"
      (0.9999998109536763, S.gammaIncP (1E~06,1.09))
    val () = checkRel 2E~13 "gammaIncP(1e-06,1.5)"
      (0.9999998999802843, S.gammaIncP (1E~06,1.5))
    val () = checkRel 2E~13 "gammaIncP(0.19,0.5)"
      (0.8851692622560897, S.gammaIncP (0.19,0.5))
    val () = checkRel 2E~13 "gammaIncP(0.21,0.5)"
      (0.8723572078590676, S.gammaIncP (0.21,0.5))
    val () = checkRel 2E~13 "gammaIncP(0.5,0.5)"
      (0.6826894921370859, S.gammaIncP (0.5,0.5))
    val () = checkRel 2E~13 "gammaIncP(0.9,1.05)"
      (0.692141012064783, S.gammaIncP (0.9,1.05))
    val () = checkRel 2E~13 "gammaIncP(0.01,1.099)"
      (0.9981167095174023, S.gammaIncP (0.01,1.099))
    val () = checkRel 2E~13 "gammaIncP(1e-10,3.0)"
      (0.9999999999986952, S.gammaIncP (1E~10,3.0))
    val () = checkRel 2E~13 "gammaIncP(20.0,25.0)"
      (0.8664251659143496, S.gammaIncP (20.0,25.0))
    val () = checkRel 2E~13 "gammaIncP(20.0,15.0)"
      (0.12478121503252482, S.gammaIncP (20.0,15.0))
    val () = checkRel 2E~13 "gammaIncP(100000.0,100000.0)"
      (0.5004205221103651, S.gammaIncP (100000.0,100000.0))
    val () = checkRel 2E~13 "gammaIncP(100.0,60.0)"
      (1.4815276326460468E~06, S.gammaIncP (100.0,60.0))
    val () = checkRel 2E~13 "gammaIncP(30.0,80.0)"
      (0.9999999999509677, S.gammaIncP (30.0,80.0))
    val () = checkRel 2E~13 "gammaIncP(0.7,1e-09)"
      (5.515803094229571E~07, S.gammaIncP (0.7,1E~09))
    val () = checkRel 2E~13 "gammaIncP(1000000.0,1001000.0)"
      (0.8413447863683403, S.gammaIncP (1000000.0,1001000.0))

    val () = Harness.section "incomplete beta: large shapes (values from mpmath)"
    val () = checkRel 1E~13 "betaInc(1000000.0,1000000.0,0.5)"
      (0.5, S.betaInc (1000000.0,1000000.0,0.5))
    val () = checkRel 1E~13 "betaInc(1000000.0,0.5,0.999999)"
      (0.15729915515583529, S.betaInc (1000000.0,0.5,0.999999))
    val () = checkRel 1E~13 "betaInc(100000.0,0.5,0.99999)"
      (0.1572986881624258, S.betaInc (100000.0,0.5,0.99999))
    val () = checkRel 1E~13 "betaInc(1000000.0,1000000.0,0.4995)"
      (0.07864957758090163, S.betaInc (1000000.0,1000000.0,0.4995))
    val () = checkRel 1E~13 "betaInc(20.0,30.0,0.4)"
      (0.507700199657648, S.betaInc (20.0,30.0,0.4))
    val () = checkRel 1E~13 "betaInc(20.0,30.0,0.1)"
      (1.5694545999362012E~08, S.betaInc (20.0,30.0,0.1))
    val () = checkRel 1E~13 "betaInc(12.0,5.0,0.9)"
      (0.9829960017221205, S.betaInc (12.0,5.0,0.9))
    val () = checkRel 1E~13 "betaInc(1000000000.0,1000000000.0,0.5)"
      (0.5, S.betaInc (1000000000.0,1000000000.0,0.5))
    val () = checkRel 1E~13 "betaInc(10000000.0,3.0,0.9999995)"
      (0.1246518721251697, S.betaInc (10000000.0,3.0,0.9999995))
    val () = checkRel 1E~13 "betaInc(3.0,10000000.0,3e-07)"
      (0.5768100869045175, S.betaInc (3.0,10000000.0,3E~07))
    val () = checkRel 1E~13 "betaInc(50.0,1000000.0,5e-05)"
      (0.5189477199007594, S.betaInc (50.0,1000000.0,5E~05))
    val () = checkRel 1E~13 "betaInc(0.5,0.5,0.3)"
      (0.36901011956554536, S.betaInc (0.5,0.5,0.3))
    val () = checkRel 1E~13 "betaInc(10000.0,20000.0,0.33)"
      (0.11020551912741972, S.betaInc (10000.0,20000.0,0.33))
    val () = checkRel 1E~13 "betaInc(20000.0,10000.0,0.67)"
      (0.8897944808725842, S.betaInc (20000.0,10000.0,0.67))

    val () = checkRel 1E~13 "far lower tail of betaInc" (5.7482612157182694E~44, S.betaInc (12.0, 24.0, 4.5E~5))
    val () = checkRel 1E~13 "far lower tail of gammaIncP" (1.2244222982349101E~168, S.gammaIncP (40.0, 1E~3))

    val () = Harness.section "incomplete gamma at infinity"
    val inf = Real.posInf
    val nan = inf - inf
    fun is name (expected, actual) = Harness.check name (Real.== (expected, actual))
    val () = is "P(2,inf) = 1" (1.0, S.gammaIncP (2.0, inf))
    val () = is "Q(2,inf) = 0" (0.0, S.gammaIncQ (2.0, inf))
    val () = is "P(inf,2) = 0" (0.0, S.gammaIncP (inf, 2.0))
    val () = is "Q(inf,2) = 1" (1.0, S.gammaIncQ (inf, 2.0))
    val () = Harness.check "P(inf,inf) is nan" (Real.isNan (S.gammaIncP (inf, inf)))
    val () = Harness.check "Q(nan,2) is nan" (Real.isNan (S.gammaIncQ (nan, 2.0)))
    val () = Harness.check "Q(2,nan) is nan" (Real.isNan (S.gammaIncQ (2.0, nan)))

    (* a + m - 1 lost the digits of a small shape: the first was 1.05 *)
    val () = Harness.section "incomplete beta: a shape near 0"
    val () = checkRel 5E~13 "betaInc(1E~12,10.0,0.05)"
      (0.99999999999942493, S.betaInc (1E~12, 10.0, 0.05))
    val () = checkRel 5E~13 "betaInc(1E~6,1000.0,0.0005)"
      (0.99999944007446372, S.betaInc (1E~6, 1000.0, 0.0005))
    val () = checkRel 5E~13 "betaInc(0.001,20.0,0.03)"
      (0.99953986014864014, S.betaInc (0.001, 20.0, 0.03))
    val () = checkRel 5E~13 "betaInc(30.0,0.002,0.99)"
      (0.0018293257246799797, S.betaInc (30.0, 0.002, 0.99))
    (* 1 - I_0.1(1E~6, 5): only the absolute error is small *)
    val () = Harness.check "betaInc(5.0,1E~6,0.9)"
      (Real.abs (S.betaInc (5.0, 1E~6, 0.9) - 5.9056031391540931E~7) < 1E~14)

    (* these ran to the step limit, 1E8 steps for an infinite shape *)
    val () = Harness.section "incomplete beta at infinity and NaN"
    val () = is "I_0.5(inf,2) = 0" (0.0, S.betaInc (inf, 2.0, 0.5))
    val () = is "I_0.5(2,inf) = 1" (1.0, S.betaInc (2.0, inf, 0.5))
    val () = is "I_0(2,inf) = 0" (0.0, S.betaInc (2.0, inf, 0.0))
    val () = is "I_1(inf,2) = 1" (1.0, S.betaInc (inf, 2.0, 1.0))
    val () = Harness.check "I_0.5(inf,inf) is nan" (Real.isNan (S.betaInc (inf, inf, 0.5)))
    val () = Harness.check "I_nan(2,3) is nan" (Real.isNan (S.betaInc (2.0, 3.0, nan)))
    val () = Harness.check "I_nan(2,inf) is nan" (Real.isNan (S.betaInc (2.0, inf, nan)))
    val () = Harness.check "I_0.5(nan,3) is nan" (Real.isNan (S.betaInc (nan, 3.0, 0.5)))
    val () = Harness.check "I_0.5(2,nan) is nan" (Real.isNan (S.betaInc (2.0, nan, 0.5)))
  in
    ()
  end
end
