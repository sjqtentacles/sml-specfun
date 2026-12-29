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
  in
    ()
  end
end
