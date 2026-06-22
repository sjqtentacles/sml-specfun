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
  in
    ()
  end
end
