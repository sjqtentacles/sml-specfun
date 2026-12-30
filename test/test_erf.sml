(* test_erf.sml -- erf, erfc, erfInv reference values & identities. *)

structure ErfTests =
struct
  open Support
  structure S = Specfun

  fun run () =
  let
    val () = Harness.section "erf: reference values"
    val () = checkNear "erf(0) = 0"     (0.0, S.erf 0.0)
    val () = checkNear "erf(1)"         (0.842700792949714869, S.erf 1.0)
    val () = checkNear "erf(0.5)"       (0.520499877813046538, S.erf 0.5)
    val () = checkNear "erf(2)"         (0.995322265018952734, S.erf 2.0)
    val () = checkNear "erf(0.1)"       (0.112462916018284892, S.erf 0.1)
    val () = checkNear "erf odd: erf(-1) = -erf(1)" (~(S.erf 1.0), S.erf (~1.0))

    val () = Harness.section "erfc: complement, accurate in the tail"
    val () = checkNear "erfc(0) = 1"    (1.0, S.erfc 0.0)
    val () = checkNear "erfc(1)"        (0.157299207050285131, S.erfc 1.0)
    val () = checkNear "erfc(2)"        (0.00467773498104726583, S.erfc 2.0)
    (* far tail: 1 - erf would lose all precision; erfc via upper-gamma keeps it *)
    val () = checkNearTol 1E~15 "erfc(5) tail" (1.53745979442803485E~12, S.erfc 5.0)
    val () = checkNear "erfc(-1) = 2 - erfc(1)" (2.0 - S.erfc 1.0, S.erfc (~1.0))

    val () = Harness.section "erf + erfc = 1 identity"
    val () = checkNear "erf(0.3) + erfc(0.3) = 1" (1.0, S.erf 0.3 + S.erfc 0.3)
    val () = checkNear "erf(2.5) + erfc(2.5) = 1" (1.0, S.erf 2.5 + S.erfc 2.5)

    val () = Harness.section "erfInv: inverse of erf"
    val () = checkNear "erfInv(0) = 0"  (0.0, S.erfInv 0.0)
    val () = checkNear "erfInv(0.5)"    (0.476936276204469873, S.erfInv 0.5)
    val () = checkNear "erfInv(erf(0.7)) = 0.7" (0.7, S.erfInv (S.erf 0.7))
    val () = checkNear "erfInv(erf(-1.3)) = -1.3" (~1.3, S.erfInv (S.erf (~1.3)))
    val () = checkNear "erf(erfInv(0.9)) = 0.9" (0.9, S.erf (S.erfInv 0.9))

    val () = Harness.section "erf / erfc: tiny and huge arguments"
    val () = checkRel 1E~14 "erf(1e-200)" (1.1283791670955125739E~200, S.erf 1E~200)
    val () = checkRel 1E~14 "erf(1e-160)" (1.1283791670955125739E~160, S.erf 1E~160)
    val () = checkRel 1E~14 "erf(-1e-160)" (~1.1283791670955125739E~160, S.erf (~1E~160))
    val () = checkRel 1E~12 "erf(1e-7), above the switch"
      (1.1283791670955088127E~7, S.erf 1E~7)
    val () = checkRel 1E~12 "erf(1e-9), below the switch"
      (1.1283791670955125735E~9, S.erf 1E~9)
    fun is name (expected, actual) = Harness.check name (Real.== (expected, actual))
    val () = is "erf(1e200) = 1"   (1.0, S.erf 1E200)
    val () = is "erf(inf) = 1"     (1.0, S.erf Real.posInf)
    val () = is "erf(-inf) = -1"   (~1.0, S.erf Real.negInf)
    val () = is "erfc(1e200) = 0"  (0.0, S.erfc 1E200)
    val () = is "erfc(inf) = 0"    (0.0, S.erfc Real.posInf)
    val () = is "erfc(-inf) = 2"   (2.0, S.erfc Real.negInf)
    val () = checkRel 1E~10 "erfc(26) is not cut off"
      (5.6631924088561428465E~296, S.erfc 26.0)
    val () = Harness.check "erf(nan) is nan" (Real.isNan (S.erf (Real.posInf - Real.posInf)))

    val () = Harness.section "erfInv near 1 (values from mpmath, 60 digits)"
    val () = checkRel 1E~13 "erfInv(0.999999999999)"
      (5.042031898572696, S.erfInv 0.999999999999)
    val () = checkRel 1E~13 "erfInv(0.9999999999)"
      (4.572824958544925, S.erfInv 0.9999999999)
    val () = checkRel 1E~13 "erfInv(0.9999999999999999)"
      (5.8635847487551676, S.erfInv 0.9999999999999999)
    val () = checkRel 1E~13 "erfInv(-0.9999999999)"
      (~4.572824958544925, S.erfInv ~0.9999999999)
    val () = checkRel 1E~13 "erfInv(0.51)"
      (0.4881220505159588, S.erfInv 0.51)
    val () = checkRel 1E~13 "erfInv(0.49)"
      (0.46586860023505733, S.erfInv 0.49)
    val () = checkRel 1E~13 "erfInv(0.9)"
      (1.1630871536766743, S.erfInv 0.9)
    val () = checkRel 1E~13 "erfInv(0.99)"
      (1.8213863677184494, S.erfInv 0.99)
    val () = checkRel 1E~13 "erfInv(-0.7)"
      (~0.7328690779592167, S.erfInv ~0.7)
    val () = checkRel 1E~13 "erfInv(0.5)"
      (0.4769362762044699, S.erfInv 0.5)
    val () = checkRel 1E~13 "erfInv(0.001)"
      (0.0008862271574665521, S.erfInv 0.001)
  in
    ()
  end
end
