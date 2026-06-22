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
  in
    ()
  end
end
