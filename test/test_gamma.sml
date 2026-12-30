(* test_gamma.sml -- gamma, lgamma, beta/lbeta, digamma reference values. *)

structure GammaTests =
struct
  open Support
  structure S = Specfun

  fun run () =
  let
    val () = Harness.section "gamma: integer & half-integer reference values"
    val () = checkNear "gamma(1) = 1"        (1.0,  S.gamma 1.0)
    val () = checkNear "gamma(2) = 1"        (1.0,  S.gamma 2.0)
    val () = checkNear "gamma(5) = 24"       (24.0, S.gamma 5.0)
    val () = checkNear "gamma(6) = 120"      (120.0, S.gamma 6.0)
    val () = checkNear "gamma(1/2) = sqrt pi" (sqrtPi, S.gamma 0.5)
    val () = checkNear "gamma(3/2) = sqrt(pi)/2" (sqrtPi / 2.0, S.gamma 1.5)
    val () = checkNear "gamma(7/2) = 15 sqrt(pi)/8" (15.0 * sqrtPi / 8.0, S.gamma 3.5)
    val () = checkNear "gamma(0.1)"          (9.51350769866873183, S.gamma 0.1)

    val () = Harness.section "gamma: reflection for x < 1/2"
    val () = checkNear "gamma(-1/2) = -2 sqrt pi" (~2.0 * sqrtPi, S.gamma (~0.5))
    val () = checkNear "gamma(-3/2) = 4 sqrt(pi)/3" (4.0 * sqrtPi / 3.0, S.gamma (~1.5))

    val () = Harness.section "gamma: recurrence identity G(x+1) = x G(x)"
    val () = checkNear "G(4.3) = 3.3 G(3.3)" (3.3 * S.gamma 3.3, S.gamma 4.3)
    val () = checkNear "G(0.7) = G(1.7)/0.7" (S.gamma 1.7 / 0.7, S.gamma 0.7)

    val () = Harness.section "lgamma: stable log-gamma for large arguments"
    val () = checkNear "lgamma(1) = 0"  (0.0, S.lgamma 1.0)
    val () = checkNear "lgamma(2) = 0"  (0.0, S.lgamma 2.0)
    val () = checkNear "lgamma(1/2) = ln sqrt pi" (Math.ln sqrtPi, S.lgamma 0.5)
    val () = checkNear "lgamma(10) = ln 9!" (12.8018274800814696, S.lgamma 10.0)
    val () = checkNear "lgamma(100) = ln 99!" (359.134205369575399, S.lgamma 100.0)
    val () = checkNear "exp(lgamma 6) = 120" (120.0, Math.exp (S.lgamma 6.0))

    val () = Harness.section "beta / lbeta"
    val () = checkNear "B(1,1) = 1"          (1.0, S.beta (1.0, 1.0))
    val () = checkNear "B(2,3) = 1/12"       (1.0 / 12.0, S.beta (2.0, 3.0))
    val () = checkNear "B(1/2,1/2) = pi"     (pi, S.beta (0.5, 0.5))
    val () = checkNear "B(5,3) symmetric"    (S.beta (3.0, 5.0), S.beta (5.0, 3.0))
    val () = checkNear "lbeta(2,3) = ln(1/12)" (Math.ln (1.0 / 12.0), S.lbeta (2.0, 3.0))

    val () = Harness.section "digamma / psi"
    val () = checkNear "digamma(1) = -euler"  (~eulerGamma, S.digamma 1.0)
    val () = checkNear "digamma(2) = 1 - euler" (1.0 - eulerGamma, S.digamma 2.0)
    val () = checkNear "digamma(1/2) = -euler - 2 ln2" (~eulerGamma - 2.0 * Math.ln 2.0, S.digamma 0.5)
    val () = checkNear "digamma(10)"          (2.25175258906672110, S.digamma 10.0)
    val () = checkNear "psi alias = digamma"  (S.digamma 3.7, S.psi 3.7)
    (* recurrence psi(x+1) = psi(x) + 1/x *)
    val () = checkNear "psi(4) = psi(3) + 1/3" (S.digamma 3.0 + 1.0 / 3.0, S.digamma 4.0)

    (* reference values below: mpmath at 40 digits *)
    val () = Harness.section "gamma: up to the overflow threshold"
    val () = checkRel 1E~11 "gamma(142) = 141!" (1.8981437590761709654E243, S.gamma 142.0)
    val () = checkRel 1E~11 "gamma(150) = 149!" (3.808922637630569727E260, S.gamma 150.0)
    val () = checkRel 1E~11 "gamma(171) = 170!" (7.2574156153079989674E306, S.gamma 171.0)
    val () = checkRel 1E~11 "gamma(171.6)" (1.585896909667256509E308, S.gamma 171.6)
    val () = Harness.check "gamma(172) = inf" (Real.== (S.gamma 172.0, Real.posInf))
    val () = Harness.check "gamma(740) = inf" (Real.== (S.gamma 740.0, Real.posInf))
    val () = Harness.check "gamma(inf) = inf" (Real.== (S.gamma Real.posInf, Real.posInf))
    val () = checkRel 1E~11 "gamma(-142.5)" (~9.7553765053184950111E~247, S.gamma (~142.5))

    val () = Harness.section "poles at the non-positive integers"
    val () = checkDomain "gamma(0)"    (fn () => S.gamma 0.0)
    val () = checkDomain "gamma(-1)"   (fn () => S.gamma (~1.0))
    val () = checkDomain "gamma(-100)" (fn () => S.gamma (~100.0))
    val () = checkDomain "digamma(-1)" (fn () => S.digamma (~1.0))
    val () = Harness.check "lgamma(0) = inf"  (Real.== (S.lgamma 0.0, Real.posInf))
    val () = Harness.check "lgamma(-1) = inf" (Real.== (S.lgamma (~1.0), Real.posInf))
    val () = Harness.check "lgamma(-100) = inf" (Real.== (S.lgamma (~100.0), Real.posInf))

    val () = Harness.section "reflection near and far from the poles"
    val () = checkRel 1E~12 "gamma(-0.9999999999)" (~9999999173.019142804, S.gamma (~0.9999999999))
    val () = checkRel 1E~12 "digamma(-0.9999999999)"
      (~9999999172.1735741334, S.digamma (~0.9999999999))
    val () = checkRel 1E~12 "lgamma(-1.0000000001)"
      (23.025850847157810827, S.lgamma (~1.0000000001))
    val () = checkRel 1E~12 "digamma(-999999999999999.5)"
      (34.53877639491068526, S.digamma (~999999999999999.5))
    val () = checkRel 1E~12 "gamma(-2.5) sign" (~8.0 * sqrtPi / 15.0, S.gamma (~2.5))
    val () = checkRel 1E~12 "gamma(-3.5) sign" (16.0 * sqrtPi / 105.0, S.gamma (~3.5))

    val () = Harness.section "lbeta: large arguments (values from mpmath, 60 digits)"
    val () = checkRel 1E~13 "lbeta(1000000000000000.0,1.0)"
      (~34.538776394910684, S.lbeta (1000000000000000.0,1.0))
    val () = checkRel 1E~13 "lbeta(10000000000.0,0.5)"
      (~10.940560522033028, S.lbeta (10000000000.0,0.5))
    val () = checkRel 1E~13 "lbeta(1000000000000000.0,1e-05)"
      (11.512574305131876, S.lbeta (1000000000000000.0,1E~05))
    val () = checkRel 1E~13 "lbeta(12.0,13.0)"
      (~17.295207056576547, S.lbeta (12.0,13.0))
    val () = checkRel 1E~13 "lbeta(10.0,9.5)"
      (~13.369925608082358, S.lbeta (10.0,9.5))
    val () = checkRel 1E~13 "lbeta(9.9,100000.0)"
      (~101.40122273518213, S.lbeta (9.9,100000.0))
    val () = checkRel 1E~13 "lbeta(1000000.0,1000000.0)"
      (~1386300.003362921, S.lbeta (1000000.0,1000000.0))
    val () = checkRel 1E~13 "lbeta(0.5,0.5)"
      (1.1447298858494002, S.lbeta (0.5,0.5))
    val () = checkRel 1E~13 "lbeta(100000000.0,20.0)"
      (~329.0737325918477, S.lbeta (100000000.0,20.0))
    val () = checkRel 1E~13 "lbeta(-0.5,1000000000000.0)"
      (15.081022681448545, S.lbeta (~0.5,1000000000000.0))
    val () = checkRel 1E~13 "lbeta(-0.5,2.0)"
      (1.3862943611198906, S.lbeta (~0.5,2.0))
    val () = checkRel 1E~13 "lbeta(3.0,4.0)"
      (~4.0943445622221, S.lbeta (3.0,4.0))

    val () = Harness.section "beta: sign for negative arguments"
    val () = checkRel 1E~13 "beta(-0.5,2.0)"
      (~4.0, S.beta (~0.5,2.0))
    val () = checkRel 1E~13 "beta(-1.5,2.0)"
      (1.3333333333333333, S.beta (~1.5,2.0))
    val () = checkRel 1E~13 "beta(-0.5,-0.7)"
      (3.1230466888883455, S.beta (~0.5,~0.7))
    val () = checkRel 1E~13 "beta(-1.5,-0.7)"
      (4.5804684770362405, S.beta (~1.5,~0.7))
    val () = checkRel 1E~13 "beta(2.0,3.0)"
      (0.08333333333333333, S.beta (2.0,3.0))
    val () = checkRel 1E~13 "beta(1000.0,0.5)"
      (0.056056918840616005, S.beta (1000.0,0.5))
    val () = checkRel 1E~13 "beta(-2.5,0.2)"
      (2.9989236545627596, S.beta (~2.5,0.2))

    val () = Harness.section "digamma to full precision"
    val () = checkRel 3E~14 "digamma(1.0)"
      (~0.5772156649015329, S.digamma 1.0)
    val () = checkRel 3E~14 "digamma(2.0)"
      (0.42278433509846713, S.digamma 2.0)
    val () = checkRel 3E~14 "digamma(0.5)"
      (~1.9635100260214235, S.digamma 0.5)
    val () = checkRel 3E~14 "digamma(3.7)"
      (1.1671535393615113, S.digamma 3.7)
    val () = checkRel 3E~14 "digamma(10.0)"
      (2.251752589066721, S.digamma 10.0)
    val () = checkRel 3E~14 "digamma(11.0)"
      (2.351752589066721, S.digamma 11.0)
    val () = checkRel 3E~14 "digamma(0.51)"
      (~1.9149875241635756, S.digamma 0.51)
    val () = checkRel 3E~14 "digamma(-0.5)"
      (0.03648997397857652, S.digamma ~0.5)
    val () = checkRel 3E~14 "digamma(-3.3)"
      (3.620353460592126, S.digamma ~3.3)
    val () = checkRel 3E~14 "digamma(1e-05)"
      (~100000.57719921567, S.digamma 1E~05)
    val () = checkRel 3E~14 "digamma(100.0)"
      (4.600161852738087, S.digamma 100.0)
    val () = checkRel 3E~14 "digamma(6.0)"
      (1.7061176684318005, S.digamma 6.0)

    val () = Harness.section "gamma family at infinity"
    val inf = Real.posInf
    val nan = inf - inf
    fun is name (expected, actual) = Harness.check name (Real.== (expected, actual))
    val () = is "lgamma inf = inf" (inf, S.lgamma inf)
    val () = is "digamma inf = inf" (inf, S.digamma inf)
    val () = is "beta(inf,2) = 0" (0.0, S.beta (inf, 2.0))
    val () = is "beta(-1,1/2) stays infinite" (inf, S.beta (~1.0, 0.5))
    val () = Harness.check "lgamma nan is nan" (Real.isNan (S.lgamma nan))
  in
    ()
  end
end
