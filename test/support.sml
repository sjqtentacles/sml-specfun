(* support.sml -- shared helpers for the sml-specfun tests.

   Every value the library produces is floating point, so the suite compares
   against reference values through an explicit tolerance (`near` / `nearTol`)
   rather than string or structural equality: `Real.toString` differs between
   MLton and Poly/ML, and a converged approximation only matches a closed-form
   reference up to its rounding error.  We therefore NEVER string-compare
   reals; we assert |actual - expected| is within a documented epsilon. *)

structure Support =
struct
  (* Default absolute/relative tolerance for the reference-value checks.
     Tighter than the library's internal `Specfun.eps`, but loose enough to
     absorb last-ULP libm differences between the two compilers. *)
  val tol = 1E~9

  (* Combined absolute+relative closeness so the same predicate works for
     tiny tail values (erfc 5 ~ 1.5e-12) and large ones (lgamma 100 ~ 359). *)
  fun nearTol t (expected, actual) =
    let val d = Real.abs (expected - actual)
        val s = Real.max (Real.abs expected, Real.abs actual)
    in d <= t orelse d <= t * s end

  fun near (expected, actual) = nearTol tol (expected, actual)

  fun checkNear name (expected, actual) =
    Harness.check name (near (expected, actual))

  fun checkNearTol t name (expected, actual) =
    Harness.check name (nearTol t (expected, actual))

  (* Relative closeness only, for values far from 1 in magnitude, which the
     absolute part of `near` would accept whatever they were. *)
  fun checkRel t name (expected, actual) =
    Harness.check name
      (Real.isFinite actual
       andalso Real.abs (expected - actual) <= t * Real.abs expected)

  fun checkDomain name thunk =
    Harness.check name ((ignore (thunk ()); false) handle Domain => true | _ => false)

  (* Reference constants used across the suites. *)
  val pi        = 3.14159265358979323846
  val sqrtPi    = 1.77245385090551602730   (* = gamma(1/2)            *)
  val eulerGamma = 0.57721566490153286061   (* -digamma(1)            *)
end
