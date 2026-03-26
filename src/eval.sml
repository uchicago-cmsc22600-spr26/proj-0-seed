(* eval.sml
 *
 * COPYRIGHT (c) 2026 John Reppy (https://cs.uchicago.edu/~jhr)
 * All rights reserved.
 *)

structure Eval : sig

    (* `beta (x, e1, e2)` reduces the application `(@ (\x . e1) e2)` *)
    val beta : Lambda.var * Lambda.exp * Lambda.exp -> Lambda.exp

    (* `oneStep e` returns `NONE` if `e` is in WHNF; otherwise if E[(\ x . e) e'] is
     * the head redux and e'' is the result of `beta(x, e, e')`, then it returns
     * `SOME(E[e''])`.
     *)
    val oneStep : Lambda.exp -> Lambda.exp option

    (* repeatedly apply the oneStep evaluation until the term is in WHNF *)
    val reduceToWHNF : Lambda.exp -> Lambda.exp

  end = struct

    (* we `L` to the `Lambda` structure to allow us to refer to its components
     * more concisely.
     *)
    structure L = Lambda

    (* mapping from bound variables to expressions.
     *
     * See https://smlnj.org/doc/smlnj-lib/Util/sig-ORD_MAP.html
     * for the documentation of the `AtomMap` module.
     *)
    type env = L.exp AtomMap.map

    fun beta beta (x : L.var, body : L.exp, arg : L.exp) : L.exp =
          raise Fail "to be implemented"

    fun oneStep _ = raise Fail "to be implemented"

    fun reduceToWHNF e = (case oneStep e
           of SOME e' => reduceToWHNF e'
            | NONE => e
          (* end case *))

  end
