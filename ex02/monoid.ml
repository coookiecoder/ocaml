module type MONOID = sig
    type element
    val zero1 : element
    val zero2 : element
    val mul : element -> element -> element
    val add : element -> element -> element
    val div : element -> element -> element
    val sub : element -> element -> element
end

module FLOAT = struct
    type element = float
    let zero1 = 0.0
    let zero2 = 1.0
    let add (x:element) (y:element) = x +. y
    let sub (x:element) (y:element) = x -. y
    let mul (x:element) (y:element) = x *. y
    let div (x:element) (y:element) = x /. y
end

module INT = struct
    type element = int
    let zero1 = 0
    let zero2 = 1
    let add (x:element) (y:element) = x + y
    let sub (x:element) (y:element) = x - y
    let mul (x:element) (y:element) = x * y
    let div (x:element) (y:element) = x / y
end

module type Calc = functor (M : MONOID) -> sig
    val add : M.element -> M.element -> M.element
    val sub : M.element -> M.element -> M.element
    val mul : M.element -> M.element -> M.element
    val div : M.element -> M.element -> M.element
    val power : M.element -> int -> M.element
    val fact : M.element -> M.element
end

module Calc = functor (M : MONOID) -> struct
    let add (x:M.element) (y:M.element) = M.add x y
    let sub (x:M.element) (y:M.element) = M.sub x y
    let mul (x:M.element) (y:M.element) = M.mul x y
    let div (x:M.element) (y:M.element) = M.div x y
    let rec power (x:M.element) n = if n <= M.zero1 then M.zero1 else if n = M.zero2 then x else M.mul x (power x (M.sub n M.zero2))
    let rec fact (x:M.element) = if x <= M.zero1 then M.zero2 else M.mul x (fact (M.sub x M.zero2))
end

module Calc_int = Calc(INT)
module Calc_float = Calc(FLOAT)