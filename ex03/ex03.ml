module type FRACTIONNAL_BITS = sig
    val bits : int
end

module type FIXED = sig
    type t
    val of_float : float -> t
    val of_int : int -> t
    val to_float : t -> float
    val to_int : t -> int
    val to_string : t -> string
    val zero : t
    val one : t
    val succ : t -> t
    val pred : t -> t
    val min : t -> t -> t
    val max : t -> t -> t
    val gth : t -> t -> bool
    val lth : t -> t -> bool
    val gte : t -> t -> bool
    val lte : t -> t -> bool
    val eqp : t -> t -> bool
    val eqs : t -> t -> bool
    val add : t -> t -> t
    val sub : t -> t -> t
    val mul : t -> t -> t
    val div : t -> t -> t
    val foreach : t -> t -> (t -> unit) -> unit
end

module type MAKE = functor (Bits : FRACTIONNAL_BITS) -> FIXED

module Make : MAKE = functor (Bits : FRACTIONNAL_BITS) -> struct
    type t = int
    let bits = Bits.bits

    let of_float f = int_of_float (floor (f *. (2. ** float_of_int bits) +. 0.5))
    let of_int x = x lsl bits

    let to_float x = float_of_int x /. (2. ** float_of_int bits)
    let to_int x = x asr bits
    let to_string x = string_of_float (to_float x)

    let zero = 0
    let one = 1 lsl bits

    let succ x = x + 1
    let pred x = x - 1

    let min x y = if x < y then x else y
    let max x y = if x > y then x else y

    let gth x y = x > y
    let lth x y = x < y
    let gte x y = x >= y
    let lte x y = x <= y
    let eqp x y = x == y
    let eqs x y = x = y

    let add x y = x + y
    let sub x y = x - y

    let mul x y = (x * y) asr bits
    let div x y = (x lsl bits) / y

    let rec foreach start_t end_t f =
        if start_t > end_t then () else
        begin
            f start_t;
            foreach (start_t + 1) end_t f
        end
end

module Fixed4 : FIXED = Make (struct let bits = 4 end)
module Fixed8 : FIXED = Make (struct let bits = 8 end)

let () =
    let x8 = Fixed8.of_float 21.10 in
    let y8 = Fixed8.of_float 21.32 in

    let r8 = Fixed8.add x8 y8 in

    print_endline (Fixed8.to_string r8);
    Fixed4.foreach (Fixed4.zero) (Fixed4.one) (fun f -> print_endline (Fixed4.to_string f))