module type PAIR = sig val pair : (int * int) end
module type VAL = sig val x : int end

module type MAKEPROJECTION = functor (Item : PAIR) -> VAL

module MakeFst : MAKEPROJECTION = functor (Item : PAIR) -> struct
  let x = fst Item.pair
end

module MakeSnd : MAKEPROJECTION = functor (Item : PAIR) -> struct
  let x = snd Item.pair
end

module Pair : PAIR = struct
    let pair = ( 100 , 200 )
end

module Fst : VAL = MakeFst (Pair)
module Snd : VAL = MakeSnd (Pair)

let () = Printf.printf "Fst.x = %d, Snd.x = %d\n" Fst.x Snd.x