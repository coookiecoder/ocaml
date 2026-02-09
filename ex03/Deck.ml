module Card = struct
    module Color = struct
        type t = Spade | Heart | Diamond | Club

        let all = [Spade; Heart; Diamond; Club]

        let toInt = function
            | Spade -> 1
            | Heart -> 2
            | Diamond -> 3
            | Club -> 4

        let toString = function
            | Spade -> "S"
            | Heart -> "H"
            | Diamond -> "D"
            | Club -> "C"

        let toStringVerbose = function
            | Spade -> "Spade"
            | Heart -> "Heart"
            | Diamond -> "Diamond"
            | Club -> "Club"
    end

    module Value = struct
        type t = T2 | T3 | T4 | T5 | T6 | T7 | T8 | T9 | T10 | Jack | Queen | King | As

        let all = [T2; T3; T4; T5; T6; T7; T8; T9; T10; Jack; Queen; King; As;]

        let toInt (card:t) =
            match card with
            | T2 -> 1
            | T3 -> 2
            | T4 -> 3
            | T5 -> 4
            | T6 -> 5
            | T7 -> 6
            | T8 -> 7
            | T9 -> 8
            | T10 -> 9
            | Jack -> 10
            | Queen -> 11
            | King -> 12
            | As -> 13

        let toString (card:t) =
            match card with
            | T2 -> "2"
            | T3 -> "3"
            | T4 -> "4"
            | T5 -> "5"
            | T6 -> "6"
            | T7 -> "7"
            | T8 -> "8"
            | T9 -> "9"
            | T10 -> "10"
            | Jack -> "J"
            | Queen -> "Q"
            | King -> "K"
            | As -> "A"

        let toStringVerbose (card:t) =
            match card with
            | T2 -> "2"
            | T3 -> "3"
            | T4 -> "4"
            | T5 -> "5"
            | T6 -> "6"
            | T7 -> "7"
            | T8 -> "8"
            | T9 -> "9"
            | T10 -> "10"
            | Jack -> "Jack"
            | Queen -> "Queen"
            | King -> "King"
            | As -> "As"

        let next (card:t) =
            match card with
            | T2 -> T3
            | T3 -> T4
            | T4 -> T5
            | T5 -> T6
            | T6 -> T7
            | T7 -> T8
            | T8 -> T9
            | T9 -> T10
            | T10 -> Jack
            | Jack -> Queen
            | Queen -> King
            | King -> As
            | As -> invalid_arg "invalid card"

        let previous (card:t) =
            match card with
            | T2 -> invalid_arg "invalid card"
            | T3 -> T2
            | T4 -> T3
            | T5 -> T4
            | T6 -> T5
            | T7 -> T6
            | T8 -> T7
            | T9 -> T8
            | T10 -> T9
            | Jack -> T10
            | Queen -> Jack
            | King -> Queen
            | As -> King
    end

    type t = {
        value: Value.t;
        color: Color.t;
    }

    let newCard (value:Value.t) (color:Color.t) : t =
        {value = value; color = color}

    let allSpades   = List.map (fun v -> newCard v Color.Spade) Value.all
    let allHearts   = List.map (fun v -> newCard v Color.Heart) Value.all
    let allDiamonds = List.map (fun v -> newCard v Color.Diamond) Value.all
    let allClubs    = List.map (fun v -> newCard v Color.Club) Value.all

    let all = allSpades @ allHearts @ allDiamonds @ allClubs

    let getValue (card:t) : Value.t =
        card.value

    let getColor (card:t) : Color.t =
        card.color

    let toString (card:t) : string =
        (Value.toString (card.value)) ^ (Color.toString (card.color))

    let toStringVerbose (card:t) : string =
        "Card(" ^ (Value.toStringVerbose (card.value)) ^ ", " ^ (Color.toStringVerbose (card.color)) ^ ")"

    let compare (card_one:t) (card_two:t) : int =
        if card_one = card_two then 0 else if card_one < card_two then -1 else 1

    let max (card_one:t) (card_two:t) : t =
        if card_one < card_two then card_two else card_one

    let min (card_one:t) (card_two:t) : t =
        if card_one > card_two then card_two else card_one

    let best (cards : t list) : t =
        match cards with
        | [] -> invalid_arg "best: empty list"
        | head :: tail -> List.fold_left (fun current_best next_card -> if compare next_card current_best > 0 then next_card else current_best) head tail

    let isOf (card : t) (c : Color.t) : bool =
        card.color = c

    let isSpade (card : t) : bool =
        isOf card Color.Spade

    let isHeart (card : t) : bool =
        isOf card Color.Heart

    let isDiamond (card : t) : bool =
        isOf card Color.Diamond

    let isClub (card : t) : bool =
        isOf card Color.Club
end

type t = Card.t list

let shuffle list =
    Random.self_init ();
    let annotated = List.map (fun c -> (Random.bits (), c)) list in
    let sorted = List.sort compare annotated in
    List.map snd sorted

let newDeck () =
    let full_list = List.concat (List.map (fun c -> List.map (fun v -> Card.newCard v c) Card.Value.all) Card.Color.all) in
    shuffle full_list

  let toStringList (deck : t) =
    List.map Card.toString deck

  let toStringListVerbose (deck : t) =
    List.map Card.toStringVerbose deck

  let drawCard (deck : t) =
    match deck with
    | [] -> failwith "Cannot draw from an empty deck"
    | head :: tail -> (head, tail)