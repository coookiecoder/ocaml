class dalek =
    let generate_name () =
        let chars = "abcdefghijklmnopqrstuvwxyzABCDEFGHIJKLMNOPQRSTUVWXYZ" in
        let random_suffix = String.init 3 (fun _ -> chars.[Random.int (String.length chars)]) in
        "Dalek" ^ random_suffix
    in

    object (self)
        val name : string = generate_name ()
        val hp : int = 100
        val mutable shield : bool = true

        method to_string = ("NAME : " ^ name ^ " | HP : " ^ (string_of_int hp) ^ " | SHIELD : " ^ string_of_bool shield)

        method talk =
            let phrases = [|"Explain! Explain!"; "Exterminate! Exterminate!"; "I obey!"; "You are the Doctor! You are the enemy of the Daleks!"|] in
            print_endline phrases.(Random.int 4)

        method exterminate (target : People.people) = target#die; shield <- not shield

        method die = print_endline "Emergency Temporal Shift!"
    end