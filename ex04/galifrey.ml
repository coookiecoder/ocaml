class galifrey =
    object (self)
        val mutable dalek_members : Dalek.dalek list = []
        val mutable doctor_members : Doctor.doctor list = []
        val mutable people_members : People.people list = []

        method add_dalek d = dalek_members <- d :: dalek_members
        method add_doctor d = doctor_members <- d :: doctor_members
        method add_people p = people_members <- p :: people_members

        method private has_survivors_dalek = List.length dalek_members > 0
        method private has_survivors_doctor = List.length doctor_members > 0
        method private has_survivors_people = List.length people_members > 0

        method private get_random_target (l : 'a list) =
            let idx = Random.int (List.length l) in
            List.nth l idx

        method do_time_war =
            print_endline "--- THE TIME WAR HAS BEGUN ---";

            while self#has_survivors_dalek && (self#has_survivors_doctor || self#has_survivors_people) do
                let dalek_attacker = List.nth dalek_members (Random.int (List.length dalek_members)) in
                dalek_attacker#talk;

                if self#has_survivors_people then (
                    let target = List.nth people_members (Random.int (List.length people_members)) in
                    print_endline ("Dalek exterminates " ^ target#to_string);
                    dalek_attacker#exterminate target;
                    people_members <- List.filter (fun p -> p#is_alive) people_members
                ) else if self#has_survivors_doctor then (
                    let target = List.nth doctor_members (Random.int (List.length doctor_members)) in
                    target#regenerate;
                    target#use_sonic_screwdriver;
                    print_endline ("Doctor dissemble a dalek");
                    dalek_members <- List.tl dalek_members
                );

                if self#has_survivors_doctor && self#has_survivors_dalek then (
                    let doc = List.nth doctor_members (Random.int (List.length doctor_members)) in
                    doc#use_sonic_screwdriver;
                    print_endline ("Doctor dissemble a dalek");
                    dalek_members <- List.tl dalek_members
                )
            done;

            if not self#has_survivors_dalek then print_endline "The Daleks have been defeated. Gallifrey Falls No More." else print_endline "The Daleks have conquered time and space."
    end