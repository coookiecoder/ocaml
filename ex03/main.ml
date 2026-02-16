let () =
    Random.self_init ();

    print_endline "=== Human Army Construction ===";
    let human_army = new Army.army in

    human_army#add (new People.people "Rose");
    human_army#add (new People.people "Martha");
    human_army#add (new People.people "Donna");

    Printf.printf "Humans in army: %d\n" (List.length human_army#get_members);

    print_endline "--- Human Army Destruction ---";
    human_army#delete;
    human_army#delete;
    human_army#delete;
    Printf.printf "Humans remaining: %d\n\n" (List.length human_army#get_members);

    print_endline "=== Doctor Army Construction ===";
    let doctor_army = new Army.army in
    let companion = new People.people "Jack" in

    doctor_army#add (new Doctor.doctor "Ten" 900 companion);
    doctor_army#add (new Doctor.doctor "Eleven" 1100 companion);

    Printf.printf "Doctors in army: %d\n" (List.length doctor_army#get_members);

    print_endline "--- Doctor Army Destruction ---";
    doctor_army#delete;
    doctor_army#delete;
    Printf.printf "Doctors remaining: %d\n\n" (List.length doctor_army#get_members);


    print_endline "=== Dalek Army Construction ===";
    let dalek_army = new Army.army in

    for i = 1 to 4 do
        dalek_army#add (new Dalek.dalek)
    done;

    List.iter (fun d -> print_endline d#to_string) dalek_army#get_members;

    print_endline "--- Dalek Army Destruction ---";
    while (List.length dalek_army#get_members) > 0 do
        print_string "Removing unit... ";
        dalek_army#delete;
        Printf.printf "Units left: %d\n" (List.length dalek_army#get_members)
    done;

    dalek_army#delete;
    print_endline "Successfully handled empty army deletion.";
    print_endline "=== Simulation Complete ===";