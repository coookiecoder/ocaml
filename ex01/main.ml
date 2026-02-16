let () =
    let random = new People.people "UwU" in

    print_endline random#to_string;
    random#talk;
    random#die;

    let random_doctor = new Doctor.doctor "OwO" 50 random in

    print_endline random_doctor#to_string;
    random_doctor#talk;
    random_doctor#travel_in_time 100 150;
    random_doctor#travel_in_time 150 100;
    random_doctor#use_sonic_screwdriver;
    random_doctor#regenerate;