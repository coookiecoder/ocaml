let () =
    Random.self_init ();
    let war_zone = new  Galifrey.galifrey in

    for i = 1 to 5 do war_zone#add_dalek (new Dalek.dalek) done;

    let civilian = new People.people "Innocent Bystander" in
    war_zone#add_people civilian;

    let doctor_ten = new Doctor.doctor "10th Doctor" 900 civilian in
    war_zone#add_doctor doctor_ten;

    war_zone#do_time_war