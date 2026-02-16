class doctor (doctor_name:string) (doctor_age:int) (doctor_sidekick:People.people) =
	object (self)
		val name:string = doctor_name
		val mutable age:int = doctor_age
		val sidekick:People.people = doctor_sidekick
		val mutable hp:int = 100

		initializer print_endline ("OBJECT DOCTOR CREATED => " ^ self#to_string)

		method to_string = "NAME : " ^ name ^ " | AGE : " ^ (string_of_int age) ^ " | SIDEKICK : (" ^ sidekick#to_string ^ ") | HP : " ^ (string_of_int hp)
		method talk = print_endline "Hi! I’m the Doctor!"
		method travel_in_time (start : int) (arrival : int) = print_endline "
                   _______
                  |  ___  |
                  | |   | |
                  | |___| |
                  |_______|
                  |       |
                  |_______|";

              let diff = arrival - start in
              age <- age + abs(diff);
              print_endline ("Traveling from " ^ string_of_int start ^ " to " ^ string_of_int arrival)
        method use_sonic_screwdriver = print_endline "Whiiiiwhiiiwhiii Whiiiiwhiiiwhiii Whiiiiwhiiiwhiii"
        method regenerate = hp <- 100

	end