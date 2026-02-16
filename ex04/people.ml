class people (people_name:string) =
	object (self)
		val name:string = people_name
		val mutable hp:int = 100

		initializer print_endline ("OBJECT PEOPLE CREATED => " ^ self#to_string)
		
		method to_string = "NAME : " ^ name ^ " | HP : " ^ (string_of_int hp)
		method talk = print_endline ("I’m " ^ name ^ "! Do you know the Doctor?")
		method die = hp <- 0; print_endline "Aaaarghh!"
		method is_alive = hp > 0
	end