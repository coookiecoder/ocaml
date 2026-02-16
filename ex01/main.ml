let print_proj (p : App.project) = Printf.printf "Project: [%s] | Status: %s | Grade: %d\n"  p.name p.status p.grade

let () =
    let p1 = { App.name = "Alpha"; status = "succeed"; grade = 90 } in
    let p2 = { App.name = "Beta"; status = "failed"; grade = 60 } in

    let combined = App.combine p1 p2 in

    print_endline "--- Testing Monoid Operations ---";
    print_proj p1;
    print_proj p2;
    print_proj combined;
    print_proj (App.success p2);
    print_proj (App.fail p1);