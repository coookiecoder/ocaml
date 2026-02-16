exception Negative_value

let () =
    let result1 = Try.bind (Try.return 10) (fun x -> Try.return (x * 2)) in
    assert (result1 = Try.Success 20);

    let result2 = Try.bind (Try.return 5) (fun _ -> raise Negative_value) in
    let () = match result2 with Try.Failure Negative_value -> print_endline "Caught exception in bind!" | _ -> failwith "Test 2 failed" in

    let result3 = Try.filter (Try.return 100) (fun x -> x > 50) in
    let result4 = Try.filter (Try.return 10) (fun x -> x > 50) in
    assert (result3 = Try.Success 100);

    let () = match result4 with Try.Failure _ -> print_endline "Filter correctly failed" | _ -> failwith "Test 3 failed" in

    let result5 = Try.recover (Try.Failure Negative_value) (fun _ -> Try.Success 0) in
    assert (result5 = Try.Success 0);

    let nested_fail = Try.Success (Try.Failure Negative_value) in
    assert (Try.flatten nested_fail = Try.Failure Negative_value);

    let nested_succ = Try.Success (Try.Success 42) in
    assert (Try.flatten nested_succ = Try.Success 42);
