type phosphate = string
type deoxyribose = string
type nucleobase =
    | A
    | T
    | C
    | G
    | U
    | None
type nucleotide = {
    phosphate: phosphate;
    deoxyribose: deoxyribose;
    nucleobase: nucleobase;
}
type helix = nucleotide list
type rna = nucleobase list

let generate_nucleotide (nucleobase:char) : nucleotide =
    match nucleobase with
    | 'A' -> {phosphate = "phosphate"; deoxyribose = "deoxyribose"; nucleobase = A}
    | 'T' -> {phosphate = "phosphate"; deoxyribose = "deoxyribose"; nucleobase = T}
    | 'C' -> {phosphate = "phosphate"; deoxyribose = "deoxyribose"; nucleobase = C}
    | 'G' -> {phosphate = "phosphate"; deoxyribose = "deoxyribose"; nucleobase = G}
    | _ -> {phosphate = "phosphate"; deoxyribose = "deoxyribose"; nucleobase = None}

let generate_helix (n:int) : helix =
    let rec build (acc:helix) (count:int) =
        if count <= 0 then acc
        else
            let nb = match Random.int 4 with
                | 0 -> 'A'
                | 1 -> 'T'
                | 2 -> 'C'
                | _ -> 'G'
            in
        build (generate_nucleotide nb :: acc) (count - 1)
    in
    build [] n

let helix_to_string (helix:helix) =
    let convert (nucleotide:nucleotide) =
        match nucleotide.nucleobase with
        | A -> "A"
        | T -> "T"
        | C -> "C"
        | G -> "G"
        | U -> "U"
        | None -> "-"
    in

    let rec aux (helix:helix) =
        match helix with
        | [] -> ""
        | head :: tail -> (convert (head)) ^ (aux (tail))
    in
    aux (helix)

let string_of_nucleobase (nucleobase: nucleobase) =
    match nucleobase with
    | A -> "A"
    | T -> "T"
    | C -> "C"
    | G -> "G"
    | U -> "U"
    | None -> "-"

let complementary_helix (helix:helix) =
    let rec reverse (acc:helix) (rest:helix) =
        match rest with
        | [] -> acc
        | head :: tail -> reverse (head :: acc) tail
    in

    let comp_char (nucleotide:nucleotide) =
        match nucleotide.nucleobase with
        | A -> 'T'
        | T -> 'A'
        | C -> 'G'
        | G -> 'C'
        | U -> ' '
        | None -> ' '
    in

    let rec build (acc:helix) (rest:helix) =
        match rest with
        | [] -> reverse [] acc
        | head :: tail -> build (generate_nucleotide (comp_char (head)) :: acc) tail
    in
    build [] helix

let generate_rna (helix:helix) =
    let rec reverse (acc:rna) (rest:rna) =
        match rest with
        | [] -> acc
        | head :: tail -> reverse (head :: acc) tail
    in

    let comp_nucleobase (nucleotide:nucleotide) =
        match nucleotide.nucleobase with
        | A -> U
        | T -> A
        | C -> G
        | G -> C
        | U -> None
        | None -> None
    in

    let rec build (acc:rna) (rest:helix) =
        match rest with
        | [] -> reverse [] acc
        | head :: tail -> build (comp_nucleobase (head) :: acc) tail
    in
    build [] helix

let rec generate_bases_triplets (rna : rna) =
  match rna with
  | b1 :: b2 :: b3 :: tail -> (b1, b2, b3) :: generate_bases_triplets tail
  | _ -> []

let print_nucleobase (nucleobase:nucleobase) =
    match nucleobase with
    | A -> print_char 'A'
    | T -> print_char 'T'
    | C -> print_char 'C'
    | G -> print_char 'G'
    | U -> print_char 'U'
    | None -> print_string "None"

let print_nucleotide (nucleotide:nucleotide) =
    print_string (nucleotide.phosphate);
    print_char ' ';
    print_string (nucleotide.deoxyribose);
    print_char ' ';
    print_nucleobase (nucleotide.nucleobase);
    print_char '\n';
    ()

let print_helix_full (helix:helix) =
    let rec aux (helix:helix) =
        match helix with
        | [] -> print_endline "helix empty"
        | [last] -> print_nucleotide (last)
        | head :: tail -> print_nucleotide (head); aux (tail)
    in

    match helix with
    | [] -> print_endline "helix empty"
    | helix -> print_endline "----- helix start -----"; aux (helix); print_endline "-----  helix end  -----"

let print_rna_full (rna:rna) =
    let rec aux (rna:rna) =
        match rna with
        | [] -> print_endline "rna empty"
        | [last] -> print_nucleobase (last)
        | head :: tail -> print_nucleobase (head); aux (tail)
    in

    match rna with
    | [] -> print_endline "rna empty"
    | rna -> aux (rna); print_endline ""

let test () =
    Random.self_init ();

    let batch_one = generate_helix (0) in
    let batch_two = generate_helix (12) in

    print_helix_full (batch_one);
    print_helix_full (batch_two);

    print_endline (helix_to_string (batch_one));
    print_endline (helix_to_string (batch_two));

    let batch_one_complementary = complementary_helix(batch_one) in
    let batch_two_complementary = complementary_helix(batch_two) in

    print_endline (helix_to_string (batch_one_complementary));
    print_endline (helix_to_string (batch_two_complementary));

    let batch_one_rna = generate_rna (batch_one_complementary) in
    let batch_two_rna = generate_rna (batch_two_complementary) in

    print_rna_full (batch_one_rna);
    print_rna_full (batch_two_rna);
    ()

let () =
    test ();
    ()