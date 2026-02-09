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
type aminoacid =
  | Stop
  | Ala
  | Arg
  | Asn
  | Asp
  | Cys
  | Gln
  | Glu
  | Gly
  | His
  | Ile
  | Leu
  | Lys
  | Met
  | Phe
  | Pro
  | Ser
  | Thr
  | Trp
  | Tyr
  | Val
type protein = aminoacid list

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

let string_of_aminoacid (aminoacid : aminoacid) =
    match aminoacid with
        | Stop -> "Stop"
        | Ala -> "Ala"
        | Arg -> "Arg"
        | Asn -> "Asn"
        | Asp -> "Asp"
        | Cys -> "Cys"
        | Gln -> "Gln"
        | Glu -> "Glu"
        | Gly -> "Gly"
        | His -> "His"
        | Ile -> "Ile"
        | Leu -> "Leu"
        | Lys -> "Lys"
        | Met -> "Met"
        | Phe -> "Phe"
        | Pro -> "Pro"
        | Ser -> "Ser"
        | Thr -> "Thr"
        | Trp -> "Trp"
        | Tyr -> "Tyr"
        | Val -> "Val"

let rec string_of_protein (protein : protein) : string =
    match protein with
    | [] -> ""
    | [last] -> string_of_aminoacid last
    | head :: tail -> (string_of_aminoacid head) ^ "-" ^ (string_of_protein tail)

let string_of_triplets (triplets : (nucleobase * nucleobase * nucleobase) list) =
    let string_of_tuple (nucleobase_one, nucleobase_two, nucleobase_three) =
        "(" ^ (string_of_nucleobase nucleobase_one) ^ "," ^ (string_of_nucleobase nucleobase_two) ^ "," ^ (string_of_nucleobase nucleobase_three) ^ ")"
    in

    let rec aux (triplets : (nucleobase * nucleobase * nucleobase) list) =
        match triplets with
        | [] -> ""
        | head :: tail -> (string_of_tuple head) ^ " " ^ (aux tail)
    in

    match triplets with
    | [] -> ""
    | _ -> aux (triplets)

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

let decode_arn (rna : rna) =
    let triplets = generate_bases_triplets rna in

    let comp (triplet : (nucleobase * nucleobase * nucleobase)) =
    match triplet with
        | (U, A, A) | (U, A, G) | (U, G, A) -> Stop
        | (G, C, A) | (G, C, C) | (G, C, G) | (G, C, U) -> Ala
        | (A, G, A) | (A, G, G) | (C, G, A) | (C, G, C) | (C, G, G) | (C, G, U) -> Arg
        | (A, A, C) | (A, A, U) -> Asn
        | (G, A, C) | (G, A, U) -> Asp
        | (U, G, C) | (U, G, U) -> Cys
        | (C, A, A) | (C, A, G) -> Gln
        | (G, A, A) | (G, A, G) -> Glu
        | (G, G, A) | (G, G, C) | (G, G, G) | (G, G, U) -> Gly
        | (C, A, C) | (C, A, U) -> His
        | (A, U, A) | (A, U, C) | (A, U, U) -> Ile
        | (C, U, A) | (C, U, C) | (C, U, G) | (C, U, U) | (U, U, A) | (U, U, G) -> Leu
        | (A, A, A) | (A, A, G) -> Lys
        | (A, U, G) -> Met
        | (U, U, C) | (U, U, U) -> Phe
        | (C, C, C) | (C, C, A) | (C, C, G) | (C, C, U) -> Pro
        | (U, C, A) | (U, C, C) | (U, C, G) | (U, C, U) | (A, G, U) | (A, G, C) -> Ser
        | (A, C, A) | (A, C, C) | (A, C, G) | (A, C, U) -> Thr
        | (U, G, G) -> Trp
        | (U, A, C) | (U, A, U) -> Tyr
        | (G, U, A) | (G, U, C) | (G, U, G) | (G, U, U) -> Val
        | _ -> Stop
    in

    let rec translate (triplets : (nucleobase * nucleobase * nucleobase) list) =
        match triplets with
        | [] -> []
        | triplet :: tail -> let aa = comp (triplet) in if aa = Stop then [Stop] else aa :: translate tail
    in
    translate triplets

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

let helix_from_string (string : string) : helix =
    let len = String.length string in
    let rec build (index : int) =
        if index >= len then []
        else
            let nucleobase = match string.[index] with
                | 'A' -> A
                | 'T' -> T
                | 'C' -> C
                | 'G' -> G
                | 'U' -> U
                | _   -> None
            in
            let nucleotide = {
                phosphate = "phosphate";
                deoxyribose = "deoxyribose";
                nucleobase = nucleobase
            } in
            nucleotide :: build (index + 1)
    in
    match string with
    | "" -> generate_helix 111
    | _  -> build 0

let life (string:string) =
    let batch = helix_from_string (string) in
    print_endline (helix_to_string (batch));

    let batch_complementary = complementary_helix(batch) in
    print_endline (helix_to_string (batch_complementary));

    let batch_rna = generate_rna (batch_complementary) in
    print_rna_full (batch_rna);

    let batch_triplets = generate_bases_triplets (batch_rna) in
    print_endline (string_of_triplets (batch_triplets));
    print_endline (string_of_protein (decode_arn (batch_rna)));
    ()

let test () =
    Random.self_init ();
    life ("");
    life ("AAAAAAAAAAAACCCCCCCCCGGGGGGGGGGTTTTTTTTTTTTAA");
    ()

let () =
    test ();
    ()