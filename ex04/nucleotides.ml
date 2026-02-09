type phosphate = string
type deoxyribose = string
type nucleobase =
    | A
    | T
    | C
    | G
    | None
type nucleotide = {
    phosphate: phosphate;
    deoxyribose: deoxyribose;
    nucleobase: nucleobase;
}

let generate_nucleotide (nucleobase:char) : nucleotide =
    match nucleobase with
    | 'A' -> {phosphate = "phosphate"; deoxyribose = "deoxyribose"; nucleobase = A}
    | 'T' -> {phosphate = "phosphate"; deoxyribose = "deoxyribose"; nucleobase = T}
    | 'C' -> {phosphate = "phosphate"; deoxyribose = "deoxyribose"; nucleobase = C}
    | 'G' -> {phosphate = "phosphate"; deoxyribose = "deoxyribose"; nucleobase = G}
    | _ -> {phosphate = "phosphate"; deoxyribose = "deoxyribose"; nucleobase = None}

let print_nucleobase (nucleobase:nucleobase) =
    match nucleobase with
    | A -> print_char 'A'
    | T -> print_char 'T'
    | C -> print_char 'C'
    | G -> print_char 'G'
    | None -> print_string "None"

let print_nucleotide (nucleotide:nucleotide) =
    print_string (nucleotide.phosphate);
    print_char ' ';
    print_string (nucleotide.deoxyribose);
    print_char ' ';
    print_nucleobase (nucleotide.nucleobase);
    print_char '\n';
    ()

let test () =
    print_nucleotide (generate_nucleotide ('A'));
    print_nucleotide (generate_nucleotide ('T'));
    print_nucleotide (generate_nucleotide ('C'));
    print_nucleotide (generate_nucleotide ('G'));
    print_nucleotide (generate_nucleotide ('P'));
    ()

let () =
    test ();
    ()