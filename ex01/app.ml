type project = {name: string; status: string; grade: int;}
let zero = {name = ""; status = ""; grade = 0;}
let combine p1 p2 =
    let new_name = p1.name ^ p2.name in
    let avg_grade = (p1.grade + p2.grade) / 2 in
    let new_status = if avg_grade > 80 then "succeed" else "failed" in
    { name = new_name; status = new_status; grade = avg_grade }
let fail p = { p with grade = 0; status = "failed" }
let success p = { p with grade = 80; status = "succeed" }