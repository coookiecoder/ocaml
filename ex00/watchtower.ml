type hour = int

let zero = 12
let normalize h =
    let m = h mod 12 in
    if m <= 0 then m + 12 else m
let add h1 h2 = normalize (h1 + h2)
let sub h1 h2 = normalize (h1 - h2)