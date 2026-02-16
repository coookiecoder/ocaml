type 'a t = Success of 'a | Failure of exn

let return (x : 'a) : 'a t = Success x

let bind (m : 'a t) (f : 'a -> 'b t) : 'b t =
    match m with Failure e -> Failure e | Success v -> try f v with e -> Failure e

let recover (m : 'a t) (f : exn -> 'a t) : 'a t =
    match m with Success _ -> m | Failure e -> f e

let filter (m : 'a t) (p : 'a -> bool) : 'a t =
    match m with Success v -> if p v then m else Failure (Failure "Predicate failed") | Failure _ -> m

let flatten (mm : 'a t t) : 'a t =
    match mm with | Success (Success v) -> Success v | Success (Failure e) -> Failure e | Failure e -> Failure e