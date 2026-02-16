
type 'a t = 'a list

let rec mem x l = match l with [] -> false | h :: t -> h = x || mem x t

let uniq l =
    let rec aux acc l = match l with [] -> List.rev acc | h :: t ->  if mem h acc then aux acc t else aux (h :: acc) t in
    aux [] l

let return (x : 'a) : 'a t = [x]

let union (s1 : 'a t) (s2 : 'a t) : 'a t = uniq (s1 @ s2)

let bind (m : 'a t) (f : 'a -> 'b t) : 'b t =
    let lists = List.map f m in
    uniq (List.flatten lists)

let inter (s1 : 'a t) (s2 : 'a t) : 'a t = List.filter (fun x -> mem x s2) s1

let diff (s1 : 'a t) (s2 : 'a t) : 'a t = List.filter (fun x -> not (mem x s2)) s1

let filter (s : 'a t) (p : 'a -> bool) : 'a t = List.filter p s

let foreach (s : 'a t) (f : 'a -> unit) : unit = List.iter f s

let for_all (s : 'a t) (p : 'a -> bool) : bool = List.for_all p s

let exists (s : 'a t) (p : 'a -> bool) : bool = List.exists p s