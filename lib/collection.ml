module type Collection = sig
  type 'a t

  val empty : 'a t
  val of_list : 'a list -> 'a t
  val to_list : 'a t -> 'a list
  val length : 'a t -> int
  val is_empty : 'a t -> bool
  val map : ('a -> 'b) -> 'a t -> 'b t
  val filter : ('a -> bool) -> 'a t -> 'a t
  val find : ('a -> bool) -> 'a t -> 'a option
  val find_map : ('a -> 'b option) -> 'a t -> 'b option
  val some : ('a -> bool) -> 'a t -> bool
  val every : ('a -> bool) -> 'a t -> bool
  val fold : ('b -> 'a -> 'b) -> 'b -> 'a t -> 'b
  val reduce : ('a -> 'a -> 'a) -> 'a t -> 'a option
  val sort : ('a -> 'a -> int) -> 'a t -> 'a t
  val random : ?state:Random.State.t -> 'a t -> 'a option
  val at : int -> 'a t -> 'a option
end

include (
  struct
    type 'a t = 'a list

    let empty : 'a t = []
    let of_list (items : 'a list) : 'a t = items
    let to_list (collection : 'a t) : 'a list = collection
    let length (collection : 'a t) : int = List.length collection
    let is_empty (collection : 'a t) : bool = collection = []
    let map (f : 'a -> 'b) (collection : 'a t) : 'b t = List.map f collection

    let filter (f : 'a -> bool) (collection : 'a t) : 'a t =
      List.filter f collection

    let find (f : 'a -> bool) (collection : 'a t) : 'a option =
      List.find_opt f collection

    let find_map (f : 'a -> 'b option) (collection : 'a t) : 'b option =
      List.find_map f collection

    let some (f : 'a -> bool) (collection : 'a t) : bool =
      List.exists f collection

    let every (f : 'a -> bool) (collection : 'a t) : bool =
      List.for_all f collection

    let fold (f : 'b -> 'a -> 'b) (init : 'b) (collection : 'a t) : 'b =
      List.fold_left f init collection

    let reduce (f : 'a -> 'a -> 'a) (collection : 'a t) : 'a option =
      match collection with
      | [] -> None
      | first :: rest -> Some (List.fold_left f first rest)

    let sort (compare : 'a -> 'a -> int) (collection : 'a t) : 'a t =
      List.sort compare collection

    let random ?(state : Random.State.t option) (collection : 'a t) : 'a option
        =
      match collection with
      | [] -> None
      | items ->
          let state =
            match state with
            | Some state -> state
            | None -> Random.State.make_self_init ()
          in
          Some (List.nth items (Random.State.int state (List.length items)))

    let at (index : int) (collection : 'a t) : 'a option =
      if index < 0 then None else List.nth_opt collection index
  end :
    Collection)
