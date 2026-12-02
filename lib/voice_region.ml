module type Voice_region = sig
  type t

  val id : t -> string
  val name : t -> string
  val optimal : t -> bool
  val deprecated : t -> bool
  val custom : t -> bool
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
end

include (
  struct
    type t = {
      id : string;
      name : string;
      optimal : bool;
      deprecated : bool;
      custom : bool;
    }
    [@@deriving show, eq]

    let id (r : t) : string = r.id
    let name (r : t) : string = r.name
    let optimal (r : t) : bool = r.optimal
    let deprecated (r : t) : bool = r.deprecated
    let custom (r : t) : bool = r.custom

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        Ok
          {
            id = json |> member "id" |> to_string;
            name = json |> member "name" |> to_string;
            optimal =
              json |> member "optimal" |> to_bool_option
              |> Option.value ~default:false;
            deprecated =
              json |> member "deprecated" |> to_bool_option
              |> Option.value ~default:false;
            custom =
              json |> member "custom" |> to_bool_option
              |> Option.value ~default:false;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
  end :
    Voice_region)
