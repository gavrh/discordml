module type Oauth2_guild = sig
  type t

  val id : t -> string
  val name : t -> string
  val icon : t -> string option
  val banner : t -> string option
  val owner : t -> bool
  val permissions : t -> Permission.t
  val features : t -> string list
  val approximate_member_count : t -> int option
  val approximate_presence_count : t -> int option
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
      icon : string option;
      banner : string option;
      owner : bool;
      permissions : Permission.t;
      features : string list;
      approximate_member_count : int option;
      approximate_presence_count : int option;
    }
    [@@deriving show, eq]

    let id (g : t) : string = g.id
    let name (g : t) : string = g.name
    let icon (g : t) : string option = g.icon
    let banner (g : t) : string option = g.banner
    let owner (g : t) : bool = g.owner
    let permissions (g : t) : Permission.t = g.permissions
    let features (g : t) : string list = g.features

    let approximate_member_count (g : t) : int option =
      g.approximate_member_count

    let approximate_presence_count (g : t) : int option =
      g.approximate_presence_count

    let string_list (json : Yojson.Safe.t) : string list =
      match json with
      | `List values ->
          List.filter_map
            (function `String value -> Some value | _ -> None)
            values
      | _ -> []

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        Ok
          {
            id = json |> member "id" |> to_string;
            name =
              json |> member "name" |> to_string_option
              |> Option.value ~default:"";
            icon = json |> member "icon" |> to_string_option;
            banner = json |> member "banner" |> to_string_option;
            owner =
              json |> member "owner" |> to_bool_option
              |> Option.value ~default:false;
            permissions = Permission.of_yojson (json |> member "permissions");
            features = string_list (json |> member "features");
            approximate_member_count =
              json |> member "approximate_member_count" |> to_int_option;
            approximate_presence_count =
              json |> member "approximate_presence_count" |> to_int_option;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
  end :
    Oauth2_guild)
