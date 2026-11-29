module type Team = sig
  module Member : sig
    type t = {
      membership_state : int;
      team_id : string;
      user : User.t;
      role : string;
    }

    val membership_state : t -> int
    val team_id : t -> string
    val user : t -> User.t
    val role : t -> string
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val show : t -> string
    val of_yojson : Yojson.Safe.t -> (t, string) result
  end

  type t = {
    icon : string option;
    id : string;
    members : Member.t list;
    name : string;
    owner_user_id : string;
  }

  val icon : t -> string option
  val id : t -> string
  val members : t -> Member.t list
  val name : t -> string
  val owner_user_id : t -> string
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
  val of_yojson : Yojson.Safe.t -> (t, string) result
end

include (
  struct
    module Member = struct
      type t = {
        membership_state : int;
        team_id : string;
        user : User.t;
        role : string;
      }
      [@@deriving show, eq]

      let membership_state (m : t) : int = m.membership_state
      let team_id (m : t) : string = m.team_id
      let user (m : t) : User.t = m.user
      let role (m : t) : string = m.role

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          match User.of_yojson (json |> member "user") with
          | Ok user ->
              Ok
                {
                  membership_state =
                    json |> member "membership_state" |> to_int_option
                    |> Option.value ~default:0;
                  team_id =
                    json |> member "team_id" |> to_string_option
                    |> Option.value ~default:"";
                  user;
                  role =
                    json |> member "role" |> to_string_option
                    |> Option.value ~default:"";
                }
          | Error msg -> Error msg
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
        | Failure msg -> Error msg
    end

    type t = {
      icon : string option;
      id : string;
      members : Member.t list;
      name : string;
      owner_user_id : string;
    }
    [@@deriving show, eq]

    let icon (t : t) : string option = t.icon
    let id (t : t) : string = t.id
    let members (t : t) : Member.t list = t.members
    let name (t : t) : string = t.name
    let owner_user_id (t : t) : string = t.owner_user_id

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        let members =
          match json |> member "members" with
          | `List members ->
              List.map
                (fun item ->
                  match Member.of_yojson item with
                  | Ok member -> member
                  | Error msg -> raise (Failure msg))
                members
          | _ -> []
        in
        Ok
          {
            icon = json |> member "icon" |> to_string_option;
            id = json |> member "id" |> to_string;
            members;
            name =
              json |> member "name" |> to_string_option
              |> Option.value ~default:"";
            owner_user_id =
              json |> member "owner_user_id" |> to_string_option
              |> Option.value ~default:"";
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
      | Failure msg -> Error msg
  end :
    Team)
