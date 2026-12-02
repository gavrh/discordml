module type Activity_instance = sig
  module Location : sig
    type t = {
      id : string;
      kind : string;
      channel_id : string;
      guild_id : string option;
    }

    val id : t -> string
    val kind : t -> string
    val channel_id : t -> string
    val guild_id : t -> string option
    val of_yojson : Yojson.Safe.t -> (t, string) result
    val pp : Format.formatter -> t -> unit
    val equal : t -> t -> bool
    val show : t -> string
  end

  type t = {
    application_id : string;
    instance : bool;
    launch_id : string option;
    location : Location.t option;
  }

  val application_id : t -> string
  val instance : t -> bool
  val launch_id : t -> string option
  val location : t -> Location.t option
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
end

include (
  struct
    module Location = struct
      type t = {
        id : string;
        kind : string;
        channel_id : string;
        guild_id : string option;
      }
      [@@deriving show, eq]

      let id (l : t) : string = l.id
      let kind (l : t) : string = l.kind
      let channel_id (l : t) : string = l.channel_id
      let guild_id (l : t) : string option = l.guild_id

      let of_yojson (json : Yojson.Safe.t) : (t, string) result =
        let open Yojson.Safe.Util in
        try
          Ok
            {
              id = json |> member "id" |> to_string;
              kind =
                json |> member "kind" |> to_string_option
                |> Option.value ~default:"";
              channel_id =
                json |> member "channel_id" |> to_string_option
                |> Option.value ~default:"";
              guild_id = json |> member "guild_id" |> to_string_option;
            }
        with
        | Type_error (msg, _) -> Error msg
        | Undefined (msg, _) -> Error msg
    end

    type t = {
      application_id : string;
      instance : bool;
      launch_id : string option;
      location : Location.t option;
    }
    [@@deriving show, eq]

    let application_id (a : t) : string = a.application_id
    let instance (a : t) : bool = a.instance
    let launch_id (a : t) : string option = a.launch_id
    let location (a : t) : Location.t option = a.location

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        let location =
          match json |> member "location" with
          | `Null -> None
          | value -> (
              match Location.of_yojson value with
              | Ok location -> Some location
              | Error msg -> raise (Failure msg))
        in
        Ok
          {
            application_id =
              json |> member "application_id" |> to_string_option
              |> Option.value ~default:"";
            instance =
              json |> member "instance" |> to_bool_option
              |> Option.value ~default:false;
            launch_id = json |> member "launch_id" |> to_string_option;
            location;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
      | Failure msg -> Error msg
  end :
    Activity_instance)
