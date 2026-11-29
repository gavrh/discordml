module type Guild_template = sig
  type t = {
    code : string;
    name : string;
    description : string option;
    usage_count : int;
    creator_id : string;
    creator : User.t;
    created_at : string;
    updated_at : string;
    source_guild_id : string;
    serialized_source_guild : Guild.t;
    is_dirty : bool option;
  }

  val code : t -> string
  val name : t -> string
  val description : t -> string option
  val usage_count : t -> int
  val creator_id : t -> string
  val creator : t -> User.t
  val created_at : t -> string
  val updated_at : t -> string
  val source_guild_id : t -> string
  val serialized_source_guild : t -> Guild.t
  val is_dirty : t -> bool option
  val pp : Format.formatter -> t -> unit
  val show : t -> string
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val list : Rest.t -> guild_id:string -> t list
  val fetch : Rest.t -> string -> t

  val create :
    Rest.t -> guild_id:string -> name:string -> ?description:string -> unit -> t

  val sync : Rest.t -> guild_id:string -> code:string -> t

  val edit :
    Rest.t ->
    guild_id:string ->
    code:string ->
    ?name:string ->
    ?description:string ->
    unit ->
    t

  val delete : Rest.t -> guild_id:string -> code:string -> t
end

include (
  struct
    type t = {
      code : string;
      name : string;
      description : string option;
      usage_count : int;
      creator_id : string;
      creator : User.t;
      created_at : string;
      updated_at : string;
      source_guild_id : string;
      serialized_source_guild : Guild.t;
      is_dirty : bool option;
    }
    [@@deriving show]

    let code (t : t) : string = t.code
    let name (t : t) : string = t.name
    let description (t : t) : string option = t.description
    let usage_count (t : t) : int = t.usage_count
    let creator_id (t : t) : string = t.creator_id
    let creator (t : t) : User.t = t.creator
    let created_at (t : t) : string = t.created_at
    let updated_at (t : t) : string = t.updated_at
    let source_guild_id (t : t) : string = t.source_guild_id
    let serialized_source_guild (t : t) : Guild.t = t.serialized_source_guild
    let is_dirty (t : t) : bool option = t.is_dirty

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        let creator =
          match User.of_yojson (json |> member "creator") with
          | Ok user -> user
          | Error msg -> raise (Failure msg)
        in
        let serialized_source_guild =
          match Guild.of_yojson (json |> member "serialized_source_guild") with
          | Ok guild -> guild
          | Error msg -> raise (Failure msg)
        in
        Ok
          {
            code = json |> member "code" |> to_string;
            name = json |> member "name" |> to_string;
            description = json |> member "description" |> to_string_option;
            usage_count =
              json |> member "usage_count" |> to_int_option
              |> Option.value ~default:0;
            creator_id = json |> member "creator_id" |> to_string;
            creator;
            created_at =
              json |> member "created_at" |> to_string_option
              |> Option.value ~default:"";
            updated_at =
              json |> member "updated_at" |> to_string_option
              |> Option.value ~default:"";
            source_guild_id = json |> member "source_guild_id" |> to_string;
            serialized_source_guild;
            is_dirty = json |> member "is_dirty" |> to_bool_option;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg
      | Failure msg -> Error msg

    let decode (path : string) (resp : string) : t =
      match of_yojson (Yojson.Safe.from_string resp) with
      | Ok template -> template
      | Error msg -> failwith (path ^ ": " ^ msg)

    let decode_list (path : string) (resp : string) : t list =
      Yojson.Safe.from_string resp
      |> Yojson.Safe.Util.to_list
      |> List.map (fun json ->
          match of_yojson json with
          | Ok template -> template
          | Error msg -> failwith (path ^ ": " ^ msg))

    let list (rest : Rest.t) ~(guild_id : string) : t list =
      let path = "/guilds/" ^ guild_id ^ "/templates" in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      decode_list path resp

    let fetch (rest : Rest.t) (code : string) : t =
      let path = "/guilds/templates/" ^ code in
      let status, resp = Rest.request rest Rest.Get path in
      if status < 200 || status >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path status resp);
      decode path resp

    let opt (name : string) (value : 'a option) (f : 'a -> Yojson.Safe.t) =
      Option.map (fun v -> (name, f v)) value

    let create (rest : Rest.t) ~(guild_id : string) ~(name : string)
        ?description () : t =
      let path = "/guilds/" ^ guild_id ^ "/templates" in
      let body =
        `Assoc
          (("name", `String name)
          :: List.filter_map
               (fun x -> x)
               [ opt "description" description (fun v -> `String v) ])
        |> Yojson.Safe.to_string
      in
      let status, resp = Rest.request rest ~body Rest.Post path in
      if status < 200 || status >= 300 then
        failwith (Printf.sprintf "POST %s: HTTP %d: %s" path status resp);
      decode path resp

    let sync (rest : Rest.t) ~(guild_id : string) ~(code : string) : t =
      let path = "/guilds/" ^ guild_id ^ "/templates/" ^ code in
      let status, resp = Rest.request rest Rest.Put path in
      if status < 200 || status >= 300 then
        failwith (Printf.sprintf "PUT %s: HTTP %d: %s" path status resp);
      decode path resp

    let edit (rest : Rest.t) ~(guild_id : string) ~(code : string) ?name
        ?description () : t =
      let path = "/guilds/" ^ guild_id ^ "/templates/" ^ code in
      let body =
        `Assoc
          (List.filter_map
             (fun x -> x)
             [
               opt "name" name (fun v -> `String v);
               opt "description" description (fun v -> `String v);
             ])
        |> Yojson.Safe.to_string
      in
      let status, resp = Rest.request rest ~body Rest.Patch path in
      if status < 200 || status >= 300 then
        failwith (Printf.sprintf "PATCH %s: HTTP %d: %s" path status resp);
      decode path resp

    let delete (rest : Rest.t) ~(guild_id : string) ~(code : string) : t =
      let path = "/guilds/" ^ guild_id ^ "/templates/" ^ code in
      let status, resp = Rest.request rest Rest.Delete path in
      if status < 200 || status >= 300 then
        failwith (Printf.sprintf "DELETE %s: HTTP %d: %s" path status resp);
      decode path resp
  end :
    Guild_template)
