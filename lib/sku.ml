module type Sku = sig
  type t = {
    id : string;
    type_ : int;
    application_id : string;
    name : string;
    slug : string;
    flags : int;
  }

  val id : t -> string
  val type_ : t -> int
  val application_id : t -> string
  val name : t -> string
  val slug : t -> string
  val flags : t -> int
  val pp : Format.formatter -> t -> unit
  val equal : t -> t -> bool
  val show : t -> string
  val of_yojson : Yojson.Safe.t -> (t, string) result
  val list : Rest.t -> application_id:string -> t list
end

include (
  struct
    type t = {
      id : string;
      type_ : int;
      application_id : string;
      name : string;
      slug : string;
      flags : int;
    }
    [@@deriving show, eq]

    let id (s : t) : string = s.id
    let type_ (s : t) : int = s.type_
    let application_id (s : t) : string = s.application_id
    let name (s : t) : string = s.name
    let slug (s : t) : string = s.slug
    let flags (s : t) : int = s.flags

    let of_yojson (json : Yojson.Safe.t) : (t, string) result =
      let open Yojson.Safe.Util in
      try
        Ok
          {
            id = json |> member "id" |> to_string;
            type_ =
              json |> member "type" |> to_int_option |> Option.value ~default:0;
            application_id =
              json |> member "application_id" |> to_string_option
              |> Option.value ~default:"";
            name =
              json |> member "name" |> to_string_option
              |> Option.value ~default:"";
            slug =
              json |> member "slug" |> to_string_option
              |> Option.value ~default:"";
            flags =
              json |> member "flags" |> to_int_option |> Option.value ~default:0;
          }
      with
      | Type_error (msg, _) -> Error msg
      | Undefined (msg, _) -> Error msg

    let decode (path : string) (resp : string) : t =
      match of_yojson (Yojson.Safe.from_string resp) with
      | Ok sku -> sku
      | Error msg -> failwith (path ^ ": " ^ msg)

    let decode_list (path : string) (resp : string) : t list =
      Yojson.Safe.from_string resp
      |> Yojson.Safe.Util.to_list
      |> List.map (fun json ->
          match of_yojson json with
          | Ok sku -> sku
          | Error msg -> failwith (path ^ ": " ^ msg))

    let list (rest : Rest.t) ~(application_id : string) : t list =
      let path = "/applications/" ^ application_id ^ "/skus" in
      let code, resp = Rest.request rest Rest.Get path in
      if code < 200 || code >= 300 then
        failwith (Printf.sprintf "GET %s: HTTP %d: %s" path code resp);
      decode_list path resp
  end :
    Sku)
