(** Qdrant Vector Database Client for OCaml

    Pure OCaml client for Qdrant REST API.
    Type-safe, declarative, following functional programming principles.

    Reference: https://qdrant.tech/documentation/
*)

(** {1 Configuration} *)

type config = {
  base_url: string;
  api_key: string option;
  timeout_s: float;
}

(** Default configuration - localhost:6333, no API key, 30s timeout *)
val default_config : config

(** Create config from environment variables.
    Reads QDRANT_URL and QDRANT_API_KEY from environment.
    @param timeout_s Optional timeout override (default: 30.0) *)
val config_from_env : ?timeout_s:float -> unit -> config

(** {1 Types} *)

(** Distance metrics for vector similarity *)
type distance =
  | Cosine
  | Euclid
  | Dot
  | Manhattan

val distance_to_string : distance -> string

(** Vector configuration *)
type vector_config = {
  size: int;
  distance: distance;
}

(** Point with vector and payload *)
type point = {
  id: string;
  vector: float array;
  payload: (string * Yojson.Safe.t) list;
}

(** Search result *)
type search_result = {
  id: string;
  score: float;
  payload: Yojson.Safe.t;
  vector: float array option;
}

(** Collection info *)
type collection_info = {
  status: string;
  vectors_count: int;
  points_count: int;
  segments_count: int;
}

(** {1 Errors} *)

(** Error type - pragmatic, not over-engineered *)
type error =
  | ConnectionError of string
  | ApiError of int * string      (** HTTP status code + message *)
  | ParseError of string
  | ValidationError of string     (** Simple string - sum type overhead removed *)
  | Timeout
  | NotFound of string

val error_to_string : error -> string

(** {1 Health & Info} *)

val health : ?config:config -> unit -> (bool, error) result Lwt.t
val version : ?config:config -> unit -> (string, error) result Lwt.t

(** {1 Collections} *)

val list_collections : ?config:config -> unit -> (string list, error) result Lwt.t
val collection_exists : ?config:config -> name:string -> unit -> (bool, error) result Lwt.t
val get_collection : ?config:config -> name:string -> unit -> (collection_info, error) result Lwt.t
val create_collection : ?config:config -> name:string -> vector_config:vector_config -> unit -> (unit, error) result Lwt.t
val delete_collection : ?config:config -> name:string -> unit -> (unit, error) result Lwt.t

(** {1 Points} *)

val upsert : ?config:config -> collection:string -> points:point list -> unit -> (int, error) result Lwt.t
val delete_points : ?config:config -> collection:string -> ids:string list -> unit -> (unit, error) result Lwt.t
val get_point : ?config:config -> collection:string -> id:string -> unit -> (search_result, error) result Lwt.t

(** {1 Search} *)

val search : ?config:config -> collection:string -> vector:float array -> limit:int -> ?score_threshold:float -> ?with_vector:bool -> unit -> (search_result list, error) result Lwt.t
val search_with_filter : ?config:config -> collection:string -> vector:float array -> limit:int -> filter:Yojson.Safe.t -> ?score_threshold:float -> ?with_vector:bool -> unit -> (search_result list, error) result Lwt.t

(** {1 Scroll} *)

val scroll : ?config:config -> collection:string -> ?limit:int -> ?offset:string -> unit -> (search_result list * string option, error) result Lwt.t
val count : ?config:config -> collection:string -> unit -> (int, error) result Lwt.t

(** {1 Batch Operations} *)

val batch_upsert : ?config:config -> collection:string -> points:point list -> ?chunk_size:int -> unit -> (int, error) result Lwt.t

(** {1 Recommend} *)

val recommend : ?config:config -> collection:string -> positive:string list -> ?negative:string list -> limit:int -> unit -> (search_result list, error) result Lwt.t

(** {1 Typed Filter API}

    Type-safe, declarative filter construction using sum types.
    Follows functional programming principles: explicit, declarative, exhaustive.
*)

module Filter : sig
  (** {2 Sum Types} *)

  (** Primitive value types *)
  type value =
    | String of string
    | Int of int
    | Float of float
    | Bool of bool

  (** Range bounds - at least one must be Some *)
  type 'a bounds = {
    gt: 'a option;
    gte: 'a option;
    lt: 'a option;
    lte: 'a option;
  }

  (** Geo point *)
  type geo_point = {
    lat: float;
    lon: float;
  }

  (** Filter condition - explicit, typed variants *)
  type condition =
    | MatchKeyword of string * string
    | MatchInt of string * int
    | MatchBool of string * bool
    | MatchAny of string * string list
    | MatchText of string * string
    | Range of string * float bounds
    | RangeInt of string * int bounds
    | GeoRadius of string * geo_point * float
    | IsNull of string
    | IsEmpty of string
    | HasValue of string
    | NotEmpty of string
    | Nested of t

  (** Filter combinator - how to combine conditions *)
  and t =
    | Must of condition list
    | Should of condition list
    | MustNot of condition list
    | And of t list

  (** {2 Smart Constructors} *)

  val bounds : ?gt:'a -> ?gte:'a -> ?lt:'a -> ?lte:'a -> unit -> 'a bounds
  val empty_bounds : 'a bounds

  (** {2 Fluent Helper Functions}

      Go/Rust-inspired builder pattern for ergonomic filter construction.
      These are convenience wrappers around the sum types.
  *)

  val match_keyword : string -> string -> condition
  val match_int : string -> int -> condition
  val match_bool : string -> bool -> condition
  val match_any : string -> string list -> condition
  val full_text : string -> string -> condition
  val range : string -> ?gt:float -> ?gte:float -> ?lt:float -> ?lte:float -> unit -> condition
  val range_int : string -> ?gt:int -> ?gte:int -> ?lt:int -> ?lte:int -> unit -> condition
  val geo_radius : string -> lat:float -> lon:float -> radius_m:float -> condition
  val is_null : string -> condition
  val is_not_null : string -> condition
  val is_empty : string -> condition
  val is_not_empty : string -> condition
  val nested : t -> condition

  val must : condition list -> t
  val should : condition list -> t
  val must_not : condition list -> t
  val combine : t list -> t

  (** {2 JSON Conversion} *)

  val value_to_json : value -> Yojson.Safe.t
  val condition_to_json : condition -> Yojson.Safe.t
  val to_json : t -> Yojson.Safe.t
end
