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

val health : sw:Eio.Switch.t -> net:_ Eio.Net.t -> clock:_ Eio.Time.clock -> ?config:config -> unit -> (bool, error) result
val version : sw:Eio.Switch.t -> net:_ Eio.Net.t -> clock:_ Eio.Time.clock -> ?config:config -> unit -> (string, error) result

(** {1 Collections} *)

val list_collections : sw:Eio.Switch.t -> net:_ Eio.Net.t -> clock:_ Eio.Time.clock -> ?config:config -> unit -> (string list, error) result
val collection_exists : sw:Eio.Switch.t -> net:_ Eio.Net.t -> clock:_ Eio.Time.clock -> ?config:config -> name:string -> unit -> (bool, error) result
val get_collection : sw:Eio.Switch.t -> net:_ Eio.Net.t -> clock:_ Eio.Time.clock -> ?config:config -> name:string -> unit -> (collection_info, error) result
val create_collection : sw:Eio.Switch.t -> net:_ Eio.Net.t -> clock:_ Eio.Time.clock -> ?config:config -> name:string -> vector_config:vector_config -> unit -> (unit, error) result
val delete_collection : sw:Eio.Switch.t -> net:_ Eio.Net.t -> clock:_ Eio.Time.clock -> ?config:config -> name:string -> unit -> (unit, error) result

(** {1 Points} *)

val upsert : sw:Eio.Switch.t -> net:_ Eio.Net.t -> clock:_ Eio.Time.clock -> ?config:config -> collection:string -> points:point list -> unit -> (int, error) result
val delete_points : sw:Eio.Switch.t -> net:_ Eio.Net.t -> clock:_ Eio.Time.clock -> ?config:config -> collection:string -> ids:string list -> unit -> (unit, error) result
val get_point : sw:Eio.Switch.t -> net:_ Eio.Net.t -> clock:_ Eio.Time.clock -> ?config:config -> collection:string -> id:string -> unit -> (search_result, error) result

(** {1 Search} *)

val search : sw:Eio.Switch.t -> net:_ Eio.Net.t -> clock:_ Eio.Time.clock -> ?config:config -> collection:string -> vector:float array -> limit:int -> ?score_threshold:float -> ?with_vector:bool -> unit -> (search_result list, error) result
val search_with_filter : sw:Eio.Switch.t -> net:_ Eio.Net.t -> clock:_ Eio.Time.clock -> ?config:config -> collection:string -> vector:float array -> limit:int -> filter:Yojson.Safe.t -> ?score_threshold:float -> ?with_vector:bool -> unit -> (search_result list, error) result

(** {1 Scroll} *)

val scroll : sw:Eio.Switch.t -> net:_ Eio.Net.t -> clock:_ Eio.Time.clock -> ?config:config -> collection:string -> ?limit:int -> ?offset:string -> unit -> (search_result list * string option, error) result
val count : sw:Eio.Switch.t -> net:_ Eio.Net.t -> clock:_ Eio.Time.clock -> ?config:config -> collection:string -> unit -> (int, error) result

(** {1 Batch Operations} *)

val batch_upsert : sw:Eio.Switch.t -> net:_ Eio.Net.t -> clock:_ Eio.Time.clock -> ?config:config -> collection:string -> points:point list -> ?chunk_size:int -> unit -> (int, error) result

(** {1 Recommend} *)

val recommend : sw:Eio.Switch.t -> net:_ Eio.Net.t -> clock:_ Eio.Time.clock -> ?config:config -> collection:string -> positive:string list -> ?negative:string list -> limit:int -> unit -> (search_result list, error) result

(** {1 Typed Filter API} *)

module Filter : sig
  type value =
    | String of string
    | Int of int
    | Float of float
    | Bool of bool

  type 'a bounds = {
    gt: 'a option;
    gte: 'a option;
    lt: 'a option;
    lte: 'a option;
  }

  type geo_point = {
    lat: float;
    lon: float;
  }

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

  and t =
    | Must of condition list
    | Should of condition list
    | MustNot of condition list
    | And of t list

  val bounds : ?gt:'a -> ?gte:'a -> ?lt:'a -> ?lte:'a -> unit -> 'a bounds
  val empty_bounds : 'a bounds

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

  val value_to_json : value -> Yojson.Safe.t
  val condition_to_json : condition -> Yojson.Safe.t
  val to_json : t -> Yojson.Safe.t
end