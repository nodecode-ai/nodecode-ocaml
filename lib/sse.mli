(** Incremental Server-Sent Events (SSE) parser for streaming completions. *)

type event = {
  event : string option;
  data : string;
  id : string option;
}

type parser

val create : unit -> parser
(** Create a fresh incremental SSE parser. *)

val feed : parser -> string -> event list
(** Feed an arbitrary byte chunk into [parser] and return all complete events
    delimited so far in arrival order. *)

val flush : parser -> event list
(** Flush any buffered trailing event at EOF. *)

val parse_lines : string list -> event list
(** Parse a complete list of lines (with or without trailing ['\r']). *)

val is_done : event -> bool
(** [true] when [String.trim event.data = "[DONE]"]. *)
