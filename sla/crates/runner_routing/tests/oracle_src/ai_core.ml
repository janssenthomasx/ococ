(* Scripted-face Ai_core submodules runner_routing touches. *)

module Media = struct
  type asset = { media_type : string; data : string }
end

module Content_part = struct
  type t =
    | Text of string
    | Media of {
        asset : Media.asset;
        filename : string option;
        native : Message.json option;
      }

  let show = function
    | Text text -> "text:" ^ Rrlog.esc text
    | Media { asset; filename; native } ->
        "media:" ^ Rrlog.esc asset.media_type ^ ":"
        ^ Rrlog.esc asset.data ^ ":" ^ Rrlog.opt_s filename ^ ":"
        ^ Rrlog.json_opt_s native

  let list_s parts = String.concat "," (List.map show parts)
end

module Cache_policy = struct
  type t =
    | Object of {
        tools : string option;
        system : string option;
        messages : string option;
        ttl : string option;
      }
    | Explicit_targets of {
        targets : string list;
        max_breakpoints : int option;
      }

  let qwen =
    Explicit_targets { targets = [ "tools"; "system" ]; max_breakpoints = None }

  let show = function
    | Object { ttl; _ } -> "cache-object:ttl=" ^ Rrlog.opt_s ttl
    | Explicit_targets { targets; max_breakpoints } ->
        "cache-explicit:" ^ Rrlog.list_s targets ^ ":"
        ^ Rrlog.int_opt_s max_breakpoints

  let opt_s = function Some c -> show c | None -> "-"
end

module Request_encoding = struct
  type t = Zstd | Gzip | None_encoding

  let of_string = function
    | "zstd" -> Some Zstd
    | "gzip" -> Some Gzip
    | "none" -> Some None_encoding
    | _ -> None

  let to_string = function
    | Zstd -> "zstd"
    | Gzip -> "gzip"
    | None_encoding -> "none"

  let opt_s = function Some e -> to_string e | None -> "-"

  (* Scripted: queue "compress": "none" (default) or
     "some:<encoding>:<compressed>". *)
  let compress body encoding =
    Rrlog.logf "call.compress body=%s encoding=%s" (Rrlog.esc body)
      (opt_s encoding);
    match Rrlog.pop_or "compress" "none" with
    | item when Rrlog.starts_with "some:" item ->
        let rest = Rrlog.drop_prefix "some:" item in
        (match String.index_opt rest ':' with
         | Some i ->
             let name = String.sub rest 0 i in
             let compressed =
               String.sub rest (i + 1) (String.length rest - i - 1)
             in
             (match of_string name with
              | Some enc -> Some (enc, compressed)
              | None -> None)
         | None -> None)
    | _ -> None
end
