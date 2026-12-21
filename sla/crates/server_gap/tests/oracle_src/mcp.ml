(* Face: Mcp scripted socket attach. *)
type tool = { server : string; name : string; title : string option; description : string option; input_schema : Json.t; output_schema : Json.t option; annotations : Json.t option; meta : Json.t option; codemode : bool }
type client = { name : string; directory : string; version : string; mutable listed_tools : tool list; mutable closed : bool; mutable calls : (string * Json.t) list }
type socket_attach = { client : client; deliver : string -> unit; ended : unit -> unit }
let attach_socket ?(version = "2.5.1") ?elicitation:_ ?on_tools_changed:_ ?on_close:_ ?on_transport:_ ~directory ~name ~timeout_ms:_ ~send () =
  let client = { name; directory; version; listed_tools = []; closed = false; calls = [] } in
  Ok { client; deliver = send; ended = (fun () -> client.closed <- true) }
let ended () = ()
let tools_call ?elicitation:_ ?session_id:_ ~timeout_ms:_ client ~name ~arguments =
  if client.closed then Error "MCP client is closed"
  else begin
    client.calls <- client.calls @ [ (name, Option.value arguments ~default:(Json.Object [])) ];
    Ok (Json.Object [ ("content", Json.Array [ Json.Object [ ("type", Json.String "text"); ("text", Json.String ("ok:" ^ name)) ] ]) ])
  end
