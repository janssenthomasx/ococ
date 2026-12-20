(* Instructions stub: only the mcp_summary record the wiring's
   guidance_summaries builds. *)

type mcp_summary = {
  mcp_server : string;
  mcp_instructions : string;
  mcp_codemode : bool option;
}
