(* Differential oracle for the tool_model_policy crate: prints the
   canonical lines from the OCaml original
   (lib/tool_model_policy.ml). Case table mirrors
   tool_model_policy_harness.sla exactly. *)

let csv = function [] -> "-" | xs -> String.concat "," xs
let bit b = if b then "1" else "0"

type case = {
  has_model : bool;
  id : string;
  model_id : string;
  websearch : bool;
  full : bool;
}

let case_model id model_id websearch full =
  { has_model = true; id; model_id; websearch; full }

let case_none websearch full =
  { has_model = false; id = ""; model_id = ""; websearch; full }

let cases =
  [
    case_model "gpt-5" "gpt-5" true true;
    case_model "dep" "gpt-6" true true;
    case_model "gpt-4.1" "gpt-4.1" true true;
    case_model "openai/gpt-oss-120b" "openai/gpt-oss-120b" true true;
    case_model "gpt-dep" "gpt-4o" true true;
    case_model "custom-sonnet" "custom-sonnet" true true;
    case_model "opus" "opus" true true;
    case_model "deepseek-reasoner" "deepseek-reasoner" true true;
    case_model "glm-5.3" "glm-5.3" true true;
    case_model "gemini-4-neon" "gemini-4-neon" true true;
    case_model "gpt-5" "gpt-5" true false;
    case_model "opus" "opus" false false;
    case_none true true;
    case_none false true;
    case_none true false;
    case_none false false;
    case_model "GPT-5" "GPT-5" true true;
    case_model "gpt-boss" "x" true true;
    case_model "x" "GPT-4o" true true;
    case_model "" "" true true;
    case_model "gpt-" "gpt-" true true;
    case_model "oss" "gpt-5" true true;
    case_model "gpt-5" "oss-model" true true;
    case_model "mygpt-5" "y" true true;
    case_model "gpt-4" "gpt-5" true true;
    case_model "GPT-5" "GPT-5" false false;
    case_model "gpt-5" "gpt-5" false true;
    case_model "gpt-5" "gpt-5" false false;
  ]

let () =
  List.iteri
    (fun k c ->
      let model =
        if c.has_model then
          Some { Tool_model_policy.id = c.id; model_id = c.model_id }
        else None
      in
      let r =
        Tool_model_policy.model_tools ?model ~websearch:c.websearch
          ~full_codemode:c.full ()
      in
      Printf.printf "P%d m=%s ws=%s full=%s hidden=%s direct=%s\n" k
        (if c.has_model then c.id ^ "|" ^ c.model_id else "none")
        (bit c.websearch) (bit c.full) (csv r.hidden) (csv r.direct))
    cases
