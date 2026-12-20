(* Mirror stub for lib/tool_patch.ml: scripted leaf.
   Authorizes action edit over [f1; f2] with both diffs;
   patch text "EXTMETA" carries its own metadata
   (filepath /ext), "EXTACT" asserts an external
   action, "ERR" fails after authorize. *)

let name = "patch"
let id = "opencode.tool.patch"
let permission_action = "edit"
let codemode_description = "Apply a patch (stub codemode)."
let description = "Apply a patch (stub)."
let grammar = "GRAMMAR"

type input = { patch_text : string }

type result = { output : string; files : Tool_edit.file_diff list }

let contains s needle =
  let n = String.length s and m = String.length needle in
  let rec go i = i + m <= n && (String.sub s i m = needle || go (i + 1)) in
  m = 0 || go 0

let execute ~cwd ~authorize ?(format_file = fun _ -> false) (input : input) =
  ignore cwd;
  if contains input.patch_text "SLOW" then Thread.delay 0.03;
  let files =
    [
      {
        Tool_edit.file = "f1";
        patch = "p1";
        additions = 2;
        deletions = 0;
        status = Tool_edit.Added;
      };
      {
        Tool_edit.file = "f2";
        patch = "p2";
        additions = 1;
        deletions = 3;
        status = Tool_edit.Modified;
      };
    ]
  in
  let action =
    if contains input.patch_text "EXTACT" then "external_directory"
    else "edit"
  in
  let metadata =
    if contains input.patch_text "EXTMETA" then
      Some [ ("filepath", "/ext") ]
    else None
  in
  if
    not
      (authorize
         {
           Tool_edit.action;
           resources = [ "f1"; "f2" ];
           save = [ "*" ];
           files = Some files;
           metadata;
         })
  then Error ("Permission denied: " ^ action)
  else if contains input.patch_text "ERR" then Error "patch failed"
  else
    Ok
      {
        output =
          "Patch applied: 2 files"
          ^ if format_file "f1" then " formatted" else "";
        files;
      }
