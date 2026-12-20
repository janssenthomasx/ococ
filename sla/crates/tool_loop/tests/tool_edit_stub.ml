(* Mirror stub for lib/tool_edit.ml (Edit/Write leaves):
   scripted. Edit authorizes with the diff preview
   (files Some [diff]); identical old/new and empty old
   fail with the real wording before authorizing (the
   real leaf checks them first); "MISS" misses with an
   allows_read-gated hint; "ERR" fails after authorize.
   Write authorizes then writes. format_file appends
   " formatted" to the output when it returns true. *)

type status = Added | Deleted | Modified

let status_to_string = function
  | Added -> "added"
  | Deleted -> "deleted"
  | Modified -> "modified"

type file_diff = {
  file : string;
  patch : string;
  additions : int;
  deletions : int;
  status : status;
}

type permission_request = {
  action : string;
  resources : string list;
  save : string list;
  files : file_diff list option;
  metadata : (string * string) list option;
}

type target = { absolute : string; resource : string; external_ : bool }

let resolve_target ~cwd path =
  let absolute =
    if String.length path > 0 && path.[0] = '/' then path
    else cwd ^ "/" ^ path
  in
  { absolute; resource = path; external_ = false }

let contains s needle =
  let n = String.length s and m = String.length needle in
  let rec go i = i + m <= n && (String.sub s i m = needle || go (i + 1)) in
  m = 0 || go 0

module Edit = struct
  let name = "edit"
  let id = "opencode.tool.edit"
  let permission_action = "edit"
  let codemode_description = "Edit a file (stub codemode)."
  let description = "Edit a file (stub)."

  type input = {
    path : string;
    old_string : string;
    new_string : string;
    replace_all : bool;
  }

  type result = {
    output : string;
    resource : string;
    replacements : int;
    diff : file_diff;
  }

  let execute ~cwd ~authorize ?(allows_read = false)
      ?(format_file = fun _ -> false) (input : input) =
    ignore cwd;
    if contains input.path "SLOW" then Thread.delay 0.03;
    if input.old_string = input.new_string then
      Error "No changes to apply: oldString and newString are identical."
    else if input.old_string = "" then
      Error "oldString must not be empty. Use write to create or overwrite a file."
    else
      let diff =
        {
          file = input.path;
          patch = "@@ " ^ input.path;
          additions = 1;
          deletions = 1;
          status = Modified;
        }
      in
      if
        not
          (authorize
             {
               action = "edit";
               resources = [ input.path ];
               save = [ "*" ];
               files = Some [ diff ];
               metadata = None;
             })
      then Error "Permission denied: edit"
      else if input.path = "ERR" then Error "edit failed"
      else if input.path = "MISS" then
        Error
          ("oldString not found in " ^ input.path
          ^ if allows_read then " hint: the file starts with alpha"
            else "")
      else
        let replacements = if input.replace_all then 2 else 1 in
        let output =
          "EDITED " ^ input.path ^ " x" ^ string_of_int replacements
          ^ if format_file input.path then " formatted" else ""
        in
        Ok { output; resource = input.path; replacements; diff }
end

module Write = struct
  let name = "write"
  let id = "opencode.tool.write"
  let permission_action = "edit"
  let codemode_description = "Write a file (stub codemode)."
  let description = "Write a file (stub)."

  type input = { path : string; content : string }

  type result = {
    output : string;
    resource : string;
    existed : bool;
    diff : file_diff;
  }

  let execute ~cwd ~authorize ?(format_file = fun _ -> false)
      (input : input) =
    ignore cwd;
    if contains input.path "SLOW" then Thread.delay 0.03;
    let lines =
      if input.content = "" then 0
      else List.length (String.split_on_char '\n' input.content)
    in
    let diff =
      {
        file = input.path;
        patch = "@@ new " ^ input.path;
        additions = lines;
        deletions = 0;
        status = Added;
      }
    in
    if
      not
        (authorize
           {
             action = "edit";
             resources = [ input.path ];
             save = [ "*" ];
             files = Some [ diff ];
             metadata = None;
           })
    then Error "Permission denied: edit"
    else if input.path = "ERR" then Error "write failed"
    else
      let output =
        "Wrote " ^ input.path ^ " (" ^ string_of_int (String.length input.content)
        ^ " bytes)" ^ if format_file input.path then " formatted" else ""
      in
      Ok { output; resource = input.path; existed = false; diff }
end
