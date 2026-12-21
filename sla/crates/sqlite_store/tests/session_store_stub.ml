(* Stub face for lib/session_store.ml: order/parent variants and
   title_case_variants + uppercase_cp verbatim (lowercase ranges
   from lib/fuzzy.ml via Fuzzy.lowercase_cp). *)

type order = Asc | Desc
type parent_filter = All | Root | Parent of string

let uppercase_cp cp =
  if cp >= 0x61 && cp <= 0x7A then [ cp - 32 ]
  else if cp = 0xDF then [ 0x53; 0x53 ]
  else if cp = 0x131 then [ 0x49 ]
  else if cp = 0x17F then [ 0x53 ]
  else if cp >= 0xE0 && cp <= 0xFE && cp <> 0xF7 then [ cp - 32 ]
  else if cp = 0xFF then [ 0x178 ]
  else if cp = 0xB5 then [ 0x39C ]
  else if cp >= 0x101 && cp <= 0x12F && cp mod 2 = 1 then [ cp - 1 ]
  else if cp >= 0x133 && cp <= 0x137 && cp mod 2 = 1 then [ cp - 1 ]
  else if cp >= 0x13A && cp <= 0x148 && cp mod 2 = 0 then [ cp - 1 ]
  else if cp >= 0x14B && cp <= 0x177 && cp mod 2 = 1 then [ cp - 1 ]
  else if cp >= 0x17A && cp <= 0x17E && cp mod 2 = 0 then [ cp - 1 ]
  else if cp >= 0x3B1 && cp <= 0x3C1 then [ cp - 32 ]
  else if cp = 0x3C2 then [ 0x3A3 ]
  else if cp >= 0x3C3 && cp <= 0x3CB then [ cp - 32 ]
  else if cp >= 0x450 && cp <= 0x45F then [ cp - 80 ]
  else if cp >= 0x430 && cp <= 0x44F then [ cp - 32 ]
  else if cp >= 0xFF41 && cp <= 0xFF5A then [ cp - 32 ]
  else [ cp ]

let title_case_variants cp =
  let single = function [ one ] -> [ one ] | _ -> [] in
  List.fold_left
    (fun acc variant ->
      if List.mem variant acc then acc else acc @ [ variant ])
    []
    ([ cp ] @ single (Fuzzy.lowercase_cp cp) @ single (uppercase_cp cp))
