type format = Lark of { grammar : string; field : string option } | Regex of { pattern : string; field : string option }
