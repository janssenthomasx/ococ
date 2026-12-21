let resolve ~cwd path = if String.length path > 0 && path.[0] = '/' then path else cwd ^ "/" ^ path
