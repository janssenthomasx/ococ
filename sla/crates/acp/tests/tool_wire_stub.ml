let overrides : (string * string * Message.json) list = [
  ("read", "Read override", Message.Object [("type",Message.String "object")]);
  ("execute", "Execute code", Message.Object [("type",Message.String "object");("properties",Message.Object [("code",Message.Object [("type",Message.String "string")])])]);
]
