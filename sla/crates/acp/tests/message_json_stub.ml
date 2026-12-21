let to_json message = Message.Object [("id", Message.String (Message.id message)); ("type", Message.String (Message.type_name message))]
let of_json _json = None
