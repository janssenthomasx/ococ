let to_json message = Message.Object [("id", Message.String (Message.id message)); ("type", Message.String (Message.type_name message))]
let of_json _json = None
let model_ref_to_json (model : Message.model_ref) = Message.Object [("id", Message.String model.id); ("providerID", Message.String model.providerID)]
let error_to_json (error : Message.error) = Message.Object [("type", Message.String error.type_); ("message", Message.String error.message)]
