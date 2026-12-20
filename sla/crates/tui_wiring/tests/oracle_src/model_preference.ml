type model = { provider_id:string; model_id:string }
type t = { favorite:model list; recent:model list;
           variants:(string * string) list }
let current : t ref = ref { favorite=[]; recent=[]; variants=[] }
let load () =
  Twlog.logf "model_preference.load fav=%s recent=%s"
    (Twlog.list_s (List.map (fun m -> m.provider_id^"/"^m.model_id) !current.favorite))
    (Twlog.list_s (List.map (fun m -> m.provider_id^"/"^m.model_id) !current.recent));
  !current
let resolve_variant pref m =
  let key = m.provider_id ^ "/" ^ m.model_id in
  let result = List.assoc_opt key pref.variants in
  Twlog.logf "model_preference.resolve_variant key=%s -> %s"
    (Twlog.esc key) (Twlog.opt_s result);
  result
let save_variant m variant =
  Twlog.logf "model_preference.save_variant key=%s variant=%s"
    (Twlog.esc (m.provider_id^"/"^m.model_id)) (Twlog.opt_s variant)
let toggle_favorite m =
  let key = m.provider_id ^ "/" ^ m.model_id in
  let exists = List.exists
    (fun f -> f.provider_id = m.provider_id && f.model_id = m.model_id)
    !current.favorite in
  let enabled = not exists in
  Twlog.logf "model_preference.toggle_favorite key=%s -> %s"
    (Twlog.esc key) (Twlog.bool_s enabled);
  enabled
