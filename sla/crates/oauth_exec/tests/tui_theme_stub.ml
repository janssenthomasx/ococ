type feedback = { base : string }
type t = { background_base : string; background_raised_base : string; background_raised_high : string; border_base : string; scrollbar_base : string; scrollbar : feedback; text_base : string; text_muted : string; text_faint : string; text_feedback_error : feedback; text_feedback_success : feedback; text_feedback_warning : feedback }
let default = { background_base=""; background_raised_base=""; background_raised_high=""; border_base=""; scrollbar_base=""; scrollbar={base=""}; text_base=""; text_muted=""; text_faint=""; text_feedback_error={base=""}; text_feedback_success={base=""}; text_feedback_warning={base=""} }
let style ~enabled:_ ?fg:_ ?bg:_ ?bold:_ text = text
