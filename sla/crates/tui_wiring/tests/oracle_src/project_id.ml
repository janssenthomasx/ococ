let resolve dir =
  Twlog.logf "project_id.resolve dir=%s" (Twlog.esc dir);
  "proj:" ^ dir
