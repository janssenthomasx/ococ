module Google_quota = struct
  let rewrite_url url =
    Rrlog.logf "call.google_quota.rewrite_url url=%s" (Rrlog.esc url);
    let suffix = "/interactions" in
    let n = String.length url and m = String.length suffix in
    if n >= m && String.sub url (n - m) m = suffix then
      url ^ ":createPerUserQuota"
    else url
end
