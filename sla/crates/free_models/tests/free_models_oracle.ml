let text_cat_a = "{\"opencode\":{\"id\":\"opencode\",\"name\":\"OpenCode\",\"env\":[\"OPENCODE_API_KEY\"],\"models\":{\"big-pickle\":{\"id\":\"big-pickle\",\"type\":\"chat\",\"name\":\"big-pickle\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"deepseek-v4.1-flash-free\":{\"id\":\"deepseek-v4.1-flash-free\",\"type\":\"chat\",\"name\":\"deepseek-v4.1-flash-free\",\"release_date\":\"2025-06-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"muse-spark-1.3-contributor-free\":{\"id\":\"muse-spark-1.3-contributor-free\",\"type\":\"chat\",\"name\":\"muse-spark-1.3-contributor-free\",\"release_date\":\"2025-03-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"zeta-free\":{\"id\":\"zeta-free\",\"type\":\"chat\",\"name\":\"zeta-free\",\"release_date\":\"2026-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"paid-pro\":{\"id\":\"paid-pro\",\"type\":\"chat\",\"name\":\"paid-pro\",\"release_date\":\"2025-02-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"},\"base_url\":\"https://api.example.com/v1\",\"capabilities\":{\"effort_updates\":true,\"system_updates\":true,\"tools\":{\"freeform\":[\"text\",\"bogus\",\"lark\"]}},\"compatibility\":{\"reasoning_field\":\"reasoning_content\",\"max_tokens_field\":\"max_completion_tokens\",\"media_input\":\"assets\"}}},\"cost\":{\"text\":{\"input\":{\"price\":3,\"cache\":{\"read\":0.3,\"explicit\":{\"write\":{\"amount\":3.75}}},\"overrides\":[{\"when\":{\"context\":{\"gt\":200000}},\"price\":6,\"cache\":{\"read\":0.6}}]},\"output\":{\"price\":15,\"overrides\":[{\"when\":{\"context\":{\"gte\":100000}},\"price\":22.5}]}}}},\"no-cost-model\":{\"id\":\"no-cost-model\",\"type\":\"chat\",\"name\":\"no-cost-model\",\"release_date\":\"2025-04-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}}},\"deprecated-free\":{\"id\":\"deprecated-free\",\"type\":\"chat\",\"name\":\"deprecated-free\",\"release_date\":\"2026-06-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"status\":\"deprecated\",\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"speed-model\":{\"id\":\"speed-model\",\"type\":\"chat\",\"name\":\"speed-model\",\"release_date\":\"2025-09-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}},\"experimental\":{\"speed\":{\"base\":\"big-pickle\",\"id\":\"fast\",\"faster\":true}}},\"promo-model\":{\"id\":\"promo-model\",\"type\":\"chat\",\"name\":\"promo-model\",\"release_date\":\"2025-05-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":2},\"output\":{\"price\":8}},\"multipliers\":[{\"when\":{\"date\":{\"lt\":\"2999-01-01\"}},\"factor\":0.5}]}},\"aisdk-model\":{\"id\":\"aisdk-model\",\"type\":\"chat\",\"name\":\"aisdk-model\",\"release_date\":\"2025-07-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"responses\":{\"sdk\":{\"aisdk\":\"@ai-sdk/openai\"},\"base_url\":\"https://api.openai.com/v1\"}}},\"unknown-pkg-model\":{\"id\":\"unknown-pkg-model\",\"type\":\"chat\",\"name\":\"unknown-pkg-model\",\"release_date\":\"2025-08-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/nope-x\",\"aisdk\":\"@ai-sdk/mistral\"}}}},\"realtime-model\":{\"id\":\"realtime-model\",\"type\":\"realtime\",\"name\":\"realtime-model\",\"release_date\":\"2025-10-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"live\":{\"sdk\":{\"aisdk\":\"@ai-sdk/google\"},\"base_url\":\"wss://rt.example.com\"},\"bidi\":{\"sdk\":{\"aisdk\":\"@ai-sdk/google\"}}}},\"speech-model\":{\"id\":\"speech-model\",\"type\":\"speech\",\"name\":\"speech-model\",\"release_date\":\"2025-11-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai/speech\"}}}},\"embedding-model\":{\"id\":\"embedding-model\",\"type\":\"embedding\",\"name\":\"embedding-model\",\"release_date\":\"2025-12-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai/embeddings\"}}}},\"image-model\":{\"id\":\"image-model\",\"type\":\"image\",\"name\":\"image-model\",\"release_date\":\"2025-12-15\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai/images\"}}}},\"modalities-model\":{\"id\":\"modalities-model\",\"type\":\"chat\",\"name\":\"modalities-model\",\"release_date\":\"2024-02-29\",\"modalities\":{\"input\":[\"text/plain\",\"image/png\",\"application/pdf\",\"audio/wav\",\"text\",\"video/mp4\",\"application/json\"],\"output\":[\"text\",\"image\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":1},\"output\":{\"price\":2}}}},\"beta-model\":{\"id\":\"beta-model\",\"type\":\"chat\",\"name\":\"beta-model\",\"release_date\":\"2024-06-15\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true,\"async\":true},\"reasoning\":{\"supported\":false},\"temperature\":true},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"status\":\"beta\",\"family\":\"fam-x\",\"cost\":{\"text\":{\"input\":{\"price\":0.5},\"output\":{\"price\":1.5}}},\"limit\":{\"context\":1000,\"input\":500,\"output\":100}},\"weird-date-model\":{\"id\":\"weird-date-model\",\"type\":\"chat\",\"name\":\"weird-date-model\",\"release_date\":\"2024-13-40\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"hex-date-model\":{\"id\":\"hex-date-model\",\"type\":\"chat\",\"name\":\"hex-date-model\",\"release_date\":\"0x7e8-1-5\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}}}},\"opencode-go\":{\"id\":\"opencode-go\",\"name\":\"OpenCode Go\",\"env\":[\"OPENCODE_API_KEY\"],\"models\":{\"go-free\":{\"id\":\"go-free\",\"type\":\"chat\",\"name\":\"go-free\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"go-paid\":{\"id\":\"go-paid\",\"type\":\"chat\",\"name\":\"go-paid\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":5},\"output\":{\"price\":5}}}}}},\"anthropic\":{\"id\":\"anthropic\",\"name\":\"Anthropic\",\"env\":[\"ANTHROPIC_API_KEY\"],\"models\":{\"claude-x\":{\"id\":\"claude-x\",\"type\":\"chat\",\"name\":\"claude-x\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"messages\":{\"sdk\":{\"aisdk\":\"@ai-sdk/anthropic\"}}},\"cost\":{\"text\":{\"input\":{\"price\":3},\"output\":{\"price\":15}}}}}}}"
let text_cat_b = "{\"prov-tie\":{\"id\":\"prov-tie\",\"name\":\"Tie\",\"env\":[],\"models\":{\"t1\":{\"id\":\"t1\",\"type\":\"chat\",\"name\":\"t1\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai/chat\"}}}},\"t2\":{\"id\":\"t2\",\"type\":\"chat\",\"name\":\"t2\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai/chat\"}}}},\"t3\":{\"id\":\"t3\",\"type\":\"chat\",\"name\":\"t3\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai/responses\"}}}},\"t4\":{\"id\":\"t4\",\"type\":\"chat\",\"name\":\"t4\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai/responses\"}}}}}},\"prov-urls\":{\"id\":\"prov-urls\",\"name\":\"Urls\",\"env\":[\"URLS_KEY\"],\"models\":{\"u1\":{\"id\":\"u1\",\"type\":\"chat\",\"name\":\"u1\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai/chat\"},\"base_url\":\"https://u1.example.com\"}}},\"u2\":{\"id\":\"u2\",\"type\":\"chat\",\"name\":\"u2\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai/chat\"},\"base_url\":\"https://u1.example.com\"}}},\"u3\":{\"id\":\"u3\",\"type\":\"chat\",\"name\":\"u3\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai/chat\"},\"base_url\":\"https://u2.example.com\"}}}}},\"prov-partial-url\":{\"id\":\"prov-partial-url\",\"name\":\"Partial\",\"env\":[],\"models\":{\"p1\":{\"id\":\"p1\",\"type\":\"chat\",\"name\":\"p1\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai/chat\"},\"base_url\":\"https://p.example.com\"}}},\"p2\":{\"id\":\"p2\",\"type\":\"chat\",\"name\":\"p2\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai/chat\"}}}}}},\"google-vertex\":{\"id\":\"google-vertex\",\"name\":\"Vertex\",\"env\":[],\"models\":{\"gv1\":{\"id\":\"gv1\",\"type\":\"chat\",\"name\":\"gv1\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/google/chat\"}},\"responses\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/google/responses\"}}},\"recommended_api\":\"responses\"}}},\"prov-rec\":{\"id\":\"prov-rec\",\"name\":\"Rec\",\"env\":[],\"models\":{\"r1\":{\"id\":\"r1\",\"type\":\"chat\",\"name\":\"r1\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/google/chat\"}},\"responses\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/google/responses\"}}},\"recommended_api\":\"responses\"}}},\"openai-codex\":{\"id\":\"openai-codex\",\"name\":\"Codex\",\"env\":[],\"models\":{\"c1\":{\"id\":\"c1\",\"type\":\"chat\",\"name\":\"c1\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":1},\"output\":{\"price\":1}}}}}},\"prov-empty\":{\"id\":\"prov-empty\",\"name\":\"Empty\",\"env\":[],\"models\":{\"e1\":{\"id\":\"e1\",\"type\":\"chat\",\"name\":\"E1\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}}}}}}"
let text_cat_dup = "{\"prov-dup\":{\"id\":\"prov-dup\",\"name\":\"First\",\"env\":[],\"models\":{\"d1\":{\"id\":\"d1\",\"type\":\"chat\",\"name\":\"d1\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":1},\"output\":{\"price\":1}}}}}},\"prov-dup\":{\"id\":\"prov-dup\",\"name\":\"Second\",\"env\":[],\"models\":{\"d2\":{\"id\":\"d2\",\"type\":\"chat\",\"name\":\"d2\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":2},\"output\":{\"price\":2}}}}}}}"
let text_cat_c = "{\"v1prov\":{\"id\":\"v1prov\",\"name\":\"V1\",\"env\":[\"V1_KEY\"],\"npm\":\"@ai-sdk/openai\",\"api\":\"https://v1.example.com\",\"models\":{\"m1\":{\"id\":\"m1\",\"name\":\"M1\",\"release_date\":\"2025-01-01\",\"tool_call\":false,\"reasoning\":true,\"temperature\":true,\"cost\":{\"input\":1.5,\"output\":2.5,\"cache_read\":0.1},\"limit\":{\"context\":100,\"output\":50},\"family\":\"vfam\",\"status\":\"beta\"},\"m2\":{\"id\":\"m2\",\"name\":\"M2\",\"release_date\":\"2025-02-01\",\"provider\":{\"npm\":\"@ai-sdk/anthropic\",\"api\":\"https://alt.example.com\"},\"cost\":{\"output\":3}},\"m3\":{\"id\":\"m3\",\"name\":\"M3\"},\"m4\":{\"id\":\"m4\",\"name\":\"M4\",\"release_date\":\"2025-03-01\",\"type\":\"speech\",\"cost\":{\"input\":1,\"output\":1}}}}}"
let text_cat_d = "{\"noenv\":{\"id\":\"noenv\",\"name\":\"NoEnv\",\"models\":{\"x1\":{\"id\":\"x1\",\"type\":\"chat\",\"name\":\"x1\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}}}}},\"badmodels\":{\"id\":\"badmodels\",\"name\":\"Bad\",\"env\":[],\"models\":[1,2]},\"mixed\":{\"id\":\"mixed\",\"name\":\"Mixed\",\"env\":[],\"models\":{\"ok1\":{\"id\":\"ok1\",\"type\":\"chat\",\"name\":\"ok1\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":1},\"output\":{\"price\":1}}}},\"nomod\":{\"id\":\"nomod\",\"type\":\"chat\",\"name\":\"NoMod\",\"release_date\":\"2025-01-01\",\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai/chat\"}}}},\"weirdtype\":{\"id\":\"weirdtype\",\"type\":\"weird\",\"name\":\"weirdtype\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}}},\"badapi\":{\"id\":\"badapi\",\"type\":\"chat\",\"name\":\"badapi\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":\"x\"},\"badmod\":{\"id\":\"badmod\",\"type\":\"chat\",\"name\":\"badmod\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[1],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}}},\"notools\":{\"id\":\"notools\",\"type\":\"chat\",\"name\":\"NoTools\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai/chat\"}}}},\"noreason\":{\"id\":\"noreason\",\"type\":\"chat\",\"name\":\"NoReason\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai/chat\"}}}},\"badrelease\":{\"id\":\"badrelease\",\"type\":\"chat\",\"name\":\"badrelease\",\"release_date\":20250101,\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}}}}}}"
let text_cat_f = "{\"prov-mult\":{\"id\":\"prov-mult\",\"name\":\"Mult\",\"env\":[],\"models\":{\"mult-lt\":{\"id\":\"mult-lt\",\"type\":\"chat\",\"name\":\"mult-lt\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":4},\"output\":{\"price\":8}},\"multipliers\":[{\"when\":{\"date\":{\"lt\":\"2999-01-01\"}},\"factor\":0.5}]}},\"mult-lte-leap\":{\"id\":\"mult-lte-leap\",\"type\":\"chat\",\"name\":\"mult-lte-leap\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":4},\"output\":{\"price\":8}},\"multipliers\":[{\"when\":{\"date\":{\"lte\":\"2024-02-28\"}},\"factor\":0.25}]}},\"mult-gt\":{\"id\":\"mult-gt\",\"type\":\"chat\",\"name\":\"mult-gt\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":4},\"output\":{\"price\":8}},\"multipliers\":[{\"when\":{\"date\":{\"gt\":\"2999-01-01\"}},\"factor\":2}]}},\"mult-objfactor\":{\"id\":\"mult-objfactor\",\"type\":\"chat\",\"name\":\"mult-objfactor\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":4},\"output\":{\"price\":8}},\"multipliers\":[{\"when\":{\"date\":{\"lt\":\"2999-01-01\"}},\"factor\":{\"text\":{\"input\":{\"price\":0.1},\"output\":{\"price\":0.2},\"cache\":{\"read\":0.3,\"write\":0.4}}}}]}},\"mult-firstval\":{\"id\":\"mult-firstval\",\"type\":\"chat\",\"name\":\"mult-firstval\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":4},\"output\":{\"price\":8}},\"multipliers\":[{\"when\":{\"date\":{\"lt\":\"2999-01-01\"}},\"factor\":{\"a\":0.5}}]}},\"mult-invalid\":{\"id\":\"mult-invalid\",\"type\":\"chat\",\"name\":\"mult-invalid\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":4},\"output\":{\"price\":8}},\"multipliers\":[{\"when\":{\"date\":{\"lt\":\"2999-01-01\"}},\"factor\":\"x\"}]}},\"mult-extrawhen\":{\"id\":\"mult-extrawhen\",\"type\":\"chat\",\"name\":\"mult-extrawhen\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":4},\"output\":{\"price\":8}},\"multipliers\":[{\"when\":{\"date\":{\"lt\":\"2999-01-01\"},\"tier\":\"x\"},\"factor\":0.5}]}},\"mult-baddate\":{\"id\":\"mult-baddate\",\"type\":\"chat\",\"name\":\"mult-baddate\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":4},\"output\":{\"price\":8}},\"multipliers\":[{\"when\":{\"date\":{\"lt\":5}},\"factor\":0.5}]}},\"mult-round\":{\"id\":\"mult-round\",\"type\":\"chat\",\"name\":\"mult-round\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":3},\"output\":{\"price\":3}},\"multipliers\":[{\"when\":{\"date\":{\"lt\":\"2999-01-01\"}},\"factor\":0.333333333333}]}},\"mult-two\":{\"id\":\"mult-two\",\"type\":\"chat\",\"name\":\"mult-two\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":4},\"output\":{\"price\":8}},\"multipliers\":[{\"when\":{\"date\":{\"lt\":\"2999-01-01\"}},\"factor\":0.5},{\"when\":{\"date\":{\"gte\":\"2000-01-01\"}},\"factor\":0.25}]}},\"mult-lte-1970\":{\"id\":\"mult-lte-1970\",\"type\":\"chat\",\"name\":\"mult-lte-1970\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":4},\"output\":{\"price\":8}},\"multipliers\":[{\"when\":{\"date\":{\"lte\":\"1970-01-01\"}},\"factor\":0.5}]}},\"mult-lte-1969\":{\"id\":\"mult-lte-1969\",\"type\":\"chat\",\"name\":\"mult-lte-1969\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":4},\"output\":{\"price\":8}},\"multipliers\":[{\"when\":{\"date\":{\"lte\":\"1969-12-31\"}},\"factor\":0.5}]}},\"mult-lte-9999\":{\"id\":\"mult-lte-9999\",\"type\":\"chat\",\"name\":\"mult-lte-9999\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":4},\"output\":{\"price\":8}},\"multipliers\":[{\"when\":{\"date\":{\"lte\":\"9999-12-31\"}},\"factor\":0.5}]}},\"mult-lte-bad\":{\"id\":\"mult-lte-bad\",\"type\":\"chat\",\"name\":\"mult-lte-bad\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":4},\"output\":{\"price\":8}},\"multipliers\":[{\"when\":{\"date\":{\"lte\":\"2024-13-01\"}},\"factor\":0.5}]}},\"mult-lte-max\":{\"id\":\"mult-lte-max\",\"type\":\"chat\",\"name\":\"mult-lte-max\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":4},\"output\":{\"price\":8}},\"multipliers\":[{\"when\":{\"date\":{\"lte\":\"275760-09-13\"}},\"factor\":0.5}]}},\"mult-lte-maxm1\":{\"id\":\"mult-lte-maxm1\",\"type\":\"chat\",\"name\":\"mult-lte-maxm1\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":4},\"output\":{\"price\":8}},\"multipliers\":[{\"when\":{\"date\":{\"lte\":\"275760-09-12\"}},\"factor\":0.5}]}},\"mult-lte-garbage\":{\"id\":\"mult-lte-garbage\",\"type\":\"chat\",\"name\":\"mult-lte-garbage\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":4},\"output\":{\"price\":8}},\"multipliers\":[{\"when\":{\"date\":{\"lte\":\"garbage\"}},\"factor\":0.5}]}},\"mult-lt-leap\":{\"id\":\"mult-lt-leap\",\"type\":\"chat\",\"name\":\"mult-lt-leap\",\"release_date\":\"2025-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":4},\"output\":{\"price\":8}},\"multipliers\":[{\"when\":{\"date\":{\"lt\":\"2024-02-29\"}},\"factor\":0.5}]}}}}}"
let text_cat_dates = "{\"prov-dates\":{\"id\":\"prov-dates\",\"name\":\"Dates\",\"env\":[],\"models\":{\"d0\":{\"id\":\"d0\",\"type\":\"chat\",\"name\":\"d0\",\"release_date\":\"2024-02-29\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d1\":{\"id\":\"d1\",\"type\":\"chat\",\"name\":\"d1\",\"release_date\":\"2023-02-29\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d2\":{\"id\":\"d2\",\"type\":\"chat\",\"name\":\"d2\",\"release_date\":\"2024-13-40\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d3\":{\"id\":\"d3\",\"type\":\"chat\",\"name\":\"d3\",\"release_date\":\"0x7e8-1-5\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d4\":{\"id\":\"d4\",\"type\":\"chat\",\"name\":\"d4\",\"release_date\":\"2024/01/05\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d5\":{\"id\":\"d5\",\"type\":\"chat\",\"name\":\"d5\",\"release_date\":\"0001-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d6\":{\"id\":\"d6\",\"type\":\"chat\",\"name\":\"d6\",\"release_date\":\"9999-12-31\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d7\":{\"id\":\"d7\",\"type\":\"chat\",\"name\":\"d7\",\"release_date\":\"1970-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d8\":{\"id\":\"d8\",\"type\":\"chat\",\"name\":\"d8\",\"release_date\":\"1969-12-31\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d9\":{\"id\":\"d9\",\"type\":\"chat\",\"name\":\"d9\",\"release_date\":\"2024-00-10\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d10\":{\"id\":\"d10\",\"type\":\"chat\",\"name\":\"d10\",\"release_date\":\"2024-01-00\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d11\":{\"id\":\"d11\",\"type\":\"chat\",\"name\":\"d11\",\"release_date\":\"2024-+1-05\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d12\":{\"id\":\"d12\",\"type\":\"chat\",\"name\":\"d12\",\"release_date\":\"2024- 1-05\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d13\":{\"id\":\"d13\",\"type\":\"chat\",\"name\":\"d13\",\"release_date\":\"2_024-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d14\":{\"id\":\"d14\",\"type\":\"chat\",\"name\":\"d14\",\"release_date\":\"2024-1__0-05\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d15\":{\"id\":\"d15\",\"type\":\"chat\",\"name\":\"d15\",\"release_date\":\"2024-_1-05\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d16\":{\"id\":\"d16\",\"type\":\"chat\",\"name\":\"d16\",\"release_date\":\"2024-01-05x\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d17\":{\"id\":\"d17\",\"type\":\"chat\",\"name\":\"d17\",\"release_date\":\" 2024-01-05\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d18\":{\"id\":\"d18\",\"type\":\"chat\",\"name\":\"d18\",\"release_date\":\"2024-01-05 \",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}},\"d19\":{\"id\":\"d19\",\"type\":\"chat\",\"name\":\"d19\",\"release_date\":\"0o17-01-01\",\"modalities\":{\"input\":[\"text\"],\"output\":[\"text\"]},\"capabilities\":{\"tools\":{\"supported\":true},\"reasoning\":{\"supported\":false}},\"api\":{\"chat-completions\":{\"sdk\":{\"opencodeai\":\"@opencode/ai/providers/openai-compatible\"}}},\"cost\":{\"text\":{\"input\":{\"price\":0},\"output\":{\"price\":0}}}}}}}"
let text_cat_e = "[{\"info\":{\"id\":\"opencode\",\"name\":\"OpenCode\",\"activation\":\"enabled\",\"package\":\"@opencode/ai/providers/openai-compatible\",\"integrationID\":\"oc-int\",\"canonical\":\"oc-canon\",\"identity\":\"top-id\",\"experimental\":{\"identity\":\"exp-id\"},\"settings\":{\"apiKey\":\"sk-e\",\"supportsPromptCacheKey\":true,\"reasoningField\":\"rf\"},\"headers\":{\"X-A\":\"1\",\"X-B\":5,\"X-C\":\"3\"},\"body\":{\"b\":1},\"compatibility\":{\"supportsPromptCacheKey\":false}},\"models\":[{\"id\":\"e1\",\"modelID\":\"e1-alt\",\"providerID\":\"opencode\",\"canonical\":\"canon-e1\",\"type\":\"chat\",\"family\":\"\",\"name\":\"E1\",\"package\":\"@opencode/ai/providers/openai/chat\",\"settings\":{\"apiKey\":\"k1\",\"maxTokensField\":\"max_tokens\",\"mediaInput\":\"root\",\"z\":1},\"headers\":{\"H\":\"v\"},\"body\":[1,2],\"capabilities\":{\"tools\":true,\"freeform\":[\"lark\",\"bogus\"],\"input\":[\"text\",\"image\"],\"output\":[\"text\"],\"temperature\":false},\"compatibility\":{\"supportsEffortUpdates\":true,\"supportsThinkingBlockBinding\":true,\"supportsAsyncTools\":true,\"supportsSystemUpdates\":true,\"reasoningField\":\"rf2\"},\"variants\":[{\"id\":\"v1\",\"settings\":{\"a\":1},\"headers\":{\"X\":\"y\"},\"body\":{\"b\":2}},{\"id\":\"v2\"},{\"settings\":{}}],\"time\":{\"released\":1e999},\"cost\":[{\"input\":1,\"output\":2,\"cache\":{\"read\":0.5,\"write\":0.25},\"tier\":{\"type\":\"context\",\"size\":100}},{\"input\":\"x\",\"output\":2},{\"output\":2}],\"status\":\"beta\",\"enabled\":false,\"experimental\":{\"speed\":{\"base\":\"e0\",\"id\":\"fast\",\"faster\":true},\"promotion\":{\"factor\":0.5,\"until\":\"2999-01-01\"}},\"limit\":{\"context\":10,\"input\":5,\"output\":3}},{\"id\":\"e2\",\"providerID\":\"opencode\",\"name\":\"E2\"},{\"id\":\"e3\",\"providerID\":\"opencode\",\"name\":\"E3\",\"cost\":[{\"input\":0,\"output\":0}]},{\"name\":\"NoId\"}],\"environment\":[\"OPENCODE_API_KEY\"]},{\"info\":{\"id\":\"p2\",\"name\":\"P2\",\"activation\":\"weird\"},\"models\":[],\"environment\":[\"A\",\"B\",5]},{\"info\":{\"name\":\"NoId\"},\"models\":[],\"environment\":[]}]"
let text_dc_json = "[{\"providerID\":\"opencode\",\"modelID\":\"paid-pro\",\"cases\":[{\"date\":{\"lt\":\"2999-01-01\",\"gte\":\"2000-01-01\"},\"cost\":[{\"input\":9,\"output\":9}],\"promotion\":{\"factor\":0.9,\"until\":\"2999-01-01\"}},{\"cost\":[]}]},{\"providerID\":\"opencode\",\"modelID\":\"paid-pro\",\"cases\":[{\"cost\":[{\"input\":7,\"output\":7}]}]},{\"providerID\":\"other\",\"modelID\":\"paid-pro\",\"cases\":[{\"cost\":[{\"input\":5,\"output\":5}]}]}]"
let text_keys_json = "[{\"info\":{\"id\":\"opencode\",\"name\":\"OC\",\"settings\":{\"apiKey\":\"sk-real\"}},\"models\":[],\"environment\":[]},{\"info\":{\"id\":\"opencode\",\"name\":\"OC\",\"settings\":{\"apiKey\":\"public\"}},\"models\":[],\"environment\":[]},{\"info\":{\"id\":\"opencode\",\"name\":\"OC\",\"settings\":{\"apiKey\":\"\"}},\"models\":[],\"environment\":[]},{\"info\":{\"id\":\"opencode\",\"name\":\"OC\",\"settings\":{\"apiKey\":5}},\"models\":[],\"environment\":[]},{\"info\":{\"id\":\"opencode\",\"name\":\"OC\",\"settings\":{}},\"models\":[],\"environment\":[]},{\"info\":{\"id\":\"opencode\",\"name\":\"OC\"},\"models\":[],\"environment\":[]},{\"info\":{\"id\":\"opencode\",\"name\":\"OC\",\"settings\":{\"apiKey\":\"sk-real\"}},\"models\":[{\"id\":\"km\",\"providerID\":\"opencode\",\"name\":\"KM\",\"settings\":{\"apiKey\":\"sk-model\"}}],\"environment\":[]}]"
let dc_bad_list = [
  ("missing_fields", "[{\"providerID\":\"x\"}]");
  ("bad_cost", "[{\"providerID\":\"x\",\"modelID\":\"y\",\"cases\":[{\"cost\":[{\"input\":\"x\",\"output\":1}]}]}]");
  ("bad_date", "[{\"providerID\":\"x\",\"modelID\":\"y\",\"cases\":[{\"date\":{\"lt\":5},\"cost\":[]}]}]");
  ("bad_promo", "[{\"providerID\":\"x\",\"modelID\":\"y\",\"cases\":[{\"cost\":[],\"promotion\":{\"factor\":\"x\",\"until\":\"2999-01-01\"}}]}]");
  ("not_array", "{}");
  ("empty_cases", "[{\"providerID\":\"x\",\"modelID\":\"y\",\"cases\":[]}]");
  ("case_no_cost", "[{\"providerID\":\"x\",\"modelID\":\"y\",\"cases\":[{}]}]");
  ("tier_bad", "[{\"providerID\":\"x\",\"modelID\":\"y\",\"cases\":[{\"cost\":[{\"input\":1,\"output\":2,\"tier\":{\"type\":\"context\",\"size\":\"z\"}}]}]}]");
]
let entry_bad_list = [
  ("ok", "{\"version\":\"1.0\",\"updatedAt\":5,\"digest\":\"d\",\"base\":\"[]\",\"dateCosts\":[],\"meta\":{\"updatedAt\":7,\"version\":\"9.9\"}}");
  ("no_dc", "{\"version\":\"1.0\",\"updatedAt\":5,\"digest\":\"d\",\"base\":\"[]\"}");
  ("dc_obj", "{\"version\":\"1.0\",\"updatedAt\":5,\"digest\":\"d\",\"base\":\"[]\",\"dateCosts\":{}}");
  ("bad_updated", "{\"version\":\"1.0\",\"updatedAt\":\"x\",\"digest\":\"d\",\"base\":\"[]\",\"dateCosts\":[]}");
  ("no_base", "{\"version\":\"1.0\",\"updatedAt\":5,\"digest\":\"d\",\"dateCosts\":[]}");
  ("no_version", "{\"updatedAt\":5,\"digest\":\"d\",\"base\":\"[]\",\"dateCosts\":[]}");
  ("meta_missing", "{\"version\":\"1.0\",\"updatedAt\":5,\"digest\":\"d\",\"base\":\"[]\",\"dateCosts\":[]}");
]
let fetch_bad_list = [
  ("s304", 304, "garbage");
  ("s201", 201, "{}");
  ("s299", 299, "[]");
  ("s300", 300, "{}");
  ("s199", 199, "{}");
  ("s404", 404, "{}");
  ("s500", 500, "{}");
  ("s0", 0, "{}");
  ("sneg", -1, "{}");
  ("empty_obj", 200, "{}");
  ("empty_arr", 200, "[]");
  ("null_body", 200, "null");
  ("num_body", 200, "5");
  ("str_body", 200, "\"x\"");
  ("empty_body", 200, "");
  ("lbrace", 200, "{");
  ("bad_value", 200, "{\"a\":}");
  ("trailing_comma", 200, "{\"a\":1,}");
  ("span_bad", 200, "{\"a\":tru}");
  ("leading_zero", 200, "{\"a\":01}");
  ("trailing_garbage", 200, "{\"a\":1} garbage");
  ("bad_unicode", 200, "{\"a\":\"\\u00zz\"}");
  ("bad_escape", 200, "{\"a\":\"\\q\"}");
  ("ctrl_char", 200, "{\"a\":\"x\ty\"}");
  ("missing_comma", 200, "{\"a\":1 \"b\":2}");
  ("bare_key", 200, "{a:1}");
  ("unterminated_str", 200, "{\"a\":\"x}");
  ("unterminated_comment", 200, "/* xx");
  ("bad_literal", 200, "{\"a\":nul}");
  ("plus_num", 200, "{\"a\":+1}");
  ("dot_num", 200, "{\"a\":.5}");
  ("exp_num", 200, "{\"a\":1e}");
  ("arr_missing_comma", 200, "[1 2]");
  ("deep", 200, String.make 513 '[' ^ String.make 513 ']');
  ("deep_ok", 200, String.make 100 '[' ^ String.make 100 ']');
  ("comments", 200, "{/*c*/\"p\":{\"id\":\"p\",\"name\":\"P\",\"env\":[],\"models\":{}},//x
}");
  ("bom", 200, "\xef\xbb\xbf" ^ "{}");
  ("dup_in_provider", 200, "{\"p\":{\"id\":\"p\",\"name\":\"First\",\"name\":\"Second\",\"env\":[],\"models\":{}}}");
  ("key_escapes", 200, "{\"p\\u0061\":{\"id\":\"pa\",\"name\":\"PA\",\"env\":[],\"models\":{}}}");
]
(* Differential oracle for sla/crates/free_models: drives the real
   lib/free_models.ml (with lib/models_catalog.ml replaced by the
   verbatim-extraction stub in models_catalog_stub.ml and Service by
   service_stub.ml) and prints one fact per line. The SLA harness
   prints the same lines; the runner diffs them.

   Clock note: free_models reads the host UTC day through
   Models_catalog.utc_day. Every dated case below uses ranges that
   give the same result for any today in 2020..2998, and the SLA
   harness passes today = "2026-12-20". *)

module MC = Models_catalog
module FM = Free_models

let today = "2026-12-20"
let bits f = Printf.sprintf "%016Lx" (Int64.bits_of_float f)
let b01 b = if b then "1" else "0"
let opt_s = function None -> "-" | Some s -> s
let opt_b = function None -> "-" | Some b -> b01 b
let opt_i = function None -> "-" | Some i -> string_of_int i
let csv l = String.concat "," l
let opt_csv = function None -> "-" | Some l -> csv l
let opt_json = function None -> "-" | Some j -> Json.to_string j

let headers_s = function
  | None -> "-"
  | Some hs -> String.concat ";" (List.map (fun (k, v) -> k ^ "=" ^ v) hs)

let cost_s (c : MC.cost) =
  Printf.sprintf "%s:%s,%s,%s,%s" (opt_i c.tier_size) (bits c.input)
    (bits c.output) (bits c.cache_read) (bits c.cache_write)

let costs_s cs = String.concat ";" (List.map cost_s cs)

let variant_s (v : MC.variant) =
  Printf.sprintf "%s:%s:%s:%s" v.id (opt_json v.settings) (headers_s v.headers)
    (opt_json v.body)

let model_line (m : MC.model_info) =
  let caps = m.capabilities in
  let speed_s =
    match m.speed with
    | None -> "-"
    | Some (base, id, faster) -> base ^ "," ^ id ^ "," ^ b01 faster
  in
  let promo_s =
    match m.promotion with
    | None -> "-"
    | Some (factor, until) -> bits factor ^ "," ^ until
  in
  Printf.sprintf
    "MODEL %s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s"
    m.provider_id m.id m.model_id m.type_ m.name (opt_s m.family)
    (opt_s m.canonical) (opt_s m.package) m.status (b01 m.enabled)
    (bits m.released) (costs_s m.cost) (b01 caps.tools) (csv caps.input)
    (csv caps.output) (opt_b caps.temperature) (opt_b caps.reasoning_updates)
    (opt_b caps.reasoning_block_binding) (opt_b caps.tools_async)
    (opt_csv caps.tools_freeform) (csv caps.tools_updates)
    (opt_b caps.system_updates) speed_s promo_s
    (string_of_int m.limit_context ^ "," ^ opt_i m.limit_input ^ ","
   ^ string_of_int m.limit_output)
    (opt_json m.settings) (headers_s m.headers) (opt_json m.body)
    (String.concat ";" (List.map variant_s m.variants))

let print_catalog catalog =
  Printf.printf "CATALOG %d\n" (List.length catalog);
  List.iter
    (fun (s : MC.snapshot) ->
      let p = s.provider in
      Printf.printf "SNAP %s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s\n" p.id p.name
        (match p.activation with MC.Auto -> "auto" | MC.Enabled -> "enabled" | MC.Disabled -> "disabled")
        p.package (opt_s p.integration_id) (opt_s p.canonical)
        (opt_s p.identity) (csv s.environment) (opt_json p.settings)
        (headers_s p.headers) (opt_json p.body);
      List.iter (fun m -> print_endline (model_line m)) s.models;
      print_endline "ENDSNAP")
    catalog;
  print_endline "ENDCATALOG"

let print_catjson catalog =
  Printf.printf "CATJSON %s\n" (Json.to_string (MC.catalog_to_json catalog))

let env_of pairs name = List.assoc_opt name pairs

let print_fetch label status body etag =
  match FM.decode_fetch_response { FM.status; etag; body } with
  | Error e -> Printf.printf "FETCH %s error %s\n" label e
  | Ok FM.Not_modified -> Printf.printf "FETCH %s not_modified\n" label
  | Ok FM.Empty_catalog -> Printf.printf "FETCH %s empty\n" label
  | Ok (FM.Updated u) ->
      Printf.printf "FETCH %s updated digest=%s etag=%s\n" label u.digest
        (opt_s u.etag);
      Printf.printf "DCJSON %s\n" (Json.to_string (MC.date_costs_to_json u.date_costs));
      print_catalog u.catalog;
      print_catjson u.catalog;
      let applied = MC.apply_date_costs ~today u.catalog u.date_costs in
      print_endline "APPLIED";
      print_catjson applied

let catalog_of_text body =
  match FM.decode_fetch_response { FM.status = 200; etag = None; body } with
  | Ok (FM.Updated u) -> (u.catalog, u.date_costs, u.digest)
  | _ -> failwith "expected updated"

let print_ids label models =
  Printf.printf "%s %s\n" label
    (csv (List.map (fun (m : MC.model_info) -> m.provider_id ^ "/" ^ m.id) models))

let access_s = function
  | FM.Has_key -> "has_key"
  | FM.Signed_out_free -> "signed_out_free"
  | FM.Free_disabled -> "free_disabled"

let () =
  (* ---- constants ---- *)
  Printf.printf "CONST %s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%s|%d\n" FM.provider_id
    FM.go_provider_id FM.provider_name FM.provider_doc (csv FM.environment)
    FM.plugin_id FM.models_dev_plugin_id FM.public_api_key FM.disable_env_name
    FM.default_source FM.catalog_path (FM.catalog_url ()) FM.cache_ttl_ms;
  Printf.printf "PREFERRED %s\n" (csv FM.preferred_free);
  Printf.printf "AUTH %s\n"
    (String.concat ";"
       (List.map
          (fun (a : FM.auth_method) -> opt_s a.id ^ ":" ^ a.type_ ^ ":" ^ a.label)
          FM.auth_methods));
  let d = FM.provider_definition in
  Printf.printf "DEFINITION %s|%s|%s|%s|%s|%d\n" d.id d.name d.doc
    (csv d.environment) d.plugin_id (List.length d.auth_methods);
  Printf.printf "CACHEKEYS %s|%s|%s|%s\n" (FM.cache_key MC.default_source)
    (FM.cache_key "https://mirror.example.com") (FM.cache_meta_key MC.default_source)
    (FM.cache_meta_key "https://mirror.example.com");

  (* ---- digests ---- *)
  List.iter
    (fun s -> Printf.printf "SHA256 %d %s\n" (String.length s) (FM.body_digest s))
    [ ""; "a"; "abc"; String.make 56 'x'; String.make 64 'y'; String.make 1000 'a';
      "The quick brown fox jumps over the lazy dog" ];
  List.iter
    (fun s -> Printf.printf "SHA1 %s\n" (Service.sha1_hex s))
    [ "abc"; "https://mirror.example.com"; "" ];

  (* ---- json_number ---- *)
  List.iter
    (fun f -> Printf.printf "JSONNUM %s %s\n" (bits f) (Json.to_string (MC.json_number f)))
    [ 0.0; -0.0; 1.0; -1.0; 0.5; 0.1; 1e21; 1e15; 9007199254740991.0;
      9007199254740992.0; 0.000003; 123456789.123456789; 1e-7; 123.456e10;
      2.5; -1234.5678; 100.0; 0.0001; 0.00001; 123456789012345.0;
      5e-324; 1.7976931348623157e308; 3.141592653589793; 1e16; 1e17;
      999999999999999.0; 4503599627370496.5 ];
  List.iter
    (fun b ->
      let f = Int64.float_of_bits b in
      Printf.printf "JSONNUM %s %s\n" (bits f) (Json.to_string (MC.json_number f)))
    [ 0x7FF0000000000000L; 0xFFF0000000000000L; 0x7FF8000000000000L; 1L; 2L;
      0x000FFFFFFFFFFFFFL; 0x0010000000000000L ];

  (* ---- disable flag ---- *)
  List.iter
    (fun v ->
      Printf.printf "DISABLE %s %s %s\n" (opt_s v)
        (b01 (FM.disable_free_of_value v))
        (b01 (FM.disable_free ~getenv:(env_of (match v with None -> [] | Some x -> [ (FM.disable_env_name, x) ])))))
    [ None; Some "1"; Some "true"; Some "TRUE"; Some " true"; Some "0";
      Some "yes"; Some "TrUe"; Some ""; Some "TRUE " ];

  (* ---- catalog scenarios ---- *)
  print_fetch "cat_a" 200 text_cat_a (Some "etag-a");
  print_fetch "cat_b" 200 text_cat_b None;
  print_fetch "cat_dup" 200 text_cat_dup None;
  print_fetch "cat_c" 200 text_cat_c None;
  print_fetch "cat_d" 200 text_cat_d None;
  print_fetch "cat_f" 200 text_cat_f None;
  print_fetch "cat_dates" 200 text_cat_dates None;

  (* ---- fetch statuses and malformed bodies ---- *)
  List.iter
    (fun (label, status, body) -> print_fetch label status body None)
    fetch_bad_list;

  (* ---- access / apply matrix on cat_a ---- *)
  let catalog_a, date_costs_a, digest_a = catalog_of_text text_cat_a in
  let envs =
    [ ("e0", []); ("e1", [ ("OPENCODE_API_KEY", "sk-x") ]);
      ("e2", [ ("OPENCODE_API_KEY", "") ]);
      ("e3", [ (FM.disable_env_name, "1") ]);
      ("e4", [ (FM.disable_env_name, "TRUE"); ("OPENCODE_API_KEY", "sk-x") ]);
      ("e5", [ (FM.disable_env_name, " true") ]);
      ("e6", [ ("ANTHROPIC_API_KEY", "sk-a") ]) ]
  in
  List.iter
    (fun (label, pairs) ->
      let getenv = env_of pairs in
      List.iter
        (fun connected ->
          List.iter
            (fun extra ->
              Printf.printf "ACCESS %s c=%s x=%s %s ids=%s\n" label
                (b01 connected) (csv extra)
                (access_s (FM.access ~getenv ~connected catalog_a))
                (csv (FM.connected_ids ~connected extra));
              let available =
                FM.available_catalog ~getenv ~connected ~connected_ids:extra catalog_a
              in
              print_catjson available;
              print_ids "AVAILABLE" (MC.available_models available);
              print_ids "AVAILABLE_FREE"
                (FM.available_free_models ~getenv ~connected ~connected_ids:extra catalog_a);
              print_ids "AVAILABLE_TYPES"
                (MC.available_of_types available [ "chat"; "image"; "speech"; "realtime"; "embedding" ]);
              print_ids "AVAILABLE_TYPES_EMPTY" (MC.available_of_types available []);
              Printf.printf "DEFAULT %s\n"
                (match FM.default_model ~getenv ~connected ~connected_ids:extra
                         ~configured:None ~recent:None catalog_a with
                 | None -> "-"
                 | Some m -> m.provider_id ^ "/" ^ m.id))
            [ []; [ "anthropic" ]; [ "opencode" ] ])
        [ false; true ])
    envs;
  let getenv1 = env_of [ ("OPENCODE_API_KEY", "sk-x") ] in
  print_endline "PREPARE_E1";
  print_catjson (FM.prepare ~getenv:getenv1 ~connected:false catalog_a);
  print_endline "PREPARE_E0_CONN";
  print_catjson (FM.prepare ~getenv:(env_of []) ~connected:true catalog_a);
  print_endline "APPLY_PROVIDER";
  print_catjson (FM.apply_provider ~getenv:getenv1 ~connected:false catalog_a);
  print_endline "APPLY_MODELS";
  print_catjson (FM.apply_models ~getenv:getenv1 ~connected:false catalog_a);
  print_endline "APPLY_DISABLE_E3";
  print_catjson (FM.apply_disable_free ~getenv:(env_of [ (FM.disable_env_name, "1") ]) catalog_a);
  print_endline "APPLY_DISABLE_E0";
  print_catjson (FM.apply_disable_free ~getenv:(env_of []) catalog_a);

  (* default_model variants *)
  List.iter
    (fun (label, configured, recent) ->
      Printf.printf "DEFAULT %s %s\n" label
        (match FM.default_model ~getenv:getenv1 ~connected:false ~connected_ids:[]
                 ~configured ~recent catalog_a with
         | None -> "-"
         | Some m -> m.provider_id ^ "/" ^ m.id))
    [ ("cfg_paid", Some { Model_ref.provider_id = "opencode"; model_id = "paid-pro"; variant = None }, None);
      ("cfg_big", Some { Model_ref.provider_id = "opencode"; model_id = "big-pickle"; variant = None }, None);
      ("cfg_missing", Some { Model_ref.provider_id = "opencode"; model_id = "nope"; variant = None }, None);
      ("cfg_image", Some { Model_ref.provider_id = "opencode"; model_id = "image-model"; variant = None }, None);
      ("cfg_deprecated", Some { Model_ref.provider_id = "opencode"; model_id = "deprecated-free"; variant = None }, None);
      ("cfg_anthropic", Some { Model_ref.provider_id = "anthropic"; model_id = "claude-x"; variant = None }, None);
      ("recent_zeta", None, Some ("opencode", "zeta-free"));
      ("recent_missing", None, Some ("opencode", "nope"));
      ("both", Some { Model_ref.provider_id = "opencode"; model_id = "nope"; variant = None }, Some ("opencode", "zeta-free")) ];

  List.iter
    (fun (m : MC.model_info) ->
      Printf.printf "MODELFLAGS %s/%s free=%s paid=%s oc=%s speed=%s text=%s\n"
        m.provider_id m.id (b01 (FM.is_free_model m)) (b01 (FM.has_paid_input m))
        (b01 (FM.is_opencode_model m)) (b01 (MC.speed_offered catalog_a m))
        (b01 (MC.supports_text m)))
    (List.concat_map (fun (s : MC.snapshot) -> s.models) catalog_a);

  (* ---- keys ---- *)
  let keys_catalog =
    match Json.parse text_keys_json
    with
    | Ok j -> MC.catalog_of_json j
    | Error _ -> failwith "keys parse"
  in
  Printf.printf "ENVKEY %s %s %s\n" (opt_s (FM.env_key ~getenv:getenv1))
    (opt_s (FM.env_key ~getenv:(env_of [])))
    (opt_s (FM.env_key ~getenv:(env_of [ ("OPENCODE_API_KEY", "") ])));
  List.iteri
    (fun i (s : MC.snapshot) ->
      Printf.printf "KEYS %d settings=%s provkey=%s modelkey=%s\n" i
        (opt_s (FM.settings_api_key s))
        (b01 (FM.provider_has_key ~getenv:getenv1 ~connected:false s))
        (b01 (FM.model_has_key ~getenv:getenv1 ~connected:false s));
      Printf.printf "KEYS %d conn provkey=%s modelkey=%s\n" i
        (b01 (FM.provider_has_key ~getenv:(env_of []) ~connected:true s))
        (b01 (FM.model_has_key ~getenv:(env_of []) ~connected:true s)))
    keys_catalog;
  List.iter
    (fun (label, settings) ->
      Printf.printf "WPK %s %s\n" label (opt_json (FM.with_public_api_key settings)))
    [ ("none", None);
      ("string", Some (Json.String "x"));
      ("dup", Some (Json.Object [ ("apiKey", Json.Number "1"); ("apiKey", Json.String "y"); ("other", Json.Number "2") ]));
      ("no_key", Some (Json.Object [ ("other", Json.Number "2") ]));
      ("empty_obj", Some (Json.Object []));
      ("array", Some (Json.Array []));
      ("null", Some Json.Null) ];

  (* ---- cache entry + refresh ---- *)
  let entry =
    MC.make_cache_entry ~date_costs:date_costs_a ~updated_at:1000.0 ~version:"1.0"
      ~digest:(Some digest_a) ~etag:(Some "e1") catalog_a
  in
  Printf.printf "ENTRY %s\n" (Json.to_string (MC.cache_entry_to_json entry));
  (match MC.cache_entry_of_json (MC.cache_entry_to_json entry) with
   | None -> print_endline "ENTRY_RT none"
   | Some e ->
       Printf.printf "ENTRY_RT %s|%s|%s|%s|%s\n" (bits e.meta.updated_at) e.version
         (opt_s e.meta.digest) (opt_s e.meta.etag) (opt_s e.meta.version);
       Printf.printf "ENTRY_RT_BASE %s\n" e.base;
       Printf.printf "ENTRY_RT_DC %s\n" (Json.to_string e.date_costs));
  let catalog_b, date_costs_b, digest_b = catalog_of_text text_cat_b in
  let updated_b =
    FM.Updated { catalog = catalog_b; date_costs = date_costs_b; etag = Some "e9"; digest = digest_b }
  in
  let updated_same =
    FM.Updated { catalog = catalog_a; date_costs = date_costs_a; etag = Some "e2"; digest = digest_a }
  in
  let updated_same_noetag =
    FM.Updated { catalog = catalog_a; date_costs = date_costs_a; etag = None; digest = digest_a }
  in
  let print_refresh label stored outcome =
    let r = FM.apply_refresh ~now_ms:2000.0 ~app_version:"1.0" ~stored outcome in
    Printf.printf "REFRESH %s refreshed=%s\n" label (b01 r.refreshed);
    (match r.catalog with
     | None -> print_endline "REFRESH_CATALOG none"
     | Some c -> print_catjson c);
    (match r.entry with
     | None -> print_endline "REFRESH_ENTRY none"
     | Some e -> Printf.printf "REFRESH_ENTRY %s\n" (Json.to_string (MC.cache_entry_to_json e)))
  in
  print_refresh "empty_stored" (Some entry) FM.Empty_catalog;
  print_refresh "empty_none" None FM.Empty_catalog;
  print_refresh "notmod_stored" (Some entry) FM.Not_modified;
  print_refresh "notmod_none" None FM.Not_modified;
  print_refresh "same_digest" (Some entry) updated_same;
  print_refresh "same_digest_noetag" (Some entry) updated_same_noetag;
  print_refresh "changed" (Some entry) updated_b;
  print_refresh "changed_none" None updated_b;
  let corrupt_entry = { entry with base = "not json" } in
  print_refresh "empty_corrupt" (Some corrupt_entry) FM.Empty_catalog;
  print_refresh "notmod_corrupt" (Some corrupt_entry) FM.Not_modified;
  print_refresh "same_corrupt" (Some corrupt_entry) updated_same;
  (match MC.catalog_of_cache_entry ~today entry with
   | None -> print_endline "COCE none"
   | Some c -> print_endline "COCE"; print_catjson c);
  (match MC.catalog_of_cache_entry ~today corrupt_entry with
   | None -> print_endline "COCE_CORRUPT none"
   | Some _ -> print_endline "COCE_CORRUPT some");
  let entry_dc_json =
    { entry with
      date_costs =
        Json.Array
          [ Json.Object
              [ ("providerID", Json.String "opencode"); ("modelID", Json.String "paid-pro");
                ("cases",
                 Json.Array
                   [ Json.Object
                       [ ("date", Json.Object [ ("lt", Json.String "2999-01-01") ]);
                         ("cost", Json.Array [ Json.Object [ ("input", Json.Number "9"); ("output", Json.Number "9") ] ]);
                         ("promotion", Json.Object [ ("factor", Json.Number "0.9"); ("until", Json.String "2999-01-01") ]) ] ]) ] ] }
  in
  (match MC.catalog_of_cache_entry ~today entry_dc_json with
   | None -> print_endline "COCE_DC none"
   | Some c -> print_endline "COCE_DC"; print_catjson c);
  let meta = entry.meta in
  List.iter
    (fun (label, now, force, version, stored) ->
      Printf.printf "SHOULD %s %s\n" label
        (b01 (FM.should_refresh ~now_ms:now ~force ~app_version:version stored)))
    [ ("exact_ttl", 1000.0 +. float_of_int FM.cache_ttl_ms, false, "1.0", Some meta);
      ("before_ttl", 1000.0 +. float_of_int FM.cache_ttl_ms -. 1.0, false, "1.0", Some meta);
      ("after_ttl", 1000.0 +. float_of_int FM.cache_ttl_ms +. 1.0, false, "1.0", Some meta);
      ("version_diff", 1000.0, false, "2.0", Some meta);
      ("force", 1000.0, true, "1.0", Some meta);
      ("none_stored", 1000.0, false, "1.0", None);
      ("meta_nover", 1000.0, false, "1.0", Some { meta with version = None });
      ("meta_ver2", 1000.0, false, "2.0", Some { meta with version = Some "2.0" }) ];
  List.iter
    (fun (label, force, stored) ->
      Printf.printf "REVAL %s %s\n" label (opt_s (FM.revalidate_etag ~force stored)))
    [ ("normal", false, Some meta); ("force", true, Some meta);
      ("none", false, None);
      ("no_digest", false, Some { meta with digest = None });
      ("no_etag", false, Some { meta with etag = None }) ];

  (* ---- date_costs JSON ---- *)
  (match Json.parse text_dc_json with
   | Error _ -> print_endline "DC parse error"
   | Ok j ->
       (match MC.date_costs_of_json j with
        | None -> print_endline "DC none"
        | Some dcs ->
            Printf.printf "DC_RT %s\n" (Json.to_string (MC.date_costs_to_json dcs));
            let applied = MC.apply_date_costs ~today catalog_a dcs in
            List.iter
              (fun (s : MC.snapshot) ->
                List.iter
                  (fun (m : MC.model_info) ->
                    if m.id = "paid-pro" then print_endline (model_line m))
                  s.models)
              applied));
  List.iter
    (fun (label, text) ->
      match Json.parse text with
      | Error e -> Printf.printf "DCBAD %s parse %s\n" label (Json.error_to_string e)
      | Ok j ->
          Printf.printf "DCBAD %s %s\n" label
            (match MC.date_costs_of_json j with None -> "none" | Some _ -> "some"))
    dc_bad_list;

  (* ---- cache JSON catalog round trip ---- *)
  (match Json.parse text_cat_e with
   | Error e -> Printf.printf "CATE parse %s\n" (Json.error_to_string e)
   | Ok j ->
       let cat = MC.catalog_of_json j in
       print_endline "CATE";
       print_catalog cat;
       print_catjson cat;
       let rt = MC.catalog_of_json (MC.catalog_to_json cat) in
       print_endline "CATE_RT";
       print_catalog rt;
       print_catjson rt);
  (match Json.parse "{}" with
   | Ok j -> print_catalog (MC.catalog_of_json j)
   | Error _ -> ());

  (* ---- cache entry JSON failures ---- *)
  List.iter
    (fun (label, text) ->
      match Json.parse text with
      | Error _ -> Printf.printf "ENTRYBAD %s parse\n" label
      | Ok j ->
          Printf.printf "ENTRYBAD %s %s\n" label
            (match MC.cache_entry_of_json j with
             | None -> "none"
             | Some e -> "some " ^ e.version ^ " " ^ opt_s e.meta.version))
    entry_bad_list;

  (* ---- populate ---- *)
  for i = 0 to 31 do
    let get b = i land b <> 0 in
    Printf.printf "POP %d %s\n" i
      (match FM.choose_populate ~file:(get 1) ~pending:(get 2) ~cache:(get 4)
               ~bundled:(get 8) ~fetch_enabled:(get 16) with
       | FM.File_catalog -> "file"
       | FM.Pending_refresh -> "pending"
       | FM.Cache -> "cache"
       | FM.Bundled_snapshot -> "bundled"
       | FM.Fetch -> "fetch"
       | FM.Empty -> "empty")
  done;

  (* ---- url / request ---- *)
  Printf.printf "URL %s|%s|%s|%s\n" (FM.catalog_url ())
    (FM.catalog_url ~source:"https://mirror.example.com/x" ())
    (opt_s (FM.fallback_url ()))
    (opt_s (FM.fallback_url ~source:"https://mirror.example.com/x" ()));
  List.iter
    (fun etag ->
      let r = FM.fetch_request ~user_agent:"ua-test" ?etag () in
      Printf.printf "REQ %s %s %s\n" (opt_s etag) r.url (headers_s (Some r.headers)))
    [ None; Some "e1" ];

  (* ---- manual catalog: NaN prefer_free, speed, supports_text ---- *)
  let nan = Int64.float_of_bits 0x7FF8000000000000L in
  let mk id released cost_input enabled input speed =
    { (MC.empty_model "opencode" id) with
      released; enabled; speed;
      capabilities = { (MC.empty_model "opencode" id).capabilities with input };
      cost = [ { MC.tier_size = None; input = cost_input; output = 0.0; cache_read = 0.0; cache_write = 0.0 } ] }
  in
  let manual : MC.catalog =
    [ { MC.provider = { (MC.empty_provider "opencode") with name = "OC"; package = "pkg" };
        environment = [];
        models =
          [ mk "big-pickle" 2000.0 nan true [ "text" ] None;
            mk "plain-free" 3000.0 0.0 true [ "text" ] None;
            mk "audio-only" 4000.0 0.0 true [ "audio" ] None;
            mk "fast-x" 5000.0 0.0 true [ "text" ] (Some ("base-x", "fast", true));
            mk "base-x" 1000.0 0.0 false [ "text" ] None;
            mk "fast-y" 6000.0 0.0 true [ "text" ] (Some ("plain-free", "fast", true));
            mk "nan-released" nan 0.0 true [ "text" ] None ] } ]
  in
  print_ids "MANUAL_AVAILABLE" (MC.available_models manual);
  print_ids "MANUAL_FREE"
    (FM.available_free_models ~getenv:(env_of []) ~connected:false ~connected_ids:[] manual);
  Printf.printf "MANUAL_DEFAULT %s\n"
    (match FM.default_model ~getenv:(env_of []) ~connected:false ~connected_ids:[]
             ~configured:None ~recent:None manual with
     | None -> "-"
     | Some m -> m.provider_id ^ "/" ^ m.id);
  List.iter
    (fun (m : MC.model_info) ->
      Printf.printf "MANUALFLAGS %s free=%s paid=%s speed=%s text=%s\n" m.id
        (b01 (FM.is_free_model m)) (b01 (FM.has_paid_input m))
        (b01 (MC.speed_offered manual m)) (b01 (MC.supports_text m)))
    (List.hd manual).models;
  print_endline "DONE"
