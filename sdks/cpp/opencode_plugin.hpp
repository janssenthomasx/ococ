// opencode plugin SDK for C++ (single header, C++17).
//
// A plugin is an executable named server and/or tui speaking
// NDJSON on stdin/stdout (see ../README.md). This header
// wraps the C SDK (../c/opencode_plugin.h, included with its
// implementation) in RAII + std::function types. Copy both
// headers keeping the ../c relative layout, or adjust the
// include path.
#pragma once

#define OC_PLUGIN_IMPLEMENTATION
#include "../c/opencode_plugin.h"

#include <cstring>
#include <functional>
#include <map>
#include <optional>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

namespace opencode {

// RAII JSON value. get()/at() return borrowed views (owning
// flag off); constructors and clone() own.
class Json {
 public:
  Json() : value_(oc_json_null()), owning_(true) {}
  explicit Json(oc_json *value, bool owning = true)
      : value_(value ? value : oc_json_null()), owning_(owning) {}
  Json(std::nullptr_t) : Json() {}
  Json(bool v) : value_(oc_json_bool(v)), owning_(true) {}
  Json(double v) : value_(oc_json_number(v)), owning_(true) {}
  Json(int v) : Json(static_cast<double>(v)) {}
  Json(const char *v) : value_(oc_json_string(v)), owning_(true) {}
  Json(const std::string &v) : Json(v.c_str()) {}
  ~Json() { if (owning_) oc_json_free(value_); }
  Json(const Json &other)
      : value_(oc_json_clone(other.value_)), owning_(true) {}
  Json(Json &&other) noexcept
      : value_(other.value_), owning_(other.owning_) {
    other.value_ = nullptr;
    other.owning_ = false;
  }
  Json &operator=(Json other) {
    std::swap(value_, other.value_);
    std::swap(owning_, other.owning_);
    return *this;
  }

  static Json array() { return Json(oc_json_array()); }
  static Json object() { return Json(oc_json_object()); }
  static Json parse(const std::string &text) {
    oc_json *v = oc_json_parse(text.c_str());
    if (!v) throw std::runtime_error("invalid JSON");
    return Json(v);
  }
  std::string stringify() const {
    char *text = oc_json_stringify(value_);
    std::string out(text);
    free(text);
    return out;
  }
  oc_json_type kind() const { return oc_json_kind(value_); }
  bool is_null() const { return kind() == OC_NULL; }
  std::optional<std::string> as_string() const {
    const char *s = oc_json_as_string(value_);
    if (!s) return std::nullopt;
    return std::string(s);
  }
  std::string string_or(const std::string &fallback = "") const {
    return as_string().value_or(fallback);
  }
  double as_number() const { return oc_json_as_number(value_); }
  bool as_bool() const { return oc_json_as_bool(value_); }
  size_t size() const { return oc_json_len(value_); }
  Json get(const std::string &key) const {
    oc_json *v = oc_json_get(value_, key.c_str());
    return v ? Json(v, false) : Json();
  }
  Json at(size_t index) const {
    oc_json *v = oc_json_at(value_, index);
    return v ? Json(v, false) : Json();
  }
  void set(const std::string &key, Json value) {
    oc_json_set(value_, key.c_str(), value.release());
  }
  void push(Json value) { oc_json_push(value_, value.release()); }
  Json clone() const { return Json(oc_json_clone(value_)); }
  oc_json *release() {
    oc_json *v = owning_ ? value_ : oc_json_clone(value_);
    value_ = nullptr;
    owning_ = false;
    return v;
  }
  const oc_json *raw() const { return value_; }

 private:
  oc_json *value_;
  bool owning_;
};

struct RpcError : std::exception {
  std::string type;
  std::string message;
  std::optional<Json> data;
  RpcError(std::string t, std::string m, std::optional<Json> d = std::nullopt)
      : type(std::move(t)), message(std::move(m)), data(std::move(d)) {}
  const char *what() const noexcept override { return message.c_str(); }
};

inline Json call_host(const std::string &method, Json params = Json::object()) {
  char *error = nullptr;
  oc_json *result = oc_call_host(method.c_str(), params.release(), &error);
  if (!result) {
    std::string message = error ? error : "host error";
    free(error);
    throw std::runtime_error(message);
  }
  return Json(result);
}

inline void emit_rpc_event(const std::string &rpc_id, const std::string &name,
                           Json data) {
  oc_emit_rpc_event(rpc_id.c_str(), name.c_str(), data.release());
}

inline Json snapshot_of_seed(const Json &state) {
  return Json(oc_snapshot_of_seed(state.raw()));
}

inline std::string base64_encode(const std::string &data) {
  char *out = oc_base64_encode(
      reinterpret_cast<const unsigned char *>(data.data()), data.size());
  std::string result(out);
  free(out);
  return result;
}

inline std::string base64_decode(const std::string &text) {
  size_t len = 0;
  unsigned char *out = oc_base64_decode(text.c_str(), &len);
  std::string result(reinterpret_cast<char *>(out), len);
  free(out);
  return result;
}

struct Hook {
  std::string domain, name;
  std::optional<std::string> provider_id;
  std::function<Json(const Json &)> run;
};
struct Tool {
  std::string name, description;
  std::optional<Json> input;
  std::function<Json(const Json &, const Json &)> run;
};
struct Command {
  std::string name;
  std::optional<std::string> description;
  std::function<void(const Json &)> run;
};
struct ArtifactProvider {
  std::string id, name;
  std::vector<std::string> capabilities, audiences;
  std::string default_audience, prompt;
  bool has_read = false;
  std::function<Json(const std::string &, const Json &)> run;
};
struct CallbackProvider {
  std::string id;
  std::optional<std::string> name;
  bool has_init = false, has_base = false;
  std::function<Json(const std::string &, const Json &,
                     std::optional<long>)>
      run;
};

struct ServerPlugin {
  std::string id;
  std::vector<Hook> hooks;
  std::vector<Tool> tools;
  std::vector<Command> commands;
  std::map<std::string, std::vector<std::string>> rpcs;
  std::function<Json()> transforms;
  std::vector<ArtifactProvider> artifact_providers;
  std::optional<std::string> artifact_default;
  std::vector<CallbackProvider> vcs_providers;
  std::optional<std::string> vcs_default;
  std::vector<CallbackProvider> worktree_providers;
  std::optional<std::string> worktree_default;
  std::function<void(const Json &)> on_load;
  std::function<Json(const std::string &, const std::string &, const Json &)>
      on_rpc;
  std::function<void(const Json &)> on_event;
  std::function<void()> on_dispose;
};

namespace detail {
// One plugin per process; C callbacks carry no user data, so
// trampolines dispatch through these globals by index encoded
// in a per-slot function pointer table generated below.
inline ServerPlugin *current_server = nullptr;
inline size_t hook_index = 0, tool_index = 0, command_index = 0;
inline size_t artifact_index = 0, vcs_index = 0, worktree_index = 0;

inline char *dup_error(const std::exception &e) {
  const char *s = e.what();
  char *copy = static_cast<char *>(malloc(strlen(s) + 1));
  strcpy(copy, s);
  return copy;
}

template <size_t N>
oc_json *hook_trampoline(const oc_json *event, char **error) {
  try {
    Json borrowed(const_cast<oc_json *>(event), false);
    return current_server->hooks[N].run(borrowed).release();
  } catch (const std::exception &e) {
    *error = dup_error(e);
    return nullptr;
  }
}
template <size_t N>
oc_json *tool_trampoline(const oc_json *input, const oc_json *context,
                         char **error) {
  try {
    Json in(const_cast<oc_json *>(input), false);
    Json ctx(const_cast<oc_json *>(context), false);
    return current_server->tools[N].run(in, ctx).release();
  } catch (const std::exception &e) {
    *error = dup_error(e);
    return nullptr;
  }
}
template <size_t N>
bool command_trampoline(const oc_json *invocation, char **error) {
  try {
    Json borrowed(const_cast<oc_json *>(invocation), false);
    current_server->commands[N].run(borrowed);
    return true;
  } catch (const std::exception &e) {
    *error = dup_error(e);
    return false;
  }
}
template <size_t N>
oc_json *artifact_trampoline(const char *op, const oc_json *input,
                             char **error) {
  try {
    Json borrowed(const_cast<oc_json *>(input), false);
    return current_server->artifact_providers[N].run(op, borrowed).release();
  } catch (const std::exception &e) {
    *error = dup_error(e);
    return nullptr;
  }
}
template <size_t N>
oc_json *vcs_trampoline(const char *op, const oc_json *input, long abort_ms,
                        char **error) {
  try {
    Json borrowed(const_cast<oc_json *>(input), false);
    std::optional<long> abort =
        abort_ms < 0 ? std::nullopt : std::optional<long>(abort_ms);
    return current_server->vcs_providers[N].run(op, borrowed, abort).release();
  } catch (const std::exception &e) {
    *error = dup_error(e);
    return nullptr;
  }
}
template <size_t N>
oc_json *worktree_trampoline(const char *op, const oc_json *input,
                             long abort_ms, char **error) {
  try {
    Json borrowed(const_cast<oc_json *>(input), false);
    std::optional<long> abort =
        abort_ms < 0 ? std::nullopt : std::optional<long>(abort_ms);
    return current_server->worktree_providers[N]
        .run(op, borrowed, abort)
        .release();
  } catch (const std::exception &e) {
    *error = dup_error(e);
    return nullptr;
  }
}

// Trampoline tables: up to 64 entries per kind.
#define OC_TABLE(name, fn, type)                                       \
  inline type name##_table[] = {                                       \
      fn<0>,  fn<1>,  fn<2>,  fn<3>,  fn<4>,  fn<5>,  fn<6>,  fn<7>,   \
      fn<8>,  fn<9>,  fn<10>, fn<11>, fn<12>, fn<13>, fn<14>, fn<15>,  \
      fn<16>, fn<17>, fn<18>, fn<19>, fn<20>, fn<21>, fn<22>, fn<23>,  \
      fn<24>, fn<25>, fn<26>, fn<27>, fn<28>, fn<29>, fn<30>, fn<31>,  \
      fn<32>, fn<33>, fn<34>, fn<35>, fn<36>, fn<37>, fn<38>, fn<39>,  \
      fn<40>, fn<41>, fn<42>, fn<43>, fn<44>, fn<45>, fn<46>, fn<47>,  \
      fn<48>, fn<49>, fn<50>, fn<51>, fn<52>, fn<53>, fn<54>, fn<55>,  \
      fn<56>, fn<57>, fn<58>, fn<59>, fn<60>, fn<61>, fn<62>, fn<63>};

using HookFn = oc_json *(*)(const oc_json *, char **);
using ToolFn = oc_json *(*)(const oc_json *, const oc_json *, char **);
using CommandFn = bool (*)(const oc_json *, char **);
using ArtifactFn = oc_json *(*)(const char *, const oc_json *, char **);
using CallbackFn = oc_json *(*)(const char *, const oc_json *, long, char **);
OC_TABLE(hook, hook_trampoline, HookFn)
OC_TABLE(tool, tool_trampoline, ToolFn)
OC_TABLE(command, command_trampoline, CommandFn)
OC_TABLE(artifact, artifact_trampoline, ArtifactFn)
OC_TABLE(vcs, vcs_trampoline, CallbackFn)
OC_TABLE(worktree, worktree_trampoline, CallbackFn)
#undef OC_TABLE

inline void check_count(size_t count, const char *what) {
  if (count > 64)
    throw std::runtime_error(std::string("too many ") + what +
                             " (C++ SDK trampoline limit 64)");
}
}  // namespace detail

inline int serve_server(ServerPlugin &plugin) {
  using namespace detail;
  check_count(plugin.hooks.size(), "hooks");
  check_count(plugin.tools.size(), "tools");
  check_count(plugin.commands.size(), "commands");
  check_count(plugin.artifact_providers.size(), "artifact providers");
  check_count(plugin.vcs_providers.size(), "vcs providers");
  check_count(plugin.worktree_providers.size(), "worktree providers");
  current_server = &plugin;

  std::vector<oc_hook> hooks;
  for (size_t i = 0; i < plugin.hooks.size(); i++) {
    const Hook &h = plugin.hooks[i];
    hooks.push_back({h.domain.c_str(), h.name.c_str(),
                     h.provider_id ? h.provider_id->c_str() : nullptr,
                     hook_table[i]});
  }
  std::vector<std::string> schemas;
  std::vector<oc_tool> tools;
  for (size_t i = 0; i < plugin.tools.size(); i++) {
    const Tool &t = plugin.tools[i];
    schemas.push_back(t.input ? t.input->stringify() : "");
    tools.push_back({t.name.c_str(), t.description.c_str(),
                     t.input ? schemas.back().c_str() : nullptr,
                     tool_table[i]});
  }
  std::vector<oc_command> commands;
  for (size_t i = 0; i < plugin.commands.size(); i++) {
    const Command &c = plugin.commands[i];
    commands.push_back({c.name.c_str(),
                        c.description ? c.description->c_str() : nullptr,
                        command_table[i]});
  }
  std::vector<std::vector<const char *>> rpc_methods;
  std::vector<oc_rpc> rpcs;
  for (const auto &[id, methods] : plugin.rpcs) {
    rpc_methods.emplace_back();
    for (const std::string &m : methods)
      rpc_methods.back().push_back(m.c_str());
    rpcs.push_back({id.c_str(), rpc_methods.back().data(),
                    rpc_methods.back().size()});
  }
  std::vector<std::vector<const char *>> cap_lists, aud_lists;
  std::vector<oc_artifact_provider> artifacts;
  for (size_t i = 0; i < plugin.artifact_providers.size(); i++) {
    const ArtifactProvider &a = plugin.artifact_providers[i];
    cap_lists.emplace_back();
    aud_lists.emplace_back();
    for (const std::string &s : a.capabilities)
      cap_lists.back().push_back(s.c_str());
    for (const std::string &s : a.audiences)
      aud_lists.back().push_back(s.c_str());
    artifacts.push_back({a.id.c_str(), a.name.c_str(),
                         cap_lists.back().data(), cap_lists.back().size(),
                         aud_lists.back().data(), aud_lists.back().size(),
                         a.default_audience.c_str(), a.prompt.c_str(),
                         a.has_read, artifact_table[i]});
  }
  auto callbacks = [](const std::vector<CallbackProvider> &table,
                      CallbackFn *trampolines) {
    std::vector<oc_callback_provider> out;
    for (size_t i = 0; i < table.size(); i++) {
      const CallbackProvider &c = table[i];
      out.push_back({c.id.c_str(), c.name ? c.name->c_str() : nullptr,
                     c.has_init, c.has_base, trampolines[i]});
    }
    return out;
  };
  std::vector<oc_callback_provider> vcs =
      callbacks(plugin.vcs_providers, vcs_table);
  std::vector<oc_callback_provider> worktree =
      callbacks(plugin.worktree_providers, worktree_table);

  oc_server_plugin raw{};
  raw.id = plugin.id.c_str();
  raw.hooks = hooks.data();
  raw.hook_count = hooks.size();
  raw.tools = tools.data();
  raw.tool_count = tools.size();
  raw.commands = commands.data();
  raw.command_count = commands.size();
  raw.rpcs = rpcs.data();
  raw.rpc_count = rpcs.size();
  raw.transforms = plugin.transforms
                       ? static_cast<oc_json *(*)()>([]() -> oc_json * {
                           return current_server->transforms().release();
                         })
                       : nullptr;
  raw.artifact_providers = artifacts.data();
  raw.artifact_provider_count = artifacts.size();
  raw.artifact_default =
      plugin.artifact_default ? plugin.artifact_default->c_str() : nullptr;
  raw.vcs_providers = vcs.data();
  raw.vcs_provider_count = vcs.size();
  raw.vcs_default = plugin.vcs_default ? plugin.vcs_default->c_str() : nullptr;
  raw.worktree_providers = worktree.data();
  raw.worktree_provider_count = worktree.size();
  raw.worktree_default =
      plugin.worktree_default ? plugin.worktree_default->c_str() : nullptr;
  raw.on_load = plugin.on_load
                    ? static_cast<bool (*)(const oc_json *, char **)>(
                          [](const oc_json *params, char **error) -> bool {
                        try {
                          Json borrowed(const_cast<oc_json *>(params), false);
                          current_server->on_load(borrowed);
                          return true;
                        } catch (const std::exception &e) {
                          *error = dup_error(e);
                          return false;
                        }
                      })
                    : nullptr;
  raw.on_rpc = [](const char *rpc_id, const char *method,
                  const oc_json *input, oc_rpc_error *error) -> oc_json * {
    if (!current_server->on_rpc) {
      error->type = "rpc.internal";
      error->message = "RPC call failed";
      return nullptr;
    }
    try {
      Json borrowed(const_cast<oc_json *>(input), false);
      return current_server->on_rpc(rpc_id, method, borrowed).release();
    } catch (RpcError &e) {
      // type/message must outlive the call: leak small copies
      // (bounded by rpc failure count).
      error->type = strdup(e.type.c_str());
      error->message = strdup(e.message.c_str());
      error->data = e.data ? e.data->release() : nullptr;
      return nullptr;
    } catch (const std::exception &) {
      error->type = "rpc.internal";
      error->message = "RPC call failed";
      return nullptr;
    }
  };
  raw.on_event = plugin.on_event
                     ? static_cast<void (*)(const oc_json *)>(
                           [](const oc_json *event) {
                         Json borrowed(const_cast<oc_json *>(event), false);
                         current_server->on_event(borrowed);
                       })
                     : nullptr;
  raw.on_dispose = plugin.on_dispose
                       ? static_cast<void (*)()>(
                             []() { current_server->on_dispose(); })
                       : nullptr;
  return oc_serve_server(&raw);
}

// ---------- TUI ----------

struct TuiCommand {
  std::string key;
  std::optional<std::string> id, title, description, slash;
  std::function<std::vector<std::string>(std::optional<std::string>)> run;
};
struct SlotText {
  std::string placement, path, text;
};
struct TuiPlugin {
  std::string id;
  std::vector<TuiCommand> commands;
  std::vector<std::string> toasts, slots;
  std::vector<SlotText> slot_texts;
  std::function<void()> on_cleanup;
};

namespace detail {
inline TuiPlugin *current_tui = nullptr;
template <size_t N>
bool tui_trampoline(const char *input, char ***toasts, size_t *count,
                    char **error) {
  try {
    std::optional<std::string> arg;
    if (input) arg = input;
    std::vector<std::string> messages = current_tui->commands[N].run(arg);
    *toasts = static_cast<char **>(malloc(sizeof(char *) * messages.size()));
    for (size_t i = 0; i < messages.size(); i++)
      (*toasts)[i] = strdup(messages[i].c_str());
    *count = messages.size();
    return true;
  } catch (const std::exception &e) {
    *error = dup_error(e);
    return false;
  }
}
using TuiFn = bool (*)(const char *, char ***, size_t *, char **);
inline TuiFn tui_table[] = {
    tui_trampoline<0>,  tui_trampoline<1>,  tui_trampoline<2>,
    tui_trampoline<3>,  tui_trampoline<4>,  tui_trampoline<5>,
    tui_trampoline<6>,  tui_trampoline<7>,  tui_trampoline<8>,
    tui_trampoline<9>,  tui_trampoline<10>, tui_trampoline<11>,
    tui_trampoline<12>, tui_trampoline<13>, tui_trampoline<14>,
    tui_trampoline<15>, tui_trampoline<16>, tui_trampoline<17>,
    tui_trampoline<18>, tui_trampoline<19>, tui_trampoline<20>,
    tui_trampoline<21>, tui_trampoline<22>, tui_trampoline<23>,
    tui_trampoline<24>, tui_trampoline<25>, tui_trampoline<26>,
    tui_trampoline<27>, tui_trampoline<28>, tui_trampoline<29>,
    tui_trampoline<30>, tui_trampoline<31>, tui_trampoline<32>,
    tui_trampoline<33>, tui_trampoline<34>, tui_trampoline<35>,
    tui_trampoline<36>, tui_trampoline<37>, tui_trampoline<38>,
    tui_trampoline<39>, tui_trampoline<40>, tui_trampoline<41>,
    tui_trampoline<42>, tui_trampoline<43>, tui_trampoline<44>,
    tui_trampoline<45>, tui_trampoline<46>, tui_trampoline<47>,
    tui_trampoline<48>, tui_trampoline<49>, tui_trampoline<50>,
    tui_trampoline<51>, tui_trampoline<52>, tui_trampoline<53>,
    tui_trampoline<54>, tui_trampoline<55>, tui_trampoline<56>,
    tui_trampoline<57>, tui_trampoline<58>, tui_trampoline<59>,
    tui_trampoline<60>, tui_trampoline<61>, tui_trampoline<62>,
    tui_trampoline<63>};
}  // namespace detail

inline int serve_tui(TuiPlugin &plugin) {
  using namespace detail;
  check_count(plugin.commands.size(), "tui commands");
  current_tui = &plugin;
  std::vector<oc_tui_command> commands;
  for (size_t i = 0; i < plugin.commands.size(); i++) {
    const TuiCommand &c = plugin.commands[i];
    commands.push_back({c.key.c_str(), c.id ? c.id->c_str() : nullptr,
                        c.title ? c.title->c_str() : nullptr,
                        c.description ? c.description->c_str() : nullptr,
                        c.slash ? c.slash->c_str() : nullptr, tui_table[i]});
  }
  std::vector<const char *> toasts, slots;
  for (const std::string &s : plugin.toasts) toasts.push_back(s.c_str());
  for (const std::string &s : plugin.slots) slots.push_back(s.c_str());
  std::vector<oc_slot_text> slot_texts;
  for (const SlotText &s : plugin.slot_texts)
    slot_texts.push_back({s.placement.c_str(), s.path.c_str(), s.text.c_str()});
  oc_tui_plugin raw{};
  raw.id = plugin.id.c_str();
  raw.commands = commands.data();
  raw.command_count = commands.size();
  raw.toasts = toasts.data();
  raw.toast_count = toasts.size();
  raw.slots = slots.data();
  raw.slot_count = slots.size();
  raw.slot_texts = slot_texts.data();
  raw.slot_text_count = slot_texts.size();
  raw.on_cleanup = plugin.on_cleanup
                       ? static_cast<void (*)()>(
                             []() { current_tui->on_cleanup(); })
                       : nullptr;
  return oc_serve_tui(&raw);
}

}  // namespace opencode
