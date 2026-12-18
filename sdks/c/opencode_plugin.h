/* opencode plugin SDK for C (single header, no dependencies).
 *
 * A plugin is an executable named server and/or tui speaking
 * NDJSON on stdin/stdout (see ../README.md). Define
 * OC_PLUGIN_IMPLEMENTATION in exactly one translation unit
 * before including this header.
 *
 * Ownership: callbacks receive borrowed oc_json* values and
 * return a newly allocated oc_json* (or NULL with *error set
 * to a string literal / malloc'd string the SDK frees only if
 * it came from oc_strdup_error). The SDK frees returned
 * values after replying.
 */
#ifndef OPENCODE_PLUGIN_H
#define OPENCODE_PLUGIN_H

#include <stdbool.h>
#include <stddef.h>

typedef struct oc_json oc_json;

typedef enum {
  OC_NULL, OC_BOOL, OC_NUMBER, OC_STRING, OC_ARRAY, OC_OBJECT
} oc_json_type;

oc_json *oc_json_null(void);
oc_json *oc_json_bool(bool value);
oc_json *oc_json_number(double value);
oc_json *oc_json_string(const char *value); /* copies */
oc_json *oc_json_array(void);
oc_json *oc_json_object(void);
void oc_json_free(oc_json *value);
oc_json *oc_json_clone(const oc_json *value);
oc_json_type oc_json_kind(const oc_json *value);
const char *oc_json_as_string(const oc_json *value); /* NULL if not string */
double oc_json_as_number(const oc_json *value);
bool oc_json_as_bool(const oc_json *value);
oc_json *oc_json_get(const oc_json *object, const char *key); /* borrowed */
void oc_json_set(oc_json *object, const char *key, oc_json *value); /* takes value */
void oc_json_push(oc_json *array, oc_json *value); /* takes value */
size_t oc_json_len(const oc_json *array_or_object);
oc_json *oc_json_at(const oc_json *array, size_t index); /* borrowed */
oc_json *oc_json_parse(const char *text); /* NULL on error */
char *oc_json_stringify(const oc_json *value); /* malloc'd */

char *oc_base64_encode(const unsigned char *data, size_t len);
unsigned char *oc_base64_decode(const char *text, size_t *out_len);

/* Reverse RPC into the host. Returns result (caller frees)
 * or NULL with *error set (malloc'd, caller frees). */
oc_json *oc_call_host(const char *method, oc_json *params, char **error);
void oc_emit_rpc_event(const char *rpc_id, const char *name, oc_json *data);
oc_json *oc_snapshot_of_seed(const oc_json *state);

typedef struct {
  const char *domain;
  const char *name;
  const char *provider_id; /* NULL matches any */
  oc_json *(*run)(const oc_json *event, char **error);
} oc_hook;

typedef struct {
  const char *name;
  const char *description;
  const char *input_schema_json; /* JSON text or NULL */
  oc_json *(*run)(const oc_json *input, const oc_json *context, char **error);
} oc_tool;

typedef struct {
  const char *name;
  const char *description; /* may be NULL */
  bool (*run)(const oc_json *invocation, char **error);
} oc_command;

typedef struct {
  const char *id;
  const char *const *methods;
  size_t method_count;
} oc_rpc;

typedef struct {
  const char *type;
  const char *message;
  oc_json *data; /* may be NULL; SDK frees */
} oc_rpc_error;

typedef struct {
  const char *id;
  const char *name;
  const char *const *capabilities;
  size_t capability_count;
  const char *const *audiences;
  size_t audience_count;
  const char *default_audience;
  const char *prompt;
  bool has_read;
  oc_json *(*run)(const char *op, const oc_json *input, char **error);
} oc_artifact_provider;

typedef struct {
  const char *id;
  const char *name; /* may be NULL */
  bool has_init;
  bool has_base;
  oc_json *(*run)(const char *op, const oc_json *input,
                  long abort_after_ms /* -1 when unset */, char **error);
} oc_callback_provider;

typedef struct {
  const char *id;
  const oc_hook *hooks;
  size_t hook_count;
  const oc_tool *tools;
  size_t tool_count;
  const oc_command *commands;
  size_t command_count;
  const oc_rpc *rpcs;
  size_t rpc_count;
  oc_json *(*transforms)(void); /* may be NULL -> {} */
  const oc_artifact_provider *artifact_providers;
  size_t artifact_provider_count;
  const char *artifact_default;
  const oc_callback_provider *vcs_providers;
  size_t vcs_provider_count;
  const char *vcs_default;
  const oc_callback_provider *worktree_providers;
  size_t worktree_provider_count;
  const char *worktree_default;
  bool (*on_load)(const oc_json *params, char **error);
  oc_json *(*on_rpc)(const char *rpc_id, const char *method,
                     const oc_json *input, oc_rpc_error *error);
  void (*on_event)(const oc_json *event);
  void (*on_dispose)(void);
} oc_server_plugin;

int oc_serve_server(const oc_server_plugin *plugin);

typedef struct {
  const char *key;
  const char *id;          /* may be NULL */
  const char *title;       /* may be NULL */
  const char *description; /* may be NULL */
  const char *slash;       /* may be NULL */
  /* Fill toasts (malloc'd array of malloc'd strings, SDK
   * frees) and return true, or false with *error set. */
  bool (*run)(const char *input /* may be NULL */,
              char ***toasts, size_t *toast_count, char **error);
} oc_tui_command;

typedef struct {
  const char *placement;
  const char *path;
  const char *text;
} oc_slot_text;

typedef struct {
  const char *id;
  const oc_tui_command *commands;
  size_t command_count;
  const char *const *toasts;
  size_t toast_count;
  const char *const *slots;
  size_t slot_count;
  const oc_slot_text *slot_texts;
  size_t slot_text_count;
  void (*on_cleanup)(void);
} oc_tui_plugin;

int oc_serve_tui(const oc_tui_plugin *plugin);

#endif /* OPENCODE_PLUGIN_H */

#ifdef OC_PLUGIN_IMPLEMENTATION
#ifndef OC_PLUGIN_IMPLEMENTED
#define OC_PLUGIN_IMPLEMENTED

#include <ctype.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>

/* ---------- JSON value ---------- */

struct oc_json {
  oc_json_type kind;
  bool boolean;
  double number;
  char *string;
  oc_json **items;      /* array items / object values */
  char **keys;          /* object keys */
  size_t len, cap;
};

static char *oc_strdup(const char *s) {
  size_t n = strlen(s) + 1;
  char *copy = (char *)malloc(n);
  memcpy(copy, s, n);
  return copy;
}

static oc_json *oc_new(oc_json_type kind) {
  oc_json *v = (oc_json *)calloc(1, sizeof *v);
  v->kind = kind;
  return v;
}

oc_json *oc_json_null(void) { return oc_new(OC_NULL); }
oc_json *oc_json_bool(bool value) {
  oc_json *v = oc_new(OC_BOOL);
  v->boolean = value;
  return v;
}
oc_json *oc_json_number(double value) {
  oc_json *v = oc_new(OC_NUMBER);
  v->number = value;
  return v;
}
oc_json *oc_json_string(const char *value) {
  oc_json *v = oc_new(OC_STRING);
  v->string = oc_strdup(value ? value : "");
  return v;
}
oc_json *oc_json_array(void) { return oc_new(OC_ARRAY); }
oc_json *oc_json_object(void) { return oc_new(OC_OBJECT); }

void oc_json_free(oc_json *v) {
  if (!v) return;
  free(v->string);
  for (size_t i = 0; i < v->len; i++) {
    oc_json_free(v->items[i]);
    if (v->keys) free(v->keys[i]);
  }
  free(v->items);
  free(v->keys);
  free(v);
}

oc_json *oc_json_clone(const oc_json *v) {
  if (!v) return oc_json_null();
  oc_json *copy = oc_new(v->kind);
  copy->boolean = v->boolean;
  copy->number = v->number;
  if (v->string) copy->string = oc_strdup(v->string);
  for (size_t i = 0; i < v->len; i++) {
    if (v->kind == OC_OBJECT)
      oc_json_set(copy, v->keys[i], oc_json_clone(v->items[i]));
    else
      oc_json_push(copy, oc_json_clone(v->items[i]));
  }
  return copy;
}

oc_json_type oc_json_kind(const oc_json *v) { return v ? v->kind : OC_NULL; }
const char *oc_json_as_string(const oc_json *v) {
  return v && v->kind == OC_STRING ? v->string : NULL;
}
double oc_json_as_number(const oc_json *v) {
  return v && v->kind == OC_NUMBER ? v->number : 0;
}
bool oc_json_as_bool(const oc_json *v) {
  return v && v->kind == OC_BOOL && v->boolean;
}
size_t oc_json_len(const oc_json *v) { return v ? v->len : 0; }
oc_json *oc_json_at(const oc_json *v, size_t i) {
  return v && i < v->len ? v->items[i] : NULL;
}
oc_json *oc_json_get(const oc_json *v, const char *key) {
  if (!v || v->kind != OC_OBJECT) return NULL;
  for (size_t i = 0; i < v->len; i++)
    if (strcmp(v->keys[i], key) == 0) return v->items[i];
  return NULL;
}

static void oc_grow(oc_json *v) {
  if (v->len == v->cap) {
    v->cap = v->cap ? v->cap * 2 : 8;
    v->items = (oc_json **)realloc(v->items, v->cap * sizeof *v->items);
    if (v->kind == OC_OBJECT)
      v->keys = (char **)realloc(v->keys, v->cap * sizeof *v->keys);
  }
}

void oc_json_push(oc_json *array, oc_json *value) {
  oc_grow(array);
  array->items[array->len++] = value ? value : oc_json_null();
}

void oc_json_set(oc_json *object, const char *key, oc_json *value) {
  for (size_t i = 0; i < object->len; i++) {
    if (strcmp(object->keys[i], key) == 0) {
      oc_json_free(object->items[i]);
      object->items[i] = value ? value : oc_json_null();
      return;
    }
  }
  oc_grow(object);
  object->keys[object->len] = oc_strdup(key);
  object->items[object->len++] = value ? value : oc_json_null();
}

/* ---------- JSON parse ---------- */

typedef struct { const char *p; } oc_parser;

static void oc_skip(oc_parser *ps) {
  while (*ps->p && isspace((unsigned char)*ps->p)) ps->p++;
}

static oc_json *oc_parse_value(oc_parser *ps);

static char *oc_parse_string_raw(oc_parser *ps) {
  if (*ps->p != '"') return NULL;
  ps->p++;
  size_t cap = 16, len = 0;
  char *out = (char *)malloc(cap);
  while (*ps->p && *ps->p != '"') {
    unsigned cp;
    if (*ps->p == '\\') {
      ps->p++;
      switch (*ps->p) {
        case 'n': cp = '\n'; ps->p++; break;
        case 't': cp = '\t'; ps->p++; break;
        case 'r': cp = '\r'; ps->p++; break;
        case 'b': cp = '\b'; ps->p++; break;
        case 'f': cp = '\f'; ps->p++; break;
        case 'u': {
          cp = (unsigned)strtoul(ps->p + 1, NULL, 16);
          ps->p += 5;
          if (cp >= 0xD800 && cp <= 0xDBFF && ps->p[0] == '\\' && ps->p[1] == 'u') {
            unsigned lo = (unsigned)strtoul(ps->p + 2, NULL, 16);
            if (lo >= 0xDC00 && lo <= 0xDFFF) {
              cp = 0x10000 + ((cp - 0xD800) << 10) + (lo - 0xDC00);
              ps->p += 6;
            }
          }
          break;
        }
        default: cp = (unsigned char)*ps->p; ps->p++; break;
      }
    } else {
      cp = (unsigned char)*ps->p++;
      /* copy UTF-8 continuation bytes verbatim */
      if (cp >= 0x80) {
        if (len + 5 > cap) { cap *= 2; out = (char *)realloc(out, cap); }
        out[len++] = (char)cp;
        while ((*ps->p & 0xC0) == 0x80) out[len++] = *ps->p++;
        continue;
      }
    }
    char buf[4];
    int n = 0;
    if (cp < 0x80) buf[n++] = (char)cp;
    else if (cp < 0x800) {
      buf[n++] = (char)(0xC0 | (cp >> 6));
      buf[n++] = (char)(0x80 | (cp & 0x3F));
    } else if (cp < 0x10000) {
      buf[n++] = (char)(0xE0 | (cp >> 12));
      buf[n++] = (char)(0x80 | ((cp >> 6) & 0x3F));
      buf[n++] = (char)(0x80 | (cp & 0x3F));
    } else {
      buf[n++] = (char)(0xF0 | (cp >> 18));
      buf[n++] = (char)(0x80 | ((cp >> 12) & 0x3F));
      buf[n++] = (char)(0x80 | ((cp >> 6) & 0x3F));
      buf[n++] = (char)(0x80 | (cp & 0x3F));
    }
    if (len + (size_t)n + 1 > cap) { cap = (len + n + 1) * 2; out = (char *)realloc(out, cap); }
    memcpy(out + len, buf, n);
    len += n;
  }
  if (*ps->p != '"') { free(out); return NULL; }
  ps->p++;
  if (len + 1 > cap) out = (char *)realloc(out, len + 1);
  out[len] = '\0';
  return out;
}

static oc_json *oc_parse_value(oc_parser *ps) {
  oc_skip(ps);
  if (*ps->p == '{') {
    ps->p++;
    oc_json *obj = oc_json_object();
    oc_skip(ps);
    if (*ps->p == '}') { ps->p++; return obj; }
    for (;;) {
      oc_skip(ps);
      char *key = oc_parse_string_raw(ps);
      if (!key) { oc_json_free(obj); return NULL; }
      oc_skip(ps);
      if (*ps->p != ':') { free(key); oc_json_free(obj); return NULL; }
      ps->p++;
      oc_json *value = oc_parse_value(ps);
      if (!value) { free(key); oc_json_free(obj); return NULL; }
      oc_json_set(obj, key, value);
      free(key);
      oc_skip(ps);
      if (*ps->p == ',') { ps->p++; continue; }
      if (*ps->p == '}') { ps->p++; return obj; }
      oc_json_free(obj);
      return NULL;
    }
  }
  if (*ps->p == '[') {
    ps->p++;
    oc_json *arr = oc_json_array();
    oc_skip(ps);
    if (*ps->p == ']') { ps->p++; return arr; }
    for (;;) {
      oc_json *value = oc_parse_value(ps);
      if (!value) { oc_json_free(arr); return NULL; }
      oc_json_push(arr, value);
      oc_skip(ps);
      if (*ps->p == ',') { ps->p++; continue; }
      if (*ps->p == ']') { ps->p++; return arr; }
      oc_json_free(arr);
      return NULL;
    }
  }
  if (*ps->p == '"') {
    char *s = oc_parse_string_raw(ps);
    if (!s) return NULL;
    oc_json *v = oc_new(OC_STRING);
    v->string = s;
    return v;
  }
  if (strncmp(ps->p, "true", 4) == 0) { ps->p += 4; return oc_json_bool(true); }
  if (strncmp(ps->p, "false", 5) == 0) { ps->p += 5; return oc_json_bool(false); }
  if (strncmp(ps->p, "null", 4) == 0) { ps->p += 4; return oc_json_null(); }
  char *end = NULL;
  double number = strtod(ps->p, &end);
  if (end == ps->p) return NULL;
  ps->p = end;
  return oc_json_number(number);
}

oc_json *oc_json_parse(const char *text) {
  oc_parser ps = { text };
  oc_json *v = oc_parse_value(&ps);
  if (!v) return NULL;
  oc_skip(&ps);
  if (*ps.p) { oc_json_free(v); return NULL; }
  return v;
}

/* ---------- JSON stringify ---------- */

typedef struct { char *buf; size_t len, cap; } oc_strbuf;

static void oc_sb_putn(oc_strbuf *sb, const char *s, size_t n) {
  if (sb->len + n + 1 > sb->cap) {
    sb->cap = (sb->len + n + 1) * 2;
    sb->buf = (char *)realloc(sb->buf, sb->cap);
  }
  memcpy(sb->buf + sb->len, s, n);
  sb->len += n;
  sb->buf[sb->len] = '\0';
}
static void oc_sb_puts(oc_strbuf *sb, const char *s) {
  oc_sb_putn(sb, s, strlen(s));
}

static void oc_write_string(oc_strbuf *sb, const char *s) {
  oc_sb_puts(sb, "\"");
  for (const unsigned char *p = (const unsigned char *)s; *p; p++) {
    switch (*p) {
      case '"': oc_sb_puts(sb, "\\\""); break;
      case '\\': oc_sb_puts(sb, "\\\\"); break;
      case '\n': oc_sb_puts(sb, "\\n"); break;
      case '\r': oc_sb_puts(sb, "\\r"); break;
      case '\t': oc_sb_puts(sb, "\\t"); break;
      case '\b': oc_sb_puts(sb, "\\b"); break;
      case '\f': oc_sb_puts(sb, "\\f"); break;
      default:
        if (*p < 0x20) {
          char buf[8];
          snprintf(buf, sizeof buf, "\\u%04x", *p);
          oc_sb_puts(sb, buf);
        } else {
          oc_sb_putn(sb, (const char *)p, 1);
        }
    }
  }
  oc_sb_puts(sb, "\"");
}

static void oc_write(oc_strbuf *sb, const oc_json *v) {
  if (!v) { oc_sb_puts(sb, "null"); return; }
  switch (v->kind) {
    case OC_NULL: oc_sb_puts(sb, "null"); break;
    case OC_BOOL: oc_sb_puts(sb, v->boolean ? "true" : "false"); break;
    case OC_NUMBER: {
      char buf[40];
      if (v->number == (double)(long long)v->number)
        snprintf(buf, sizeof buf, "%lld", (long long)v->number);
      else
        snprintf(buf, sizeof buf, "%.17g", v->number);
      oc_sb_puts(sb, buf);
      break;
    }
    case OC_STRING: oc_write_string(sb, v->string); break;
    case OC_ARRAY:
      oc_sb_puts(sb, "[");
      for (size_t i = 0; i < v->len; i++) {
        if (i) oc_sb_puts(sb, ",");
        oc_write(sb, v->items[i]);
      }
      oc_sb_puts(sb, "]");
      break;
    case OC_OBJECT:
      oc_sb_puts(sb, "{");
      for (size_t i = 0; i < v->len; i++) {
        if (i) oc_sb_puts(sb, ",");
        oc_write_string(sb, v->keys[i]);
        oc_sb_puts(sb, ":");
        oc_write(sb, v->items[i]);
      }
      oc_sb_puts(sb, "}");
      break;
  }
}

char *oc_json_stringify(const oc_json *value) {
  oc_strbuf sb = {0};
  oc_write(&sb, value);
  return sb.buf ? sb.buf : oc_strdup("null");
}

/* ---------- base64 ---------- */

static const char oc_b64[] =
  "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/";

char *oc_base64_encode(const unsigned char *data, size_t len) {
  char *out = (char *)malloc((len + 2) / 3 * 4 + 1);
  size_t o = 0;
  for (size_t i = 0; i < len; i += 3) {
    unsigned triple = data[i] << 16;
    if (i + 1 < len) triple |= data[i + 1] << 8;
    if (i + 2 < len) triple |= data[i + 2];
    out[o++] = oc_b64[(triple >> 18) & 63];
    out[o++] = oc_b64[(triple >> 12) & 63];
    out[o++] = i + 1 < len ? oc_b64[(triple >> 6) & 63] : '=';
    out[o++] = i + 2 < len ? oc_b64[triple & 63] : '=';
  }
  out[o] = '\0';
  return out;
}

unsigned char *oc_base64_decode(const char *text, size_t *out_len) {
  size_t len = strlen(text);
  unsigned char *out = (unsigned char *)malloc(len / 4 * 3 + 3);
  size_t o = 0;
  for (size_t i = 0; i + 3 < len; i += 4) {
    unsigned v[4];
    for (int j = 0; j < 4; j++) {
      const char *hit = strchr(oc_b64, text[i + j]);
      v[j] = hit ? (unsigned)(hit - oc_b64) : 0;
    }
    unsigned triple = (v[0] << 18) | (v[1] << 12) | (v[2] << 6) | v[3];
    out[o++] = (unsigned char)(triple >> 16);
    if (text[i + 2] != '=') out[o++] = (unsigned char)(triple >> 8);
    if (text[i + 3] != '=') out[o++] = (unsigned char)triple;
  }
  if (out_len) *out_len = o;
  return out;
}

/* ---------- transport ---------- */

static oc_json **oc_stashed = NULL;
static size_t oc_stashed_len = 0, oc_stashed_cap = 0;
static long oc_next_reverse_id = 1;

static void oc_emit(oc_json *value) {
  char *text = oc_json_stringify(value);
  fputs(text, stdout);
  fputc('\n', stdout);
  fflush(stdout);
  free(text);
  oc_json_free(value);
}

static char *oc_read_line(void) {
  size_t cap = 4096, len = 0;
  char *buf = (char *)malloc(cap);
  int c;
  while ((c = fgetc(stdin)) != EOF) {
    if (len + 2 > cap) { cap *= 2; buf = (char *)realloc(buf, cap); }
    buf[len++] = (char)c;
    if (c == '\n') break;
  }
  if (len == 0) { free(buf); return NULL; }
  buf[len] = '\0';
  return buf;
}

static oc_json *oc_next_message(void) {
  if (oc_stashed_len) {
    oc_json *msg = oc_stashed[0];
    memmove(oc_stashed, oc_stashed + 1,
            --oc_stashed_len * sizeof *oc_stashed);
    return msg;
  }
  for (;;) {
    char *line = oc_read_line();
    if (!line) return NULL;
    oc_json *msg = oc_json_parse(line);
    free(line);
    if (msg) return msg;
  }
}

oc_json *oc_call_host(const char *method, oc_json *params, char **error) {
  long id = oc_next_reverse_id++;
  oc_json *request = oc_json_object();
  oc_json_set(request, "reverse_id", oc_json_number((double)id));
  oc_json_set(request, "method", oc_json_string(method));
  oc_json_set(request, "params", params ? params : oc_json_object());
  oc_emit(request);
  for (;;) {
    char *line = oc_read_line();
    if (!line) {
      if (error) *error = oc_strdup("host closed");
      return NULL;
    }
    oc_json *msg = oc_json_parse(line);
    free(line);
    if (!msg) continue;
    oc_json *rid = oc_json_get(msg, "reverse_id");
    if (rid && oc_json_kind(rid) == OC_NUMBER &&
        (long)oc_json_as_number(rid) == id) {
      const char *message = oc_json_as_string(oc_json_get(msg, "error"));
      if (message) {
        if (error) *error = oc_strdup(message);
        oc_json_free(msg);
        return NULL;
      }
      oc_json *result = oc_json_clone(oc_json_get(msg, "result"));
      oc_json_free(msg);
      return result;
    }
    if (oc_stashed_len == oc_stashed_cap) {
      oc_stashed_cap = oc_stashed_cap ? oc_stashed_cap * 2 : 8;
      oc_stashed = (oc_json **)realloc(oc_stashed, oc_stashed_cap * sizeof *oc_stashed);
    }
    oc_stashed[oc_stashed_len++] = msg;
  }
}

void oc_emit_rpc_event(const char *rpc_id, const char *name, oc_json *data) {
  oc_json *event = oc_json_object();
  char type[512];
  snprintf(type, sizeof type, "rpc.%s.%s", rpc_id, name);
  oc_json_set(event, "event", oc_json_string("rpc.event"));
  oc_json_set(event, "rpcID", oc_json_string(rpc_id));
  oc_json_set(event, "name", oc_json_string(name));
  oc_json_set(event, "type", oc_json_string(type));
  oc_json_set(event, "data", data ? data : oc_json_null());
  oc_emit(event);
}

static oc_json *oc_values(const oc_json *v) {
  oc_json *out = oc_json_array();
  if (v && (v->kind == OC_ARRAY || v->kind == OC_OBJECT))
    for (size_t i = 0; i < v->len; i++)
      oc_json_push(out, oc_json_clone(v->items[i]));
  return out;
}

static const oc_json *oc_field(const oc_json *obj, const char *name) {
  oc_json *v = oc_json_get(obj, name);
  return v;
}

oc_json *oc_snapshot_of_seed(const oc_json *state) {
  const oc_json *agent = oc_field(state, "agent");
  const oc_json *model = oc_field(state, "model");
  oc_json *snap = oc_json_object();

  oc_json *snap_agent = oc_json_object();
  oc_json_set(snap_agent, "agents", oc_values(oc_field(agent, "agents")));
  if (oc_field(agent, "default"))
    oc_json_set(snap_agent, "default", oc_json_clone(oc_field(agent, "default")));
  oc_json_set(snap, "agent", snap_agent);

  oc_json *commands = oc_json_array();
  oc_json *seed_commands = oc_values(oc_field(state, "command"));
  for (size_t i = 0; i < seed_commands->len; i++) {
    const oc_json *cmd = seed_commands->items[i];
    oc_json *entry = oc_json_object();
    oc_json_set(entry, "name",
                oc_field(cmd, "name") ? oc_json_clone(oc_field(cmd, "name"))
                                      : oc_json_object());
    if (oc_field(cmd, "description"))
      oc_json_set(entry, "description", oc_json_clone(oc_field(cmd, "description")));
    oc_json_push(commands, entry);
  }
  oc_json_free(seed_commands);
  oc_json_set(snap, "command", commands);

  oc_json *providers = oc_json_array();
  oc_json *seed_providers = oc_values(oc_field(state, "provider"));
  for (size_t i = 0; i < seed_providers->len; i++) {
    const oc_json *rec = seed_providers->items[i];
    oc_json *entry = oc_json_object();
    oc_json_set(entry, "provider",
                oc_field(rec, "provider")
                    ? oc_json_clone(oc_field(rec, "provider"))
                    : oc_json_object());
    oc_json_set(entry, "models", oc_values(oc_field(rec, "models")));
    if (oc_field(rec, "sourceConnection"))
      oc_json_set(entry, "sourceConnection",
                  oc_json_clone(oc_field(rec, "sourceConnection")));
    oc_json_push(providers, entry);
  }
  oc_json_free(seed_providers);
  oc_json_set(snap, "provider", providers);

  oc_json *snap_model = oc_json_object();
  oc_json *models = oc_json_object();
  const oc_json *seed_models = oc_field(model, "models");
  if (seed_models && seed_models->kind == OC_OBJECT)
    for (size_t i = 0; i < seed_models->len; i++)
      oc_json_set(models, seed_models->keys[i],
                  oc_values(seed_models->items[i]));
  oc_json_set(snap_model, "models", models);
  if (oc_field(model, "defaultModel"))
    oc_json_set(snap_model, "defaultModel",
                oc_json_clone(oc_field(model, "defaultModel")));
  oc_json_set(snap, "model", snap_model);
  return snap;
}

/* ---------- server ---------- */

static void oc_reply(const oc_json *id, oc_json *result) {
  oc_json *msg = oc_json_object();
  oc_json_set(msg, "id", oc_json_clone(id));
  oc_json_set(msg, "result", result ? result : oc_json_null());
  oc_emit(msg);
}

static void oc_reply_error(const oc_json *id, const char *message) {
  oc_json *msg = oc_json_object();
  oc_json_set(msg, "id", oc_json_clone(id));
  oc_json_set(msg, "error", oc_json_string(message ? message : "error"));
  oc_emit(msg);
}

static oc_json *oc_string_array(const char *const *values, size_t count) {
  oc_json *out = oc_json_array();
  for (size_t i = 0; i < count; i++)
    oc_json_push(out, oc_json_string(values[i]));
  return out;
}

static oc_json *oc_load_result(const oc_server_plugin *p) {
  oc_json *result = oc_json_object();
  oc_json_set(result, "id", oc_json_string(p->id));
  oc_json *hooks = oc_json_array();
  for (size_t i = 0; i < p->hook_count; i++) {
    oc_json *entry = oc_json_object();
    oc_json_set(entry, "domain", oc_json_string(p->hooks[i].domain));
    oc_json_set(entry, "name", oc_json_string(p->hooks[i].name));
    if (p->hooks[i].provider_id)
      oc_json_set(entry, "providerID", oc_json_string(p->hooks[i].provider_id));
    oc_json_push(hooks, entry);
  }
  oc_json_set(result, "hooks", hooks);
  oc_json *tools = oc_json_array();
  for (size_t i = 0; i < p->tool_count; i++) {
    oc_json *entry = oc_json_object();
    oc_json_set(entry, "name", oc_json_string(p->tools[i].name));
    oc_json_set(entry, "description", oc_json_string(p->tools[i].description));
    if (p->tools[i].input_schema_json) {
      oc_json *schema = oc_json_parse(p->tools[i].input_schema_json);
      oc_json_set(entry, "input", schema ? schema : oc_json_object());
    }
    oc_json_push(tools, entry);
  }
  oc_json_set(result, "tools", tools);
  oc_json *commands = oc_json_array();
  for (size_t i = 0; i < p->command_count; i++) {
    oc_json *entry = oc_json_object();
    oc_json_set(entry, "name", oc_json_string(p->commands[i].name));
    if (p->commands[i].description)
      oc_json_set(entry, "description", oc_json_string(p->commands[i].description));
    oc_json_push(commands, entry);
  }
  oc_json_set(result, "commands", commands);
  oc_json *rpcs = oc_json_array();
  for (size_t i = 0; i < p->rpc_count; i++)
    oc_json_push(rpcs, oc_json_string(p->rpcs[i].id));
  oc_json_set(result, "rpcs", rpcs);
  oc_json_set(result, "transforms",
              p->transforms ? p->transforms() : oc_json_object());
  oc_json *artifacts = oc_json_array();
  for (size_t i = 0; i < p->artifact_provider_count; i++) {
    const oc_artifact_provider *a = &p->artifact_providers[i];
    oc_json *entry = oc_json_object();
    oc_json_set(entry, "id", oc_json_string(a->id));
    oc_json_set(entry, "name", oc_json_string(a->name));
    oc_json_set(entry, "capabilities",
                oc_string_array(a->capabilities, a->capability_count));
    oc_json_set(entry, "audiences",
                oc_string_array(a->audiences, a->audience_count));
    oc_json_set(entry, "defaultAudience", oc_json_string(a->default_audience));
    oc_json_set(entry, "prompt", oc_json_string(a->prompt));
    oc_json_set(entry, "hasRead", oc_json_bool(a->has_read));
    oc_json_push(artifacts, entry);
  }
  oc_json_set(result, "artifactProviders", artifacts);
  struct { const char *key; const oc_callback_provider *table; size_t count; }
  tables[2] = {
    { "vcsProviders", p->vcs_providers, p->vcs_provider_count },
    { "worktreeProviders", p->worktree_providers, p->worktree_provider_count },
  };
  for (int t = 0; t < 2; t++) {
    oc_json *out = oc_json_array();
    for (size_t i = 0; i < tables[t].count; i++) {
      const oc_callback_provider *c = &tables[t].table[i];
      oc_json *entry = oc_json_object();
      oc_json_set(entry, "id", oc_json_string(c->id));
      oc_json_set(entry, "hasInit", oc_json_bool(c->has_init));
      oc_json_set(entry, "hasBase", oc_json_bool(c->has_base));
      if (c->name) oc_json_set(entry, "name", oc_json_string(c->name));
      oc_json_push(out, entry);
    }
    oc_json_set(result, tables[t].key, out);
  }
  if (p->artifact_default)
    oc_json_set(result, "artifactDefault", oc_json_string(p->artifact_default));
  if (p->vcs_default)
    oc_json_set(result, "vcsDefault", oc_json_string(p->vcs_default));
  if (p->worktree_default)
    oc_json_set(result, "worktreeDefault", oc_json_string(p->worktree_default));
  return result;
}

static const char *oc_param_string(const oc_json *params, const char *name) {
  const char *s = oc_json_as_string(oc_json_get(params, name));
  return s ? s : "";
}

int oc_serve_server(const oc_server_plugin *p) {
  bool disposed = false;
  for (;;) {
    oc_json *msg = oc_next_message();
    if (!msg) {
      if (oc_stashed_len) continue;
      return 0;
    }
    const oc_json *id = oc_json_get(msg, "id");
    const oc_json *params = oc_json_get(msg, "params");
    static oc_json empty_params;
    if (!params) { empty_params.kind = OC_OBJECT; params = &empty_params; }
    const char *method = oc_json_as_string(oc_json_get(msg, "method"));
    char *error = NULL;
    if (!method) {
      /* ignore, as the OCaml SDK does */
    } else if (strcmp(method, "load") == 0) {
      if (p->on_load && !p->on_load(params, &error))
        oc_reply_error(id, error);
      else
        oc_reply(id, oc_load_result(p));
    } else if (strcmp(method, "ping") == 0) {
      oc_reply(id, oc_json_null());
    } else if (strcmp(method, "hook") == 0) {
      oc_json *event = oc_json_clone(oc_json_get(params, "event"));
      if (oc_json_kind(event) == OC_NULL) {
        oc_json_free(event);
        event = oc_json_object();
      }
      bool failed = false;
      for (size_t i = 0; i < p->hook_count && !failed; i++) {
        const oc_hook *h = &p->hooks[i];
        const char *provider = oc_json_as_string(oc_json_get(params, "providerID"));
        if (strcmp(h->domain, oc_param_string(params, "domain")) == 0 &&
            strcmp(h->name, oc_param_string(params, "name")) == 0 &&
            (!h->provider_id ||
             (provider && strcmp(h->provider_id, provider) == 0))) {
          oc_json *mutated = h->run(event, &error);
          if (!mutated) failed = true;
          else { oc_json_free(event); event = mutated; }
        }
      }
      if (failed) { oc_reply_error(id, error); oc_json_free(event); }
      else oc_reply(id, event);
    } else if (strcmp(method, "tool") == 0) {
      const char *name = oc_param_string(params, "name");
      const oc_tool *tool = NULL;
      for (size_t i = 0; i < p->tool_count; i++)
        if (strcmp(p->tools[i].name, name) == 0) tool = &p->tools[i];
      if (!tool) {
        char buf[512];
        snprintf(buf, sizeof buf, "Plugin tool not found: %s", name);
        oc_reply_error(id, buf);
      } else {
        const oc_json *context = oc_json_get(params, "context");
        oc_json *result = tool->run(oc_json_get(params, "input"),
                                    context ? context : &empty_params,
                                    &error);
        if (result) oc_reply(id, result);
        else oc_reply_error(id, error);
      }
    } else if (strcmp(method, "command_execute") == 0) {
      const char *name = oc_param_string(params, "name");
      const oc_command *command = NULL;
      for (size_t i = 0; i < p->command_count; i++)
        if (strcmp(p->commands[i].name, name) == 0) command = &p->commands[i];
      if (!command) {
        char buf[512];
        snprintf(buf, sizeof buf, "Command not found: %s", name);
        oc_reply_error(id, buf);
      } else {
        const oc_json *invocation = oc_json_get(params, "invocation");
        if (command->run(invocation ? invocation : &empty_params, &error))
          oc_reply(id, oc_json_null());
        else
          oc_reply_error(id, error);
      }
    } else if (strcmp(method, "artifact_call") == 0) {
      const char *pid = oc_param_string(params, "providerID");
      const oc_artifact_provider *provider = NULL;
      for (size_t i = 0; i < p->artifact_provider_count; i++)
        if (strcmp(p->artifact_providers[i].id, pid) == 0)
          provider = &p->artifact_providers[i];
      if (!provider) {
        char buf[512];
        snprintf(buf, sizeof buf, "Artifact provider not found: %s", pid);
        oc_reply_error(id, buf);
      } else {
        oc_json *result = provider->run(oc_param_string(params, "op"),
                                        oc_json_get(params, "input"), &error);
        if (result) oc_reply(id, result);
        else oc_reply_error(id, error);
      }
    } else if (strcmp(method, "vcs_call") == 0 ||
               strcmp(method, "worktree_call") == 0) {
      bool vcs = strcmp(method, "vcs_call") == 0;
      const oc_callback_provider *table =
        vcs ? p->vcs_providers : p->worktree_providers;
      size_t count = vcs ? p->vcs_provider_count : p->worktree_provider_count;
      const char *pid = oc_param_string(params, "providerID");
      const oc_callback_provider *provider = NULL;
      for (size_t i = 0; i < count; i++)
        if (strcmp(table[i].id, pid) == 0) provider = &table[i];
      if (!provider) {
        char buf[512];
        snprintf(buf, sizeof buf, "Provider not found: %s", pid);
        oc_reply_error(id, buf);
      } else {
        oc_json *abort_ms = oc_json_get(params, "abortAfterMs");
        long abort_after = abort_ms && oc_json_kind(abort_ms) == OC_NUMBER
                             ? (long)oc_json_as_number(abort_ms) : -1;
        oc_json *result = provider->run(oc_param_string(params, "op"),
                                        oc_json_get(params, "input"),
                                        abort_after, &error);
        if (result) oc_reply(id, result);
        else oc_reply_error(id, error);
      }
    } else if (strcmp(method, "rpc_call") == 0) {
      const char *rpc_id = oc_param_string(params, "rpcID");
      const char *name = oc_param_string(params, "method");
      const oc_rpc *rpc = NULL;
      for (size_t i = 0; i < p->rpc_count; i++)
        if (strcmp(p->rpcs[i].id, rpc_id) == 0) rpc = &p->rpcs[i];
      oc_rpc_error rpc_error = {0};
      oc_json *result = NULL;
      if (disposed || !rpc) {
        char *message = (char *)malloc(strlen(rpc_id) + 32);
        sprintf(message, "RPC is unavailable: %s", rpc_id);
        rpc_error.type = "rpc.unavailable";
        rpc_error.message = message;
      } else {
        bool known = false;
        for (size_t i = 0; i < rpc->method_count; i++)
          if (strcmp(rpc->methods[i], name) == 0) known = true;
        if (!known) {
          char *message = (char *)malloc(strlen(rpc_id) + strlen(name) + 32);
          sprintf(message, "Unknown RPC method: %s.%s", rpc_id, name);
          rpc_error.type = "rpc.method_not_found";
          rpc_error.message = message;
        } else if (p->on_rpc) {
          result = p->on_rpc(rpc_id, name, oc_json_get(params, "input"),
                             &rpc_error);
          if (!result && !rpc_error.type) {
            rpc_error.type = "rpc.internal";
            rpc_error.message = "RPC call failed";
          }
        } else {
          rpc_error.type = "rpc.internal";
          rpc_error.message = "RPC call failed";
        }
      }
      oc_json *body = oc_json_object();
      if (result) {
        oc_json_set(body, "ok", oc_json_bool(true));
        oc_json_set(body, "result", result);
      } else {
        oc_json *failure = oc_json_object();
        oc_json_set(failure, "type", oc_json_string(rpc_error.type));
        oc_json_set(failure, "message", oc_json_string(rpc_error.message));
        if (rpc_error.data) oc_json_set(failure, "data", rpc_error.data);
        oc_json_set(body, "ok", oc_json_bool(false));
        oc_json_set(body, "failure", failure);
      }
      oc_reply(id, body);
    } else if (strcmp(method, "emit_event") == 0) {
      oc_json *event = oc_json_get(params, "event");
      if (event && p->on_event) p->on_event(event);
      oc_reply(id, oc_json_null());
    } else if (strcmp(method, "dispose") == 0) {
      disposed = true;
      if (p->on_dispose) p->on_dispose();
      oc_reply(id, oc_json_null());
    } else {
      char buf[512];
      snprintf(buf, sizeof buf, "Unknown plugin method: %s", method);
      oc_reply_error(id, buf);
    }
    free(error);
    oc_json_free(msg);
  }
}

/* ---------- TUI ---------- */

static oc_json *oc_slot_texts_json(const oc_tui_plugin *p) {
  oc_json *out = oc_json_array();
  for (size_t i = 0; i < p->slot_text_count; i++) {
    oc_json *entry = oc_json_object();
    oc_json_set(entry, "placement", oc_json_string(p->slot_texts[i].placement));
    oc_json_set(entry, "path", oc_json_string(p->slot_texts[i].path));
    oc_json_set(entry, "text", oc_json_string(p->slot_texts[i].text));
    oc_json_push(out, entry);
  }
  return out;
}

int oc_serve_tui(const oc_tui_plugin *p) {
  oc_json *ready = oc_json_object();
  oc_json_set(ready, "type", oc_json_string("ready"));
  oc_json_set(ready, "id", oc_json_string(p->id));
  oc_json *commands = oc_json_array();
  for (size_t i = 0; i < p->command_count; i++) {
    const oc_tui_command *c = &p->commands[i];
    oc_json *entry = oc_json_object();
    oc_json_set(entry, "key", oc_json_string(c->key));
    oc_json_set(entry, "id", c->id ? oc_json_string(c->id) : oc_json_null());
    oc_json_set(entry, "title",
                c->title ? oc_json_string(c->title) : oc_json_null());
    oc_json_set(entry, "description",
                c->description ? oc_json_string(c->description) : oc_json_null());
    if (c->slash) oc_json_set(entry, "slash", oc_json_string(c->slash));
    oc_json_push(commands, entry);
  }
  oc_json_set(ready, "commands", commands);
  oc_json_set(ready, "bindings", oc_json_array());
  oc_json_set(ready, "modes", oc_json_array());
  oc_json *toasts = oc_json_array();
  for (size_t i = 0; i < p->toast_count; i++) {
    oc_json *entry = oc_json_object();
    oc_json_set(entry, "message", oc_json_string(p->toasts[i]));
    oc_json_push(toasts, entry);
  }
  oc_json_set(ready, "toasts", toasts);
  oc_json_set(ready, "slots", oc_string_array(p->slots, p->slot_count));
  oc_json_set(ready, "slotTexts", oc_slot_texts_json(p));
  oc_json_set(ready, "pages", oc_json_array());
  oc_emit(ready);

  for (;;) {
    oc_json *msg = oc_next_message();
    if (!msg) return 0;
    const char *type = oc_json_as_string(oc_json_get(msg, "type"));
    if (type && strcmp(type, "dispatch") == 0) {
      const char *cid = oc_param_string(msg, "id");
      const oc_tui_command *command = NULL;
      for (size_t i = 0; i < p->command_count; i++) {
        const oc_tui_command *c = &p->commands[i];
        if (strcmp(cid, c->key) == 0 ||
            (c->id && strcmp(cid, c->id) == 0) ||
            (c->slash && strcmp(cid, c->slash) == 0))
          command = c;
      }
      oc_json *result = oc_json_object();
      oc_json_set(result, "type", oc_json_string("dispatch_result"));
      if (!command) {
        char buf[512];
        snprintf(buf, sizeof buf, "Unknown command: %s", cid);
        oc_json_set(result, "error", oc_json_string(buf));
        oc_json_set(result, "toasts", oc_json_array());
      } else {
        char **messages = NULL;
        size_t count = 0;
        char *error = NULL;
        const char *input = oc_json_as_string(oc_json_get(msg, "input"));
        if (command->run(input, &messages, &count, &error)) {
          oc_json *out = oc_json_array();
          for (size_t i = 0; i < count; i++) {
            oc_json *entry = oc_json_object();
            oc_json_set(entry, "message", oc_json_string(messages[i]));
            oc_json_push(out, entry);
            free(messages[i]);
          }
          free(messages);
          oc_json_set(result, "toasts", out);
        } else {
          oc_json_set(result, "error", oc_json_string(error ? error : "error"));
          oc_json_set(result, "toasts", oc_json_array());
          free(error);
        }
      }
      oc_json_set(result, "slotTexts", oc_slot_texts_json(p));
      oc_emit(result);
    } else if (type && strcmp(type, "slot_render") == 0) {
      oc_json *result = oc_json_object();
      oc_json_set(result, "type", oc_json_string("slot_render_result"));
      oc_json_set(result, "slotTexts", oc_slot_texts_json(p));
      oc_emit(result);
    } else if (type && strcmp(type, "cleanup") == 0) {
      if (p->on_cleanup) p->on_cleanup();
      oc_json *result = oc_json_object();
      oc_json_set(result, "type", oc_json_string("cleanup_result"));
      oc_emit(result);
      oc_json_free(msg);
      return 0;
    }
    oc_json_free(msg);
  }
}

#endif /* OC_PLUGIN_IMPLEMENTED */
#endif /* OC_PLUGIN_IMPLEMENTATION */
