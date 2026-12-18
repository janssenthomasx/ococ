#define OC_PLUGIN_IMPLEMENTATION
#include "../opencode_plugin.h"

#include <stdlib.h>
#include <string.h>

static oc_json *prompt_hook(const oc_json *event, char **error) {
  (void)error;
  oc_json *out = oc_json_clone(event);
  const char *text = oc_json_as_string(oc_json_get(event, "text"));
  if (text) {
    char *joined = malloc(strlen(text) + 16);
    sprintf(joined, "%s [c-plugin]", text);
    oc_json_set(out, "text", oc_json_string(joined));
    free(joined);
  }
  return out;
}

static oc_json *echo_tool(const oc_json *input, const oc_json *context,
                          char **error) {
  (void)context;
  (void)error;
  const char *text = oc_json_as_string(oc_json_get(input, "text"));
  char *content = malloc(strlen(text ? text : "") + 8);
  sprintf(content, "echo:%s", text ? text : "");
  oc_json *out = oc_json_object();
  oc_json_set(out, "output", oc_json_clone(input));
  oc_json_set(out, "content", oc_json_string(content));
  free(content);
  return out;
}

static const oc_hook hooks[] = {
  { "session", "prompt", NULL, prompt_hook },
};
static const oc_tool tools[] = {
  { "echo", "Echo input", "{\"type\":\"object\"}", echo_tool },
};

int main(void) {
  oc_server_plugin plugin = {
    .id = "example.c",
    .hooks = hooks, .hook_count = 1,
    .tools = tools, .tool_count = 1,
  };
  return oc_serve_server(&plugin);
}
