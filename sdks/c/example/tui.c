#define OC_PLUGIN_IMPLEMENTATION
#include "../opencode_plugin.h"

#include <stdlib.h>
#include <string.h>

static bool hello(const char *input, char ***toasts, size_t *count,
                  char **error) {
  (void)error;
  const char *text = input ? input : "";
  char *message = malloc(strlen(text) + 8);
  sprintf(message, "ran:%s", text);
  *toasts = malloc(sizeof(char *));
  (*toasts)[0] = message;
  *count = 1;
  return true;
}

static const oc_tui_command commands[] = {
  { "example.hello", "example.hello", "Hello", NULL, "hello", hello },
};
static const char *const toasts[] = { "hello from c plugin" };
static const char *const slots[] = { "append:sidebar.content" };

int main(void) {
  oc_tui_plugin plugin = {
    .id = "example.c.tui",
    .commands = commands, .command_count = 1,
    .toasts = toasts, .toast_count = 1,
    .slots = slots, .slot_count = 1,
  };
  return oc_serve_tui(&plugin);
}
