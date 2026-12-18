#include "../opencode_plugin.hpp"

using namespace opencode;

int main() {
  TuiPlugin plugin;
  plugin.id = "example.cpp.tui";
  plugin.toasts = {"hello from cpp plugin"};
  plugin.slots = {"append:sidebar.content"};
  plugin.commands.push_back(
      {"example.hello", "example.hello", "Hello", std::nullopt, "hello",
       [](std::optional<std::string> input) {
         return std::vector<std::string>{"ran:" + input.value_or("")};
       }});
  return serve_tui(plugin);
}
