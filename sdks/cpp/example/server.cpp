#include "../opencode_plugin.hpp"

using namespace opencode;

int main() {
  ServerPlugin plugin;
  plugin.id = "example.cpp";
  plugin.hooks.push_back({"session", "prompt", std::nullopt,
                          [](const Json &event) {
                            Json out = event.clone();
                            if (auto text = event.get("text").as_string())
                              out.set("text", Json(*text + " [cpp-plugin]"));
                            return out;
                          }});
  plugin.tools.push_back(
      {"echo", "Echo input", Json::parse("{\"type\":\"object\"}"),
       [](const Json &input, const Json &) {
         Json out = Json::object();
         out.set("output", input.clone());
         out.set("content",
                 Json("echo:" + input.get("text").string_or()));
         return out;
       }});
  return serve_server(plugin);
}
