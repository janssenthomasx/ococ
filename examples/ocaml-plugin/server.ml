open Plugin_sdk

let () =
  serve_server
    {
      (default_server ~id:"example.ocaml") with
      hooks =
        [
          {
            domain = "session";
            name = "prompt";
            provider_id = None;
            run =
              (fun event ->
                match Json.find "text" event with
                | Some (Json.String text) ->
                    Ok
                      (Json.Object
                         [ ("text", Json.String (text ^ " [ocaml-plugin]")) ])
                | _ -> Ok event);
          };
        ];
      tools =
        [
          {
            name = "echo";
            description = "Echo input";
            input = Some (Json.Object [ ("type", Json.String "object") ]);
            run =
              (fun ~input ~context:_ ->
                Ok
                  (Json.Object
                     [
                       ("output", input);
                       ( "content",
                         Json.String
                           ("echo:"
                           ^
                           match Json.find "text" input with
                           | Some (Json.String text) -> text
                           | _ -> "") );
                     ]));
          };
        ];
    }
