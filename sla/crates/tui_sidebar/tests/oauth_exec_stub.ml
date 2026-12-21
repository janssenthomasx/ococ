type env = { script : (Credential.value option, Oauth_refresh.error) result }
let resolve_credential env _store ?lock_dir:_ ~id:_ () = env.script
