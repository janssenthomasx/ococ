type env = { id : string }
let make_env ~catalog:_ ~credentials:_ ~connected_ids:_ ?db:_ ~directory:_ ~text_generate:_ ~user_agent:_ () = { id = "" }
let base64_encode _bytes = ""
let generate_image _env _payload = Error (Server_media.Unavailable { message=""; service=None })
let generate_decisions _env _payload = Error (Server_media.Unavailable { message=""; service=None })
let video_create _env _payload = Error (Server_media.Unavailable { message=""; service=None })
let video_cancel _env _id = Ok ()
let video_get _env _id = Error (Server_media.Unavailable { message=""; service=None })
let video_blob_bytes _env _blob = None
let configure _env = ()
let base _env = ""
let video_download_url _env _provider_id _url = Error (Server_media.Unavailable { message=""; service=None })
