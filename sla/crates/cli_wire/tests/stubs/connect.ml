type status = Auth_models.status

type integration = {
  id : string;
  name : string;
  metadata_source : string option;
  methods : Auth_login.method_ list;
  connections : Auth_models.connection list;
  experimental_status : status option;
}

let of_auth_login (item : Auth_login.integration) : integration =
  {
    id = item.id;
    name = item.name;
    metadata_source = item.metadata_source;
    methods = item.methods;
    connections = item.connections;
    experimental_status = item.experimental_status;
  }

let to_auth_login (item : integration) : Auth_login.integration =
  {
    id = item.id;
    name = item.name;
    metadata_source = item.metadata_source;
    methods = item.methods;
    connections = item.connections;
    experimental_status = item.experimental_status;
  }
