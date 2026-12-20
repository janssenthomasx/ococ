type status = Auth_models.status

type integration = {
  id : string;
  name : string;
  metadata_source : string option;
  methods : Auth_login.method_ list;
  connections : Auth_models.connection list;
  experimental_status : status option;
}
