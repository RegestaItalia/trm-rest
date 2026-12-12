# abaplint stubs

Signature-only stubs of SAP's REST library (`CL_REST_*`, `IF_REST_*`) for abaplint.
The stubs in https://github.com/abaplint/deps cover only a few methods of these objects,
so `check_syntax` reported every `mo_request->get_method( )`, `if_rest_resource~get` and so
on as unknown. These files replace those stubs: same names, signatures copied from
SAP_BASIS 758. They are loaded as an abaplint dependency (see `abaplint.json`) and are
never deployed; abapGit only serializes `/src/`.

Add a method here when trm-rest starts using a REST API member that is not stubbed yet.
