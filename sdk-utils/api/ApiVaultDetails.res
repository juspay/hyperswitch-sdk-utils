open CommonUtils

type vaultConfig =
  | HyperswitchVault({sdkAuthorization: string})
  | VgsVault({vaultId: string, environment: option<string>})

type vaultDetails = {
  vaultTypeStr: string,
  config: vaultConfig,
}

let optionalString = (dict, key) =>
  dict->Dict.get(key)->Option.flatMap(JSON.Decode.string)->getNonEmptyOption

let parseVaultDetails = (sessionTokenResponse: JSON.t): option<vaultDetails> => {
  sessionTokenResponse
  ->JSON.Decode.object
  ->Option.flatMap(root => root->Dict.get("vault_details"))
  ->Option.flatMap(JSON.Decode.object)
  ->Option.flatMap(vd => {
    let vaultTypeStr =
      vd->optionalString("vault_type")->Option.map(String.toLowerCase)->Option.getOr("")
    let vaultData = vd->Dict.get("vault_data")->Option.flatMap(JSON.Decode.object)

    switch (vaultTypeStr, vaultData) {
    | ("hyperswitch", Some(data)) =>
      data
      ->optionalString("sdk_authorization")
      ->Option.map(sdkAuthorization => {
        vaultTypeStr: "hyperswitch",
        config: HyperswitchVault({sdkAuthorization: sdkAuthorization}),
      })
    | ("vgs", Some(data)) =>
      data
      ->optionalString("vault_id")
      ->Option.map(vaultId => {
        vaultTypeStr: "vgs",
        config: VgsVault({vaultId, environment: data->optionalString("environment")}),
      })
    | _ => None
    }
  })
}
