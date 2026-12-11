let authHeaders = (~publishableKey, ~sdkAuthorization="", ()) => {
  if sdkAuthorization->String.length > 0 {
    [
      ("Content-Type", "application/json"),
      ("Authorization", sdkAuthorization),
      ("Accept", "application/json"),
    ]->Dict.fromArray
  } else {
    [
      ("Content-Type", "application/json"),
      ("api-key", publishableKey),
      ("Accept", "application/json"),
    ]->Dict.fromArray
  }
}

let configAuthHeaders = (config: ApiClient.config) =>
  authHeaders(
    ~publishableKey=config.publishableKey,
    ~sdkAuthorization=config.sdkAuthorization->Option.getOr(""),
    (),
  )

let pollStatus = (config: ApiClient.config, ~pollId, ~noResponseLabel=?) =>
  config->ApiClient.request(
    ~event=ApiEvent.PollStatus,
    ~uri=`${config.baseUrl}/poll/status/${pollId}`,
    ~method_=#GET,
    ~headers=config->configAuthHeaders,
    ~noResponseLabel?,
    ~decode=json => json->CommonUtils.getDictFromJson->ApiThreeDsTypes.pollResponseItemToObjMapper,
  )

let authenticate = (config: ApiClient.config, ~url, ~body, ~noResponseLabel=?) =>
  config->ApiClient.request(
    ~event=ApiEvent.Authentication,
    ~uri=url,
    ~method_=#POST,
    ~headers=config->configAuthHeaders,
    ~body,
    ~noResponseLabel?,
    ~decode=ApiThreeDsTypes.authResponseItemToObjMapper,
  )

let authorize = (config: ApiClient.config, ~url, ~noResponseLabel=?) => {
  let sdkAuthorization = config.sdkAuthorization->Option.getOr("")
  config->ApiClient.request(
    ~event=ApiEvent.Authorize,
    ~uri=url,
    ~method_=#POST,
    ~headers=sdkAuthorization->String.length > 0
      ? [("Content-Type", "application/json"), ("Authorization", sdkAuthorization)]->Dict.fromArray
      : [("Content-Type", "application/json")]->Dict.fromArray,
    ~body="",
    ~noResponseLabel?,
    ~readSuccessBody=false,
    ~decode=_ => (),
  )
}
