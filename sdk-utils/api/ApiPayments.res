let hasSdkAuthorization = (config: ApiClient.config) =>
  config.sdkAuthorization->CommonUtils.getNonEmptyOption->Option.isSome

let clientSecretQuery = (config: ApiClient.config, ~clientSecret, ~separator) =>
  hasSdkAuthorization(config) ? "" : `${separator}client_secret=${clientSecret}`

let decodeIntent = json => json->CommonUtils.getDictFromJson->ApiPaymentConfirm.itemToObjMapper

let toIntent = (response: ApiClient.response<ApiPaymentConfirm.intent>) =>
  switch response {
  | ApiClient.Success(intent) => intent
  | ApiClient.Failure({body}) => body->decodeIntent
  | ApiClient.NoResponse => Dict.make()->ApiPaymentConfirm.itemToObjMapper
  }

let statusOf = (response: ApiClient.response<ApiPaymentConfirm.intent>) =>
  switch response {
  | ApiClient.NoResponse => None
  | response => Some(toIntent(response).status)
  }

let retrieve = (config: ApiClient.config, ~paymentId, ~clientSecret, ~forceSync=false) =>
  config->ApiClient.request(
    ~event=ApiEvent.Retrieve,
    ~uri=`${config.baseUrl}/payments/${paymentId}?force_sync=${forceSync
        ? "true"
        : "false"}${config->clientSecretQuery(~clientSecret, ~separator="&")}`,
    ~method_=#GET,
    ~headers=config->ApiClient.headers,
    ~decode=decodeIntent,
  )

let clientList = (config: ApiClient.config, ~paymentId, ~clientSecret) =>
  config->ApiClient.request(
    ~event=ApiEvent.ClientList,
    ~uri=`${config.baseUrl}/payments/${paymentId}/client${config->clientSecretQuery(
        ~clientSecret,
        ~separator="?",
      )}`,
    ~method_=#GET,
    ~headers=config->ApiClient.headers,
    ~decode=json => json,
  )

let sessionTokensBody = (~paymentId, ~clientSecret, ~sdkAuthorization=?, ~wallets) => {
  let baseArr = [
    ("payment_id", paymentId->JSON.Encode.string),
    ("wallets", wallets->JSON.Encode.array),
  ]
  let bodyArr = switch sdkAuthorization->CommonUtils.getNonEmptyOption {
  | Some(_) => baseArr
  | None => baseArr->Array.concat([("client_secret", clientSecret->JSON.Encode.string)])
  }
  bodyArr
  ->Dict.fromArray
  ->JSON.Encode.object
  ->JSON.stringify
}

let sessionTokens = (config: ApiClient.config, ~paymentId, ~clientSecret, ~wallets=[]) =>
  config->ApiClient.request(
    ~event=ApiEvent.Sessions,
    ~uri=`${config.baseUrl}/payments/session_tokens`,
    ~method_=#POST,
    ~headers=config->ApiClient.headers,
    ~body=sessionTokensBody(
      ~paymentId,
      ~clientSecret,
      ~sdkAuthorization=?config.sdkAuthorization,
      ~wallets,
    ),
    ~decode=json => json,
  )

let sdkConfig = (config: ApiClient.config, ~platformGroup, ~clientSecret) =>
  config->ApiClient.request(
    ~event=ApiEvent.SdkConfig,
    ~uri=`${config.baseUrl}/v1/sdk/configs/${platformGroup}/sdk_config.json?client_secret=${clientSecret}`,
    ~method_=#GET,
    ~headers=config->ApiClient.headers,
    ~decode=json => json,
  )

let postSessionTokens = (config: ApiClient.config, ~paymentId, ~body) =>
  config->ApiClient.request(
    ~event=ApiEvent.PostSessionTokens,
    ~uri=`${config.baseUrl}/payments/${paymentId}/post_session_tokens`,
    ~method_=#POST,
    ~headers=config->ApiClient.headers,
    ~body,
    ~decode=json => json,
  )

let confirm = (config: ApiClient.config, ~paymentId, ~body) =>
  config->ApiClient.request(
    ~event=ApiEvent.Confirm,
    ~uri=`${config.baseUrl}/payments/${paymentId}/confirm`,
    ~method_=#POST,
    ~headers=config->ApiClient.headers,
    ~body,
    ~decode=decodeIntent,
  )

let eligibility = (config: ApiClient.config, ~paymentId, ~paymentMethodType, ~paymentMethodData) =>
  {...config, logger: None}->ApiClient.request(
    ~event=ApiEvent.Eligibility,
    ~uri=`${config.baseUrl}/payments/${paymentId}/eligibility`,
    ~method_=#POST,
    ~headers=config->ApiClient.headers,
    ~body=[
      ("payment_method_type", paymentMethodType->JSON.Encode.string),
      ("payment_method_data", paymentMethodData),
    ]
    ->Dict.fromArray
    ->JSON.Encode.object
    ->JSON.stringify,
    ~decode=json => json,
  )
