let sessionUrl = (config: ApiClient.config, ~pmSessionId) =>
  `${config.baseUrl}/v1/payment-method-sessions/${pmSessionId}`

let list = (config: ApiClient.config, ~pmSessionId) =>
  config->ApiClient.request(
    ~event=ApiEvent.PaymentMethodSessionList,
    ~uri=`${config->sessionUrl(~pmSessionId)}/list-payment-methods`,
    ~method_=#GET,
    ~headers=config->ApiClient.headers,
    ~decode=json => json,
  )

let delete = (config: ApiClient.config, ~pmSessionId, ~paymentMethodToken) =>
  config->ApiClient.request(
    ~event=ApiEvent.DeletePaymentMethod,
    ~uri=config->sessionUrl(~pmSessionId),
    ~method_=#DELETE,
    ~headers=config->ApiClient.headers,
    ~body=[("payment_method_token", paymentMethodToken->JSON.Encode.string)]
    ->Dict.fromArray
    ->JSON.Encode.object
    ->JSON.stringify,
    ~decode=json => json,
  )

let update = (config: ApiClient.config, ~pmSessionId, ~paymentMethodToken, ~cardDetails) =>
  config->ApiClient.request(
    ~event=ApiEvent.UpdatePaymentMethod,
    ~uri=`${config->sessionUrl(~pmSessionId)}/update-saved-payment-method`,
    ~method_=#PUT,
    ~headers=config->ApiClient.headers,
    ~body=[
      ("payment_method_token", paymentMethodToken->JSON.Encode.string),
      ("payment_method_data", [("card", cardDetails)]->Dict.fromArray->JSON.Encode.object),
    ]
    ->Dict.fromArray
    ->JSON.Encode.object
    ->JSON.stringify,
    ~decode=json => json,
  )
