// Checks shared by the mobile and web SDKs for data that comes from outside the SDK:
// URLs from API responses, sdkAuthorization claims, and values sent to remote logs.

// A URL supplied by an API response (redirect, 3DS, DDC) is used only when it is absolute
// https, or http when allowHttp (sandbox and integ keys, for local testing), and carries no
// credentials. javascript:, intent:, file:, protocol-relative and user@host URLs are refused.
let isSafeApiSuppliedUrl = (url: string, ~allowHttp: bool) => {
  let pattern = allowHttp
    ? %re("/^https?:\/\/[^\/?#@\\\s]+(?:[\/?#]|$)/i")
    : %re("/^https:\/\/[^\/?#@\\\s]+(?:[\/?#]|$)/i")
  pattern->RegExp.test(url)
}

// sdkAuthorization claims are unsigned, so they must never contradict the publishable key the
// merchant gave the SDK. No conflict when either side has no key.
let hasConflictingPublishableKey = (
  ~merchantPublishableKey: string,
  ~sdkAuthorizationPublishableKey: option<string>,
) =>
  switch (merchantPublishableKey, sdkAuthorizationPublishableKey) {
  | ("", _) | (_, None) => false
  | (merchantKey, Some(publishableKey)) => merchantKey !== publishableKey
  }

// Keys whose values must never leave the device through remote logging.
let sensitiveLogKeys = [
  "client_secret",
  "sdk_authorization",
  "ephemeral_key",
  "authorization",
  "api-key",
  "api_key",
  "card_number",
  "card_cvc",
  "card_exp_month",
  "card_exp_year",
  "cvc",
  "payment_token",
  "card_holder_name",
  "email",
  "phone",
  "phone_number",
  "first_name",
  "last_name",
  "line1",
  "line2",
  "line3",
  "zip",
]

let redactedValue = "REDACTED"

// Client secrets look like `pay_xxx_secret_yyy`: hide the secret part wherever it appears,
// and the value of any secret-carrying query parameter.
let redactUrl = (url: string) =>
  url
  ->String.replaceRegExp(
    %re("/((?:client_secret|sdk_authorization|ephemeral_key)=)[^&#\s]*/gi"),
    "$1" ++ redactedValue,
  )
  ->String.replaceRegExp(%re("/_secret_[A-Za-z0-9]+/g"), "_secret_" ++ redactedValue)

// Replaces the values of sensitiveLogKeys at any depth. Error bodies often arrive as JSON text:
// they are redacted inside, and any other text has its secrets hidden as in redactUrl.
let rec redactSensitiveData = (json: JSON.t): JSON.t =>
  switch json->JSON.Classify.classify {
  | Object(dict) =>
    dict
    ->Dict.toArray
    ->Array.map(((key, value)) => (
      key,
      sensitiveLogKeys->Array.includes(key->String.toLowerCase)
        ? redactedValue->JSON.Encode.string
        : value->redactSensitiveData,
    ))
    ->Dict.fromArray
    ->JSON.Encode.object
  | Array(arr) => arr->Array.map(redactSensitiveData)->JSON.Encode.array
  | String(str) =>
    switch try {Some(str->JSON.parseExn->JSON.Classify.classify)} catch {
    | _ => None
    } {
    | Some(Object(_) | Array(_)) =>
      str->JSON.parseExn->redactSensitiveData->JSON.stringify->JSON.Encode.string
    | _ => str->redactUrl->JSON.Encode.string
    }
  | _ => json
  }
