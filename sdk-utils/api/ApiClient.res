/* React Native gives Android's OkHttp client no transport timeouts
 at all (iOS's NSURLSession defaults to 60 s) */
let requestTimeoutMs = 60_000

type logPhase =
  | Request
  | Response({statusCode: string, body: JSON.t})
  | Err({statusCode: string, body: JSON.t})
  | NoResponse({error: JSON.t})

type logger = (ApiEvent.t, ~url: string, logPhase) => unit

type config = {
  baseUrl: string,
  publishableKey: string,
  sdkAuthorization: option<string>,
  appId: option<string>,
  platformHeader: string,
  logger: option<logger>,
}

type failure = {statusCode: string, body: JSON.t}

type response<'a> =
  | Success('a)
  | Failure(failure)
  | NoResponse

let toJson = (response: response<JSON.t>) =>
  switch response {
  | Success(json) => json
  | Failure({body}) => body
  | NoResponse => JSON.Encode.null
  }

let getHeader = (~apiKey, ~appId, ~redirectUri="", ~sdkAuthorization="", ()) => {
  let appIdHeader = appId->Option.getOr("")->String.replace(".hyperswitch://", "")
  if sdkAuthorization->String.length > 0 {
    [
      ("Authorization", sdkAuthorization),
      ("x-app-id", appIdHeader),
      ("x-redirect-uri", redirectUri),
    ]->Dict.fromArray
  } else {
    [
      ("api-key", apiKey),
      ("x-app-id", appIdHeader),
      ("x-redirect-uri", redirectUri),
    ]->Dict.fromArray
  }
}

let headers = (config: config, ~redirectUri=?) =>
  getHeader(
    ~apiKey=config.publishableKey,
    ~appId=config.appId,
    ~redirectUri?,
    ~sdkAuthorization=config.sdkAuthorization->Option.getOr(""),
    (),
  )

let errorMessage = (err, defaultError) =>
  switch err->Exn.asJsExn {
  | Some(exn) => exn->Exn.message->Option.getOr(defaultError)->JSON.Encode.string
  | None => defaultError->JSON.Encode.string
  }

exception FetchError(string)

let fetchRaw = (
  ~uri,
  ~bodyStr: string="",
  ~headers=Dict.make(),
  ~method_: Fetch.method,
  ~mode: option<Fetch.requestMode>=?,
  ~platformHeader="",
  ~dontUseDefaultHeader=false,
) => {
  if !dontUseDefaultHeader {
    headers->Dict.set("Content-Type", "application/json")
    headers->Dict.set("X-Client-Platform", platformHeader)
  }

  let body = switch method_ {
  | #GET => Promise.resolve(None)
  | _ => Promise.resolve(Some(Fetch.Body.string(bodyStr)))
  }

  open Promise

  body->then(body => {
    let controller = Fetch.AbortController.make()
    let deadline = setTimeout(() => controller->Fetch.AbortController.abort, requestTimeoutMs)
    Fetch.fetch(
      uri,
      (
        {
          method: method_,
          ?body,
          headers: Fetch.Headers.fromObject(headers->Obj.magic),
          ?mode,
          signal: controller->Fetch.AbortController.signal,
        }: Fetch.Request.init
      ),
    )
    ->catch(err => {
      clearTimeout(deadline)
      Promise.reject(FetchError(err->errorMessage(`API call failed: ${uri}`)->JSON.stringify))
    })
    ->then(resp => {
      clearTimeout(deadline)
      Promise.resolve(resp)
    })
  })
}

let log = (config: config, event, ~url, phase) =>
  config.logger->Option.forEach(logger => logger(event, ~url, phase))

let request = async (
  config: config,
  ~event: ApiEvent.t,
  ~uri,
  ~method_: Fetch.method,
  ~headers,
  ~body=?,
  ~noResponseLabel=?,
  ~readSuccessBody=true,
  ~decode: JSON.t => 'a,
): response<'a> => {
  try {
    config->log(event, ~url=uri, Request)

    let data = await fetchRaw(
      ~uri,
      ~method_,
      ~headers,
      ~bodyStr=body->Option.getOr(""),
      ~platformHeader=config.platformHeader,
    )

    let statusCode = data->Fetch.Response.status->Int.toString

    if statusCode->String.charAt(0) === "2" {
      let json = readSuccessBody ? await data->Fetch.Response.json : JSON.Encode.null
      config->log(event, ~url=uri, Response({statusCode, body: json}))
      Success(decode(json))
    } else {
      let error = await data->Fetch.Response.json
      config->log(event, ~url=uri, Err({statusCode, body: error}))
      Failure({statusCode, body: error})
    }
  } catch {
  | err =>
    config->log(
      event,
      ~url=uri,
      NoResponse({
        error: err->errorMessage(noResponseLabel->Option.getOr(`API call failed: ${uri}`)),
      }),
    )
    NoResponse
  }
}
