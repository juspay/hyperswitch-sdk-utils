let send = (~uri, ~body, ~headers, ~platformHeader) =>
  ApiClient.fetchRaw(
    ~uri,
    ~method_=#POST,
    ~bodyStr=body,
    ~headers,
    ~mode=#"no-cors",
    ~platformHeader,
  )
  ->Promise.then(response => response->Fetch.Response.json)
  ->Promise.catch(_ => Promise.resolve(JSON.Encode.null))
  ->ignore
