let fetchJson = (~url, ~decode) =>
  ApiClient.fetchRaw(
    ~uri=url,
    ~method_=#GET,
    ~headers=[("Accept-Encoding", "br, gzip")]->Dict.fromArray,
    ~dontUseDefaultHeader=true,
  )
  ->Promise.then(response => response->Fetch.Response.json)
  ->Promise.then(json => Promise.resolve(Some(decode(json))))
  ->Promise.catch(_ => Promise.resolve(None))

let fetchText = url =>
  Fetch.fetch(
    url,
    {
      method: #GET,
    },
  )->Promise.then(Fetch.Response.text)
