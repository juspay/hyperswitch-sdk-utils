let isError = (res: JSON.t) => {
  res
  ->JSON.Decode.object
  ->Option.getOr(Dict.make())
  ->Dict.get("error")
  ->Option.isSome
}

let getErrorCode = (res: JSON.t) => {
  res
  ->JSON.Decode.object
  ->Option.getOr(Dict.make())
  ->Dict.get("error")
  ->Option.getOr(JSON.Encode.null)
  ->JSON.Decode.object
  ->Option.getOr(Dict.make())
  ->Dict.get("code")
  ->Option.getOr(JSON.Encode.null)
  ->JSON.stringify
}

let getErrorMessage = (res: JSON.t) => {
  res
  ->JSON.Decode.object
  ->Option.getOr(Dict.make())
  ->Dict.get("error")
  ->Option.getOr(JSON.Encode.null)
  ->JSON.Decode.object
  ->Option.getOr(Dict.make())
  ->Dict.get("message")
  ->Option.getOr(JSON.Encode.null)
  ->JSON.stringify
}
