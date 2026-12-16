type statusType = {
  status: string,
  message: string,
}

type sdkEphemeralKey = {
  kty: string,
  crv: string,
  x: string,
  y: string,
}

type sdkInformation = {
  sdk_app_id: string,
  sdk_enc_data: string,
  sdk_ephem_pub_key: sdkEphemeralKey,
  sdk_trans_id: string,
  sdk_reference_number: string,
  sdk_max_timeout: int,
}
type authCallBody = {
  client_secret?: string,
  device_channel: string,
  threeds_method_comp_ind: string,
  sdk_information: sdkInformation,
}

type aReqParams = {
  deviceData: string,
  messageVersion: string,
  sdkTransId: string,
  sdkAppId: string,
  sdkEphemeralKey: Js.Json.t,
  sdkReferenceNo: string,
}
type authCallResponse = {
  transStatus: string,
  acsSignedContent: string,
  acsRefNumber: string,
  acsTransactionId: string,
  threeDSRequestorAppURL: option<string>,
  threeDSServerTransId: string,
  dsTransactionId: string,
}

type pollCallResponse = {
  pollId: string,
  status: string,
}

type errorType = {
  errorCode: string,
  errorMessage: string,
}

type authResponse = AUTH_RESPONSE(authCallResponse) | AUTH_ERROR(errorType)

let authResponseItemToObjMapper = (dict): authResponse => {
  dict->ApiErrors.isError
    ? AUTH_ERROR({
        errorCode: dict->ApiErrors.getErrorCode,
        errorMessage: dict->ApiErrors.getErrorMessage,
      })
    : AUTH_RESPONSE({
        transStatus: dict->CommonUtils.getDictFromJson->CommonUtils.getString("trans_status", ""),
        acsSignedContent: dict
        ->CommonUtils.getDictFromJson
        ->CommonUtils.getString("acs_signed_content", ""),
        acsRefNumber: dict
        ->CommonUtils.getDictFromJson
        ->CommonUtils.getString("acs_reference_number", ""),
        acsTransactionId: dict
        ->CommonUtils.getDictFromJson
        ->CommonUtils.getString("acs_trans_id", ""),
        threeDSRequestorAppURL: dict
        ->CommonUtils.getDictFromJson
        ->CommonUtils.getOptionString("three_ds_requestor_app_url"),
        threeDSServerTransId: dict
        ->CommonUtils.getDictFromJson
        ->CommonUtils.getString("three_dsserver_trans_id", ""),
        dsTransactionId: "",
      })
}

let pollResponseItemToObjMapper = (dict): pollCallResponse => {
  {
    pollId: dict->CommonUtils.getString("poll_id", ""),
    status: dict->CommonUtils.getString("status", ""),
  }
}
