let shouldEmitEvent = (
  ~eventType: PaymentEventTypes.events,
  ~subscribedEvents: array<PaymentEventTypes.events>,
): bool => {
  if subscribedEvents->Array.length === 0 {
    false
  } else {
    subscribedEvents->Array.some(subscribed => subscribed === eventType)
  }
}

type cardInfo = {
  bin: option<string>,
  extendedBin: option<string>,
  last4: option<string>,
  brand: option<string>,
  expiryMonth: option<string>,
  expiryYear: option<string>,
  formattedExpiry: option<string>,
  isCardNumberComplete: bool,
  isCvcComplete: bool,
  isExpiryComplete: bool,
  isCardNumberValid: bool,
  isExpiryValid: bool,
}

let standardBinLength = 6
let extendedBinLength = 8
let extendedBinPanLength = 16
let fixedLengthBrands = ["MASTERCARD", "DISCOVER", "JCB"]
let variableLengthBrands = ["VISA", "UNIONPAY"]

let isExtendedBinAllowed = (~brand: string, ~isComplete16: bool=false) => {
  let normalizedBrand = brand->String.replaceRegExp(%re("/[^a-zA-Z]/g"), "")->String.toUpperCase
  fixedLengthBrands->Array.includes(normalizedBrand) ||
    (isComplete16 && variableLengthBrands->Array.includes(normalizedBrand))
}

let getTruncatedBins = (~digits: string, ~brand: string, ~isComplete16: bool=false) => {
  let len = digits->String.length
  let bin = if len >= standardBinLength {
    Some(digits->String.substring(~start=0, ~end=standardBinLength))
  } else {
    None
  }
  let extendedBin = if len >= extendedBinLength && isExtendedBinAllowed(~brand, ~isComplete16) {
    Some(digits->String.substring(~start=0, ~end=extendedBinLength))
  } else {
    None
  }
  (bin, extendedBin)
}

let buildCardInfo = (
  ~cardNumber: string,
  ~expiry: string,
  ~cvc: string,
  ~brand: string,
): cardInfo => {
  let cleanNumber = cardNumber->Validation.clearSpaces
  let len = cleanNumber->String.length

  let isCardNumberValid = Validation.cardValid(cardNumber, brand)
  let isCardNumberComplete =
    Validation.isCardNumberEqualsMax(cleanNumber, brand) && isCardNumberValid

  let (bin, extendedBin) = getTruncatedBins(
    ~digits=cleanNumber,
    ~brand,
    ~isComplete16=isCardNumberComplete && len == extendedBinPanLength,
  )

  let last4 = if isCardNumberComplete {
    Some(cleanNumber->String.substring(~start=len - 4, ~end=len))
  } else {
    None
  }

  let (month, year) = expiry->Validation.getExpiryDates
  let expiryMonth = if month !== "" {
    Some(month)
  } else {
    None
  }
  let expiryYear = if year->String.length == 4 {
    Some(year)
  } else {
    None
  }

  let formattedExpiry = if month !== "" && year->String.length == 4 {
    Some(expiry)
  } else {
    None
  }

  let isExpiryValid = Validation.checkCardExpiry(expiry)

  let isExpiryComplete = isExpiryValid
  let isCvcComplete = Validation.checkCardCVC(cvc, brand)

  {
    bin,
    extendedBin,
    last4,
    brand: if brand === "" {
      None
    } else {
      Some(brand)
    },
    expiryMonth,
    expiryYear,
    formattedExpiry,
    isCardNumberComplete,
    isCvcComplete,
    isExpiryComplete,
    isCardNumberValid,
    isExpiryValid,
  }
}

let buildCardInfoFromSavedCard = (
  ~bin: string,
  ~last4: string,
  ~brand: string,
  ~expiryMonth: string,
  ~expiryYear: string,
  ~isCvcComplete: bool,
): cardInfo => {
  let shortYear = if expiryYear->String.length >= 4 {
    expiryYear->String.substring(~start=2, ~end=4)
  } else {
    expiryYear
  }
  let formattedExpiry = `${expiryMonth}/${shortYear}`

  let (bin, extendedBin) = getTruncatedBins(~digits=bin->Validation.clearSpaces, ~brand)
  let lastLen = last4->String.length
  let last4 = lastLen > 4 ? last4->String.substring(~start=lastLen - 4, ~end=lastLen) : last4

  {
    bin,
    extendedBin,
    last4: Some(last4),
    brand: Some(brand),
    expiryMonth: Some(expiryMonth),
    expiryYear: Some(expiryYear),
    formattedExpiry: Some(formattedExpiry),
    isCardNumberComplete: true,
    isCardNumberValid: true,
    isExpiryComplete: true,
    isExpiryValid: true,
    isCvcComplete,
  }
}

let cardInfoToJson = (info: cardInfo): JSON.t => {
  [
    ("bin", info.bin->Option.map(JSON.Encode.string)->Option.getOr(JSON.Null)),
    ("extendedBin", info.extendedBin->Option.map(JSON.Encode.string)->Option.getOr(JSON.Null)),
    ("last4", info.last4->Option.map(JSON.Encode.string)->Option.getOr(JSON.Null)),
    ("brand", info.brand->Option.map(JSON.Encode.string)->Option.getOr(JSON.Null)),
    ("expiryMonth", info.expiryMonth->Option.map(JSON.Encode.string)->Option.getOr(JSON.Null)),
    ("expiryYear", info.expiryYear->Option.map(JSON.Encode.string)->Option.getOr(JSON.Null)),
    (
      "formattedExpiry",
      info.formattedExpiry->Option.map(JSON.Encode.string)->Option.getOr(JSON.Null),
    ),
    ("isCardNumberComplete", info.isCardNumberComplete->JSON.Encode.bool),
    ("isCvcComplete", info.isCvcComplete->JSON.Encode.bool),
    ("isExpiryComplete", info.isExpiryComplete->JSON.Encode.bool),
    ("isCardNumberValid", info.isCardNumberValid->JSON.Encode.bool),
    ("isExpiryValid", info.isExpiryValid->JSON.Encode.bool),
  ]
  ->Dict.fromArray
  ->JSON.Encode.object
}

type paymentMethodStatusEvent = {
  paymentMethod: string,
  paymentMethodType: string,
  isSavedPaymentMethod: bool,
  isOneClickWallet: bool,
}

let buildPaymentMethodStatusEvent = (
  ~paymentMethod: string,
  ~paymentMethodType: string,
  ~isSavedPaymentMethod: bool=false,
  ~isOneClickWallet: bool=false,
): paymentMethodStatusEvent => {
  {paymentMethod, paymentMethodType, isSavedPaymentMethod, isOneClickWallet}
}

let paymentMethodStatusEventToJson = (
  ~paymentMethod: string,
  ~paymentMethodType: string,
  ~isSavedPaymentMethod: bool=false,
  ~isOneClickWallet: bool=false,
): JSON.t => {
  [
    ("paymentMethod", paymentMethod->JSON.Encode.string),
    ("isSavedPaymentMethod", isSavedPaymentMethod->JSON.Encode.bool),
    ("paymentMethodType", paymentMethodType->JSON.Encode.string),
    ("isOneClickWallet", isOneClickWallet->JSON.Encode.bool),
  ]
  ->Dict.fromArray
  ->JSON.Encode.object
}

type formStatusEvent = {status: string}

let buildFormStatusEvent = (~status: PaymentEventTypes.formStatusValue): formStatusEvent => {
  {status: PaymentEventTypes.formStatusValueToString(status)}
}

let formStatusEventToJson = (~status: PaymentEventTypes.formStatusValue): JSON.t => {
  [("status", status->PaymentEventTypes.formStatusValueToString->JSON.Encode.string)]
  ->Dict.fromArray
  ->JSON.Encode.object
}

type paymentMethodInfoAddress = {
  country: string,
  state: string,
  postalCode: string,
}

let buildPaymentMethodInfoAddress = (
  ~country: string,
  ~state: string,
  ~postalCode: string,
): paymentMethodInfoAddress => {
  {country, state, postalCode}
}

let paymentMethodInfoAddressToJson = (
  ~country: string,
  ~state: string,
  ~postalCode: string,
): JSON.t => {
  [
    ("country", country->JSON.Encode.string),
    ("state", state->JSON.Encode.string),
    ("postalCode", postalCode->JSON.Encode.string),
  ]
  ->Dict.fromArray
  ->JSON.Encode.object
}

let computeFormStatus = (~isComplete: bool, ~isEmpty: bool): PaymentEventTypes.formStatusValue => {
  if isComplete {
    Complete
  } else if isEmpty {
    Empty
  } else {
    Filling
  }
}

type cvcStatusEvent = {
  isCvcFocused: option<bool>,
  isCvcBlur: option<bool>,
  isCvcEmpty: bool,
  isCvcComplete: bool,
}

let buildCvcStatusEvent = (
  ~isCvcFocused=?,
  ~isCvcBlur=?,
  ~isCvcEmpty: bool=true,
  ~isCvcComplete: bool=false,
): cvcStatusEvent => {
  {isCvcFocused, isCvcBlur, isCvcEmpty, isCvcComplete}
}

let cvcStatusEventToJson = (event: cvcStatusEvent): JSON.t => {
  let baseFields = [
    ("isCvcEmpty", event.isCvcEmpty->JSON.Encode.bool),
    ("isCvcComplete", event.isCvcComplete->JSON.Encode.bool),
  ]
  let withFocused = switch event.isCvcFocused {
  | Some(v) => Array.concat(baseFields, [("isCvcFocused", v->JSON.Encode.bool)])
  | None => baseFields
  }
  let withBlur = switch event.isCvcBlur {
  | Some(v) => Array.concat(withFocused, [("isCvcBlur", v->JSON.Encode.bool)])
  | None => withFocused
  }
  [("cvcStatus", withBlur->Dict.fromArray->JSON.Encode.object)]
  ->Dict.fromArray
  ->JSON.Encode.object
}

type surchargeType = {
  \"type": string,
  value: float,
}

type surchargeEvent = {
  surcharge: surchargeType,
  taxOnSurcharge: option<float>,
  displaySurchargeAmount: float,
  displayTaxOnSurchargeAmount: float,
  displayTotalSurchargeAmount: float,
}

let buildSurchargeEvent = (
  ~surcharge: surchargeType,
  ~taxOnSurcharge: option<float>=None,
  ~displaySurchargeAmount: float=0.0,
  ~displayTaxOnSurchargeAmount: float=0.0,
  ~displayTotalSurchargeAmount: float=0.0,
): surchargeEvent => {
  {
    surcharge,
    taxOnSurcharge,
    displaySurchargeAmount,
    displayTaxOnSurchargeAmount,
    displayTotalSurchargeAmount,
  }
}

let surchargeEventToJson = (event: surchargeEvent): JSON.t => {
  let surchargeJson =
    [
      ("type", event.surcharge.\"type"->JSON.Encode.string),
      ("value", event.surcharge.value->JSON.Encode.float),
    ]
    ->Dict.fromArray
    ->JSON.Encode.object

  let baseFields = [
    ("surcharge", surchargeJson),
    (
      "taxOnSurcharge",
      event.taxOnSurcharge->Option.map(JSON.Encode.float)->Option.getOr(JSON.Null),
    ),
    ("displaySurchargeAmount", event.displaySurchargeAmount->JSON.Encode.float),
    ("displayTaxOnSurchargeAmount", event.displayTaxOnSurchargeAmount->JSON.Encode.float),
    ("displayTotalSurchargeAmount", event.displayTotalSurchargeAmount->JSON.Encode.float),
  ]

  baseFields->Dict.fromArray->JSON.Encode.object
}

type eligibleOffer = {
  offerQuoteId: string,
  offerAmount: int,
  currency: string,
  code: string,
  title: string,
  description: string,
}

type offersEvent = {
  offers: array<eligibleOffer>,
}

let buildOffersEvent = (~offers=[]) => {
  {offers: offers}
}

let offersEventToJson = (event: offersEvent): JSON.t => {
  let offers =
    event.offers
    ->Array.map(offer =>
      [
        ("offerQuoteId", offer.offerQuoteId->JSON.Encode.string),
        ("offerAmount", offer.offerAmount->JSON.Encode.int),
        ("currency", offer.currency->JSON.Encode.string),
        ("code", offer.code->JSON.Encode.string),
        ("title", offer.title->JSON.Encode.string),
        ("description", offer.description->JSON.Encode.string),
      ]
      ->Dict.fromArray
      ->JSON.Encode.object
    )
    ->JSON.Encode.array

  [("offers", offers)]
  ->Dict.fromArray
  ->JSON.Encode.object
}

let paymentMethodFlowCancelEventToJson = (
  ~paymentMethod: string,
  ~paymentMethodType: string,
  ~canRetryPayment: bool,
): JSON.t => {
  [
    ("paymentMethod", paymentMethod->JSON.Encode.string),
    ("paymentMethodType", paymentMethodType->JSON.Encode.string),
    ("canRetryPayment", canRetryPayment->JSON.Encode.bool),
  ]
  ->Dict.fromArray
  ->JSON.Encode.object
}
