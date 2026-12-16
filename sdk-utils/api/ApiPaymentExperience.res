type eligible_connectors = array<JSON.t>

type paymentExperience = {
  payment_experience_type: string,
  payment_experience_type_decode: ApiPaymentMethod.payment_experience_type,
  eligible_connectors: eligible_connectors,
}
