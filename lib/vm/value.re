// This would be identical to `value` from the compiler in the future when we support all its value types
[@deriving bliss_pretty]
type value =
  | Number(float)
  | String(string)
  | Boolean(bool)
  | Unit;
