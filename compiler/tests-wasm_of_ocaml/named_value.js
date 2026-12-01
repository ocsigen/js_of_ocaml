//Provides: caml_test_named_value_lookup
//Requires: caml_named_value
function caml_test_named_value_lookup(_unit) {
  return caml_named_value("Test.named_value") ? 1 : 0;
}
