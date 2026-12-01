(module
   (import "env" "caml_named_value"
      (func $caml_named_value (param (ref eq)) (result (ref null eq))))

   (type $bytes (array (mut i8)))

   (@string $name "Test.named_value")

   (func (export "caml_test_named_value_lookup") (param (ref eq)) (result (ref eq))
      (ref.i31
         (i32.eqz (ref.is_null (call $caml_named_value (global.get $name)))))))
