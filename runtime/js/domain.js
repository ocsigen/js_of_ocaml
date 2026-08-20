// Js_of_ocaml runtime support
// http://www.ocsigen.org/js_of_ocaml/
// Copyright (C) 2022 Jérôme Vouillon, Hugo Heuzard
//
// This program is free software; you can redistribute it and/or modify
// it under the terms of the GNU Lesser General Public License as published by
// the Free Software Foundation, with linking exception;
// either version 2.1 of the License, or (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Lesser General Public License for more details.
//
// You should have received a copy of the GNU Lesser General Public License
// along with this program; if not, write to the Free Software
// Foundation, Inc., 59 Temple Place - Suite 330, Boston, MA 02111-1307, USA.

//Provides: caml_domain_dls
//Version: >= 5
var caml_domain_dls = [0];

//Provides: caml_domain_dls_set
//Requires: caml_domain_dls
//Version: >= 5
function caml_domain_dls_set(a) {
  caml_domain_dls = a;
  return 0;
}

//Provides: caml_domain_dls_compare_and_set
//Requires: caml_domain_dls
//Version: >= 5.2
function caml_domain_dls_compare_and_set(old, n) {
  if (caml_domain_dls !== old) return 0;
  caml_domain_dls = n;
  return 1;
}

//Provides: caml_domain_dls_get
//Requires: caml_domain_dls
//Version: >= 5
function caml_domain_dls_get(_unit) {
  return caml_domain_dls;
}

//Provides: caml_domain_tls
//Version: >= 5.2
//If: oxcaml
var caml_domain_tls = [0];

//Provides: caml_domain_tls_set
//Requires: caml_domain_tls
//Version: >= 5.2
//If: oxcaml
function caml_domain_tls_set(a) {
  caml_domain_tls = a;
  return 0;
}

//Provides: caml_domain_tls_get
//Requires: caml_domain_tls
//Version: >= 5.2
//If: oxcaml
function caml_domain_tls_get(_unit) {
  return caml_domain_tls;
}

//Provides: caml_dynamic_make
//If: oxcaml
function caml_dynamic_make(_unit) {
  // [header, empty]
  return [0, 0];
}

//Provides: caml_dynamic_get
//If: oxcaml
function caml_dynamic_get(dynamic) {
  var stack = dynamic[1];
  return stack === 0 ? null : stack[1];
}

//Provides: caml_dynamic_push
//If: oxcaml
function caml_dynamic_push(dynamic, value) {
  // stack <- [header, head, tail]
  dynamic[1] = [0, value, dynamic[1]];
  return 0;
}

//Provides: caml_dynamic_pop
//If: oxcaml
function caml_dynamic_pop(dynamic) {
  // stack <- tail
  dynamic[1] = dynamic[1][2];
  return 0;
}

//Provides: caml_atomic_load
//Version: >= 5
function caml_atomic_load(ref) {
  return ref[1];
}

//Provides: caml_atomic_load_field
//Version: >= 5.4
function caml_atomic_load_field(b, i) {
  return b[i + 1];
}

//Provides: caml_atomic_cas
//Version: >= 5
function caml_atomic_cas(ref, o, n) {
  if (ref[1] === o) {
    ref[1] = n;
    return 1;
  }
  return 0;
}

//Provides: caml_atomic_cas_field
//Version: >= 5.4
function caml_atomic_cas_field(b, i, o, n) {
  if (b[i + 1] === o) {
    b[i + 1] = n;
    return 1;
  }
  return 0;
}

//Provides: caml_atomic_compare_exchange
//Version: >= 5.2
//If: oxcaml
function caml_atomic_compare_exchange(ref, o, n) {
  var old = ref[1];
  if (old === o) ref[1] = n;
  return old;
}

//Provides: caml_atomic_fetch_add
//Version: >= 5
function caml_atomic_fetch_add(ref, i) {
  var old = ref[1];
  ref[1] += i;
  return old;
}

//Provides: caml_atomic_fetch_add_field
//Version: >= 5.4
function caml_atomic_fetch_add_field(b, i, n) {
  var old = b[i + 1];
  b[i + 1] += n;
  return old;
}

//Provides: caml_atomic_add
//Version: >= 5.2
//If: oxcaml
function caml_atomic_add(ref, i) {
  ref[1] += i;
  return 0;
}

//Provides: caml_atomic_sub
//Version: >= 5.2
//If: oxcaml
function caml_atomic_sub(ref, i) {
  ref[1] -= i;
  return 0;
}

//Provides: caml_atomic_land
//Version: >= 5.2
//If: oxcaml
function caml_atomic_land(ref, i) {
  ref[1] &= i;
  return 0;
}

//Provides: caml_atomic_lor
//Version: >= 5.2
//If: oxcaml
function caml_atomic_lor(ref, i) {
  ref[1] |= i;
  return 0;
}

//Provides: caml_atomic_lxor
//Version: >= 5.2
//If: oxcaml
function caml_atomic_lxor(ref, i) {
  ref[1] ^= i;
  return 0;
}

//Provides: caml_atomic_exchange
//Version: >= 5
function caml_atomic_exchange(ref, v) {
  var r = ref[1];
  ref[1] = v;
  return r;
}

//Provides: caml_atomic_exchange_field
//Version: >= 5.4
function caml_atomic_exchange_field(b, i, v) {
  var r = b[i + 1];
  b[i + 1] = v;
  return r;
}

//Provides: caml_atomic_set
//Version: >= 5.2
//If: oxcaml
function caml_atomic_set(ref, v) {
  ref[1] = v;
  return 0;
}

//Provides: caml_atomic_make_contended
//Version: >= 5.2
function caml_atomic_make_contended(a) {
  return [0, a];
}

//Provides: caml_ml_domain_unique_token
//Version: >= 5.0, < 5.2
var caml_ml_domain_unique_token_ = [0];
function caml_ml_domain_unique_token(_unit) {
  return caml_ml_domain_unique_token_;
}

//Provides: caml_recommended_domain_count
//Version: >= 5
function caml_recommended_domain_count(_unit) {
  return 1;
}

//Provides: caml_max_domain_count
//Version: >= 5.2
//If: oxcaml
function caml_max_domain_count(_unit) {
  return 1;
}

//Provides: caml_ml_domain_index
//Requires: caml_domain_id
//Version: >= 5.03
function caml_ml_domain_index(_unit) {
  return caml_domain_id;
}

//Provides: caml_ml_domain_index
//Requires: caml_domain_id
//Version: >= 5.2, < 5.3
//If: oxcaml
function caml_ml_domain_index(_unit) {
  return caml_domain_id;
}

//Provides: caml_domain_id
//Version: >= 5
var caml_domain_id = 0;

//Provides: caml_domain_spawn
//Requires: caml_ml_mutex_unlock
//Requires: caml_domain_id
//Requires: caml_callback
//Requires: caml_wrap_exception, caml_get_exception_raw_backtrace
//Version: >= 5.5
var caml_domain_latest_idx = 1;
function caml_domain_spawn(f, term_sync) {
  var id = caml_domain_latest_idx++;
  var old = caml_domain_id;
  caml_domain_id = id;
  var result;
  try {
    // term_sync.state = Finished (Ok res)
    result = [0, [0, caml_callback(f, [0])]];
  } catch (e) {
    // term_sync.state = Finished (Error (exn, backtrace))
    var exn = caml_wrap_exception(e);
    result = [0, [1, [0, exn, caml_get_exception_raw_backtrace(0)]]];
  }
  caml_domain_id = old;
  caml_ml_mutex_unlock(term_sync[2]);
  term_sync[1] = result;
  return id;
}

//Provides: caml_domain_spawn
//Requires: caml_ml_mutex_unlock
//Requires: caml_domain_id
//Requires: caml_callback
//Requires: caml_wrap_exception
//Version: >= 5.2, < 5.5
var caml_domain_latest_idx = 1;
function caml_domain_spawn(f, term_sync) {
  var id = caml_domain_latest_idx++;
  var old = caml_domain_id;
  caml_domain_id = id;
  var result;
  try {
    // term_sync.state = Finished (Ok res)
    result = [0, [0, caml_callback(f, [0])]];
  } catch (e) {
    // term_sync.state = Finished (Error exn)
    var exn = caml_wrap_exception(e);
    result = [0, [1, exn]];
  }
  caml_domain_id = old;
  caml_ml_mutex_unlock(term_sync[2]);
  term_sync[1] = result;
  return id;
}

//Provides: caml_domain_spawn
//Requires: caml_ml_mutex_unlock
//Requires: caml_domain_id
//Requires: caml_callback
//Version: >= 5.0, < 5.2
var caml_domain_latest_idx = 1;
function caml_domain_spawn(f, mutex) {
  var id = caml_domain_latest_idx++;
  var old = caml_domain_id;
  caml_domain_id = id;
  try {
    caml_callback(f, [0]);
  } finally {
    caml_domain_id = old;
    caml_ml_mutex_unlock(mutex);
  }
  return id;
}

//Provides: caml_ml_domain_id
//Requires: caml_domain_id
//Version: >= 5.0
function caml_ml_domain_id(_unit) {
  return caml_domain_id;
}

//Provides: caml_ml_domain_cpu_relax
//Version: >= 5
function caml_ml_domain_cpu_relax(_unit) {
  return 0;
}

//Provides: caml_domain_count const
//Version: >= 5.5
function caml_domain_count(_unit) {
  return 1;
}

//Provides: caml_domain_set_tick_interval_usec_bytecode
//Requires: caml_failwith
//Version: >= 5.2
//If: oxcaml
function caml_domain_set_tick_interval_usec_bytecode(_interval_usec) {
  caml_failwith("[Domain.Tick] not implemented");
}

//Provides: caml_atomic_load_field
//Version: >= 5.2, < 5.4
//If: oxcaml
function caml_atomic_load_field(ref, field) {
  return ref[field + 1];
}

//Provides: caml_atomic_add_field
//Version: >= 5.2
//If: oxcaml
function caml_atomic_add_field(ref, field, i) {
  ref[field + 1] += i;
  return 0;
}

//Provides: caml_atomic_fetch_add_field
//Version: >= 5.2, < 5.4
//If: oxcaml
function caml_atomic_fetch_add_field(ref, field, i) {
  var old = ref[field + 1];
  ref[field + 1] += i;
  return old;
}

//Provides: caml_atomic_cas_field
//Version: >= 5.2, < 5.4
//If: oxcaml
function caml_atomic_cas_field(ref, field, o, n) {
  if (ref[field + 1] === o) {
    ref[field + 1] = n;
    return 1;
  }
  return 0;
}

//Provides: caml_atomic_compare_exchange_field
//Version: >= 5.2
//If: oxcaml
function caml_atomic_compare_exchange_field(ref, field, o, n) {
  var old = ref[field + 1];
  if (old === o) {
    ref[field + 1] = n;
  }
  return old;
}

//Provides: caml_atomic_set_field
//Version: >= 5.2
//If: oxcaml
function caml_atomic_set_field(ref, field, v) {
  ref[field + 1] = v;
  return 0;
}

//Provides: caml_atomic_exchange_field
//Version: >= 5.2, < 5.4
//If: oxcaml
function caml_atomic_exchange_field(ref, field, v) {
  var old = ref[field + 1];
  ref[field + 1] = v;
  return old;
}

//Provides: caml_atomic_sub_field
//Version: >= 5.2
//If: oxcaml
function caml_atomic_sub_field(ref, field, i) {
  ref[field + 1] -= i;
  return 0;
}

//Provides: caml_atomic_land_field
//Version: >= 5.2
//If: oxcaml
function caml_atomic_land_field(ref, field, i) {
  ref[field + 1] &= i;
  return 0;
}

//Provides: caml_atomic_lor_field
//Version: >= 5.2
//If: oxcaml
function caml_atomic_lor_field(ref, field, i) {
  ref[field + 1] |= i;
  return 0;
}

//Provides: caml_atomic_lxor_field
//Version: >= 5.2
//If: oxcaml
function caml_atomic_lxor_field(ref, field, i) {
  ref[field + 1] ^= i;
  return 0;
}
