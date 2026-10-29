// Physical hashtables and hashsets for js_of_ocaml.
//
// JS objects do not move, so a table is just a JS Map (or Set), stored in
// the [major] field of the record defined in physh.ml, with its size in
// [major_fill]. A table without storage holds [||] in [major].
//
// Map and Set compare keys with SameValueZero, which is OCaml's [==] in JS
// ([===]), except that NaN is equal to itself.
//
// Fast paths never fail: [*_sync] are no-ops, [*_slow] are the fast paths.

// Fields of a table: t[5] is [major_fill], t[6] is [major] (t[0] is the tag)

// Sentinels: fresh objects, physically different from any OCaml value

//Provides: ml_physh_empty_v
var ml_physh_empty_v = [0, 0];

//Provides: ml_physh_empty
//Requires: ml_physh_empty_v
function ml_physh_empty(_unit) { return ml_physh_empty_v; }

//Provides: ml_physh_stale_v
var ml_physh_stale_v = [0, 0];

//Provides: ml_physh_stale
//Requires: ml_physh_stale_v
function ml_physh_stale(_unit) { return ml_physh_stale_v; }

// Set stubs. Prior state of a key: 0 = Absent, 1 = Present.

//Provides: ml_physh_set_sync
function ml_physh_set_sync(_t) { return 0; }

//Provides: ml_physh_set_mem_fast
function ml_physh_set_mem_fast(t, x) {
  var s = t[6];
  return (s instanceof Set && s.has(x)) ? 1 : 0;
}

//Provides: ml_physh_set_add_fast
function ml_physh_set_add_fast(t, x) {
  var s = t[6];
  if (!(s instanceof Set)) t[6] = s = new Set();
  else if (s.has(x)) return 1;
  s.add(x);
  t[5] = s.size;
  return 0;
}

// Returns true (1) if [x] was present
//Provides: ml_physh_set_add_slow
//Requires: ml_physh_set_add_fast
function ml_physh_set_add_slow(t, x) { return ml_physh_set_add_fast(t, x); }

//Provides: ml_physh_set_remove_fast
function ml_physh_set_remove_fast(t, x) {
  var s = t[6];
  if (!(s instanceof Set) || !s.delete(x)) return 0;
  t[5] = s.size;
  return 1;
}

// Map stubs. Return the previous binding, or [empty] if there was none.

//Provides: ml_physh_map_sync
function ml_physh_map_sync(_t) { return 0; }

//Provides: ml_physh_map_find_fast
//Requires: ml_physh_empty_v
function ml_physh_map_find_fast(t, k) {
  var m = t[6];
  if (!(m instanceof Map)) return ml_physh_empty_v;
  var v = m.get(k);
  // An OCaml value can be undefined (Js.undefined)
  return (v === undefined && !m.has(k)) ? ml_physh_empty_v : v;
}

//Provides: ml_physh_map_add_fast
//Requires: ml_physh_empty_v
function ml_physh_map_add_fast(t, k, v, overwrite) {
  var m = t[6];
  if (!(m instanceof Map)) t[6] = m = new Map();
  else if (m.has(k)) {
    var prev = m.get(k);
    if (overwrite) m.set(k, v);
    return prev;
  }
  m.set(k, v);
  t[5] = m.size;
  return ml_physh_empty_v;
}

//Provides: ml_physh_map_add_slow
//Requires: ml_physh_map_add_fast
function ml_physh_map_add_slow(t, k, v, overwrite) {
  return ml_physh_map_add_fast(t, k, v, overwrite);
}

//Provides: ml_physh_map_remove_fast
//Requires: ml_physh_empty_v
function ml_physh_map_remove_fast(t, k) {
  var m = t[6];
  if (!(m instanceof Map) || !m.has(k)) return ml_physh_empty_v;
  var prev = m.get(k);
  m.delete(k);
  t[5] = m.size;
  return prev;
}

// Iteration. [next] returns the next entry as an OCaml pair (the key twice
// for sets), or [empty] at the end.

//Provides: ml_physh_js_iter
function ml_physh_js_iter(t) {
  var m = t[6];
  return (m instanceof Map || m instanceof Set) ? m.entries() : [].values();
}

//Provides: ml_physh_js_next
//Requires: ml_physh_empty_v
function ml_physh_js_next(it) {
  var r = it.next();
  return r.done ? ml_physh_empty_v : [0, r.value[0], r.value[1]];
}
