/*
 * What compiled OCaml needs in the browser: OCaml's way to compare, divide and print, and the library functions that
 * compiler/jslib.ml names. Values: an int, a float, a string and a bool are JavaScript's; a list, an array and a tuple
 * are arrays; a record is an object; a constructor is {$: 'Name', a: [its values]}, without a when it has none.
 */
(function (global) {
  'use strict';
  const lyn = global.__lyn;
  if (global.__pe.ml) return;

  class Raised extends Error {
    constructor(exn) {
      const first = exn.a && exn.a[0];
      super(typeof first === 'string' ? first : exn.$);
      this.name = exn.$;
      this.exn = exn;
    }
  }
  const raise = (exn) => { throw new Raised(exn); };
  const failure = (m) => raise({ $: 'Failure', a: [m] });
  const invalid = (m) => raise({ $: 'Invalid_argument', a: [m] });
  const notFound = () => raise({ $: 'Not_found' });

  const none = { $: 'None' };
  const some = (x) => ({ $: 'Some', a: [x] });
  const opt = (x) => (x === null || x === undefined ? none : some(x));

  // ---- functions and their values

  /** f(...args) for a function that may want fewer, or more */
  function ap(f, args) {
    for (;;) {
      const n = f.want || f.length || 1;
      if (args.length === n) return f(...args);
      if (args.length < n) {
        const rest = (...more) => ap(f, args.concat(more));
        rest.want = n - args.length;
        return rest;
      }
      f = f(...args.slice(0, n));
      args = args.slice(n);
    }
  }
  const f1 = (f) => (f.want || f.length) > 1 ? (x) => ap(f, [x]) : f;
  const f2 = (f) => (!f.want && f.length === 2 ? f : (x, y) => ap(f, [x, y]));

  // ---- comparing

  function eq(a, b) {
    if (a === b) return true;
    if (a === null || b === null || typeof a !== 'object' || typeof b !== 'object') {
      if (typeof a === 'function' || typeof b === 'function') invalid('compare: functional value');
      return false;
    }
    if (Array.isArray(a)) {
      if (!Array.isArray(b) || a.length !== b.length) return false;
      for (let i = 0; i < a.length; i++) if (!eq(a[i], b[i])) return false;
      return true;
    }
    if (a.$ !== b.$) return false;
    for (const k of Object.keys(a)) if (!eq(a[k], b[k])) return false;
    return true;
  }

  /** -1, 0 or 1, for numbers, strings, bools, and tuples, lists and options of them */
  function compare(a, b) {
    if (a === b) return 0;
    if (typeof a === 'number') return a < b ? -1 : a > b ? 1 : a === b ? 0 : Number.isNaN(a) ? (Number.isNaN(b) ? 0 : -1) : 1;
    if (typeof a === 'string') {
      // by their bytes, as OCaml does: in UTF-8 that is the order of the characters
      const n = Math.min(a.length, b.length);
      for (let i = 0; i < n; i++) {
        const x = a.charCodeAt(i);
        const y = b.charCodeAt(i);
        if (x !== y) {
          const sx = x >= 0xd800 && x < 0xe000;
          const sy = y >= 0xd800 && y < 0xe000;
          return sx !== sy ? (sx ? 1 : -1) : x < y ? -1 : 1;
        }
      }
      return a.length < b.length ? -1 : a.length > b.length ? 1 : 0;
    }
    if (typeof a === 'boolean') return a ? 1 : -1;
    if (a === null || b === null) return 0;
    if (Array.isArray(a)) {
      for (let i = 0; i < a.length && i < b.length; i++) {
        const c = compare(a[i], b[i]);
        if (c !== 0) return c;
      }
      return a.length < b.length ? -1 : a.length > b.length ? 1 : 0;
    }
    if (a.$ !== b.$) return a.$ === 'None' ? -1 : 1;
    return a.a ? compare(a.a, b.a) : 0;
  }

  // ---- text

  const ASCII = /^[\0-\x7f]*$/;
  const encode = (s) => new TextEncoder().encode(s);
  const decode = (b) => new TextDecoder().decode(b);
  const lower = (s) => s.replace(/[A-Z]/g, (c) => c.toLowerCase());
  const upper = (s) => s.replace(/[a-z]/g, (c) => c.toUpperCase());
  const size = (s) => (ASCII.test(s) ? s.length : encode(s).length);
  function sub(s, at, n) {
    if (at < 0 || n < 0 || at + n > size(s)) invalid('String.sub / Bytes.sub');
    return ASCII.test(s) ? s.substr(at, n) : decode(encode(s).subarray(at, at + n));
  }

  /** %g: at most p digits that count */
  function general(x, p, alt) {
    if (!Number.isFinite(x)) return Number.isNaN(x) ? 'nan' : x > 0 ? 'inf' : '-inf';
    if (x === 0) return Object.is(x, -0) ? '-0' : '0';
    const digits = p === 0 ? 1 : p;
    const [m, e] = x.toExponential(digits - 1).split('e');
    const exp = Number(e);
    const trim = (t) => (alt || !t.includes('.') ? t : t.replace(/\.?0+$/, ''));
    if (exp < -4 || exp >= digits) return trim(m) + 'e' + (exp < 0 ? '-' : '+') + String(Math.abs(exp)).padStart(2, '0');
    return trim(x.toFixed(digits - 1 - exp));
  }

  /** One value as a format's %... writes it */
  function fmt(spec, v) {
    const m = /^([-0+ #]*)(\d*)(?:\.(\d+))?([a-zA-Z])$/.exec(spec);
    const [, flags, width, prec, kind] = m;
    const p = prec === undefined ? 6 : Number(prec);
    let s;
    switch (kind) {
      case 'd': case 'i': case 'u': s = String(v); break;
      case 'x': case 'X': case 'o':
        s = (v < 0 ? BigInt.asUintN(63, BigInt(v)) : BigInt(v)).toString(kind === 'o' ? 8 : 16);
        if (flags.includes('#')) s = (kind === 'o' ? '0' : '0x') + s;
        if (kind === 'X') s = s.toUpperCase();
        break;
      case 's': case 'S': case 'c': case 'b': case 'B': s = kind === 'S' ? '"' + escaped(v) + '"' : String(v); break;
      case 'f': case 'F': s = Number.isFinite(v) ? (Math.abs(v) < 1e21 ? v.toFixed(p) : BigInt(v).toString() + (p ? '.' + '0'.repeat(p) : '')) : general(v, 6); break;
      case 'e': s = Number.isFinite(v) ? v.toExponential(p).replace(/e([+-])(\d)$/, 'e$10$2') : general(v, 6); break;
      case 'g': s = general(v, p, flags.includes('#')); break;
      default: s = String(v);
    }
    const num = !'sScbB'.includes(kind);
    if (num && !s.startsWith('-')) s = (flags.includes('+') ? '+' : flags.includes(' ') ? ' ' : '') + s;
    const w = Number(width || 0);
    const len = size(s);
    if (len >= w) return s;
    if (flags.includes('-')) return s + ' '.repeat(w - len);
    if (flags.includes('0') && num && Number.isFinite(v)) {
      const sign = /^[-+ ]/.test(s) ? s[0] : '';
      return sign + '0'.repeat(w - len) + s.slice(sign.length);
    }
    return ' '.repeat(w - len) + s;
  }

  function escaped(s) {
    return Array.from(ASCII.test(s) ? s : Array.from(encode(s), (b) => String.fromCharCode(b)).join('')).map((c) => {
      const n = c.charCodeAt(0);
      if (c === '"' || c === '\\') return '\\' + c;
      if (c === '\n') return '\\n';
      if (c === '\t') return '\\t';
      if (c === '\r') return '\\r';
      if (c === '\b') return '\\b';
      return n < 32 || n > 126 ? '\\' + String(n).padStart(3, '0') : c;
    }).join('');
  }

  function parseInt_(s) {
    let m = /^([-+]?)(?:0[uU])?(\d[\d_]*)$/.exec(s);
    let n;
    if (m) n = Number(m[2].replace(/_/g, ''));
    else if ((m = /^([-+]?)(0[xX][\da-fA-F][\da-fA-F_]*|0[oO][0-7][0-7_]*|0[bB][01][01_]*)$/.exec(s))) n = Number(m[2].replace(/_/g, ''));
    else return null;
    if (n > Number.MAX_SAFE_INTEGER) return null;
    return m[1] === '-' ? 0 - n : n;
  }
  function parseFloat_(s) {
    const t = s.replace(/_/g, '').trimStart();
    if (/^[-+]?(\d+\.?\d*|\.\d+)([eE][-+]?\d+)?$/.test(t)) return Number(t);
    const m = /^([-+]?)(nan|inf|infinity)$/i.exec(t);
    if (!m) return null;
    return lower(m[2]) === 'nan' ? NaN : m[1] === '-' ? -Infinity : Infinity;
  }
  function floatText(x) {
    const s = general(x, 12);
    return /^-?\d+$/.test(s) ? s + '.' : s;
  }

  // ---- showing

  function text(v) {
    if (v === null || v === undefined) return '';
    if (typeof v === 'string') return v;
    if (typeof v === 'number') return Object.is(v, -0) ? '0' : String(v);
    if (Array.isArray(v)) return v.map(text).join('');
    if (v.$ === 'None') return '';
    if (v.$ === 'Some') return text(v.a[0]);
    return String(v);
  }
  function show(v) {
    if (v === null || v === undefined) return null;
    if (typeof v === 'number') return text(v);
    if (typeof v !== 'object') return v;
    if (Array.isArray(v)) return v.map(show);
    if (v.$html !== undefined) return /[<&]/.test(v.$html) ? global.__pe.h('div', { style: 'display:contents', html: v.$html }) : v.$html;
    if (v.$ === 'None') return null;
    if (v.$ === 'Some') return show(v.a[0]);
    return v;
  }
  function attr(v) {
    if (v !== null && typeof v === 'object') return v.$ === 'Some' ? attr(v.a[0]) : null;
    return typeof v === 'number' ? text(v) : v;
  }

  const html = (s) => s.replace(/&/g, '&amp;').replace(/</g, '&lt;').replace(/>/g, '&gt;').replace(/"/g, '&quot;').replace(/'/g, '&#39;');

  // ---- lists

  const find = (f, l) => { f = f1(f); for (const x of l) if (f(x)) return some(x); return none; };
  const assoc = (k, l) => { for (const p of l) if (eq(p[0], k)) return some(p[1]); return none; };
  const orFail = (o) => (o.$ === 'None' ? notFound() : o.a[0]);
  const sort = (f, l) => { f = f2(f); return [...l].sort((a, b) => f(a, b)); };
  const pairs = (name, a, b) => { if (a.length !== b.length) invalid(name); };
  const formOf = (e) => { const t = e.target; return t.tagName === 'FORM' ? t : t.form || (t.closest && t.closest('form')); };
  const unit = (f) => (...a) => { f(...a); return null; };
  const within = (x, lo, hi) => x.length === 1 && x >= lo && x <= hi;
  const big = (f) => (a, b) => Number(BigInt.asIntN(63, f(BigInt(a), BigInt(b))));
  const zero = () => raise({ $: 'Division_by_zero' });
  const each2 = (f, s) => { f = f1(f); for (const c of s) f(c); return null; };

  const L = {
    none, opt,
    got: (b) => (b === null || b === undefined ? none : some(b.v)),
    boxed: (f) => async (...a) => ({ v: await f(...a) }),
    lazy(f) { let done = false; let v; return () => { if (!done) { v = f(); done = true; } return v; }; },
    attr, show, text, eq, compare, within, ap, raise, fmt,
    neq: (a, b) => !eq(a, b),
    with: (o, f) => Object.assign({}, o, f),
    exn(e) {
      if (e instanceof Raised) return e.exn;
      if (e && e.name === 'LynServerError') return { $: 'Refused', a: [e.message] };
      return { $: 'Failure', a: [String((e && e.message) || e)] };
    },
    unmatched: (file, line) => raise({ $: 'Match_failure', a: [[file, line, 0]] }),
    ask: (name, args) => lyn.callServer(name, args),
    meta: (name, content) => '<meta ' + (name.includes(':') ? 'property' : 'name') + '="' + html(name) + '" content="' + html(content) + '">',

    add: (a, b) => a + b, sub: (a, b) => a - b, mul: (a, b) => a * b, fdiv: (a, b) => a / b,
    and: (a, b) => a && b, or: (a, b) => a || b,
    div: (a, b) => (b === 0 ? zero() : Math.trunc(a / b) + 0),
    mod: (a, b) => (b === 0 ? zero() : (a % b) + 0),
    pow: (a, b) => a ** b,
    land: big((a, b) => a & b), lor: big((a, b) => a | b), lxor: big((a, b) => a ^ b),
    lsl: big((a, b) => a << b), asr: big((a, b) => a >> b), lsr: big((a, b) => BigInt.asUintN(63, a) >> b),

    not: (a) => !a, min: (a, b) => (compare(a, b) <= 0 ? a : b), max: (a, b) => (compare(a, b) >= 0 ? a : b),
    abs: Math.abs, abs_float: Math.abs, succ: (x) => x + 1, pred: (x) => x - 1, fst: (p) => p[0], snd: (p) => p[1],
    ignore: () => null, failwith: failure, invalid_arg: invalid,
    string_of_int: String, string_of_float: floatText, string_of_bool: String,
    int_of_string(s) { const n = parseInt_(s); return n === null ? failure('int_of_string') : n; },
    int_of_string_opt: (s) => opt(parseInt_(s)),
    float_of_string(s) { const n = parseFloat_(s); return n === null ? failure('float_of_string') : n; },
    float_of_string_opt: (s) => opt(parseFloat_(s)),
    bool_of_string: (s) => (s === 'true' ? true : s === 'false' ? false : invalid('bool_of_string')),
    bool_of_string_opt: (s) => (s === 'true' ? some(true) : s === 'false' ? some(false) : none),
    float_of_int: (x) => x, float: (x) => x,
    int_of_float: (x) => (Number.isFinite(x) ? Math.trunc(x) + 0 : 0), truncate: (x) => (Number.isFinite(x) ? Math.trunc(x) + 0 : 0),
    floor: Math.floor, ceil: Math.ceil, sqrt: Math.sqrt, exp: Math.exp, log: Math.log, log10: Math.log10,
    sin: Math.sin, cos: Math.cos, tan: Math.tan, atan: Math.atan, atan2: Math.atan2, mod_float: (a, b) => a % b,
    int_of_char: (c) => c.charCodeAt(0), char_of_int: (n) => (n < 0 || n > 255 ? invalid('char_of_int') : String.fromCharCode(n)),
    ref: (x) => ({ contents: x }),

    List_length: (l) => l.length, List_is_empty: (l) => l.length === 0,
    List_hd: (l) => (l.length ? l[0] : failure('hd')), List_tl: (l) => (l.length ? l.slice(1) : failure('tl')),
    List_nth: (l, n) => (n < 0 ? invalid('List.nth') : n < l.length ? l[n] : failure('nth')),
    List_nth_opt: (l, n) => (n < 0 ? invalid('List.nth') : n < l.length ? some(l[n]) : none),
    List_rev: (l) => [...l].reverse(), List_append: (a, b) => [...a, ...b], List_rev_append: (a, b) => [...[...a].reverse(), ...b],
    List_concat: (l) => [].concat(...l.map((x) => [...x])), List_flatten: (l) => [].concat(...l.map((x) => [...x])),
    List_init(n, f) { if (n < 0) invalid('List.init'); f = f1(f); return Array.from({ length: n }, (_, i) => f(i)); },
    List_cons: (x, l) => [x, ...l],
    List_iter: (f, l) => { f = f1(f); for (const x of l) f(x); return null; },
    List_iteri: (f, l) => { f = f2(f); l.forEach((x, i) => f(i, x)); return null; },
    List_map: (f, l) => { f = f1(f); return l.map((x) => f(x)); },
    List_mapi: (f, l) => { f = f2(f); return l.map((x, i) => f(i, x)); },
    List_rev_map: (f, l) => { f = f1(f); return l.map((x) => f(x)).reverse(); },
    List_filter_map: (f, l) => { f = f1(f); const out = []; for (const x of l) { const y = f(x); if (y.$ === 'Some') out.push(y.a[0]); } return out; },
    List_concat_map: (f, l) => { f = f1(f); return [].concat(...l.map((x) => [...f(x)])); },
    List_fold_left: (f, a, l) => { f = f2(f); for (const x of l) a = f(a, x); return a; },
    List_fold_right: (f, l, a) => { f = f2(f); for (let i = l.length - 1; i >= 0; i--) a = f(l[i], a); return a; },
    List_for_all: (f, l) => { f = f1(f); return l.every((x) => f(x)); },
    List_exists: (f, l) => { f = f1(f); return l.some((x) => f(x)); },
    List_mem: (x, l) => l.some((y) => eq(x, y)),
    List_find: (f, l) => orFail(find(f, l)), List_find_opt: find,
    List_find_index: (f, l) => { f = f1(f); const i = l.findIndex((x) => f(x)); return i < 0 ? none : some(i); },
    List_find_map: (f, l) => { f = f1(f); for (const x of l) { const y = f(x); if (y.$ === 'Some') return y; } return none; },
    List_filter: (f, l) => { f = f1(f); return l.filter((x) => f(x)); },
    List_filteri: (f, l) => { f = f2(f); return l.filter((x, i) => f(i, x)); },
    List_partition: (f, l) => { f = f1(f); const a = []; const b = []; for (const x of l) (f(x) ? a : b).push(x); return [a, b]; },
    List_assoc: (k, l) => orFail(assoc(k, l)), List_assoc_opt: assoc, List_mem_assoc: (k, l) => l.some((p) => eq(p[0], k)),
    List_remove_assoc: (k, l) => { const i = l.findIndex((p) => eq(p[0], k)); return l.filter((_, j) => j !== i); },
    List_split: (l) => [l.map((p) => p[0]), l.map((p) => p[1])],
    List_combine: (a, b) => { pairs('List.combine', a, b); return a.map((x, i) => [x, b[i]]); },
    List_sort: sort, List_stable_sort: sort, List_fast_sort: sort,
    List_sort_uniq: (f, l) => { f = f2(f); return sort(f, l).filter((x, i, s) => i === 0 || f(s[i - 1], x) !== 0); },
    List_map2: (f, a, b) => { pairs('List.map2', a, b); f = f2(f); return a.map((x, i) => f(x, b[i])); },
    List_iter2: (f, a, b) => { pairs('List.iter2', a, b); f = f2(f); a.forEach((x, i) => f(x, b[i])); return null; },
    List_equal: (f, a, b) => { f = f2(f); return a.length === b.length && a.every((x, i) => f(x, b[i])); },

    Array_length: (l) => l.length, Array_get: (l, i) => (i >= 0 && i < l.length ? l[i] : invalid('index out of bounds')),
    Array_to_list: (l) => [...l], Array_of_list: (l) => [...l],
    Array_make: (n, x) => (n < 0 ? invalid('Array.make') : Array(n).fill(x)),
    Array_sub: (l, i, n) => (i < 0 || n < 0 || i + n > l.length ? invalid('Array.sub') : l.slice(i, i + n)),

    String_length: size, String_sub: sub, String_cat: (a, b) => a + b, String_concat: (sep, l) => l.join(sep),
    String_get: (s, i) => (i < 0 || i >= size(s) ? invalid('index out of bounds') : ASCII.test(s) ? s[i] : String.fromCharCode(encode(s)[i])),
    String_trim: (s) => s.replace(/^[ \f\n\r\t]+|[ \f\n\r\t]+$/g, ''), String_make: (n, c) => (n < 0 ? invalid('String.create') : c.repeat(n)),
    String_uppercase_ascii: upper, String_lowercase_ascii: lower,
    String_capitalize_ascii: (s) => upper(s.slice(0, 1)) + s.slice(1), String_uncapitalize_ascii: (s) => lower(s.slice(0, 1)) + s.slice(1),
    String_split_on_char: (c, s) => s.split(c), String_contains: (s, c) => s.includes(c),
    String_index_opt: (s, c) => { const i = s.indexOf(c); return i < 0 ? none : some(size(s.slice(0, i))); },
    String_starts_with: (p, s) => s.startsWith(p), String_ends_with: (p, s) => s.endsWith(p), String_equal: (a, b) => a === b, String_compare: compare,
    String_map: (f, s) => { f = f1(f); return Array.from(s, (c) => f(c)).join(''); }, String_iter: each2, String_escaped: escaped,
    String_for_all: (f, s) => { f = f1(f); return Array.from(s).every((c) => f(c)); },
    String_exists: (f, s) => { f = f1(f); return Array.from(s).some((c) => f(c)); },

    Char_code: (c) => c.charCodeAt(0), Char_chr: (n) => (n < 0 || n > 255 ? invalid('Char.chr') : String.fromCharCode(n)),
    Char_uppercase_ascii: upper, Char_lowercase_ascii: lower, Char_equal: (a, b) => a === b, Char_compare: compare,
    Int_abs: Math.abs, Int_min: Math.min, Int_max: Math.max, Int_to_string: String, Int_equal: (a, b) => a === b, Int_compare: compare,
    Int_to_float: (x) => x, Int_of_float: (x) => (Number.isFinite(x) ? Math.trunc(x) + 0 : 0),
    Float_abs: Math.abs, Float_min: (a, b) => Math.min(a, b), Float_max: (a, b) => Math.max(a, b),
    Float_round: (x) => (x < 0 ? -Math.round(-x) : Math.round(x)), Float_floor: Math.floor, Float_ceil: Math.ceil, Float_trunc: Math.trunc,
    Float_to_string: floatText, Float_of_int: (x) => x, Float_to_int: (x) => (Number.isFinite(x) ? Math.trunc(x) + 0 : 0),
    Float_of_string_opt: (s) => opt(parseFloat_(s)), Float_sqrt: Math.sqrt, Float_pow: (a, b) => a ** b,
    Float_is_integer: Number.isInteger, Float_is_nan: Number.isNaN, Float_is_finite: Number.isFinite,
    Float_equal: (a, b) => a === b || (Number.isNaN(a) && Number.isNaN(b)), Float_compare: compare, Float_rem: (a, b) => a % b,
    Bool_not: (a) => !a, Bool_to_string: String, Bool_equal: (a, b) => a === b,
    Fun_id: (x) => x, Fun_const: (x) => x, Fun_negate: (f) => (x) => !f1(f)(x),

    Option_get: (o) => (o.$ === 'Some' ? o.a[0] : invalid('option is None')), Option_value: (o, d) => (o.$ === 'Some' ? o.a[0] : d),
    Option_map: (f, o) => (o.$ === 'Some' ? some(f1(f)(o.a[0])) : none), Option_bind: (o, f) => (o.$ === 'Some' ? f1(f)(o.a[0]) : none),
    Option_is_some: (o) => o.$ === 'Some', Option_is_none: (o) => o.$ === 'None',
    Option_iter: (f, o) => { if (o.$ === 'Some') f1(f)(o.a[0]); return null; },
    Option_to_list: (o) => (o.$ === 'Some' ? [o.a[0]] : []), Option_some: some, Option_join: (o) => (o.$ === 'Some' ? o.a[0] : none),
    Option_fold: (n, s, o) => (o.$ === 'Some' ? f1(s)(o.a[0]) : n),
    Option_equal: (f, a, b) => a.$ === b.$ && (a.$ === 'None' || f2(f)(a.a[0], b.a[0])),
    Result_is_ok: (r) => r.$ === 'Ok', Result_is_error: (r) => r.$ === 'Error',
    Result_map: (f, r) => (r.$ === 'Ok' ? { $: 'Ok', a: [f1(f)(r.a[0])] } : r), Result_map_error: (f, r) => (r.$ === 'Error' ? { $: 'Error', a: [f1(f)(r.a[0])] } : r),
    Result_bind: (r, f) => (r.$ === 'Ok' ? f1(f)(r.a[0]) : r), Result_value: (r, d) => (r.$ === 'Ok' ? r.a[0] : d),
    Result_to_option: (r) => (r.$ === 'Ok' ? some(r.a[0]) : none), Result_get_ok: (r) => (r.$ === 'Ok' ? r.a[0] : invalid('result is Error _')),

    contains: (s, part) => s.includes(part),
    url_encode: (s) => encodeURIComponent(s).replace(/[!'()*]/g, (c) => '%' + c.charCodeAt(0).toString(16).toUpperCase()),
    classes: (l) => l.filter(([c, on]) => on && c !== '').map(([c]) => c).join(' '),
    refuse: (m) => raise({ $: 'Refused', a: [m] }),

    Event_value: (e) => String(e.target.value ?? ''), Event_checked: (e) => !!e.target.checked, Event_key: (e) => e.key || '',
    Event_shift: (e) => !!e.shiftKey, Event_ctrl: (e) => !!(e.ctrlKey || e.metaKey),
    Event_prevent: unit((e) => e.preventDefault()), Event_stop: unit((e) => e.stopPropagation()),
    Event_field(e, name) { const f = formOf(e); const v = f ? new FormData(f).get(name) : null; return typeof v === 'string' ? v : ''; },
    Event_fields(e) { const f = formOf(e); return f ? Array.from(new FormData(f).entries()).filter(([, v]) => typeof v === 'string') : []; },
    Event_reset: unit((e) => { const f = formOf(e); if (f) f.reset(); }),
    Event_files: (e) => Array.from(e.target.files || (e.dataTransfer && e.dataTransfer.files) || [], (f) => ({ name: f.name, size: f.size, kind: f.type, $file: () => f })),
    Event_set_data: unit((e, s) => e.dataTransfer.setData('text/plain', s)), Event_data: (e) => (e.dataTransfer ? e.dataTransfer.getData('text/plain') : ''),

    Browser_navigate: unit((url) => lyn.navigate(url)), Browser_load: unit((url) => lyn.navigate(url, { reload: true })), Browser_reload: unit(() => global.location.reload()),
    Browser_refresh: unit(() => lyn.navigate(global.location.href, { replace: true })),
    Browser_confirm: (m) => global.confirm(m), Browser_alert: unit((m) => global.alert(m)),
    Browser_focus: unit((id) => { const el = document.getElementById(id); if (el) el.focus(); }),
    async Browser_copy(s) { await navigator.clipboard.writeText(s); return null; },
    Browser_after: unit((ms, f) => setTimeout(() => {
      try { const r = f1(f)(null); if (r && typeof r.then === 'function') r.then(null, (e) => lyn.report(e, null, 'Browser.after')); } catch (e) { lyn.report(e, null, 'Browser.after'); }
    }, ms)),
    Browser_log: unit((m) => console.log(m)), Browser_print: unit(() => global.print()),
    Browser_today() { const d = new Date(); return d.getFullYear() + '-' + String(d.getMonth() + 1).padStart(2, '0') + '-' + String(d.getDate()).padStart(2, '0'); },
    async Browser_upload(url, file) {
      const body = new FormData();
      body.append('file', file.$file(), file.name);
      let res;
      try { res = await fetch(url, { method: 'POST', body, credentials: 'same-origin' }); } catch (_) { return raise({ $: 'Refused', a: ['The server could not be reached'] }); }
      const t = await res.text();
      return res.ok ? t : raise({ $: 'Refused', a: [t || 'HTTP ' + res.status] });
    },
    Browser_open_dialog: unit((id) => { const d = document.getElementById(id); if (d && !d.open) d.showModal(); }),
    Browser_close_dialog: unit((id) => { const d = document.getElementById(id); if (d) d.close(); }),
    Browser_storage_get: (k) => { try { return opt(global.localStorage.getItem(k)); } catch (_) { return none; } },
    Browser_storage_set: unit((k, v) => { try { global.localStorage.setItem(k, v); } catch (_) { /* full, or not allowed */ } })
  };
  for (const n of ['map', 'mapi', 'iter', 'iteri', 'fold_left', 'append', 'concat', 'init', 'exists', 'for_all', 'mem']) L['Array_' + n] = L['List_' + n];
  L.Float_of_string = L.float_of_string;

  /** A value the server sent along. One that isn't there is an error with its name, never a guess. */
  function $(from, name) {
    const v = from[name];
    if (v === undefined) throw new Error('The server did not send the value ' + name);
    return v;
  }

  global.__pe.ml = { L, F: {}, K: {}, C: {}, $ };
})(typeof window !== 'undefined' ? window : globalThis);
