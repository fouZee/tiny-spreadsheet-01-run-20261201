// tiny spreadsheet evaluator: make.fun formula subset v1 (SPEC.md in the kit).
import { mkdirSync, readdirSync, readFileSync, writeFileSync } from 'node:fs';
import { join } from 'node:path';

const E = (c) => ({ e: c });
const DIV0 = E('#DIV/0!'), VAL = E('#VALUE!'), REF = E('#REF!'), NAME = E('#NAME?'), NA = E('#N/A'), NUM = E('#NUM!'), CIRC = E('#CIRC!');
const isE = (v) => v !== null && typeof v === 'object';

// ---------- coercion ----------
const NUMRE = /^[+-]?(\d+\.?\d*|\.\d+)([eE][+-]?\d+)?%?$/;
function toNum(v) {
  if (isE(v)) return v;
  if (typeof v === 'number') return v;
  if (typeof v === 'boolean') return v ? 1 : 0;
  if (v === null) return 0;
  const t = v.trim();
  if (!NUMRE.test(t)) return VAL;
  const n = parseFloat(t);
  return t.endsWith('%') ? n / 100 : n;
}
function toText(v) {
  if (isE(v)) return v;
  if (typeof v === 'string') return v;
  if (v === null) return '';
  if (typeof v === 'boolean') return v ? 'TRUE' : 'FALSE';
  return String(Number(v.toPrecision(15)));
}
function toBool(v) {
  if (isE(v)) return v;
  if (typeof v === 'boolean') return v;
  if (typeof v === 'number') return v !== 0;
  if (v === null) return false;
  const u = v.toUpperCase();
  if (u === 'TRUE') return true;
  if (u === 'FALSE') return false;
  return VAL;
}
function toInt(v) {
  const n = toNum(v);
  return isE(n) ? n : Math.trunc(n);
}

// ---------- dates ----------
function daysFromCivil(y, m, d) {
  y -= m <= 2 ? 1 : 0;
  const era = Math.floor(y / 400), yoe = y - era * 400;
  const doy = Math.floor((153 * (m + (m > 2 ? -3 : 9)) + 2) / 5) + d - 1;
  return era * 146097 + yoe * 365 + Math.floor(yoe / 4) - Math.floor(yoe / 100) + doy - 719468;
}
function civilFromSerial(s) {
  const z = s - 25569 + 719468, era = Math.floor(z / 146097), doe = z - era * 146097;
  const yoe = Math.floor((doe - Math.floor(doe / 1460) + Math.floor(doe / 36524) - Math.floor(doe / 146096)) / 365);
  let y = yoe + era * 400;
  const doy = doe - (365 * yoe + Math.floor(yoe / 4) - Math.floor(yoe / 100));
  const mp = Math.floor((5 * doy + 2) / 153);
  const d = doy - Math.floor((153 * mp + 2) / 5) + 1;
  const m = mp + (mp < 10 ? 3 : -9);
  if (m <= 2) y++;
  return [y, m, d];
}

// ---------- parser ----------
// node: ['n',num] ['s',str] ['b',bool] ['r',c,r] ['g',c1,r1,c2,r2] ['x'] ['c',NAME,args] ['o',op,l,r] ['u',op,x]
function parseFormula(src) {
  let p = 0;
  const sp = () => { while (src[p] === ' ') p++; };
  function parseCmp() {
    let l = parseCat();
    for (;;) {
      sp();
      const two = src.substr(p, 2);
      let op = null;
      if (two === '<>' || two === '<=' || two === '>=') { op = two; p += 2; }
      else if (src[p] === '=' || src[p] === '<' || src[p] === '>') { op = src[p]; p++; }
      if (!op) return l;
      l = ['o', op, l, parseCat()];
    }
  }
  function parseCat() {
    let l = parseAdd();
    for (;;) { sp(); if (src[p] !== '&') return l; p++; l = ['o', '&', l, parseAdd()]; }
  }
  function parseAdd() {
    let l = parseMul();
    for (;;) { sp(); const c = src[p]; if (c !== '+' && c !== '-') return l; p++; l = ['o', c, l, parseMul()]; }
  }
  function parseMul() {
    let l = parsePow();
    for (;;) { sp(); const c = src[p]; if (c !== '*' && c !== '/') return l; p++; l = ['o', c, l, parsePow()]; }
  }
  function parsePow() {
    let l = parseSgn();
    for (;;) { sp(); if (src[p] !== '^') return l; p++; l = ['o', '^', l, parseSgn()]; }
  }
  function parseSgn() {
    sp();
    const c = src[p];
    if (c === '-' || c === '+') { p++; return ['u', c, parseSgn()]; }
    return parsePct();
  }
  function parsePct() {
    let x = parsePrim();
    for (;;) { sp(); if (src[p] !== '%') return x; p++; x = ['u', '%', x]; }
  }
  function tryRef() {
    // at p: optional $, letter, optional $, digits -> [c,r] or null (rewinds on fail)
    const save = p;
    if (src[p] === '$') p++;
    const ch = src[p];
    if (!ch || !/[A-Z]/.test(ch)) { p = save; return null; }
    p++;
    if (src[p] === '$') p++;
    let d = '';
    while (src[p] >= '0' && src[p] <= '9') d += src[p++];
    if (!d) { p = save; return null; }
    return [ch.toUpperCase().charCodeAt(0) - 64, parseInt(d, 10)];
  }
  function parsePrim() {
    sp();
    const c = src[p];
    if (c === '(') { p++; const x = parseCmp(); sp(); p++; return x; } // consume ')'
    if (c === '"') {
      p++;
      let s = '';
      for (;;) {
        if (src[p] === '"') { if (src[p + 1] === '"') { s += '"'; p += 2; } else { p++; break; } }
        else s += src[p++];
      }
      return ['s', s];
    }
    if ((c >= '0' && c <= '9') || c === '.') {
      let s = '';
      while ((src[p] >= '0' && src[p] <= '9') || src[p] === '.') s += src[p++];
      if (src[p] === 'e' || src[p] === 'E') {
        let q = p + 1;
        if (src[q] === '+' || src[q] === '-') q++;
        if (src[q] >= '0' && src[q] <= '9') { s += src[p++]; if (src[p] === '+' || src[p] === '-') s += src[p++]; while (src[p] >= '0' && src[p] <= '9') s += src[p++]; }
      }
      return ['n', parseFloat(s)];
    }
    // reference, range, word, call
    const ref = tryRef();
    if (ref) {
      sp();
      if (src[p] === ':') {
        p++;
        const ref2 = tryRef();
        if (ref2) return ['g', Math.min(ref[0], ref2[0]), Math.min(ref[1], ref2[1]), Math.max(ref[0], ref2[0]), Math.max(ref[1], ref2[1])];
        return ['x'];
      }
      return ['r', ref[0], ref[1]];
    }
    let w = '';
    while (/[A-Za-z0-9]/.test(src[p] || '')) w += src[p++];
    sp();
    if (src[p] === '(') {
      p++;
      const args = [];
      sp();
      if (src[p] !== ')') {
        args.push(parseCmp());
        for (;;) { sp(); if (src[p] !== ',') break; p++; args.push(parseCmp()); }
      }
      sp(); p++; // ')'
      return ['c', w.toUpperCase(), args];
    }
    const u = w.toUpperCase();
    if (u === 'TRUE') return ['b', true];
    if (u === 'FALSE') return ['b', false];
    return ['x'];
  }
  return parseCmp();
}

// ---------- sheet ----------
const keyOf = (c, r) => String.fromCharCode(64 + c) + r;

function constantOf(content) {
  if (content.startsWith("'")) return content.slice(1);
  if (content === 'TRUE') return true;
  if (content === 'FALSE') return false;
  if (/^-?\d+(\.\d+)?$/.test(content)) return Number(content);
  return content;
}

function evaluateWorkbook(text) {
  const cells = new Map(); // key -> {formula, ast, value, done}
  const order = [];
  for (const line of text.split('\n')) {
    if (!line) continue;
    const tab = line.indexOf('\t');
    const ref = line.slice(0, tab), content = line.slice(tab + 1);
    if (content.startsWith('=')) {
      cells.set(ref, { formula: true, ast: parseFormula(content.slice(1)), done: false, value: null });
      order.push(ref);
    } else {
      cells.set(ref, { formula: false, value: constantOf(content), done: true });
    }
  }
  // reference graph + cycle detection
  function namedCells(node, out) {
    if (node[0] === 'r') { const k = keyOf(node[1], node[2]); const cell = cells.get(k); if (cell && cell.formula) out.add(k); }
    else if (node[0] === 'g') {
      for (let r = node[2]; r <= node[4]; r++) for (let c = node[1]; c <= node[3]; c++) {
        const k = keyOf(c, r); const cell = cells.get(k); if (cell && cell.formula) out.add(k);
      }
    }
    else if (node[0] === 'o') { namedCells(node[2], out); namedCells(node[3], out); }
    else if (node[0] === 'u') namedCells(node[2], out);
    else if (node[0] === 'c') for (const a of node[2]) namedCells(a, out);
  }
  const edges = new Map();
  for (const ref of order) { const s = new Set(); namedCells(cells.get(ref).ast, s); edges.set(ref, s); }
  const cyclic = new Set();
  for (const ref of order) {
    const seen = new Set(), stack = [...edges.get(ref)];
    let hit = false;
    while (stack.length) {
      const k = stack.pop();
      if (k === ref) { hit = true; break; }
      if (seen.has(k)) continue;
      seen.add(k);
      for (const n of edges.get(k)) stack.push(n);
    }
    if (hit) cyclic.add(ref);
  }

  function cellValue(c, r) {
    const k = keyOf(c, r), cell = cells.get(k);
    if (!cell) return null;
    if (!cell.formula) return cell.value;
    if (cyclic.has(k)) return CIRC;
    if (cell.done) return cell.value;
    cell.done = true; // DAG after cycle removal: safe to mark before eval? no—set after; recursion terminates via DAG
    cell.value = ev(cell.ast);
    return cell.value;
  }
  function rangeValues(node) {
    const out = [];
    for (let r = node[2]; r <= node[4]; r++) for (let c = node[1]; c <= node[3]; c++) out.push(cellValue(c, r));
    return out;
  }
  function refCells(node) {
    if (node[0] === 'r') return [cellValue(node[1], node[2])];
    if (node[0] === 'g') return rangeValues(node);
    return null;
  }
  function cmpSame(a, b) {
    if (typeof a === 'number') return a < b ? -1 : a > b ? 1 : 0;
    if (typeof a === 'string') { const x = a.toLowerCase(), y = b.toLowerCase(); return x < y ? -1 : x > y ? 1 : 0; }
    return (a ? 1 : 0) - (b ? 1 : 0);
  }
  function lookup(v, list, type) {
    let found = -1;
    for (let i = 0; i < list.length; i++) {
      const x = list[i];
      if (x === null || isE(x) || typeof x !== typeof v) continue;
      const c = cmpSame(x, v);
      if (type === 0) { if (c === 0) return i; }
      else if (type === 1) { if (c > 0) break; found = i; }
      else { if (c < 0) break; found = i; }
    }
    return found;
  }
  function ev(node) {
    switch (node[0]) {
      case 'n': case 's': case 'b': return node[1];
      case 'x': return NAME;
      case 'r': return cellValue(node[1], node[2]);
      case 'g': return VAL;
      case 'u': {
        if (node[1] === '+') return ev(node[2]);
        const n = toNum(ev(node[2]));
        if (isE(n)) return n;
        return node[1] === '-' ? -n : n / 100;
      }
      case 'o': return evBin(node);
      case 'c': return evCall(node);
    }
    return VAL;
  }
  function evBin(node) {
    const op = node[1];
    const l = ev(node[2]);
    if (isE(l)) return l;
    if (op === '&') {
      const r = ev(node[3]);
      if (isE(r)) return r;
      return toText(l) + toText(r);
    }
    if (op === '=' || op === '<>' || op === '<' || op === '>' || op === '<=' || op === '>=') {
      const r = ev(node[3]);
      if (isE(r)) return r;
      return compare(l, r, op);
    }
    const a = toNum(l);
    if (isE(a)) return a;
    const r = ev(node[3]);
    if (isE(r)) return r;
    const b = toNum(r);
    if (isE(b)) return b;
    let res;
    if (op === '+') res = a + b;
    else if (op === '-') res = a - b;
    else if (op === '*') res = a * b;
    else if (op === '/') { if (b === 0) return DIV0; res = a / b; }
    else { // ^
      if (a === 0 && b === 0) return NUM;
      if (a === 0 && b < 0) return DIV0;
      res = Math.pow(a, b);
    }
    return isFinite(res) ? res : NUM;
  }
  function compare(l, r, op) {
    let a = l, b = r;
    if (a === null && b === null) return op === '=' || op === '<=' || op === '>=';
    if (a === null) a = typeof b === 'number' ? 0 : typeof b === 'string' ? '' : false;
    if (b === null) b = typeof a === 'number' ? 0 : typeof a === 'string' ? '' : false;
    const rank = (v) => typeof v === 'number' ? 0 : typeof v === 'string' ? 1 : 2;
    let c;
    if (rank(a) !== rank(b)) c = rank(a) < rank(b) ? -1 : 1;
    else c = cmpSame(a, b);
    return op === '=' ? c === 0 : op === '<>' ? c !== 0 : op === '<' ? c < 0 : op === '>' ? c > 0 : op === '<=' ? c <= 0 : c >= 0;
  }
  function evCall(node) {
    const name = node[1], args = node[2];
    const KNOWN = ['SUM', 'AVERAGE', 'MIN', 'MAX', 'COUNT', 'IF', 'VLOOKUP', 'INDEX', 'MATCH', 'CONCAT', 'LEFT', 'RIGHT', 'LEN', 'DATE', 'YEAR', 'MONTH', 'DAY'];
    if (!KNOWN.includes(name)) return NAME;
    const n = args.length;
    const arity = { SUM: [0, 1e9], AVERAGE: [0, 1e9], MIN: [0, 1e9], MAX: [0, 1e9], COUNT: [0, 1e9], CONCAT: [0, 1e9], IF: [2, 3], VLOOKUP: [3, 4], INDEX: [2, 3], MATCH: [2, 3], LEFT: [1, 2], RIGHT: [1, 2], LEN: [1, 1], DATE: [3, 3], YEAR: [1, 1], MONTH: [1, 1], DAY: [1, 1] }[name];
    if (n < arity[0] || n > arity[1]) return VAL;

    if (name === 'SUM' || name === 'AVERAGE' || name === 'MIN' || name === 'MAX') {
      const nums = [];
      for (const a of args) {
        const cs = refCells(a);
        if (cs) { for (const v of cs) { if (isE(v)) return v; if (typeof v === 'number') nums.push(v); } }
        else { const v = ev(a); if (isE(v)) return v; const x = toNum(v); if (isE(x)) return x; nums.push(x); }
      }
      if (name === 'MIN' || name === 'MAX') {
        if (!nums.length) return 0;
        let m = nums[0];
        for (const x of nums) m = name === 'MIN' ? Math.min(m, x) : Math.max(m, x);
        return m;
      }
      let s = 0;
      for (const x of nums) s += x;
      if (!isFinite(s)) return NUM;
      if (name === 'SUM') return s;
      return nums.length ? s / nums.length : DIV0;
    }
    if (name === 'COUNT') {
      let cnt = 0;
      for (const a of args) {
        const cs = refCells(a);
        if (cs) { for (const v of cs) if (typeof v === 'number') cnt++; }
        else {
          const v = ev(a);
          if (typeof v === 'number' || typeof v === 'boolean') cnt++;
          else if (typeof v === 'string' && !isE(toNum(v))) cnt++;
        }
      }
      return cnt;
    }
    if (name === 'CONCAT') {
      let out = '';
      for (const a of args) {
        const cs = refCells(a);
        if (cs) { for (const v of cs) { if (isE(v)) return v; out += toText(v); } }
        else { const v = ev(a); if (isE(v)) return v; out += toText(v); }
      }
      return out;
    }
    if (name === 'IF') {
      const c = ev(args[0]);
      if (isE(c)) return c;
      const b = toBool(c);
      if (isE(b)) return b;
      return b ? ev(args[1]) : n > 2 ? ev(args[2]) : false;
    }
    if (name === 'VLOOKUP') {
      const v = ev(args[0]);
      if (isE(v)) return v;
      if (v === null) return NA;
      const t = args[1];
      if (t[0] !== 'r' && t[0] !== 'g') return VAL;
      const rect = t[0] === 'r' ? [t[1], t[2], t[1], t[2]] : [t[1], t[2], t[3], t[4]];
      const col = toInt(ev(args[2]));
      if (isE(col)) return col;
      let approx = true;
      if (n > 3) { const b = toBool(ev(args[3])); if (isE(b)) return b; approx = b; }
      if (col < 1) return VAL;
      if (col > rect[2] - rect[0] + 1) return REF;
      const firstCol = [];
      for (let r = rect[1]; r <= rect[3]; r++) firstCol.push(cellValue(rect[0], r));
      const idx = lookup(v, firstCol, approx ? 1 : 0);
      if (idx < 0) return NA;
      return cellValue(rect[0] + col - 1, rect[1] + idx);
    }
    if (name === 'INDEX') {
      const t = args[0];
      if (t[0] !== 'r' && t[0] !== 'g') return VAL;
      const rect = t[0] === 'r' ? [t[1], t[2], t[1], t[2]] : [t[1], t[2], t[3], t[4]];
      const h = rect[3] - rect[1] + 1, w = rect[2] - rect[0] + 1;
      let row, col;
      if (n === 2) {
        const x = toInt(ev(args[1]));
        if (isE(x)) return x;
        if (h === 1 && w > 1) { row = 1; col = x; } else { row = x; col = 1; }
      } else {
        row = toInt(ev(args[1]));
        if (isE(row)) return row;
        col = toInt(ev(args[2]));
        if (isE(col)) return col;
      }
      if (row < 1 || col < 1) return VAL;
      if (row > h || col > w) return REF;
      return cellValue(rect[0] + col - 1, rect[1] + row - 1);
    }
    if (name === 'MATCH') {
      const v = ev(args[0]);
      if (isE(v)) return v;
      if (v === null) return NA;
      const t = args[1];
      if (t[0] !== 'r' && t[0] !== 'g') return VAL;
      const rect = t[0] === 'r' ? [t[1], t[2], t[1], t[2]] : [t[1], t[2], t[3], t[4]];
      let type = 1;
      if (n > 2) { const x = toInt(ev(args[2])); if (isE(x)) return x; type = Math.sign(x); }
      if (rect[3] - rect[1] + 1 > 1 && rect[2] - rect[0] + 1 > 1) return NA;
      const idx = lookup(v, rangeValues(['g', rect[0], rect[1], rect[2], rect[3]]), type);
      return idx < 0 ? NA : idx + 1;
    }
    if (name === 'LEFT' || name === 'RIGHT') {
      const t = ev(args[0]);
      if (isE(t)) return t;
      const s = toText(t);
      let cnt = 1;
      if (n > 1) { cnt = toInt(ev(args[1])); if (isE(cnt)) return cnt; }
      if (cnt < 0) return VAL;
      return name === 'LEFT' ? s.slice(0, cnt) : s.slice(Math.max(0, s.length - cnt));
    }
    if (name === 'LEN') {
      const t = ev(args[0]);
      if (isE(t)) return t;
      return toText(t).length;
    }
    if (name === 'DATE') {
      const y = toInt(ev(args[0])); if (isE(y)) return y;
      const m = toInt(ev(args[1])); if (isE(m)) return m;
      const d = toInt(ev(args[2])); if (isE(d)) return d;
      if (y < 1900 || y > 9999) return NUM;
      const tm = y * 12 + m - 1, y2 = Math.floor(tm / 12), m2 = tm - y2 * 12 + 1;
      const serial = daysFromCivil(y2, m2, 1) + d - 1 + 25569;
      return serial < 61 || serial > 2958465 ? NUM : serial;
    }
    // YEAR MONTH DAY
    const x = toNum(ev(args[0]));
    if (isE(x)) return x;
    const s = Math.floor(x);
    if (s < 61 || s > 2958465) return NUM;
    const [yy, mm, dd] = civilFromSerial(s);
    return name === 'YEAR' ? yy : name === 'MONTH' ? mm : dd;
  }

  const out = [];
  for (const ref of order) {
    const cell = cells.get(ref);
    const v = cyclic.has(ref) ? CIRC : cellValue(cellKeyCol(ref), cellKeyRow(ref));
    out.push([ref, v]);
  }
  return out;
}
function cellKeyCol(ref) { return ref.charCodeAt(0) - 64; }
function cellKeyRow(ref) { return parseInt(ref.slice(1), 10); }

function formatValue(v) {
  if (isE(v)) return v.e;
  if (v === null) return '0';
  if (typeof v === 'boolean') return v ? 'TRUE' : 'FALSE';
  if (typeof v === 'string') return JSON.stringify(v);
  return String(v);
}

const I = process.env.MAKEFUN_INPUT_DIR ?? '/input';
const O = process.env.MAKEFUN_OUTPUT_DIR ?? '/output';
for (const id of readdirSync(I).sort()) {
  const text = readFileSync(join(I, id, 'workbook.txt'), 'utf8');
  const rows = evaluateWorkbook(text);
  mkdirSync(join(O, id), { recursive: true });
  writeFileSync(join(O, id, 'values.txt'), rows.map(([ref, v]) => `${ref}\t${formatValue(v)}\n`).join(''));
}
