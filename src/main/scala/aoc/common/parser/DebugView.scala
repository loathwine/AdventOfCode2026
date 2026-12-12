package aoc.common.parser

import java.nio.file.{Files, Path, Paths}
import java.util.concurrent.atomic.AtomicInteger

import aoc.common.parser.DebugSession.{Kind, Node}
import scala.collection.mutable

/** Turns what `.debug` recorded into a self-contained HTML page: the steps as a collapsible tree on the left, the
  * input on the right with the part consumed by the selected step highlighted.
  */
private[parser] object DebugView:
  private val counter = AtomicInteger(0)

  /** Writes the page to target/parse-debug/ (or the temp dir) and prints a link to it. */
  def write(input: String, session: DebugSession, failure: Option[Failure]): Unit =
    val base = Paths.get(sys.props.getOrElse("user.dir", "."), "target")
    val dir  = (if Files.isDirectory(base) then base else Paths.get(sys.props("java.io.tmpdir"))).resolve("parse-debug")
    val file = dir.resolve(s"parse-${counter.incrementAndGet()}.html")
    Files.createDirectories(dir)
    Files.writeString(file, page(input, session, failure))
    println(s"Parser debug view: ${file.toUri}")

  def page(input: String, session: DebugSession, failure: Option[Failure]): String =
    val (before, after) = template.splitAt(template.indexOf(placeholder))
    before + json(input, session, failure) + after.drop(placeholder.length)

  // ---- the recorded tree, tidied up ----

  private final case class Step(
    kind: Kind,
    label: String,
    ok: Boolean,
    start: Int,
    end: Int,
    value: String,
    trace: Trace,
    index: Int, // position in a repetition, 0 if not an element
    children: List[Step]
  )

  /** Drops the levels that say nothing: a choice where only one thing was tried, an element that is a single step,
    * and the nesting that `a | b | c` (which is `(a | b) | c`) produces.
    */
  private def tidy(node: Node): Step =
    val children                                   = node.children.toList.map(tidy)
    def step(children: List[Step], index: Int = 0) =
      Step(node.kind, node.label, node.ok, node.start, node.end, node.value, node.trace, index, children)
    node.kind match
      case Kind.Choice  =>
        val tried = children match
          case (first @ Step(Kind.Choice, "one of", _, _, _, _, _, _, _)) :: rest => first.children ++ rest
          case other                                                              => other
        tried match
          case only :: Nil if only.ok == node.ok => only
          case _                                 => step(tried)
      case Kind.Element =>
        val index = node.label.drop(1).toIntOption.getOrElse(0)
        children match
          case only :: Nil => only.copy(index = index)
          case _           => step(children, index).copy(label = "element")
      case _            => step(children)
      case _            => step(children)
  end tidy

  // ---- JSON ----

  private def json(input: String, session: DebugSession, failure: Option[Failure]): String =
    val strings                = mutable.LinkedHashMap.empty[String, Int]
    val traces                 = mutable.LinkedHashMap.empty[Trace, Int]
    def string(s: String): Int = strings.getOrElseUpdate(s, strings.size)
    def trace(t: Trace): Int   = if t eq Trace.unknown then -1 else traces.getOrElseUpdate(t, traces.size)

    val nodes                  = StringBuilder()
    def emit(step: Step): Unit =
      if nodes.nonEmpty then nodes += ','
      val value = if step.value.isEmpty then -1 else string(step.value)
      nodes ++= s"[${step.kind.ordinal},${string(step.label)},${if step.ok then 1 else 0},${step.start},${step.end}," +
        s"$value,${trace(step.trace)},${step.index},${step.children.size}]"
      step.children.foreach(emit)
    session.roots.foreach(root => emit(tidy(root)))

    // The source files the steps point into, so the page can show the code around each step.
    val sources                   = mutable.LinkedHashMap.empty[String, Int]
    val sourceTexts               = mutable.ArrayBuffer.empty[String]
    def source(path: String): Int = sources.getOrElseUpdate(
      path,
      scala.util.Try(Files.readString(Paths.get(path))).toOption.filter(_.length < maxSourceLength).fold(-1) { text =>
        val name = path.substring(path.lastIndexOf('/') + 1)
        sourceTexts += s"""{"name":${quote(name)},"text":${quote(text)},"ide":${quote(ideLink(path))}}"""
        sourceTexts.size - 1
      }
    )
    val traceJson                 = traces.keys.map { t =>
      val end = if t.endLine > t.line then t.endCol else t.lineEndCol
      s"""{"f":${quote(t.frame)},"s":${source(t.path)},"n":${t.line},"c":${t.col},"m":${t.endLine},"e":$end,""" +
      s""""t":${quote(t.text)}}"""
    }.toList
    val failureJson               =
      failure.fold("null")(f => s"""{"pos":${math.max(f.pos, 0)},"expected":${quote(ParseError.oneOf(f.labels))}}""")
    s"""{"input":${quote(input)},"strings":[${strings.keys.map(quote).mkString(",")}],""" +
    s""""traces":[${traceJson.mkString(",")}],"sources":[${sourceTexts.mkString(
        ","
      )}],"nodes":[$nodes],"failure":$failureJson,""" +
    s""""truncated":${session.truncated}}"""
  end json

  /** A link that opens `path` in IntelliJ (the page adds `:line:column`), or "" when the file is not in an IntelliJ
    * project. The project is the nearest folder above the file that has an `.idea` folder.
    */
  private def ideLink(path: String): String =
    def encode(s: String) = java.net.URLEncoder.encode(s, "UTF-8").replace("+", "%20").replace("%2F", "/")
    val file              = Paths.get(path)
    Iterator
      .iterate(file.getParent)(_.getParent)
      .takeWhile(_ != null)
      .find(dir => Files.isDirectory(dir.resolve(".idea")))
      .fold("") { root =>
        val named   = scala.util.Try(Files.readString(root.resolve(".idea").resolve(".name")).trim).toOption
        val project = named.filter(_.nonEmpty).getOrElse(root.getFileName.toString)
        s"jetbrains://idea/navigate/reference?project=${encode(project)}&path=${encode(root.relativize(file).toString)}"
      }

  /** A JSON string that is also safe inside a script tag. */
  private def quote(s: String): String =
    val sb = StringBuilder("\"")
    s.foreach {
      case '"'                                                    => sb ++= "\\\""
      case '\\'                                                   => sb ++= "\\\\"
      case '\n'                                                   => sb ++= "\\n"
      case '\r'                                                   => sb ++= "\\r"
      case '\t'                                                   => sb ++= "\\t"
      case c if c < ' ' || c == '<' || c == 0x2028 || c == 0x2029 => sb ++= f"\\u${c.toInt}%04x"
      case c                                                      => sb += c
    }
    (sb += '"').result()

  // ---- the page ----

  private val placeholder     = "__DATA__"
  private val maxSourceLength = 500000

  private val template = """<!doctype html>
<html lang="en">
<head>
<meta charset="utf-8">
<title>Parser debug</title>
<style>
:root{--kw:#8250df;--str:#0a7a3d;--num:#b35900;--ty:#0b6e99;--bg:#fbfaf8;--panel:#fff;--ink:#1f2328;--dim:#6b7280;--line:#e5e2dc;--ok:#1a7f4b;--bad:#c2372f;
  --sel:#e3eafc;--mark:#fde68a;--markbad:#fecaca;--accent:#3559c7}
@media (prefers-color-scheme:dark){:root{--kw:#c792ea;--str:#9ccc8a;--num:#f0a36b;--ty:#7fc8e8;--bg:#16181c;--panel:#1d2026;--ink:#e6e6e6;--dim:#8b93a1;--line:#2c3038;
  --ok:#4cc38a;--bad:#f0776e;--sel:#27324d;--mark:#6b5a12;--markbad:#6e2a26;--accent:#8aa4f5}}
*{box-sizing:border-box}
html,body{height:100%;margin:0}
body{display:grid;grid-template-rows:auto 1fr;background:var(--bg);color:var(--ink);
  font:13px/1.55 ui-monospace,SFMono-Regular,Menlo,Consolas,monospace;font-variant-ligatures:none}
header{display:flex;gap:10px;align-items:center;padding:6px 14px;border-bottom:1px solid var(--line);
  background:var(--panel);font-family:system-ui,sans-serif}
header h1{font-size:14px;margin:0;font-weight:600}
#status{flex:1;overflow:hidden;text-overflow:ellipsis;white-space:nowrap}
#status.ok{color:var(--ok)} #status.bad{color:var(--bad)}
#replay{display:flex;gap:4px;align-items:center}
#slider{width:200px}
#count{color:var(--dim);min-width:110px;text-align:right;font-variant-numeric:tabular-nums}
button,select{font:inherit;color:var(--accent);background:none;border:1px solid var(--line);border-radius:6px;
  padding:3px 9px;cursor:pointer}
button:hover{border-color:var(--accent)}
main{display:grid;grid-template-columns:minmax(320px,44%) 1fr;min-height:0}
#tree{overflow:auto;border-right:1px solid var(--line);padding:6px 0}
#right{display:grid;grid-template-rows:minmax(110px,36%) 1fr auto;min-height:0;min-width:0}
.pane{display:grid;grid-template-rows:auto 1fr;min-height:0;min-width:0;border-bottom:1px solid var(--line)}
.title{padding:2px 12px;color:var(--dim);font:11px system-ui,sans-serif;background:var(--panel);
  border-bottom:1px solid var(--line);white-space:nowrap;overflow:hidden;text-overflow:ellipsis}
.scroll{overflow:auto;display:flex;align-items:flex-start}
.gutter{margin:0;padding:6px 8px 6px 12px;text-align:right;color:var(--dim);user-select:none;white-space:pre;
  position:sticky;left:0;background:var(--bg);border-right:1px solid var(--line)}
.text{margin:0;padding:6px 12px;white-space:pre;flex:1}
#input{cursor:text}
#src{background:var(--panel)}
#srcgutter{background:var(--panel)}
.kw{color:var(--kw)} .str{color:var(--str)} .num{color:var(--num)} .ty{color:var(--ty)}
.cm{color:var(--dim);font-style:italic}
::highlight(step){background-color:var(--mark)}
.unreached{opacity:.38}
#detail{background:var(--panel);padding:8px 14px;max-height:26vh;overflow:auto}
#detail h2{font:600 13px system-ui,sans-serif;margin:0 0 4px}
#detail dl{display:grid;grid-template-columns:auto 1fr;gap:1px 12px;margin:0}
#detail dt{color:var(--dim);font-family:system-ui,sans-serif}
#detail dd{margin:0;white-space:pre-wrap;word-break:break-word}
.row{display:flex;gap:6px;align-items:baseline;padding:1px 10px 1px calc(8px + var(--d)*16px);cursor:pointer;
  white-space:nowrap}
.row:hover{background:color-mix(in srgb,var(--sel) 45%,transparent)}
.row.sel{background:var(--sel)}
.row.trying{box-shadow:inset 3px 0 var(--accent)}
.tw{flex:none;width:12px;color:var(--dim)}
.st{flex:none;width:12px}
.ok>.st{color:var(--ok)} .bad>.st{color:var(--bad)}
.bad>.lbl{color:var(--bad)}
.tried{opacity:.55}
.future{opacity:.3}
.future>.pv,.pending>.pv{visibility:hidden}
.pending>.st{color:var(--accent)}
.pending>.lbl{color:var(--ink)}
.ix{color:var(--dim)}
.pv{color:var(--dim);overflow:hidden;text-overflow:ellipsis;min-width:0}
.pos{margin-left:auto;padding-left:14px;color:var(--dim)}
.more{padding-left:calc(34px + var(--d)*16px);color:var(--accent);cursor:pointer}
.kids{display:none} .kids.open{display:block}
mark{background:var(--mark);color:inherit;border-radius:2px}
mark.bad{background:var(--markbad)}
mark.try{background:none;outline:1.5px solid var(--accent)}
.caret{display:inline-block;width:0;height:1.15em;vertical-align:text-bottom;outline:1.5px solid var(--bad)}
.caret.try{outline-color:var(--accent)}
</style>
</head>
<body>
<header>
  <h1>Parser debug</h1>
  <span id="status"></span>
  <span id="replay">
    <button id="first" title="First step">⏮</button>
    <button id="prev" title="Step back  ( , )">◀</button>
    <button id="play" title="Play / pause  (space)">▶ Play</button>
    <button id="next" title="Step  ( . )">▶|</button>
    <button id="over" title="Step over: run the current parser to its result  ( o )">⤼</button>
    <select id="speed" title="Replay speed"><option value="500">slow</option><option value="150" selected>normal</option><option value="30">fast</option></select>
    <input id="slider" type="range" min="0" value="0">
    <span id="count"></span>
  </span>
  <button id="tofail" hidden>Go to failure</button>
  <button id="collapse">Collapse all</button>
</header>
<main>
  <div id="tree"></div>
  <div id="right">
    <div class="pane"><div class="title" id="srctitle">source</div>
      <div class="scroll"><pre class="gutter" id="srcgutter"></pre><pre class="text" id="src"></pre></div></div>
    <div class="pane"><div class="title" id="inputtitle">input</div>
      <div class="scroll"><pre class="gutter" id="gutter"></pre><pre class="text" id="input"></pre></div></div>
    <div id="detail"></div>
  </div>
</main>
<script>
const D = __DATA__;
const S = D.strings, TEXT = D.input;
const LEAF = 0, HOLE = 1, ROOT = 2, REPEAT = 3, ELEMENT = 4, CHOICE = 5;
const CHUNK = 400;
const $ = id => document.getElementById(id);

// ---- the tree, and the order things happened in ----
// A step with children has two events: when it was entered and when it finished. A primitive has one.
let cursor = 0;
const all = [], events = [];
function read(parent, depth) {
  const a = D.nodes[cursor++];
  const n = {kind: a[0], label: S[a[1]], ok: !!a[2], start: a[3], end: a[4], value: a[5] < 0 ? null : S[a[5]],
             trace: a[6] < 0 ? null : D.traces[a[6]], index: a[7], parent, depth, children: [],
             open: false, shown: 0, row: null, kids: null, more: null, enterAt: events.length, at: 0};
  all.push(n);
  if (a[8]) events.push({n, enter: true});
  for (let k = 0; k < a[8]; k++) n.children.push(read(n, depth + 1));
  n.at = events.length;
  events.push({n, enter: false});
  return n;
}
const roots = [];
while (cursor < D.nodes.length) roots.push(read(null, 0));
// How far into the input any parser got: everything after it was never looked at.
const reach = all.reduce((m, n) => Math.max(m, n.end), D.failure ? D.failure.pos : 0);

// ---- helpers ----
function starts(text) {
  const r = [0];
  for (let i = 0; i < text.length; i++) if (text[i] === '\n') r.push(i + 1);
  return r;
}
const lineStarts = starts(TEXT);
function lineCol(off) {
  let lo = 0, hi = lineStarts.length - 1;
  while (lo < hi) { const mid = (lo + hi + 1) >> 1; if (lineStarts[mid] <= off) lo = mid; else hi = mid - 1; }
  return (lo + 1) + ':' + (off - lineStarts[lo] + 1);
}
function show(s, max) {
  const cut = s.length > max ? s.slice(0, max) + '…' : s;
  return '"' + cut.replace(/\n/g, '\\n').replace(/\t/g, '\\t') + '"';
}
function el(tag, cls, text) {
  const e = document.createElement(tag);
  if (cls) e.className = cls;
  if (text != null) e.textContent = text;
  return e;
}

// ---- rendering the tree, lazily ----
const tree = $('tree');
function preview(n) {
  if (!n.ok) return n.kind === LEAF ? '' : 'failed at ' + lineCol(n.end);
  if (n.value != null) return '= ' + (n.value.length > 80 ? n.value.slice(0, 80) + '…' : n.value);
  if (n.kind === REPEAT) return '× ' + n.children.filter(c => c.ok).length + '  ' + show(TEXT.slice(n.start, n.end), 30);
  return show(TEXT.slice(n.start, n.end), 40);
}
function build(n) {
  const wrap = el('div');
  const row = el('div', 'row ' + (n.ok ? 'ok' : 'bad') + (!n.ok && n.parent && n.parent.ok ? ' tried' : ''));
  row.style.setProperty('--d', n.depth);
  const tw = el('span', 'tw', n.children.length ? '▸' : '');
  row.append(tw, el('span', 'st', n.ok ? '✔' : '✗'));
  if (n.index) row.append(el('span', 'ix', '#' + n.index));
  row.append(el('span', 'lbl', n.label), el('span', 'pv', preview(n)), el('span', 'pos', lineCol(n.start)));
  row.node = n;
  if (n.enterAt > now) row.classList.add('future');
  else if (n.at > now) setPending(n, row, true);
  row.addEventListener('click', e => {
    if (e.target === tw) return toggle(n);
    select(n);
    const t = traceOf(n);
    if ((e.ctrlKey || e.metaKey) && t && t.s >= 0) openInIde(t.s, t.n, t.c);
  });
  row.addEventListener('dblclick', () => toggle(n));
  n.row = row; n.tw = tw;
  n.kids = el('div', 'kids');
  wrap.append(row, n.kids);
  return wrap;
}
function showChildren(n, upTo) {
  while (n.shown < n.children.length && n.shown <= upTo) {
    const end = Math.min(n.children.length, n.shown + CHUNK);
    const frag = document.createDocumentFragment();
    for (let i = n.shown; i < end; i++) frag.append(build(n.children[i]));
    if (n.more) n.more.remove();
    n.kids.append(frag);
    n.shown = end;
    if (end < n.children.length) {
      n.more = el('div', 'more', '… ' + (n.children.length - end) + ' more');
      n.more.style.setProperty('--d', n.depth);
      n.more.addEventListener('click', () => showChildren(n, n.shown));
      n.kids.append(n.more);
    }
  }
}
function setOpen(n, open, upTo) {
  if (!n.children.length) return;
  if (open) showChildren(n, upTo == null ? 0 : upTo);
  n.open = open;
  n.kids.classList.toggle('open', open);
  n.tw.textContent = open ? '▾' : '▸';
}
function toggle(n) { setOpen(n, !n.open); }
function reveal(n) {
  const path = [];
  for (let p = n.parent; p; p = p.parent) path.unshift(p);
  path.forEach((p, i) => setOpen(p, true, p.children.indexOf(path[i + 1] || n)));
}

// ---- a pane of text with one highlighted span ----
function paint(pre, text, start, end, cls, tail, block) {
  const before = document.createTextNode(text.slice(0, start));
  let mid, midText = null;
  if (end > start) {
    midText = document.createTextNode(text.slice(start, end).replace(/\n/g, '↵\n'));
    mid = el('mark', cls);
    mid.append(midText);
  } else mid = el('span', 'caret ' + cls);
  const limit = tail == null ? text.length : Math.max(tail, end);
  const after = document.createTextNode(text.slice(end, limit));
  const rest = el('span', 'unreached', text.slice(limit));
  rest.title = 'never reached by the parser';
  pre.replaceChildren(before, mid, after, rest);
  mid.scrollIntoView({block: block || 'nearest', inline: 'nearest'});
  return {before, midText, after, start, end};
}

// ---- the input pane ----
const input = $('input');
$('gutter').textContent = lineStarts.map((_, i) => i + 1).join('\n');
$('inputtitle').textContent = 'input' + (reach < TEXT.length ? '   (dimmed: never reached by the parser)' : '');
let painted = null;
function deepest(off) {
  let best = null, list = roots;
  for (;;) {
    let hit = null;
    for (const c of list) if (c.ok && c.start <= off && off < c.end) hit = c;
    if (!hit) for (const c of list) if (c.start <= off && off <= c.end) hit = c;
    if (!hit) return best;
    best = hit; list = hit.children;
  }
}
input.addEventListener('click', e => {
  if (String(window.getSelection()) || !painted) return;
  let node, off;
  if (document.caretPositionFromPoint) {
    const p = document.caretPositionFromPoint(e.clientX, e.clientY);
    if (!p) return; node = p.offsetNode; off = p.offset;
  } else if (document.caretRangeFromPoint) {
    const r = document.caretRangeFromPoint(e.clientX, e.clientY);
    if (!r) return; node = r.startContainer; off = r.startOffset;
  } else return;
  let abs;
  if (node === painted.before) abs = off;
  else if (node === painted.midText) abs = painted.start + off - (node.data.slice(0, off).split('↵').length - 1);
  else if (node === painted.after) abs = painted.end + off;
  else return; // the dimmed part: no parser got there
  const n = deepest(abs);
  if (n) select(n);
});

// ---- the source pane ----
const src = $('src');
const sources = D.sources.map(s => ({name: s.name, text: s.text, ide: s.ide, starts: starts(s.text), els: null, nodes: null}));
let shownSource = -1;
function traceOf(n) {
  for (let p = n; p; p = p.parent) if (p.trace) return p.trace;
  return null;
}
// A small Scala tokenizer: enough to tell code from the input next to it.
const KEYWORDS = new Set(('abstract case catch class def do else enum export extends extension final finally for given if ' +
  'implicit import inline lazy match new object opaque override package private protected return sealed super then ' +
  'throw trait try type using val var while with yield true false null').split(' '));
const TOKEN = /\/\/.*|\/\*[\s\S]*?\*\/|(?:[A-Za-z_]\w*)?"{3}[\s\S]*?"{3}|(?:[A-Za-z_]\w*)?"(?:\\.|[^"\\\n])*"|'(?:\\.|[^'\\\n])'|\b\d[\d_.]*[LlFfDd]?\b|[A-Za-z_]\w*/g;
const HOLE_IN_STRING = /\$\{[^}]*\}|\$[A-Za-z_]\w*/g;
function tokenize(text) {
  const out = [];
  let last = 0;
  const push = (a, b, cls) => { if (b > a) out.push([a, b, cls]); };
  for (const m of text.matchAll(TOKEN)) {
    const t = m[0], s = m.index, e = s + t.length;
    push(last, s, '');
    if (t.startsWith('//') || t.startsWith('/*')) push(s, e, 'cm');
    else if (t.includes('"')) {
      // In an interpolated string the holes are code, not text.
      let at = s;
      if (/^[A-Za-z_]/.test(t)) for (const h of t.matchAll(HOLE_IN_STRING)) { push(at, s + h.index, 'str'); push(s + h.index, s + h.index + h[0].length, 'hole'); at = s + h.index + h[0].length; }
      push(at, e, 'str');
    }
    else if (t[0] === "'") push(s, e, 'str');
    else if (/\d/.test(t[0])) push(s, e, 'num');
    else push(s, e, KEYWORDS.has(t) ? 'kw' : /^[A-Z]/.test(t) ? 'ty' : '');
    last = e;
  }
  push(last, text.length, '');
  return out;
}
function prepare(file) {
  file.els = []; file.nodes = [];
  for (const [a, b, cls] of tokenize(file.text)) {
    const node = document.createTextNode(file.text.slice(a, b));
    file.nodes.push({start: a, node});
    if (cls) { const span = el('span', cls); span.append(node); file.els.push(span); } else file.els.push(node);
  }
}
function locate(file, off) {
  let lo = 0, hi = file.nodes.length - 1;
  while (lo < hi) { const mid = (lo + hi + 1) >> 1; if (file.nodes[mid].start <= off) lo = mid; else hi = mid - 1; }
  const hit = file.nodes[lo];
  return [hit.node, Math.min(off - hit.start, hit.node.length)];
}
function showSource(n) {
  const t = traceOf(n);
  if (CSS.highlights) CSS.highlights.delete('step');
  if (!t || t.s < 0) {
    $('srctitle').textContent = t ? t.f : 'source';
    if (!t) return;
    $('srcgutter').textContent = String(t.n);
    paint(src, t.t, t.c, Math.max(t.e, t.c + 1), '');
    shownSource = -1;
    return;
  }
  const file = sources[t.s];
  if (shownSource !== t.s) {
    if (!file.els) prepare(file);
    $('srcgutter').textContent = file.starts.map((_, i) => i + 1).join('\n');
    src.replaceChildren(...file.els);
    shownSource = t.s;
  }
  $('srctitle').textContent = 'source   ' + t.f + (n.trace ? '' : '   (enclosing parser)') +
    (file.ide ? '      ctrl+click a line or a step to open it in IntelliJ' : '');
  const from = (file.starts[t.n - 1] || 0) + t.c;
  const to = Math.min(file.text.length, Math.max((file.starts[t.m - 1] || 0) + t.e, from + 1));
  if (CSS.highlights) {
    const range = new Range();
    range.setStart(...locate(file, from));
    range.setEnd(...locate(file, to));
    CSS.highlights.set('step', new Highlight(range));
  }
  // Bring the line to the middle of the pane, unless it is comfortably visible already.
  const box = src.parentElement, lineHeight = parseFloat(getComputedStyle(src).lineHeight);
  const y = (t.n - 1) * lineHeight;
  if (y < box.scrollTop + lineHeight || y > box.scrollTop + box.clientHeight - 3 * lineHeight)
    box.scrollTop = y - box.clientHeight / 2;
}
// Opening a source line in the IDE, through the jetbrains:// links that JetBrains Toolbox handles.
function openInIde(s, line, col) {
  const file = sources[s];
  if (file && file.ide) location.href = file.ide + ':' + (line - 1) + ':' + (col || 0);
}
src.addEventListener('click', e => {
  if (!(e.ctrlKey || e.metaKey) || shownSource < 0) return;
  const lineHeight = parseFloat(getComputedStyle(src).lineHeight);
  const top = src.getBoundingClientRect().top + parseFloat(getComputedStyle(src).paddingTop);
  openInIde(shownSource, Math.floor((e.clientY - top) / lineHeight) + 1, 0);
});

// ---- where we are: one event of the replay ----
const detail = $('detail'), slider = $('slider'), count = $('count');
const KINDS = ['primitive', 'hole', 'debugged parser', 'repetition', 'element', 'alternatives'];
slider.max = events.length - 1;
let now = -1, selected = null;
// Rows of steps that have not started yet are dimmed; steps that are still running do not show their result yet.
let started = 0, pending = [];
function setPending(n, row, on) {
  row.classList.toggle('pending', on);
  row.children[1].textContent = on ? '…' : (n.ok ? '✔' : '✗');
}
function moveTime() {
  while (started < all.length && all[started].enterAt <= now) { const r = all[started++].row; if (r) r.classList.remove('future'); }
  while (started > 0 && all[started - 1].enterAt > now) { const r = all[--started].row; if (r) r.classList.add('future'); }
  pending.forEach(n => { if (n.row) setPending(n, n.row, false); });
  pending = [];
  const e = events[now];
  for (let p = e.enter ? e.n : e.n.parent; p; p = p.parent) { pending.push(p); if (p.row) setPending(p, p.row, true); }
}
function goto(i) {
  if (!events.length) return;
  now = Math.max(0, Math.min(events.length - 1, i));
  const {n, enter} = events[now];
  moveTime();
  if (selected) selected.row.classList.remove('sel', 'trying');
  reveal(n);
  selected = n;
  n.row.classList.add('sel');
  n.row.classList.toggle('trying', enter);
  n.row.scrollIntoView({block: 'nearest'});
  slider.value = now;
  count.textContent = 'step ' + (now + 1) + ' / ' + events.length;

  if (enter) painted = paint(input, TEXT, n.start, n.start, 'try', reach);
  else if (n.ok) painted = paint(input, TEXT, n.start, n.end, '', reach);
  else painted = paint(input, TEXT, n.start, n.kind === LEAF ? n.start : n.end, 'bad', reach);
  showSource(n);

  const dl = el('dl');
  const add = (k, v) => { dl.append(el('dt', '', k), el('dd', '', v)); };
  add('kind', KINDS[n.kind] + (n.index ? ', element #' + n.index : ''));
  if (enter) {
    add('result', 'trying at ' + lineCol(n.start) + ' …');
    add('next input', show(TEXT.slice(n.start, n.start + 40), 40));
  } else {
    add('result', n.ok ? 'matched' : (n.kind === LEAF ? n.label : 'failed'));
    add('input', lineCol(n.start) + ' to ' + lineCol(n.end) + '  (' + (n.end - n.start) + ' chars)');
    if (n.ok && n.end > n.start) add('text', show(TEXT.slice(n.start, n.end), 300));
    if (n.value != null) add('value', n.value);
    if (n.kind === REPEAT) add('elements', String(n.children.filter(c => c.ok).length));
    if (n.kind === CHOICE || n.kind === REPEAT) {
      const tried = n.children.filter(c => !c.ok).length;
      if (tried) add('did not match', tried + (n.kind === REPEAT ? ' (what ended the repetition)' : ' alternative(s) tried first'));
    }
  }
  detail.replaceChildren(el('h2', '', (enter ? '▶ ' : n.ok ? '✔ ' : '✗ ') + n.label), dl);
}
function select(n) { stop(); goto(n.at); }

// ---- replay controls ----
let timer = null;
function stop() { if (timer) { clearInterval(timer); timer = null; $('play').textContent = '▶ Play'; } }
function play() {
  if (timer) return stop();
  if (now >= events.length - 1) goto(0);
  $('play').textContent = '⏸ Pause';
  timer = setInterval(() => { if (now >= events.length - 1) stop(); else goto(now + 1); }, +$('speed').value);
}
function over() { stop(); const e = events[now]; goto(e && e.enter ? e.n.at : now + 1); }
$('first').addEventListener('click', () => { stop(); goto(0); });
$('prev').addEventListener('click', () => { stop(); goto(now - 1); });
$('next').addEventListener('click', () => { stop(); goto(now + 1); });
$('over').addEventListener('click', over);
$('play').addEventListener('click', play);
$('speed').addEventListener('change', () => { if (timer) { stop(); play(); } });
slider.addEventListener('input', () => { stop(); goto(+slider.value); });

document.addEventListener('keydown', e => {
  if (e.ctrlKey || e.metaKey || e.altKey || e.target === slider || e.target.tagName === 'SELECT') return;
  if (e.key === '.' || e.key === 'n') { stop(); goto(now + 1); }
  else if (e.key === ',' || e.key === 'p') { stop(); goto(now - 1); }
  else if (e.key === 'o') over();
  else if (e.key === ' ') play();
  else if (selected && e.key.startsWith('Arrow')) {
    const rows = [...tree.querySelectorAll('.row')].filter(r => r.offsetParent !== null);
    const i = rows.indexOf(selected.row);
    if (e.key === 'ArrowDown' && i < rows.length - 1) select(rows[i + 1].node);
    else if (e.key === 'ArrowUp' && i > 0) select(rows[i - 1].node);
    else if (e.key === 'ArrowRight') { if (!selected.open) setOpen(selected, true); else if (selected.children.length) select(selected.children[0]); }
    else if (e.key === 'ArrowLeft') { if (selected.open) setOpen(selected, false); else if (selected.parent) select(selected.parent); }
  } else return;
  e.preventDefault();
});

// ---- start ----
tree.append(...roots.map(build));
const status = $('status');
let failureNode = null;
if (D.failure) {
  for (let i = all.length - 1; i >= 0 && !failureNode; i--)
    if (!all[i].ok && all[i].kind === LEAF && all[i].start === D.failure.pos) failureNode = all[i];
  status.className = 'bad';
  status.textContent = 'Failed at ' + lineCol(D.failure.pos) + ': expected ' + D.failure.expected;
} else { status.className = 'ok'; status.textContent = 'Parsed OK'; }
if (D.truncated) status.textContent += '  (recording stopped: too many steps)';
function start() {
  if (failureNode) select(failureNode);
  else if (roots.length) { setOpen(roots[0], true); select(roots[0]); }
}
if (failureNode) { $('tofail').hidden = false; $('tofail').addEventListener('click', start); }
$('collapse').addEventListener('click', () => all.forEach(n => { if (n.open) setOpen(n, false); }));
// Twice: scrolling to the selection only works once the page has been laid out.
start();
requestAnimationFrame(start);
</script>
</body>
</html>
"""
end DebugView
