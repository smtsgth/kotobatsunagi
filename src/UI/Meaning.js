// 単語の意味を描き、欄に収まるかを測る。

// ------------------------------------------------------------------ よみ

// 文の中の「始め 漢字 区切り よみ 終わり」(Core/Ruby.js が付けた印)を <ruby> にして、element の中身にする
const marks = /\ufff9([^\ufffa]*)\ufffa([^\ufffb]*)\ufffb/g;
function write(element, marked) {
  const parts = [];
  let from = 0;
  for (const { 0: whole, 1: kanji, 2: reading, index } of marked.matchAll(marks)) {
    const ruby = document.createElement("ruby");
    ruby.append(kanji, document.createElement("rt"));
    ruby.lastChild.textContent = reading;
    parts.push(marked.slice(from, index), ruby);
    from = index + whole.length;
  }
  element.replaceChildren(...parts, marked.slice(from));
}

// くわしい意味の1つ <ruby-text text="…">
class RubyText extends HTMLElement {
  static observedAttributes = ["text"];
  attributeChangedCallback(_name, _old, text) {
    write(this, text);
  }
}
customElements.define("ruby-text", RubyText);

// 見えない写しを欄に入れ、はみ出さないかを見る。make は、行の1つを p に入れる。入れ終えてから after を呼ぶ
function inside(word, lines, make, after = () => {}) {
  const probe = document.createElement("div");
  probe.className = "meaning probe";
  const copies = lines.map((line) => make(probe.appendChild(document.createElement("p")), line));
  word.append(probe);
  after(copies);
  const fitting = probe.scrollHeight <= probe.clientHeight;
  probe.remove();
  return fitting;
}

export const fits = (word) => (lines) => () => inside(word, lines, write);

// ----------------------------------------------------------- 簡素な意味

// 「簡素」の意味の1つを、なるべく1行に、長くても決めた行の数に収めて見せる要素 <brief-line>。
//
// 何文字入るかは、画面の幅と書体で変わるので、実際に置いて測る。次の順に試し、初めに収まったものを使う。
//   1. 文字を少しずつ小さくして、1行に収める
//   2. なるべく大きい文字で、決めた行の数に収める
//   3. いちばん小さい文字にし、説明の前のほうを読点の所で省く。日本語では、何のことかは文の終わりに書いてある。
//      読点がなければ、終わりのほうを省く
// 省いた所には「…」を付ける。文字の大きさの下限と行の数は ui.json にある。
//
// head は「書き方: 」、body は説明、tail は出典。説明だけを省き、ほかの2つは必ず残す。

// 表示中の要素。幅が変わるか、書体が届いたら、測り直す
const shown = new Set();
const resized = new ResizeObserver((entries) => fitLines(entries.map(({ target }) => target)));
document.fonts.addEventListener("loadingdone", () => fitLines([...shown]));

class BriefLine extends HTMLElement {
  static observedAttributes = ["head", "body", "tail"];
  #waiting = false;

  connectedCallback() {
    this.#write();
    shown.add(this);
    // 画面に置かれると、描く前に1度知らせが来る。そこで、同時に置かれた分をまとめて測る
    resized.observe(this);
  }
  disconnectedCallback() {
    shown.delete(this);
    resized.unobserve(this);
  }
  // 語が届いて中身が変わった。3つの値がそろってから測る
  attributeChangedCallback() {
    if (!this.isConnected || this.#waiting) return;
    this.#waiting = true;
    queueMicrotask(() => {
      this.#waiting = false;
      this.#write();
      fitLines([this]);
    });
  }
  #write() {
    this.show(this.getAttribute("body"));
  }

  show(body) {
    this.firstChild ?? this.append(document.createElement("span"));
    write(this.firstChild, this.getAttribute("head") + body + this.getAttribute("tail"));
  }
  // 今の行の数。隠れているときは 0
  get rows() {
    return new Set([...this.firstChild.getClientRects()].map(({ top }) => Math.round(top))).size;
  }
}
customElements.define("brief-line", BriefLine);

// まとめて収める。書き換えと測定を交互にすると遅いので、全部を書き換えてから全部を測る
function fitLines(elements) {
  for (const element of elements) {
    element.classList.remove("cut");
    element.style.fontSize = "";
    element.show(element.getAttribute("body"));
  }
  let trying = elements
    .filter((element) => element.rows > 0)
    .map((element) => {
      const size = parseFloat(getComputedStyle(element).fontSize);
      return { element, size, limit: limitOf(element), least: Math.min(size, Number(element.getAttribute("least"))), rows: new Map() };
    });

  // 文字の大きさを 1px ずつ下げる
  const long = [];
  for (let down = 0; trying.length > 0; down++) {
    for (const one of trying) one.element.style.fontSize = `${one.size - down}px`;
    for (const one of trying) one.rows.set(one.size - down, one.element.rows);
    trying = trying.filter((one) => {
      if (one.rows.get(one.size - down) === 1) return false;
      if (one.size - down - 1 >= one.least) return true;
      long.push(one);
      return false;
    });
  }

  // 1行にならなかったもの
  const over = [];
  for (const one of long) {
    const good = [...one.rows].find(([, rows]) => rows <= one.limit);
    if (good) one.element.style.fontSize = `${good[0]}px`;
    else over.push({ ...one, pieces: cuts(one.element.getAttribute("body")) });
  }
  for (let at = 0, left = over; left.length > 0; at++) {
    for (const { element, pieces } of left) element.show(pieces[at] ?? element.getAttribute("body"));
    left = left.filter(({ element, pieces, limit }) => {
      if (at < pieces.length) return element.rows > limit;
      // 書き方や出典だけでも収まらない。入る分だけを見せる
      element.style.setProperty("--most", limit);
      element.classList.add("cut");
      return false;
    });
  }
}

// 使える行の数。欄の行の数を少なく選んであれば、それに合わせる
function limitOf(element) {
  const most = Number(element.getAttribute("rows"));
  const field = element.closest(".meaning");
  return field ? Math.max(1, Math.min(most, Math.floor(field.clientHeight / parseFloat(getComputedStyle(field).lineHeight)))) : most;
}

// 文を1文字ずつに分ける。よみの付いた所は、途中で切らないよう1つにする
const units = (marked) => marked.match(/\ufff9[^\ufffb]*\ufffb|[^]/gu) ?? [];

// 説明を短くしたものを、省く所の少ない順に並べる。「」やかっこの中では切らない
function cuts(body) {
  // 「ただし」の文だけが残ると違う意味になるので、その文は先に省く
  const proviso = body.search(/。(?:ただし|但し)/);
  const main = proviso < 0 ? body : body.slice(0, proviso);
  const found = proviso < 0 ? [] : [`${main}…`];
  let depth = 0;
  for (let at = 0; at < main.length - 1; at++) {
    if ("「『（(".includes(main[at])) depth++;
    else if ("」』）)".includes(main[at])) depth = Math.max(0, depth - 1);
    else if ("、。，".includes(main[at]) && depth === 0) found.push(`…${main.slice(at + 1).trim()}${proviso < 0 ? "" : "…"}`);
  }
  // 読点で省くと短くなりすぎるか、読点がないときは、終わりのほうを少しずつ省く
  const letters = units(body);
  const shorter = Array.from({ length: Math.ceil(letters.length / 3) - 1 }, (_, n) => `${letters.slice(0, -3 * (n + 1)).join("")}…`);
  return [...found.filter((one) => units(one).length >= 12), ...shorter];
}

export const fitsBriefImpl = (limits) => (word) => (lines) => () =>
  inside(
    word,
    lines,
    (paragraph, line) => {
      const copy = document.createElement("brief-line");
      for (const [name, value] of Object.entries({ ...line, ...limits })) copy.setAttribute(name, value);
      paragraph.append(copy);
      return copy;
    },
    fitLines,
  );
