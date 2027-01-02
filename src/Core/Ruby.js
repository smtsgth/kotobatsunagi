// 漢字の読みが常用漢字表にあるかを調べ、表にない字と、表にない読み方をする所だけに、よみを付ける計算。
//
// 表(joyo.txt)は「漢字 読み 読み…」の行が並ぶ。音読みはカタカナ、訓読みはひらがなで、「-」の後は送りがな。
// 2文字以上の行は「明日 あす」のように、語の全体で読みが決まっているもの。
// 語の読み(rubies.txt)は「躊躇 ちゅうちょ」の行が並ぶ。意味の文の中で、この語を見つけて読みを決める。
//
// よみの付いた所は、文字列の中に「始め 漢字 区切り よみ 終わり」の形で入れる。印の3文字は、ふりがなのために
// Unicode に用意されているもので、ふつうの文には出てこない。文字列のままなので、ほかの計算でも普通の文と同じに扱える。
const START = "\ufff9";
const MIDDLE = "\ufffa";
const END = "\ufffb";

// 「々」は前の漢字のくり返し、「ヶ」はかなと同じに扱う
const isKanji = (letter) => /[\p{Script=Han}々]/u.test(letter) && letter !== "〆";

// 読みを比べるための形。カタカナをひらがなに、「ぁぃぅぇぉゎ」を大きい文字にする。「っゃゅょ」は別の文字のまま
export const sound = (text) =>
  text
    .replace(/[ァ-ヶ]/g, (letter) => String.fromCharCode(letter.charCodeAt(0) - 0x60))
    .replace(/[ぁぃぅぇぉゎ]/g, (letter) => String.fromCharCode(letter.charCodeAt(0) + 1));

// ------------------------------------------------------------ 常用漢字表

// 語の中では、読みの始めの音が「゛」や「゜」の付いた音に変わることがある(「手紙」の「がみ」、「一本」の「ぽん」)
function voiced(reading) {
  const marked = (mark) => (reading[0] + mark).normalize("NFC") + reading.slice(1);
  const both = /^[はひふへほ]/.test(reading) ? [marked("\u3099"), marked("\u309a")] : /^[かきくけこさしすせそたちつてと]/.test(reading) ? [marked("\u3099")] : [];
  // 「ぢ」「づ」は「じ」「ず」とも書く(「稲妻」の「ずま」)
  return [reading, ...both, ...both.filter((one) => /^[ぢづ]/.test(one)).map((one) => (one[0] === "ぢ" ? "じ" : "ず") + one.slice(1))];
}

// 前の字が「ん」で終わると、「反応」の「のう」のように始めの音が変わることがある
const joined = { あ: "な", い: "に", う: "ぬ", え: "ね", お: "の", や: "にゃ", ゆ: "にゅ", よ: "にょ" };

// 表の読み1つから、語の中で現れる形を全部作る。after は「ん」の後だけで使う形
function shapes(written) {
  if (/^[ァ-ヶ]/.test(written)) {
    const reading = sound(written);
    // 「学校」の「がっ」
    const short = reading.length > 1 && /[つちくき]$/.test(reading) ? [`${reading.slice(0, -1)}っ`] : [];
    return { any: [reading, ...short].flatMap(voiced), after: joined[reading[0]] ? [joined[reading[0]] + reading.slice(1)] : [] };
  }
  const [stem, ending = ""] = written.split("-");
  const whole = stem + ending;
  // 送りがなを漢字に含めた書き方(「受付」の「うけ」)も、表にある読みとみなす
  const found = Array.from({ length: ending.length + 1 }, (_, count) => stem + ending.slice(0, count));
  const at = ending ? "うくぐすつぬぶむる".indexOf(whole.at(-1)) : -1;
  if (at >= 0) {
    // 「かかる」の「かかり」と、「切符」の「きっ」
    const noun = whole.slice(0, -1) + "いきぎしちにびみり"[at];
    found.push(noun);
    if (/[きちり]$/.test(noun)) found.push(`${noun.slice(0, -1)}っ`);
  }
  // 「来る」は「こない」「きます」と形が変わる
  if (whole === "くる") found.push("こ", "き");
  return { any: found.flatMap(voiced), after: [] };
}

// 2つのファイルから、よみを付けるための表を作る
export const readImpl = (joyo, words) => {
  const letters = new Map();
  const fixed = new Map();
  const lines = (text) => text.split("\n").filter((line) => line && !line.startsWith("#"));
  for (const line of lines(joyo)) {
    const [written, ...readings] = line.split(" ");
    if ([...written].length === 1) {
      const all = readings.map(shapes);
      letters.set(written, { any: new Set(all.flatMap(({ any }) => any)), after: new Set(all.flatMap(({ after }) => after)) });
    } else {
      const head = [...written][0];
      fixed.set(head, [...(fixed.get(head) ?? []), { written: [...written], readings: readings.flatMap(voiced) }]);
    }
  }
  const known = new Map(lines(words).map((line) => line.split(" ")));
  const longest = Math.max(0, ...[...known.keys()].map((word) => word.length));
  return { letters, fixed, known, longest };
};

// ------------------------------------------------------ 書き方と読みを合わせる

// 表にない読みの重さ。続く漢字をまとめて1つの読みにするのは、1字ずつに分けられないときだけ
const unlisted = 100;
const together = 130;
// 表にない読みをする1字の、読みの最も長い文字数
const longestReading = 6;
// 常用漢字を表にない読みで読む語は、この字数までなら語の全体によみを付ける(「小路」の「こうじ」)
const wholeWord = 3;

// 書き方を、漢字とかなの1つずつに分け、それぞれに読みを割り当てる。分け方はいくつもあるので、
// 表にない読みが最も少なくなるものを選ぶ。返すのは { text, reading, listed } の並びで、合わなければ undefined
function align({ letters, fixed }, form, word) {
  const written = [...form];
  const reading = sound(word);
  const memo = new Map();

  // written の at 文字目より後を、reading の from 文字目より後に合わせる、最も軽い分け方
  function best(at, from) {
    if (at === written.length) return from === reading.length ? { cost: 0 } : undefined;
    const key = at * 1000 + from;
    if (memo.has(key)) return memo.get(key);
    let found;
    const take = (cost, count, length, listed) => {
      const next = best(at + count, from + length);
      if (next && (!found || cost + next.cost < found.cost))
        found = { cost: cost + next.cost, next, part: { text: written.slice(at, at + count).join(""), reading: reading.slice(from, from + length), listed } };
    };
    const letter = written[at];
    for (const { written: whole, readings } of fixed.get(letter) ?? [])
      if (whole.every((one, index) => written[at + index] === one))
        for (const one of readings) if (reading.startsWith(one, from)) take(0, whole.length, one.length, true);

    if (isKanji(letter)) {
      const entry = letters.get(letter === "々" ? written[at - 1] : letter);
      for (const one of entry?.any ?? []) {
        if (reading.startsWith(one, from)) take(0, 1, one.length, true);
        // 「並み」のように、読みの終わりを送りがなにも書いたもの
        if (one.length > 1 && one.at(-1) === written[at + 1] && reading.startsWith(one, from)) take(0, 1, one.length - 1, true);
        // 「麻雀」の「まー」のように、音を伸ばして読むもの
        if (reading.startsWith(`${one}ー`, from)) take(0, 1, one.length + 1, true);
      }
      if (reading[from - 1] === "ん") for (const one of entry?.after ?? []) if (reading.startsWith(one, from)) take(0, 1, one.length, true);
      for (let length = 1; length <= longestReading && from + length <= reading.length; length++) take(unlisted + length / 100, 1, length, false);
      if (at > 0 && isKanji(written[at - 1])) take(together, 1, 0, false);
    } else {
      const kana = sound(letter);
      if (/[ぁ-ゖ]/.test(kana)) {
        const said = reading[from];
        const same = kana === said || ["はわ", "へえ", "をお", "ぢじ", "づず", "ゖか", "ゖが", "ゖこ", "ゕか"].includes(kana + said);
        if (same) take(0, 1, 1, true);
      } else if (letter === "ー" && from < reading.length) {
        take(0, 1, 1, true);
        take(0, 1, 0, true);
      } // 英字、数字、記号は、どう読んでもよい
      else for (let length = 0; length <= longestReading && from + length <= reading.length; length++) take(length / 100, 1, length, true);
    }
    memo.set(key, found);
    return found;
  }

  const found = best(0, 0);
  if (!found) return undefined;
  const parts = [];
  for (let step = found; step.part; step = step.next) parts.push(step.part);
  return parts;
}

// 書き方 form を word と読むとき、表にない所によみを付ける。読みと合わなければ、そのまま返す
export const wordImpl = (table, form, word) => {
  // 常用漢字表を読めなかったときは、どの字が表にないか分からないので付けない
  if (table.letters.size === 0) return form;
  const parts = align(table, form, word) ?? [];
  if (parts.every(({ listed }) => listed)) return form;
  const kanji = (part) => part !== undefined && [...part.text].every(isKanji);
  for (const [index, part] of parts.entries()) {
    // 表にない漢字だけなら、その字だけによみを付ければ足りる
    const common = table.letters.has(part.text) || part.text === "々";
    if (part.listed || (!common && part.reading !== "")) continue;
    let first = index;
    let last = index;
    while (kanji(parts[first - 1])) first--;
    while (kanji(parts[last + 1])) last++;
    if (last - first < wholeWord) for (const one of parts.slice(first, last + 1)) one.listed = false;
  }
  // 続く分を1つにまとめ、表にない所だけを印で囲む
  const groups = [];
  for (const { text, reading, listed } of parts) {
    const last = groups.at(-1);
    if (last?.listed === listed) Object.assign(last, { text: last.text + text, reading: last.reading + reading });
    else groups.push({ text, reading, listed });
  }
  return groups.map(({ text, reading, listed }) => (listed ? text : START + text + MIDDLE + reading + END)).join("");
};

// 読みが書き方に合うか。合わない読みは、作るときに気づけるようにする
export const readable = (table, form, word) => align(table, form, word) !== undefined;

// 文の中の、読みの分かっている語によみを付ける。語は、漢字から始まる最も長いものを選ぶ
export const textImpl = (table, text) => {
  let marked = "";
  // すぐ前が、一覧にない漢字か。「銀行など」の「行な」のように、別の語の途中から始まるものを選ばないために使う
  let inside = false;
  for (let at = 0; at < text.length; ) {
    const letter = String.fromCodePoint(text.codePointAt(at));
    const size = isKanji(letter) ? longestAt(table, text, at, inside) : 0;
    inside = size === 0 && isKanji(letter);
    if (size === 0) {
      marked += letter;
      at += letter.length;
      continue;
    }
    const form = text.slice(at, at + size);
    const word = table.known.get(form);
    at += size;
    // 「蔦（つた）」のように、文が自分で読みを書いていれば付けない
    marked += /^[（(]([ぁ-ゖ]+)[）)]/.exec(text.slice(at))?.[1] === word ? form : wordImpl(table, form, word);
  }
  return marked;
};

// at から始まる、一覧で最も長い語の文字数。なければ 0。
// 漢字の後では、常用漢字1字とかなだけの語は選ばない。その字は、たいてい前の漢字と合わせて1つの語になっている
function longestAt({ letters, known, longest }, text, at, inside) {
  for (let size = Math.min(longest, text.length - at); size > 0; size--) {
    const word = text.slice(at, at + size);
    if (known.has(word) && !(inside && letters.has(word[0]) && ![...word].slice(1).some(isKanji))) return size;
  }
  return 0;
}

// 文を1文字ずつに分ける。よみの付いた所は、途中で分けないよう1つにする
export const units = (marked) => marked.match(/\ufff9[^\ufffb]*\ufffb|[^]/gu) ?? [];
