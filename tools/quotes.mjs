// 日本語版ウィクショナリーとウィキペディアのダンプから、語の短い説明を取り出す。
// 使い方: bzcat <ダンプ.xml.bz2> | node tools/quotes.mjs <wiktionary か wikipedia> > <出力.jsonl>
//
// 1行に1つの JSON で、{ title 見出し, kana 読みの候補, forms 漢字の書き方の候補, meaning 説明 } を出す。
// 説明の代わりに、ほかの見出しを見るよう書いてあるものは see にその見出しを入れる。
// tools/meanings.mjs が、読みと書き方の両方が合うものだけを使う。
//
// 取り出した文は CC BY-SA 4.0。書き手の言葉をそのまま引き、変えるのは次の4つだけ。
//   - リンク、振り仮名、分野の札、注などの記号を外す
//   - 長い説明は、最初の1文だけにする
//   - 百科事典の「〇〇(よみ)は、」という書き出しを省く
//   - 百科事典の（ ）の中の補足を省く
import { once } from "node:events";
import { readFile } from "node:fs/promises";

const { wiktionary, wikipedia } = JSON.parse(await readFile("dict/meanings.json", "utf8"));
const readers = { wiktionary: readWiktionary, wikipedia: readWikipedia };
const read = readers[process.argv[2]];
if (!read) throw new Error(`${Object.keys(readers).join(" か ")} を書いてください`);

const KANA = /[ぁ-ゖァ-ヺー]{2,}/g;
const isKana = (text) => /^[ぁ-ゖァ-ヺー]+$/.test(text);
const unescape = (text) =>
  text.replace(/&lt;/g, "<").replace(/&gt;/g, ">").replace(/&quot;/g, '"').replace(/&nbsp;/g, " ").replace(/&amp;/g, "&");

// ------------------------------------------------------------ 記法を外す

// 内側から順に {{ }} を置き換える。replace が undefined を返したら、その文は使わない
function expand(text, replace) {
  for (let found; (found = /\{\{([^{}]*)\}\}/.exec(text)); ) {
    const [name, ...rest] = found[1].split("|").map((part) => part.trim());
    // 「名前=値」は表示の指定なので数えない
    const args = rest.filter((part) => !/^[\w-]+=/.test(part));
    const value = replace(name, args);
    if (value === undefined) return undefined;
    text = text.slice(0, found.index) + value + text.slice(found.index + found[0].length);
  }
  return text;
}

// 参照の注、コメント、HTML のタグ、リンク、太字を外す
const strip = (text) =>
  text
    .replace(/<!--[\s\S]*?-->/g, "")
    .replace(/<ref[^>]*\/>/g, "")
    .replace(/<ref[\s\S]*?<\/ref>/g, "")
    .replace(/<[^>]*>/g, "")
    .replace(/\[\[(?:Category|カテゴリ|File|Image|ファイル|画像):[^\]]*\]\]/gi, "")
    .replace(/\[\[(?:[^\]|]*\|)?([^\]|]*)\]\]/g, "$1")
    .replace(/'{2,}/g, "");

const withoutBrackets = (text) => {
  // 全角で開いて半角で閉じるような書き方もある
  while (/[（(][^（()）]*[）)]/.test(text)) text = text.replace(/[（(][^（()）]*[）)]/g, "");
  return text;
};

const tidy = (text) => text.replace(/\s+/g, " ").replace(/^[ 、。､]+/, "").trim();
const firstSentence = (text) => /^[^。]*。?/.exec(text)[0];
const usable = (text) => text.length >= 2 && /[ぁ-ん一-龠]/.test(text) && !/&\w+;|[[\]{}|<>=]/.test(text);

// ---------------------------------------------------------- ウィクショナリー

// 語の説明の中で使われるひな型。数は、つなげて出す引数の番号。
function wiktionaryTemplate(title) {
  return (name, args) => {
    const shown = wiktionary.shown[name];
    if (shown) return shown.map((index) => args[index] ?? "").join("");
    if (name in wiktionary.words) return wiktionary.words[name].replace("*", args.at(-1) ?? "");
    if (name === "PAGENAME") return title;
    return wiktionary.dropped.some((prefix) => name.startsWith(prefix)) ? "" : undefined;
  };
}

function* readWiktionary(title, source) {
  const sort = /DEFAULTSORT[|:]([^}]*)\}\}/.exec(source)?.[1] ?? "";
  // 「==日本語==」の見出しから、次の言語の見出しまで
  const parts = source.split(/^==([^=\n]+)==[^=\n]*$/m);
  for (let at = 1; at < parts.length; at += 2) {
    if (!wiktionary.languages.includes(parts[at].trim())) continue;
    const sections = parts[at + 1].split(/^={3,}\s*(.+?)\s*={3,}.*$/m);
    // 読みは、品詞の見出しより前の「発音」などに書いてあることもある
    let above = sections[0];
    for (let index = 1; index < sections.length; index += 2) {
      const heading = sections[index];
      const body = sections[index + 1];
      const kind = wiktionary.headings.some((word) => heading.includes(word)) && !wiktionary.skipped.some((word) => heading.includes(word));
      if (!kind) {
        if (/pron|発音|etym|語源/.test(heading)) above = body;
        continue;
      }
      const start = body.search(/^#/m);
      if (start < 0) continue;
      const head = body.slice(0, start);
      const kana = strip(head).match(KANA) ?? strip(above).match(KANA) ?? [];
      const base = { title, kana: isKana(title) ? [title] : kana.length ? [...new Set(kana)] : [sort], forms: head.match(/[々〇一-龠][々〇一-龠ぁ-ゖァ-ヺー]*/g) ?? [] };
      const lines = body.slice(start).split("\n").filter((line) => /^#[^:*#;]/.test(line)).map((line) => line.slice(1));
      const seen = lines.map((line) => reference(line)).find(Boolean);
      if (seen) yield { ...base, see: seen };
      else yield* definitions(base, lines);
    }
  }
}

// 最初の説明。「（むね）人体の…」のように読みを断ってある説明は、その読みの語だけのものとして、それぞれ出す
function* definitions(base, lines) {
  let first = true;
  for (const line of lines) {
    const text = define(base.title, line);
    if (!text) continue;
    const [, noted, meaning] = /^（([ぁ-ゖァ-ヺー、・\s]+)）(.+)$/.exec(text) ?? [];
    if (noted && !isKana(base.title)) yield { ...base, kana: noted.match(KANA) ?? [noted], meaning };
    else if (first) {
      yield { ...base, meaning: text };
      first = false;
    }
  }
}

// 「〇〇の漢字表記」や「〇〇に同じ」のように、説明がほかの見出しにあるもの
function reference(line) {
  const template = /\{\{(?:wagokanji|kangokana|kyujitai)[ _]of\|([^|{}]+)/.exec(line);
  if (template) return template[1].trim();
  return /^[ 「『]*([^「」『』、。]{1,20}?)(?:[」』]?の(?:漢字|かな|仮名|ひらがな|平仮名|カタカナ|片仮名)表記|[」』]?(?:の(?:別|異)表記|に同じ|を?参照))/.exec(tidy(strip(line)))?.[1].trim();
}

// ほかの見出しを指すだけで、読んでも意味が分からない文
const pointer = /^[^。]{0,30}(?:参照|見よ|表記|表記ゆれ|表記揺れ)。?$|^（[^（）]*）。?$/;

function define(title, line) {
  // 注の中のひな型まで読まないよう、先に注を外す
  const plain = expand(line.replace(/<!--.*?-->|<ref[^>]*\/>|<ref.*?<\/ref>/g, ""), wiktionaryTemplate(title));
  if (plain === undefined) return undefined;
  const text = tidy(strip(plain).replace(/（[\s、。]*）/g, "").replace(/。{2,}/g, "。"));
  const short = text.length > wiktionary.longest ? firstSentence(text) : text;
  return usable(short) && short.length <= wiktionary.limit && !pointer.test(short) ? short : undefined;
}

// ------------------------------------------------------------ ウィキペディア

// 数式や知らないひな型があった所の印。抜けたまま引くと意味が変わるので、これの残る文は使わない
const lost = "\u0002";

// 同じ書き方の人名、地名、作品名など、普通名詞の説明ではない文
const skipped = new RegExp(wikipedia.skippedPatterns.join("|"));

// 出すのは次の4種類。どれを使うかは tools/meanings.mjs が決める。
//   - { title, kana, forms, meaning }: 書き出しの1文。別名が並べてあれば、別名ごとにも出す(from に記事の名前)
//   - { title, kana, forms, meaning, from, inside }: 記事の途中で、太字の語を説明している1文
//   - { title, kana, forms, meaning, from, also }: 書き出しの後で「'''語'''とも呼ぶ」と書いてある別名
//   - { title, redirect }: 別の記事への転送
// 読みの書いてない記事では kana が空になる。
// 「語 (分野)」の記事のうち、普通名詞を説明している分野
const fields = new RegExp(wikipedia.fields);

function* readWikipedia(title, source) {
  const redirect = /^\s*#(?:redirect|転送)[^[]*\[\[([^\]|#]+)/i.exec(source);
  if (redirect) return yield { title, redirect: redirect[1].replaceAll("_", " ").trim() };
  if (wikipedia.skippedTemplates.some((name) => source.includes(`{{${name}`))) return;
  // 「塩 (化学)」のように、同じ名前の記事を分けるための（ ）は語に含めない。人や船などの名前の記事は使わない
  const field = / \((.*)\)$/.exec(title)?.[1];
  if (field && !fields.test(field)) return;
  const base = title.replace(/ \(.*\)$/, "");
  const plain = source.replace(/<!--[\s\S]*?-->|<ref[^>]*\/>|<ref[\s\S]*?<\/ref>/g, "").replace(/<(math|chem)[^>]*>[\s\S]*?<\/\1>/g, lost).replace(/<\/?(?:strong|b)>/g, "'''");
  const [lead] = plain.slice(0, wikipedia.leadLetters).split(/^==/m);
  const lines = withoutTemplates(lead).replace(/^\{\|[\s\S]*?^\|\}/gm, "").split("\n");
  const said = lines.map(explained).find((one) => one?.names.some(({ name }) => name === base));
  if (said)
    for (const { name, kana, forms } of said.names)
      yield { title: name, kana, forms, meaning: said.meaning, ...(name === title ? {} : { from: title }) };
  if (said) for (const one of lines.flatMap(aliases)) yield { ...one, meaning: said.meaning, from: title, also: true };
  for (const line of plain.slice(lead.length).split("\n")) {
    if (!/^[*:;\s]*'{3}[^']/.test(line)) continue;
    const inside = explained(withoutTemplates(line.replace(/^[*:;\s]+/, "")));
    if (inside) for (const { name, kana, forms } of inside.names) yield { title: name, kana, forms, meaning: inside.meaning, from: title, inside: true };
  }
}

const withoutTemplates = (text) =>
  expand(text, (name, args) => {
    const shown = wikipedia.shown[name.toLowerCase()];
    if (!shown) return wikipedia.dropped.some((prefix) => name.toLowerCase().startsWith(prefix)) ? "" : lost;
    return shown.replace(/\d/g, (index) => args[index] ?? "");
  });

// 「'''語'''（よみ）または'''別名'''（よみ）とは、説明。」を、並んだ語と説明に分ける。その形でなければ undefined
function explained(line) {
  if (!line.includes("'''")) return undefined;
  let text = strip(line.replace(/'''/g, "\u0001")).replace(/[\u0001]+/g, "\u0001").trim();
  // 「数学において、」のような前置きは、説明の前に付ける
  const place = /^([^。、（(\u0001\u0002]{1,20})(?:において|における|では)(?:は)?、?[「]?(?=\u0001)/.exec(text);
  if (place) text = text.slice(place[0].length);
  const names = [];
  for (let found; (found = /^(?:\s|、|,|・|\/|または|もしくは|あるいは|ないし|および|及び|又は|別名|「|」)*\u0001([^\u0001]+)\u0001[」\s]*/.exec(text)); ) {
    text = text.slice(found[0].length);
    let notes = "";
    for (let end; (end = closing(text)) > 0; text = text.slice(end).trimStart()) notes += `、${text.slice(1, end - 1)}`;
    names.push({ name: found[1].replace(/\s/g, ""), ...writings(notes) });
  }
  const topic = /^[」\s]*(?:とは|は)[、,]?/.exec(text);
  if (names.length === 0 || !topic) return undefined;
  const sentence = tidy(firstSentence(withoutBrackets(text.slice(topic[0].length))).replaceAll("\u0001", "")).replace(/ (?=[。、])/g, "");
  if (sentence.includes(lost) || !sentence.endsWith("。") || !usable(sentence)) return undefined;
  const meaning = place ? `${place[1]}において、${sentence}` : sentence;
  if (meaning.length > wikipedia.longest || skipped.test(meaning)) return undefined;
  return { names: names.map((one) => (isKana(one.name) ? { ...one, kana: [...new Set([one.name, ...one.kana])] } : one)), meaning };
}

// 「'''別名'''（よみ）とも呼ぶ」「略称は'''別名'''」のような、別名と読み
function aliases(line) {
  const text = strip(line.replace(/'''/g, "\u0001")).replace(/[\u0001]+/g, "\u0001");
  const found = [];
  for (const { index, 0: whole, 1: name } of text.matchAll(/\u0001([^\u0001。、]{1,20})\u0001/g)) {
    const before = text.slice(Math.max(0, index - 12), index);
    let after = text.slice(index + whole.length).replace(/^[」\s]+/, "");
    const end = closing(after);
    const notes = after.slice(1, Math.max(1, end - 1));
    // 別名がいくつも並ぶときは、最後の別名の後を見る
    after = after.slice(end).replace(/^(?:(?:\s|、|,|・|や|または|あるいは|もしくは|「|」)*\u0001[^\u0001]*\u0001[」\s]*(?:[（(][^（()）]*[）)])?)*/, "");
    if (/^[」\s]*(?:など)?とも/.test(after) || /(?:別名|別称|異称|異名|略称|略して|俗称|俗に|和名)[はをの]?、?「?$/.test(before)) found.push({ title: name.replace(/\s/g, ""), ...writings(notes) });
  }
  return found.map((one) => (isKana(one.title) ? { ...one, kana: [one.title, ...one.kana] } : one));
}

// 先頭の（ ）が閉じる所。（ ）で始まらなければ 0
function closing(text) {
  if (!/^[（(]/.test(text)) return 0;
  let depth = 0;
  for (let at = 0; at < text.length; at++) {
    if (/[（(]/.test(text[at])) depth++;
    else if (/[）)]/.test(text[at]) && --depth === 0) return at + 1;
  }
  return 0;
}

// 見出しの後の（ ）から、読みと漢字の書き方を拾う
function writings(notes) {
  const parts = withoutBrackets(notes)
    .split(/[、,，;；\/／\u0001]|または|もしくは|あるいは|又は|および/)
    .map((part) => part.replace(/^\s*(?:読み|よみ|漢字表記|漢字|和名|仮名|かな)\s*[::は]?/, "").replace(/[\s・「」]/g, ""));
  return { kana: [...new Set(parts.filter(isKana))], forms: [...new Set(parts.filter((part) => /^[々〇一-龠][々〇一-龠ぁ-ゖァ-ヺー]{0,9}$/.test(part)))] };
}

// ---------------------------------------------------------------- 読み込み

// 記事を1つずつ取り出す。ns が 0 のものだけが、語や項目の記事
let rest = "";
const page = /<title>([^<]*)<\/title>\s*<ns>0<\/ns>[\s\S]*?<text[^>]*>([\s\S]*?)<\/text>/;
for await (const chunk of process.stdin.setEncoding("utf8")) {
  const pages = (rest + chunk).split("</page>");
  rest = pages.pop();
  for (const one of pages) {
    const found = page.exec(one);
    if (!found) continue;
    const lines = [...read(unescape(found[1]), unescape(found[2]))].map((entry) => `${JSON.stringify(entry)}\n`).join("");
    if (lines && !process.stdout.write(lines)) await once(process.stdout, "drain");
  }
}
