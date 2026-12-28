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
  while (/（[^（）]*）|\([^()]*\)/.test(text)) text = text.replace(/（[^（）]*）|\([^()]*\)/g, "");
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

function* readWikipedia(title, source) {
  if (/^\s*#(?:redirect|転送)/i.test(source) || wikipedia.skippedTemplates.some((name) => source.includes(`{{${name}`))) return;
  const lead = source.slice(0, wikipedia.leadLetters).split(/^==/m)[0].replace(/<!--[\s\S]*?-->|<ref[^>]*\/>|<ref[\s\S]*?<\/ref>/g, "").replace(/<(math|chem)[^>]*>[\s\S]*?<\/\1>/g, lost);
  const flat = expand(lead, (name, args) => {
    const shown = wikipedia.shown[name.toLowerCase()];
    if (!shown) return wikipedia.dropped.some((prefix) => name.toLowerCase().startsWith(prefix)) ? "" : lost;
    return shown.replace(/\d/g, (index) => args[index] ?? "");
  }).replace(/^\{\|[\s\S]*?^\|\}/gm, "");
  const line = flat.split("\n").find((one) => /^\s*'''/.test(one));
  if (!line) return;
  // 太字の見出し、読み、「は、」に続く最初の1文
  const opening = /^\s*'''(.+?)'''(.*?)(?:とは|は)[、,]?(.*)$/.exec(strip(line.replace(/'''/g, "\u0001")).replace(/\u0001/g, "'''"));
  if (!opening) return;
  const [, name, between, rest] = opening;
  if (name.replace(/\s/g, "") !== title) return;
  // 見出しと「は」の間には、読みなどの（ ）しか書かれていないこと
  if (withoutBrackets(between).trim() !== "") return;
  const kana = isKana(title) ? [title] : (/^[\s（(「『]*([ぁ-ゖァ-ヺー・\s]+)/.exec(between)?.[1].replace(/[・\s]/g, "") || undefined);
  if (!kana) return;
  const sentence = tidy(firstSentence(withoutBrackets(rest)).replaceAll("'''", "")).replace(/ (?=[。、])/g, "");
  if (sentence.includes(lost)) return;
  if (!sentence.endsWith("。") || !usable(sentence) || sentence.length > wikipedia.longest) return;
  if (skipped.test(sentence)) return;
  yield { title, kana: [kana].flat(), forms: [], meaning: sentence };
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
