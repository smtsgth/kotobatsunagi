// 単語の一覧(words.txt)の語に、漢字などの書き方と短い意味を付けた public/dict/meanings.txt を作る。
// 使い方: npm run meanings -- <wnja-2.1.xml> <wiktionary.jsonl> <wikipedia.jsonl> <small_lex.csv> <core_lex.csv>
// jsonl の2つは、tools/quotes.mjs が作る。
//
// 判定は読みだけでするので、1つの読みに複数の語がある。意味は次の順で決める。
//   1. dict/meanings.txt に手で書いた意味
//   2. 日本語 WordNet で、読みと書き方の両方が合う語の意味
//   3. 日本語版ウィクショナリー、4. 日本語版ウィキペディアから引いた文
//   5. どこにもなければ、SudachiDict にある書き方だけ
// 出力は1行に1語で「読み 書き方:意味/書き方:意味」。意味がなければ「読み 書き方/書き方」。
// 引いた意味の後には、出典を表す「@」と1文字を付ける(dict/meanings.json の marks)。
// 手で書いた意味と同じ形にしてある。読む側は src/Core/Meanings.purs。
import { createReadStream } from "node:fs";
import { readFile, writeFile } from "node:fs/promises";
import { createInterface } from "node:readline";

const [wordnet, wiktionary, wikipedia, ...lexicons] = process.argv.slice(2);
if (lexicons.length === 0) throw new Error("日本語 WordNet の XML、引いた文の jsonl 2つ、SudachiDict の CSV の場所を書いてください");

const json = async (path) => JSON.parse(await readFile(path, "utf8"));
const rows = async (path) => (await readFile(path, "utf8")).split("\n").filter((line) => line && !line.startsWith("#"));
const linesOf = (path) => createInterface({ input: createReadStream(path), crlfDelay: Infinity });

const source = await json("dict/meanings.json");
const { wordList, meaningList } = await json("public/config/dictionary.json");
const { enlarge } = await json("public/config/tiles.json");
const words = await rows(`public/${wordList}`);
const known = new Set(words);

const hiragana = (text) => text.replace(/[ァ-ヶ]/g, (letter) => String.fromCharCode(letter.charCodeAt(0) - 0x60));
// 単語の一覧と同じく、ひらがなの大きい文字にそろえる
const reading = (text) => [...hiragana(text)].map((letter) => enlarge[letter] ?? letter).join("");

// ------------------------------------------------------------ SudachiDict

// 読み → 見出しの代表の書き方 → { cost, forms }。cost が小さいほど、ふつうに使われる
const spellings = new Map();
for (const path of lexicons)
  for await (const line of linesOf(path)) {
    const fields = line.split(",");
    if ([source.category, source.kind].some(({ column, value }) => fields[column] !== value)) continue;
    const word = reading(fields[source.readingColumn]);
    if (!known.has(word)) continue;
    if (!spellings.has(word)) spellings.set(word, new Map());
    const normal = fields[source.normalFormColumn];
    const group = spellings.get(word).get(normal) ?? { cost: Infinity, forms: new Set([normal]) };
    group.cost = Math.min(group.cost, Number(fields[source.costColumn]));
    group.forms.add(fields[source.formColumn]);
    spellings.get(word).set(normal, group);
  }

// -------------------------------------------------------- 日本語 WordNet

const plain = (text) =>
  text.replace(/&lt;/g, "<").replace(/&gt;/g, ">").replace(/&quot;/g, '"').replace(/&apos;/g, "'").replace(/&amp;/g, "&");
const attribute = (line, name) => plain(line.match(new RegExp(` ${name}="([^"]*)"`))?.[1] ?? "");

// 「読み 書き方」→ 語義の一覧
const senses = new Map();
const definitions = new Map();
// 実際の文章で使われた回数。語義ごとは語義を選ぶため、概念ごとは同じ回数のときに比べるため
const conceptCounts = new Map();
let entry;
let synset;
for await (const line of linesOf(wordnet)) {
  if (line.includes("<LexicalEntry ")) entry = { forms: new Set(), readings: new Set(), senses: [] };
  else if (line.includes("<Lemma ")) {
    entry.wanted = attribute(line, "partOfSpeech") === source.partOfSpeech;
    entry.forms.add(attribute(line, "writtenForm"));
  } else if (line.includes("<Form ")) {
    const form = attribute(line, "writtenForm");
    if (attribute(line, "script") === "hira") entry.readings.add(reading(form));
    else if (attribute(line, "script") !== "kana") entry.forms.add(form);
  } else if (line.includes("<Sense "))
    entry.senses.push({ synset: attribute(line, "synset"), confidence: Number(attribute(line, "confidenceScore") || 1), count: 0 });
  else if (line.includes("<Count ")) {
    const count = Number(line.match(/>(\d+)</)[1]);
    const sense = entry.senses.at(-1);
    sense.count += count;
    conceptCounts.set(sense.synset, (conceptCounts.get(sense.synset) ?? 0) + count);
  } else if (line.includes("</LexicalEntry>") && entry.wanted) {
    if (entry.readings.size === 0) for (const form of entry.forms) entry.readings.add(reading(form));
    for (const word of entry.readings)
      for (const form of entry.forms) {
        const key = `${word} ${form}`;
        senses.set(key, [...(senses.get(key) ?? []), ...entry.senses]);
      }
  } else if (line.includes("<Synset ")) synset = attribute(line, "id");
  else if (line.includes("<Definition") && !definitions.has(synset))
    definitions.set(synset, shorten(plain(line.replace(/<[^>]*>/g, ""))));
}

// 小さな欄に収まるよう、「;」の後と（ ）の中の補足を省く。区切りに使う記号は全角にする
function shorten(definition) {
  let text = definition;
  while (/（[^（）]*）/.test(text)) text = text.replace(/（[^（）]*）/g, "");
  text = text.split(";")[0];
  // 日本語に訳されていないものは使わない
  if (/[a-z]+ [a-z]+ [a-z]+/i.test(text)) return "";
  return safe(text.trim());
}

// ファイルの区切りに使う記号を全角にする
function safe(text) {
  return text.replaceAll("/", "/").replaceAll(":", ":").replaceAll("@", "@");
}

// その書き方で最もよく使われる語義
function best(word, forms) {
  const concept = ({ synset }) => conceptCounts.get(synset) ?? 0;
  return [...forms]
    .flatMap((form) => senses.get(`${word} ${form}`) ?? [])
    .filter(({ synset }) => definitions.get(synset))
    .sort((a, b) => b.count - a.count || b.confidence - a.confidence || concept(b) - concept(a) || (a.synset < b.synset ? -1 : 1))[0];
}

// ------------------------------------------------ ウィクショナリーとウィキペディア

// 見出し → 引いた文の一覧
async function readQuotes(path) {
  const quotes = new Map();
  for await (const line of linesOf(path)) {
    const { title, kana, forms, ...said } = JSON.parse(line);
    if (!quotes.has(title)) quotes.set(title, []);
    quotes.get(title).push({ kana: new Set(kana.map(reading)), forms, ...said });
  }
  return quotes;
}
const quotations = [
  { mark: source.marks.wiktionary, quotes: await readQuotes(wiktionary) },
  { mark: source.marks.wikipedia, quotes: await readQuotes(wikipedia) },
];

const isKana = (text) => /^[ぁ-ゖァ-ヺー]+$/.test(text);

// 読みと書き方が合う説明。かなの見出しには同じ読みの別の語もあるので、漢字の書き方があれば、それも合うこと
function quote(quotes, word, spelled) {
  const kanji = [...spelled].filter((form) => !isKana(form));
  const matches = (title) => ({ kana, forms }) =>
    kana.has(word) && (!isKana(title) || kanji.length === 0 || kanji.some((form) => forms.includes(form)));
  for (const title of spelled)
    for (const entry of (quotes.get(title) ?? []).filter(matches(title))) {
      if (entry.meaning) return entry.meaning;
      // 「〇〇の漢字表記」とあれば、〇〇の説明を引く
      const target = (quotes.get(entry.see) ?? []).filter(({ kana, meaning }) => meaning && kana.has(word));
      const found = target.length === 1 ? target[0] : target.find(matches(entry.see));
      if (found) return found.meaning;
    }
}

// その書き方の意味。上の順に探す
function explain(word, forms) {
  const sense = best(word, forms);
  if (sense) return { count: sense.count, meaning: definitions.get(sense.synset), mark: source.marks.wordnet };
  for (const { mark, quotes } of quotations) {
    const meaning = quote(quotes, word, forms);
    if (meaning) return { count: 0, meaning: safe(meaning), mark };
  }
}

// ------------------------------------------------------------------ 出力

const handwritten = new Map((await rows(source.handwritten)).map((line) => [line.slice(0, line.indexOf(" ")), line]));
const unknown = [...handwritten.keys()].filter((word) => !known.has(word));
if (unknown.length > 0) throw new Error(`${source.handwritten} に、単語の一覧にない語があります: ${unknown.join("、")}`);

const tally = { 手書き: 0, 引用: 0, 書き方だけ: 0, なし: 0 };
// 出典ごとの、意味の数
const cited = {};
function describe(word) {
  if (handwritten.has(word)) return tally.手書き++, handwritten.get(word);
  const groups = [...(spellings.get(word) ?? [])]
    .map(([form, { cost, forms }]) => ({ form, cost, found: explain(word, forms) }))
    .sort((a, b) => (b.found?.count ?? 0) - (a.found?.count ?? 0) || a.cost - b.cost);
  // 同じ意味になる書き方(犬と戌など)は、先のものだけを残す
  const explained = new Map();
  for (const { form, found } of groups) {
    if (!found || source.avoid.some((phrase) => found.meaning.includes(phrase)) || explained.has(found.meaning)) continue;
    explained.set(found.meaning, `${safe(form)}:${found.meaning}@${found.mark}`);
  }
  const line = (items) => `${word} ${items.slice(0, source.maxForms).join("/")}`;
  if (explained.size > 0) {
    const shown = [...explained.values()].slice(0, source.maxForms);
    for (const mark of shown.map((one) => one.at(-1))) cited[mark] = (cited[mark] ?? 0) + 1;
    return tally.引用++, line(shown);
  }
  // ひらがなのままの書き方は、読みと同じで役に立たない
  const forms = groups.map(({ form }) => form).filter((form) => reading(form) !== word || form !== hiragana(form));
  if (forms.length > 0) return tally.書き方だけ++, line(forms.map(safe));
  tally.なし++;
}

const lines = words.map(describe).filter(Boolean);
await writeFile(`public/${meaningList}`, `${lines.join("\n")}\n`);
console.log(tally, cited);
