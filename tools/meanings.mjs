// 単語の一覧(words.txt)の語に、漢字などの書き方と短い意味を付けた public/dict/meanings.txt を作る。
// 使い方: npm run meanings -- <wnja-2.1.xml> <wiktionary.jsonl> <wikipedia.jsonl> <small_lex.csv> <core_lex.csv>
// jsonl の2つは、tools/quotes.mjs が作る。
//
// 判定は読みだけでするので、1つの読みに複数の語がある。意味は次の順で決める。
//   1. dict/meanings.txt に手で書いた意味。なければ、dict/loanwords.txt に書いたカタカナ語の意味か、
//      dict/japanese.txt に書いた漢字やひらがなの語の意味
//   2. 日本語 WordNet で、読みと書き方の両方が合う語の意味
//   3. 日本語版ウィクショナリー、4. 日本語版ウィキペディアから引いた文
//   5. どこにもなければ、SudachiDict にある書き方だけ。カタカナ語は、読みに合う書き方にする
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

// 読み → 見出しの代表の書き方 → { cost, forms, spoken }。cost が小さいほど、ふつうに使われる
// spoken は、辞書に載っているカタカナの読み。小さい文字を残してある
const spellings = new Map();
// 書き方 → その書き方の読みの全部。読みの書いていない記事を、読み違えずに使うため
const readings = new Map();
for (const path of lexicons)
  for await (const line of linesOf(path)) {
    const fields = line.split(",");
    if ([source.category, source.kind].some(({ column, value }) => fields[column] !== value)) continue;
    const word = reading(fields[source.readingColumn]);
    for (const form of [fields[source.formColumn], fields[source.normalFormColumn]]) readings.set(form, (readings.get(form) ?? new Set()).add(word));
    if (!known.has(word)) continue;
    if (!spellings.has(word)) spellings.set(word, new Map());
    const normal = fields[source.normalFormColumn];
    const group = spellings.get(word).get(normal) ?? { cost: Infinity, forms: new Set([normal]), spoken: new Set() };
    group.cost = Math.min(group.cost, Number(fields[source.costColumn]));
    group.forms.add(fields[source.formColumn]);
    group.spoken.add(fields[source.readingColumn]);
    spellings.get(word).set(normal, group);
  }

// ---------------------------------------------- 読みに合うカタカナの書き方

const isKatakana = (text) => /^[ァ-ヺー・]+$/.test(text);
const vowels = new Map(Object.entries(source.vowels).flatMap(([vowel, letters]) => [...letters].map((letter) => [letter, vowel])));

// カタカナの書き方を声に出したときの読み。「ー」は前の文字の母音にし、「ヰ」と「ヱ」は「い」と「え」にする
const sound = (form) =>
  [...reading(form.replaceAll("・", ""))].reduce(
    (said, letter) => said + (letter === "ー" ? (vowels.get(said.at(-1)) ?? "") : (source.oldLetters[letter] ?? letter)),
    "",
  );

// 2つの書き方の違いの大きさ。「ー」と母音の文字(「メープル」と「メイプル」)は、ほかの違いの半分とみなす
function difference(one, other) {
  let row = [...other, ""].map((_, column) => column);
  for (const [index, letter] of [...one].entries()) {
    const next = [index + 1];
    for (const [column, against] of [...other].entries()) {
      const swap = letter === against ? 0 : against === "ー" && /[アイウエオ]/.test(letter) ? 0.5 : 1;
      next.push(Math.min(row[column + 1] + 1, next[column] + 1, row[column] + swap));
    }
    row = next;
  }
  return row.at(-1);
}

// 代表の書き方は、表記の揺れや複数形を1つにまとめたもので、読みと違うことがある(「すぽいるず」の「スポイル」)。
// カタカナ語なら、同じ見出しの中から、読みに合う書き方のうち代表に最も近いものを選ぶ。なければ、辞書の読みをそのまま使う
function spelling(word, normal, { forms, spoken }) {
  if (!isKatakana(normal) || sound(normal) === word) return normal;
  const closest = (texts) =>
    texts
      .filter((text) => isKatakana(text) && sound(text) === word)
      .sort((a, b) => difference(a, normal) - difference(b, normal) || (a < b ? -1 : 1))[0];
  return closest([...forms]) ?? closest([...spoken]) ?? normal;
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
  return text.replaceAll("/", "／").replaceAll(":", "：").replaceAll("@", "＠");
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
    quotes.get(title).push({ kana: new Set((kana ?? []).map(reading)), forms, ...said });
  }
  return quotes;
}
const dictionary = await readQuotes(wiktionary);
const encyclopedia = await readQuotes(wikipedia);
const quotations = [
  { mark: source.marks.wiktionary, find: (word, forms) => quote(dictionary, word, forms) },
  { mark: source.marks.wikipedia, find: article },
];

const isKana = (text) => /^[ぁ-ゖァ-ヺー]+$/.test(text);

const hasKanji = (text) => /[一-龠々]/.test(text);

// 読みと書き方が合う説明。かなの見出しには同じ読みの別の語もあるので、漢字の書き方があれば、それも合うこと
function quote(quotes, word, spelled) {
  const kanji = [...spelled].filter(hasKanji);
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

// 百科事典の説明。同じ書き方の別の語や、別の読みの語を引かないよう、次のものだけを順に使う
function article(word, spelled) {
  const forms = [...spelled];
  const kanji = forms.filter(hasKanji);
  const said = (title) => (encyclopedia.get(title) ?? []).filter(({ meaning }) => meaning);
  // かなの見出しは、漢字の書き方も合うこと。読みの書いていない記事は、読みが1つしかない書き方なら使える
  const fits = ({ kana, forms: written }, form) => {
    if (isKana(form)) return kanji.length === 0 || kanji.some((one) => written.includes(one));
    return kana.size > 0 ? read(kana) : readings.get(form)?.size === 1;
  };
  // 「豆腐」の「どうふ」のように、ほかの語の後で始めの音が濁るだけの読みも、同じ語とみなす
  const read = (kana) => kana.has(word) || [...kana].some((one) => one.slice(1) === word.slice(1) && one[0] === word[0].normalize("NFD")[0]);
  const search = (choose) => {
    for (const form of forms) {
      const found = choose(form);
      if (found) return found.meaning;
    }
  };
  return (
    // 1. その語の記事
    search((form) => said(form).find((one) => !one.from && fits(one, form))) ??
    // 2. 書き出しで別名に挙げている記事か、「語 (分野)」の記事。いくつもあれば、どれの意味か決められないので使わない
    search((form) => {
      const found = said(form).filter((one) => one.from && !one.inside && !one.also && fits(one, form));
      return found.length === 1 ? found[0] : undefined;
    }) ??
    // 3. 転送先が、同じ読みの記事(書き方だけが違う)か、その中で語を説明している記事
    search((form) => {
      const target = encyclopedia.get(form)?.find(({ redirect }) => redirect)?.redirect;
      if (!target) return undefined;
      return (
        said(target).find((one) => !one.from && read(one.kana)) ??
        said(form).find((one) => (one.also || one.inside) && one.from === target && fits(one, form))
      );
    })
  );
}

// その書き方の意味。上の順に探す
function explain(word, forms) {
  const sense = best(word, forms);
  if (sense) return { count: sense.count, meaning: definitions.get(sense.synset), mark: source.marks.wordnet };
  for (const { mark, find } of quotations) {
    const meaning = find(word, forms);
    // 百科事典の説明は語の説明とは限らないので、ほかの出典の意味がある書き方を先に並べる
    if (meaning) return { count: mark === source.marks.wikipedia ? -1 : 0, meaning: safe(meaning), mark };
  }
}

// ------------------------------------------------------------------ 出力

// 読み → 書いた行。同じ読みがあれば、先に挙げたファイルのものを使う
const handwritten = new Map();
for (const path of source.handwritten) {
  const written = (await rows(path)).map((line) => [line.slice(0, line.indexOf(" ")), line]);
  const unknown = written.map(([word]) => word).filter((word) => !known.has(word));
  if (unknown.length > 0) throw new Error(`${path} に、単語の一覧にない語があります: ${unknown.join("、")}`);
  for (const [word, line] of written) if (!handwritten.has(word)) handwritten.set(word, line);
}

const tally = { 手書き: 0, 引用: 0, 書き方だけ: 0, なし: 0 };
// 出典ごとの、意味の数
const cited = {};
function describe(word) {
  if (handwritten.has(word)) return tally.手書き++, handwritten.get(word);
  const groups = [...(spellings.get(word) ?? [])]
    .map(([form, group]) => ({ form, group, cost: group.cost, found: explain(word, group.forms) }))
    .sort((a, b) => (b.found?.count ?? -1) - (a.found?.count ?? -1) || a.cost - b.cost);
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
  const forms = groups.map(({ form, group }) => spelling(word, form, group)).filter((form) => reading(form) !== word || form !== hiragana(form));
  if (forms.length > 0) return tally.書き方だけ++, line([...new Set(forms)].map(safe));
  tally.なし++;
}

const lines = words.map(describe).filter(Boolean);
await writeFile(`public/${meaningList}`, `${lines.join("\n")}\n`);
console.log(tally, cited);
