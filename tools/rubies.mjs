// 意味の文に出る語のうち、常用漢字表にない漢字や読み方を含むものの読みを調べ、public/dict/rubies.txt を作る。
// 使い方: npm run rubies
//
// 先に、文を語に分けて読みを調べる道具を入れておく: pip install sudachipy sudachidict_core
// 道具の読みが違っていた語は dict/rubies.txt に正しい読みを書く。そちらを優先する。
//
// 同じ語がいつも同じ読みとは限らないので、ほかの文字が続くときだけ読みが変わる語は、続きも含めた行を足す
// (「焙る あぶる」と「焙じる ほうじる」)。また、よみの要る短い語が別の語の中に出てくるときは、よみが付かないよう、
// 長いほうの語も書く(「等 など」に対する「平等 びょうどう」)。
import { spawnSync } from "node:child_process";
import { readFile, writeFile } from "node:fs/promises";
import { readImpl, readable, sound, textImpl, wordImpl } from "../src/Core/Ruby.js";
import settings from "./settings.json" with { type: "json" };

const { analyzer, source, contextLetters, rounds } = settings.rubies;
const text = (path) => readFile(path, "utf8");
const rows = (content) => content.split("\n").filter((line) => line && !line.startsWith("#"));
const { meaningList, briefList, joyoList, rubyList } = JSON.parse(await text("public/config/dictionary.json"));

const joyo = await text(`public/${joyoList}`);
const corrections = new Map(rows(await text(source)).map((line) => line.split(" ")));
const table = readImpl(joyo, "");
const strange = [...corrections].filter(([form, word]) => !readable(table, form, word)).map(([form]) => form);
if (strange.length > 0) throw new Error(`${source} に、読みと書き方の合わない行があります: ${strange.join("、")}`);

const isKanji = (letter) => /[\p{Script=Han}々]/u.test(letter);
// 「々」だけのものは、字の説明で、読みはない
const hasKanji = (word) => [...word].some((letter) => isKanji(letter) && !/[々〻]/.test(letter));
const needsRuby = (form, word) => wordImpl(table, form, word) !== form;

// ------------------------------------------------------------ 文を語に分ける

// 意味の文と、短く書き直した説明の文。2つのファイルは同じ形。書き方と出典の印は除く
const explained = (await Promise.all([meaningList, briefList].map((path) => text(`public/${path}`)))).flatMap(rows);
const sentences = [
  ...new Set(
    explained.flatMap((line) =>
      line
        .slice(line.indexOf(" ") + 1)
        .split("/")
        .filter((item) => item.includes(":"))
        .map((item) => item.slice(item.indexOf(":") + 1).replace(/@.$/, "")),
    ),
  ),
];
const [command, ...options] = analyzer;
const analyzed = spawnSync(command, options, { input: `${sentences.join("\n")}\n`, encoding: "utf8", maxBuffer: 2 ** 30 });
if (analyzed.status !== 0) throw new Error(`語に分ける道具(${command})が動きません: ${analyzed.error?.message ?? analyzed.stderr}`);

// 語の前後のかなを除き、漢字から漢字までを form にする。読みからも同じ分を除く
function trim(surface, reading) {
  const [, before, form, tail] = /^([^\p{Script=Han}々]*)(.*[\p{Script=Han}々])([^\p{Script=Han}々]*)$/u.exec(surface);
  const word = reading.slice(before.length, reading.length - tail.length);
  // 「町並み」のように、送りがなまで見れば表にある読みになるなら、送りがなも語に入れる
  const longer = form + tail[0];
  return tail && needsRuby(form, word) && !needsRuby(longer, word + sound(tail[0])) ? { form: longer, word: word + sound(tail[0]) } : { form, word };
}

// 「1万1千」「X線写真」のような語は除く。数字や英字は読みの長さが字の数と違い、漢字の分の読みを切り出せない
const onlyJapanese = (surface) => /^[\p{Script=Han}々ぁ-ゖァ-ヺー]+$/u.test(surface);

// 文ごとの、漢字を含む語の一覧。start は文の中の位置、after は続きのかな
const parsed = [[]];
let at = 0;
for (const line of analyzed.stdout.split("\n").slice(0, -1)) {
  if (line === "EOS") {
    parsed.push([]);
    at = 0;
    continue;
  }
  const [surface, , , , spoken] = line.split("\t");
  if (hasKanji(surface) && onlyJapanese(surface)) {
    // 送りがなのない語なら、直した読みをここで使う
    const { form, word } = trim(surface, sound(corrections.get(surface) ?? spoken));
    const start = at + surface.indexOf(form);
    const after = /^[ぁ-ゖ]*/.exec(sentences[parsed.length - 1].slice(start + form.length, start + form.length + contextLetters))[0];
    // 道具の知らない語は、読みの所に元の字が入っている
    if (/^[ぁ-ゖー]+$/.test(word) && readable(table, form, word)) parsed.at(-1).push({ form, word, start, after });
  }
  at += surface.length;
}
parsed.pop();

// ------------------------------------------------------------ 読みを決める

const most = (counts) => [...counts].sort(([a, m], [b, n]) => n - m || (a < b ? -1 : 1))[0][0];
const tally = (items) => items.reduce((counts, { word }) => counts.set(word, (counts.get(word) ?? 0) + 1), new Map());
const grouped = (items, key) => Map.groupBy(items, key);

// 語 → 読み。続きのかなで読みが分かれる語は、続きも付けたものを足す。outer は、短いほうの語の読みから決まる読み
const readings = new Map();
function decide(key, depth, items, outer) {
  const word = corrections.get(key) ?? most(tally(items));
  if (word !== outer) readings.set(key, word);
  // どれも同じ読みなら、これより長く見なくてよい
  if (depth === contextLetters || (tally(items).size === 1 && items[0].word === word)) return;
  for (const [next, same] of grouped(items.filter(({ after }) => after.length > depth), ({ after }) => after[depth]))
    decide(key + next, depth + 1, same.map((one) => ({ ...one, word: one.word + sound(next) })), word + sound(next));
}
const occurrences = grouped(parsed.flat(), ({ form }) => form);
for (const [form, items] of occurrences) decide(form, 0, items);
for (const [form, word] of corrections) readings.set(form, word);

// --------------------------------------------------------- 一覧に載せる語を選ぶ

// よみの要る語と、読みの分かれるもとになる短い語
const listed = new Map([...readings].filter(([form, word]) => corrections.has(form) || needsRuby(form, word)));
for (const form of readings.keys()) if (form.length > 1 && listed.has(form.slice(0, -1)) && !isKanji(form.at(-1))) listed.set(form, readings.get(form));

// 「兄さん」のように、続きのかなも含めて表で読みが決まっている語は、短い「兄 にい」よりも先に選ばれるようにする
for (const [form, word] of rows(joyo).map((line) => line.split(" "))) if (form.length > 1 && !isKanji(form.at(-1)) && isKanji(form[0])) listed.set(form, word);

// その語の、正しくよみを付けた形。続きのかなまで見て決まる読みがあれば、それを使う
function expected({ form, after }) {
  let size = after.length;
  while (size > 0 && !readings.has(form + after.slice(0, size))) size--;
  const key = form + after.slice(0, size);
  return { size: key.length, shown: wordImpl(table, key, readings.get(key)) };
}

// 語の中の、続いた文字の並びのすべて。語そのものは除く
const pieces = (form) => Array.from(form, (_, start) => Array.from(form.slice(start), (_, size) => form.slice(start, start + size + 1))).flat().filter((piece) => piece !== form);

// 一覧だけで付けたよみが、語に分けて付けたものと違う文を探し、違いのもとになった語を足していく
let wrong = sentences.map((_, index) => index);
for (let round = 0; round < rounds; round++) {
  const now = readImpl(joyo, [...listed].map((pair) => pair.join(" ")).join("\n"));
  const before = listed.size;
  wrong = wrong.filter((index) => {
    const sentence = sentences[index];
    let right = "";
    let from = 0;
    for (const one of parsed[index]) {
      const { size, shown } = expected(one);
      right += sentence.slice(from, one.start) + shown;
      from = one.start + size;
    }
    right += sentence.slice(from);
    // 文の中に読みが書いてある所は、よみを付けないので比べない
    return !/[（(][ぁ-ゖ]+[）)]/.test(sentence) && textImpl(now, sentence) !== right;
  });
  for (const index of wrong)
    for (const [order, { form, word, start }] of parsed[index].entries()) {
      if (!listed.has(form) && pieces(form).some((piece) => listed.has(piece))) listed.set(form, readings.get(form));
      // 「米国東部」の中の「国東」のように、隣り合う2つの語にまたがるものと、「人達」の「達」のように、
      // 前の漢字と続くために一覧から選ばれないものは、2つの語をつなげて書く
      const next = parsed[index][order + 1];
      if (!next || next.start !== start + form.length) continue;
      const both = form + next.form;
      const across = pieces(both).some((piece) => listed.has(piece) && !form.includes(piece) && !next.form.includes(piece));
      if (!listed.has(both) && (across || needsRuby(next.form, next.word))) listed.set(both, (readings.get(form) ?? word) + (readings.get(next.form) ?? next.word));
    }
  if (listed.size === before) break;
}

// ------------------------------------------------------------------- 出力

const lines = [...listed].map((pair) => pair.join(" ")).sort((one, other) => (one < other ? -1 : 1));
await writeFile(`public/${rubyList}`, `${lines.join("\n")}\n`);
console.log(`${rubyList} に ${lines.length}語。文 ${sentences.length} のうち、語の切れ目の違いなどで読みが変わるもの ${wrong.length}`);
if (process.argv.includes("--list")) {
  const now = readImpl(joyo, lines.join("\n"));
  // 表にない漢字で、よみの付いていないものと、その前後
  const bare = new Map();
  for (const sentence of sentences) {
    const shown = textImpl(now, sentence).replace(/\ufff9[^\ufffb]*\ufffb/g, "□");
    for (const [index, letter] of [...shown].entries())
      if (isKanji(letter) && letter !== "々" && !table.letters.has(letter)) bare.set(letter, [...(bare.get(letter) ?? []), [...shown].slice(Math.max(0, index - 5), index + 6).join("")]);
  }
  console.log(`よみの付いていない漢字: ${[...bare].map(([letter, found]) => `\n${letter} ${found.join(" / ")}`).join("")}`);
  console.log(`\n読みが変わる文:\n${wrong.map((index) => textImpl(now, sentences[index]).replace(/\ufff9([^\ufffa]*)\ufffa([^\ufffb]*)\ufffb/g, "{$1|$2}")).join("\n")}`);
}
