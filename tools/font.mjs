// 駒以外の文字に使う丸ゴシックから、画面に出る文字だけを取り出し、小さなフォントを作る。
//
// - いつも使う文字(英数字、かな、設定ファイルの漢字)は、太さごとに1つのファイルにする。theme.css から使う。
// - 単語の意味だけに出る漢字は約4,600字あり、まとめると約1MBになる。よく出る順に小さなファイルに分け、
//   どのファイルにどの字があるか(unicode-range)を meaning.css に書く。ブラウザは、画面に出た文字の入っている
//   ファイルだけを読む。meaning.css も小さくないので、題名画面を待たせないよう index.html が後から読む。
// 書体の場所、太さ、分ける大きさ、いつも入れる文字の範囲は settings.json の font にある。
import { mkdir, readdir, readFile, rm, writeFile } from "node:fs/promises";
import subsetFont from "subset-font";
import settings from "./settings.json" with { type: "json" };

const { family, source, target, ranges, weights, meaning, lettersPerFile } = settings.font;
const config = "public/config/";

// 範囲の両端は、文字コードを16進数で書いた文字列
const range = ([first, last]) => {
  const [low, high] = [first, last].map((code) => Number.parseInt(code, 16));
  return Array.from({ length: high - low + 1 }, (_, n) => String.fromCodePoint(low + n)).join("");
};

const texts = await Promise.all((await readdir(config)).map((name) => readFile(config + name, "utf8")));
// 英数字と記号、かな。漢字は設定ファイルにあるものだけ
const always = new Set([...ranges.map(range), ...texts].join(""));

// 意味と、短く書き直した説明だけに出る文字を、よく出る順に並べる
const { meaningList, briefList } = JSON.parse(await readFile(`${config}dictionary.json`, "utf8"));
const said = await Promise.all([meaningList, briefList].map((path) => readFile(`public/${path}`, "utf8")));
const counts = new Map();
for (const letter of said.join(""))
  if (!always.has(letter)) counts.set(letter, (counts.get(letter) ?? 0) + 1);
const rare = [...counts].sort(([a, m], [b, n]) => n - m || (a < b ? -1 : 1)).map(([letter]) => letter);

// 前に作ったものが残らないよう、作り直す
await rm(target, { recursive: true, force: true });
await mkdir(target, { recursive: true });

// 選んだ文字だけのフォントを、name という名前で作る
async function make(name, file, letters) {
  const font = await subsetFont(await readFile(source + file), letters.join(""), { targetFormat: "woff2" });
  await writeFile(`${target}${name}.woff2`, font);
}

for (const { name, file } of weights) await make(name, file, [...always]);

// 意味だけに出る文字のフォントと、それを使い分けるための CSS
const rules = [];
for (let start = 0; start < rare.length; start += lettersPerFile) {
  const name = `meaning-${start / lettersPerFile}`;
  const letters = rare.slice(start, start + lettersPerFile);
  await make(name, meaning.file, letters);
  const codes = letters.map((letter) => `U+${letter.codePointAt(0).toString(16)}`).sort();
  rules.push(
    `@font-face { font-family: "${family}"; font-weight: ${meaning.css}; font-display: swap; src: url("./${name}.woff2") format("woff2"); unicode-range: ${codes.join(",")}; }`,
  );
}
await writeFile(`${target}meaning.css`, `${rules.join("\n")}\n`);
