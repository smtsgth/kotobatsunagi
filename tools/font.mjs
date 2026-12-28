// 駒以外の文字に使う丸ゴシックから、画面に出る文字だけを取り出し、小さなフォントを作る。
//
// - いつも使う文字(英数字、かな、設定ファイルの漢字)は、太さごとに1つのファイルにする。theme.css から使う。
// - 単語の意味だけに出る漢字は約4,300字あり、まとめると約1MBになる。よく出る順に小さなファイルに分け、
//   どのファイルにどの字があるか(unicode-range)を meaning.css に書く。ブラウザは、画面に出た文字の入っている
//   ファイルだけを読む。meaning.css も小さくないので、題名画面を待たせないよう index.html が後から読む。
// 書体の場所、太さ、分ける大きさは font.json にある。
import { mkdir, readdir, readFile, rm, writeFile } from "node:fs/promises";
import subsetFont from "subset-font";

const { family, source, target, weights, meaning, lettersPerFile } = JSON.parse(await readFile("tools/font.json", "utf8"));
const config = "public/config/";

const range = (first, last) => Array.from({ length: last - first + 1 }, (_, n) => String.fromCodePoint(first + n)).join("");

const texts = await Promise.all((await readdir(config)).map((name) => readFile(config + name, "utf8")));
// 英数字と記号、かな。漢字は設定ファイルにあるものだけ
const always = new Set(range(0x20, 0x7e) + range(0x3000, 0x30ff) + texts.join(""));

// 意味だけに出る文字を、よく出る順に並べる
const { meaningList } = JSON.parse(await readFile(`${config}dictionary.json`, "utf8"));
const counts = new Map();
for (const letter of await readFile(`public/${meaningList}`, "utf8"))
  if (!always.has(letter)) counts.set(letter, (counts.get(letter) ?? 0) + 1);
const rare = [...counts].sort(([a, m], [b, n]) => n - m || (a < b ? -1 : 1)).map(([letter]) => letter);

// 前に作ったものが残らないよう、作り直す
await rm(target, { recursive: true, force: true });
await mkdir(target, { recursive: true });

async function make(name, file, letters) {
  const font = await subsetFont(await readFile(source + file), letters.join(""), { targetFormat: "woff2" });
  await writeFile(`${target}${name}.woff2`, font);
}

for (const { name, file } of weights) await make(name, file, [...always]);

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
