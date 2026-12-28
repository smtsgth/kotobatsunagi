// 駒以外の文字に使う丸ゴシックから、画面に出る文字だけを取り出し、小さなフォントを作る。
//
// 元のフォントの場所、書体の太さ、いつも入れる文字の範囲は tools/settings.json の font にある。
import { mkdir, readdir, readFile, writeFile } from "node:fs/promises";
import subsetFont from "subset-font";
import settings from "./settings.json" with { type: "json" };

const config = "public/config/";
const { source, target, ranges, weights } = settings.font;

// 範囲の両端は、文字コードを16進数で書いた文字列
const range = ([first, last]) => {
  const [low, high] = [first, last].map((code) => Number.parseInt(code, 16));
  return Array.from({ length: high - low + 1 }, (_, n) => String.fromCodePoint(low + n)).join("");
};

// 英数字と記号、かなはすべて入れる。漢字は設定ファイルにあるものだけ
const texts = await Promise.all((await readdir(config)).map((name) => readFile(config + name, "utf8")));
const letters = [...ranges.map(range), ...texts].join("");

await mkdir(target, { recursive: true });
for (const { from, to } of weights) {
  const font = await subsetFont(await readFile(source + from), letters, { targetFormat: "woff2" });
  await writeFile(target + to, font);
}
