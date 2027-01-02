import { createHash } from "node:crypto";
import { readFile } from "node:fs/promises";
import { defineConfig } from "vite";
import files from "./src/files.json" with { type: "json" };

// GitHub Pages ではリポジトリ名の下に置かれる。
// 名前が変わっても動くよう、ファイルの場所はページからの相対で書く
const base = "./";

const readPublic = (path) => readFile(new URL(`./public/${path}`, import.meta.url), "utf8");

// ブラウザは、前に読んだファイルをしばらく使い回す。更新した直後に、新しいプログラムが前の設定や単語の一覧を
// 読まないよう、中身から作った印を URL の後ろに付ける。付けて読むのは index.html と src/UI/Browser.js
const { wordList, easyWordList, meaningList, briefList, joyoList, rubyList } = JSON.parse(await readPublic(files.dictionary));
const marks = Object.fromEntries(
  await Promise.all(
    [...Object.values(files), wordList, easyWordList, meaningList, briefList, joyoList, rubyList].map(async (path) => [
      path,
      createHash("sha256").update(await readPublic(path)).digest("hex").slice(0, 8),
    ]),
  ),
);

// 題名はゲームの文言と同じ所に書いてあるので、そこから入れる。
// 開発サーバーでも、書き換えて読み込み直せば反映されるよう、毎回読む
const fillTitle = () => ({
  name: "fill-title",
  transformIndexHtml: async (html) => {
    const { title } = JSON.parse(await readPublic(files.text));
    return html.replace("<title></title>", () => `<title>${title}</title>`);
  },
});

// 設定ファイルを、プログラムが届くのを待たずに読み始めるよう、index.html に書き足す。
// ビルドで --base を変えても合うよう、場所は決まった後の base から作る
const preloadConfig = () => {
  let root;
  return {
    name: "preload-config",
    configResolved: (config) => void (root = config.base),
    transformIndexHtml: () =>
      Object.values(files).map((path) => ({
        tag: "link",
        attrs: { rel: "preload", as: "fetch", crossorigin: "", href: `${root}${path}?v=${marks[path]}` },
        injectTo: "head",
      })),
  };
};

export default defineConfig({ base, define: { FILE_MARKS: marks }, plugins: [fillTitle(), preloadConfig()] });
