import { readFile } from "node:fs/promises";
import { defineConfig } from "vite";
import files from "./src/files.json" with { type: "json" };

// GitHub Pages ではリポジトリ名の下に置かれる。
// 名前が変わっても動くよう、ファイルの場所はページからの相対で書く
const base = "./";

// 題名はゲームの文言と同じ所に書いてあるので、そこから入れる。
// 開発サーバーでも、書き換えて読み込み直せば反映されるよう、毎回読む
const fillTitle = () => ({
  name: "fill-title",
  transformIndexHtml: async (html) => {
    const { title } = JSON.parse(await readFile(new URL(`./public/${files.text}`, import.meta.url), "utf8"));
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
        attrs: { rel: "preload", as: "fetch", crossorigin: "", href: root + path },
        injectTo: "head",
      })),
  };
};

export default defineConfig({ base, plugins: [fillTitle(), preloadConfig()] });
