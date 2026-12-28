import { defineConfig } from "vite";
import files from "./src/files.json" with { type: "json" };

// GitHub Pages ではリポジトリ名の下に置かれる
const base = "/letterclear/";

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

export default defineConfig({ base, plugins: [preloadConfig()] });
