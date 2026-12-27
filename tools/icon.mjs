// public/favicon.svg から、SVG を使えない場面のための PNG を作る。絵を変えたら npm run icon で作り直す。
import { readFile } from "node:fs/promises";
import { chromium } from "@playwright/test";

const folder = "public/";
const icons = [
  { file: "favicon-32.png", size: 32, padding: 0, background: "transparent" },
  // スマホのホーム画面に置くアイコン。透明な所は黒くなるので、背景を塗る
  { file: "apple-touch-icon.png", size: 180, padding: 22, background: "#7d1a22" },
];

const drawing = await readFile(`${folder}favicon.svg`, "utf8");
const browser = await chromium.launch({ executablePath: process.env.CHROMIUM_PATH });
for (const { file, size, padding, background } of icons) {
  const page = await browser.newPage({ viewport: { width: size, height: size } });
  await page.setContent(
    `<style>body { box-sizing: border-box; height: ${size}px; margin: 0; padding: ${padding}px; background: ${background} }
     svg { display: block; width: 100%; height: 100% }</style>${drawing}`,
  );
  await page.screenshot({ path: folder + file, omitBackground: true });
}
await browser.close();
