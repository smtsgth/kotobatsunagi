// 画面のテストで使う操作。盤面は乱数で決まるため、設定ファイルの応答を差し替えて、
// どの駒でも単語になるようにしている。
import { expect } from "@playwright/test";

// 設定と一覧の URL には「?v=」と中身の印が付くので、差し替えるときは、名前の後ろに * を書く。

// 使う文字と単語を絞って、狙った単語を必ず作れるようにする
export async function open(page, { letters, words, small = {}, rules = (value) => value }) {
  await page.route("**/config/tiles.json*", (route) =>
    route.fulfill({
      json: {
        tiles: letters.map((letter) => ({ letter, weight: 1, plain: 1 })),
        small,
        enlarge: {},
        keyboard: [{ label: "すべて", rows: [letters.join("")] }],
      },
    }),
  );
  await page.route("**/dict/words.txt*", (route) => route.fulfill({ body: words.join("\n") }));
  await page.route("**/config/rules.json*", async (route) => {
    const response = await route.fetch();
    await route.fulfill({ json: rules(await response.json()) });
  });
  await page.goto("./");
}

// 初めての操作なら、先に遊び方が開く
export async function begin(page) {
  await page.locator("#start").click();
  await page.locator("#close").click();
}

export const choose = (page, group, label) =>
  page.getByRole("group", { name: group }).getByLabel(label, { exact: true }).check();

// タイトルから「ルールの設定」を開き、{ 項目: 選択肢 } のとおりに選んで閉じる
export async function setRules(page, choices) {
  await page.locator("#open-rules").click();
  for (const [group, label] of Object.entries(choices)) await choose(page, group, label);
  await page.locator("#close-rules").click();
}

// rules.json の初期値や、置く操作の決まりの一部だけを差し替える
export const withDefaults = (changes) => (rules) => ({ ...rules, defaults: { ...rules.defaults, ...changes } });
export const withPlace = (changes) => (rules) => ({
  ...rules,
  modes: { ...rules.modes, place: { ...rules.modes.place, ...changes } },
});

// 置く操作を、駒のない盤面から始める。画面で選べる下限より少ないので、下限も一緒に下げる
export const withoutTiles = (rules) => {
  const { defaults, choices } = rules;
  return {
    ...rules,
    defaults: { ...defaults, place: { ...defaults.place, filled: 0 } },
    choices: { ...choices, place: { ...choices.place, filled: { ...choices.place.filled, least: 0 } } },
  };
};

// 開き直してから「設定」を開き、選んだものが残っているか確かめる
export async function expectKept(page, group, label) {
  await page.reload();
  await page.locator("#open-prefs").click();
  await expect(page.getByRole("group", { name: group }).getByLabel(label)).toBeChecked();
}

export const press = async (page, ...ids) => {
  for (const id of ids) await page.locator(`#${id}`).click();
};

export async function openWithCats(page, rules) {
  await open(page, { letters: ["ね", "こ"], words: ["こねこね", "ねこ"], rules });
  await begin(page);
  await ready(page);
}

// 駒の動きが終わり、次の手を受け付けるまで待つ
export const ready = (page) => expect(page.locator("#pause")).toBeEnabled();

export const settled = (page) => page.waitForFunction(() => document.getAnimations().length === 0);

export const readTiles = (page) =>
  page.evaluate(() =>
    [...document.querySelectorAll(".tile")].map((element) => {
      const box = element.getBoundingClientRect();
      return {
        letter: element.textContent,
        column: Number(element.dataset.column),
        row: Number(element.dataset.row),
        x: box.x + box.width / 2,
        y: box.y + box.height / 2,
      };
    }),
  );

export const isNext = (a, b) => Math.abs(a.column - b.column) + Math.abs(a.row - b.row) === 1;

// 上下左右に隣り合う「ね」と「こ」
export async function findCat(page) {
  await settled(page);
  const tiles = await readTiles(page);
  for (const from of tiles.filter((tile) => tile.letter === "ね"))
    for (const to of tiles.filter((tile) => tile.letter === "こ")) if (isNext(from, to)) return [from, to];
  throw new Error("ねこ がない");
}

// 押したまま動かす。離すのは呼び出した側
export async function hold(page, from, to) {
  await page.mouse.move(from.x, from.y);
  await page.mouse.down();
  await page.mouse.move(to.x, to.y);
}

export async function drag(page, from, to) {
  await hold(page, from, to);
  await page.mouse.up();
}

// なぞって「ねこ」を作る
export async function makeCat(page) {
  await drag(page, ...(await findCat(page)));
}

// 盤面のマスの中心。段は下から数える
export async function cellPoint(page, column, row, { columns, rows } = { columns: 5, rows: 6 }) {
  const { x, y, width, height } = await page.locator("#board").boundingBox();
  return { x: x + (width / columns) * (column + 0.5), y: y + (height / rows) * (rows - row - 0.5) };
}

// 鳴らした音の数を window.notes に数える
export const countNotes = (page) =>
  page.addInitScript(() => {
    window.notes = 0;
    const start = AudioBufferSourceNode.prototype.start;
    AudioBufferSourceNode.prototype.start = function (...rest) {
      window.notes++;
      return start.apply(this, rest);
    };
  });
export const notes = (page) => page.evaluate(() => window.notes);
