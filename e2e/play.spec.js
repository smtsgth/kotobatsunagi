// ビルドした dist/ を実際のブラウザで動かし、操作、保存、音、設定を確かめる。
// 遊びの決まりは test/ で確かめるので、ここでは画面と端末にかかわることを扱う。
import { expect, test } from "@playwright/test";
import designs from "../public/config/designs.json" with { type: "json" };
import {
  begin,
  cellPoint,
  choose,
  countNotes,
  drag,
  expectKept,
  findCat,
  hold,
  isNext,
  makeCat,
  notes,
  open,
  openWithCats,
  press,
  readTiles,
  ready,
  setRules,
  settled,
  withDefaults,
  withPlace,
  withoutTiles,
} from "./helpers.js";

test("マウスでなぞって単語を消すと、得点が入り、駒が補充される", async ({ page }) => {
  await openWithCats(page);
  await hold(page, ...(await findCat(page)));
  await expect(page.locator("#word")).toHaveText("ねこ");
  await page.mouse.up();
  await expect(page.locator("#score")).toHaveText("40点");
  await expect(page.locator("#refill")).toHaveText("補充 残り28個");
  await expect(page.locator(".tile")).toHaveCount(30);
});

test("1人のプレイの得点も、対戦と同じ得点表に「あなた」の名前で出る", async ({ page }) => {
  await openWithCats(page);
  const players = page.locator("#players li");
  await expect(players).toHaveText(["あなた0点"]);
  await expect(players).toHaveAttribute("aria-current", "true");
  await makeCat(page);
  await expect(players).toHaveText(["あなた40点"]);
  // 1度も終えていないうちは、最高点を出さない
  await expect(page.locator("#best")).toHaveCount(0);
});

test("制限時間と、桁の多い最高点があっても、得点表の下の1行に収まる", async ({ page }) => {
  await open(page, { letters: ["ね", "こ"], words: ["こねこね", "ねこ"] });
  await setRules(page, { 制限時間: "3分" });
  await begin(page);
  await makeCat(page);
  await ready(page);
  await press(page, "pause", "quit", "yes");
  // 記録は端末のブラウザに残るので、得点だけを大きくして読み直す
  await page.evaluate(() => {
    const key = "letterclear.records";
    localStorage.setItem(key, localStorage.getItem(key).replace('"score":40', '"score":12340'));
  });
  await page.reload();
  await press(page, "start");
  await ready(page);
  await expect(page.locator("#best")).toHaveText("最高 12340点");
  const row = await page.locator(".play > header dl").evaluate((list) => ({
    over: list.scrollWidth - list.clientWidth,
    middles: [...list.children].map((one) => one.getBoundingClientRect()).map(({ top, bottom }) => (top + bottom) / 2),
  }));
  expect(row.middles).toHaveLength(4);
  expect(Math.max(...row.middles) - Math.min(...row.middles)).toBeLessThan(6);
  expect(row.over).toBeLessThanOrEqual(0);
  expect(await pageOverflow(page)).toEqual([0, 0]);
});

test("単語を作ると意味が出て、つなぐ間は文字に替わり、結果でも読める", async ({ page }) => {
  await page.route("**/dict/meanings.txt*", (route) => route.fulfill({ body: "ねこ 猫:身軽な動物/根粉:根の粉\n" }));
  await openWithCats(page);
  await expect(page.locator("#word")).toHaveText("作った単語の意味がここに出ます");
  await makeCat(page);
  await expect(page.locator("#word p")).toHaveText(["猫: 身軽な動物", "根粉: 根の粉"]);
  await ready(page);
  await hold(page, ...(await findCat(page)));
  await expect(page.locator("#word")).toHaveText("ねこ");
  await page.mouse.up();
  await ready(page);
  await press(page, "pause", "quit", "yes");
  await expect(page.getByRole("dialog").locator("li p")).toHaveText(["猫: 身軽な動物", "根粉: 根の粉"]);
});

test("引用した意味には出典の名前が付き、設定で出典とライセンスを読める", async ({ page }) => {
  await page.route("**/dict/meanings.txt*", (route) => route.fulfill({ body: "ねこ 猫:身軽な動物@k/根粉:根の粉\n" }));
  await openWithCats(page);
  await makeCat(page);
  await expect(page.locator("#word p")).toHaveText(["猫: 身軽な動物(Wiktionary)", "根粉: 根の粉"]);
  await ready(page);
  await press(page, "pause", "prefs");
  const sources = page.getByRole("group", { name: "単語の意味の出典" });
  await expect(sources.locator("li")).toHaveText([/^日本語WordNet/, "Wiktionary / CC BY-SA 4.0", "Wikipedia / CC BY-SA 4.0"]);
  await expect(sources.getByRole("link", { name: "CC BY-SA 4.0" }).first()).toHaveAttribute("href", /^https:\/\/creativecommons\.org\/licenses\/by-sa\/4\.0\//);
});

test("単語の説明は、くわしいものと簡素なものを、プレイの途中でも切り替えられ、開き直しても残る", async ({ page }) => {
  const body = "こねこね 粉:こねる\nねこ 猫:身軽な動物。人に飼われる。@k/根粉:（主に）根の粉である\n";
  await page.route("**/dict/meanings.txt*", (route) => route.fulfill({ body }));
  await openWithCats(page);
  await makeCat(page);
  const shown = page.locator("#word p");
  await expect(shown).toHaveText(["猫: 身軽な動物。人に飼われる。(Wiktionary)", "根粉: （主に）根の粉である"]);
  await ready(page);
  await press(page, "pause", "prefs");
  await choose(page, "単語の説明", "簡素");
  await press(page, "close", "back");
  await expect(shown).toHaveText(["猫: 身軽な動物(Wiktionary)", "根粉: 主に根の粉"]);
  await press(page, "pause", "prefs");
  await choose(page, "単語の説明", "くわしい");
  await press(page, "close", "back");
  await expect(shown).toHaveText(["猫: 身軽な動物。人に飼われる。(Wiktionary)", "根粉: （主に）根の粉である"]);
  await press(page, "pause", "prefs");
  await choose(page, "単語の説明", "簡素");
  await press(page, "close", "quit", "yes");
  // 終わった後の一覧も、選んだほうで出る
  await expect(page.getByRole("dialog").locator("li p")).toHaveText(["猫: 身軽な動物(Wiktionary)", "根粉: 主に根の粉"]);
  await expectKept(page, "単語の説明", "簡素");
});

test("意味の中の、常用漢字表にない漢字と読み方には、漢字の上によみが付く", async ({ page }) => {
  await page.route("**/dict/meanings.txt*", (route) => route.fulfill({ body: "ねこ 猫:味噌と醤油の、煙草の匂い/根粉:根の粉\n" }));
  await openWithCats(page);
  await makeCat(page);
  const rubies = (place) => place.locator("ruby").evaluateAll((all) => all.map(({ firstChild, lastChild }) => `${firstChild.textContent}|${lastChild.textContent}`));
  // 「根」は「ね」、「粉」は「こ」と読む、表にある漢字なので付かない
  const expected = ["味噌|みそ", "醤油|しょうゆ", "煙草|たばこ"];
  await expect.poll(() => rubies(page.locator("#word"))).toEqual(expected);
  await ready(page);
  await press(page, "pause", "prefs");
  await choose(page, "単語の説明", "簡素");
  await press(page, "close", "back");
  await expect.poll(() => rubies(page.locator("#word"))).toEqual(expected);
  await press(page, "pause", "quit", "yes");
  await expect.poll(() => rubies(page.getByRole("dialog"))).toEqual(expected);
});

test("簡素な意味は、文字の大きさがどれも同じで、長くても2行に収まる", async ({ page }) => {
  await page.setViewportSize({ width: 360, height: 640 });
  // 1行に収まる、短く書き直した説明がある、読点で省く、省ける読点がない、の4通り
  const clause = "色の付いた小さな石を集めて並べ、";
  const body = ["あ:" + "い".repeat(16), "い:" + "い".repeat(60) + "@k", `う:${clause.repeat(6)}砂の絵にする遊び@p`, "え:" + "い".repeat(120)];
  await page.route("**/dict/meanings.txt*", (route) => route.fulfill({ body: `こねこね あ:こねる\nねこ ${body.join("/")}\n` }));
  await page.route("**/dict/briefs.txt*", (route) => route.fulfill({ body: `ねこ い:${"う".repeat(28)}\n` }));
  await page.goto("./");
  await page.locator("#open-prefs").click();
  await choose(page, "単語の説明", "簡素");
  await openWithCats(page);
  await makeCat(page);
  await ready(page);
  await press(page, "pause", "quit", "yes");
  const lines = page.getByRole("dialog").locator("li brief-line");
  await expect(lines).toHaveCount(4);
  const rows = () =>
    lines.evaluateAll((all) => all.map((one) => Math.round(one.getBoundingClientRect().height / parseFloat(getComputedStyle(one).lineHeight))));
  await expect.poll(rows).toEqual([1, 2, 2, 2]);
  await expect(lines.nth(0)).toHaveText("あ: " + "い".repeat(16));
  await expect(lines.nth(1)).toHaveText("い: " + "う".repeat(28) + "(Wiktionary)");
  // 省くのは前のほうだけで、書き方、何のことか、出典は残る
  await expect(lines.nth(2)).toHaveText(/^う: …(?:色の付いた小さな石を集めて並べ、)+砂の絵にする遊び\(Wikipedia\)$/);
  await expect(lines.nth(3)).toHaveText(/^え: い+…$/);
  const sizes = await lines.evaluateAll((all) => all.map((one) => getComputedStyle(one).fontSize));
  expect(new Set(sizes).size).toBe(1);
});

test("意味を読み込めなくても遊べる", async ({ page }) => {
  await page.route("**/dict/meanings.txt*", (route) => route.abort());
  await openWithCats(page);
  await makeCat(page);
  await expect(page.locator("#score")).toHaveText("40点");
  await expect(page.locator("#word")).toHaveText("意味を読み込めませんでした");
});

test("指でなぞって単語を消せる", async ({ page, isMobile }) => {
  test.skip(!isMobile, "タッチのある端末だけ");
  await openWithCats(page);
  const [from, to] = await findCat(page);
  const session = await page.context().newCDPSession(page);
  const touch = (type, points) => session.send("Input.dispatchTouchEvent", { type, touchPoints: points });
  await touch("touchStart", [{ x: from.x, y: from.y }]);
  await touch("touchMove", [{ x: (from.x + to.x) / 2, y: (from.y + to.y) / 2 }]);
  await touch("touchMove", [{ x: to.x, y: to.y }]);
  await touch("touchEnd", []);
  await expect(page.locator("#score")).toHaveText("40点");
});

test("タップで選んで単語を消せる。同じ単語は2度使えない", async ({ page }) => {
  await openWithCats(page);
  for (const message of ["「ねこ」 +40点", "「ねこ」は使用済みです"]) {
    const [from, to] = await findCat(page);
    await page.mouse.click(from.x, from.y);
    await page.mouse.click(to.x, to.y);
    await page.mouse.click(to.x, to.y);
    await expect(page.locator("#message")).toHaveText(message);
    await ready(page);
  }
  await expect(page.locator("#score")).toHaveText("40点");
});

test("盤面の大きさ、得点の係数、補充の有無を、設定ファイルだけで変えられる", async ({ page }) => {
  await openWithCats(page, (rules) => ({
    ...withDefaults({ board: { columns: 4, rows: 4 }, refill: 0 })(rules),
    score: { exponent: 1, coefficient: 7 },
  }));
  await expect(page.locator(".tile")).toHaveCount(16);
  await makeCat(page);
  await expect(page.locator("#score")).toHaveText("14点");
  await expect(page.locator(".tile")).toHaveCount(14);
});

test("操作を隣と入替えに変え、入れ替えて単語を消せる", async ({ page }) => {
  await open(page, { letters: ["ね", "こ", "と"], words: ["ねこと"] });
  await setRules(page, { 操作: "隣と入替え" });
  await expect(page.locator("#summary")).toContainText("隣と入替え");
  await begin(page);
  await settled(page);

  // 隣と入れ替えると、一直線に「ねこと」が並ぶ2つの駒を探す
  const tiles = await readTiles(page);
  const at = (column, row) => tiles.find((tile) => tile.column === column && tile.row === row);
  const lined = (a, b) => {
    const letter = (tile) => (tile === a ? b.letter : tile === b ? a.letter : tile?.letter);
    return tiles.some(({ column, row }) =>
      [[1, 0], [0, -1], [1, -1], [1, 1], [-1, 0], [0, 1], [-1, 1], [-1, -1]].some(([dx, dy]) =>
        [..."ねこと"].every((wanted, n) => letter(at(column + dx * n, row + dy * n)) === wanted),
      ),
    );
  };
  const [from, to] = tiles
    .flatMap((a) => tiles.filter((b) => isNext(a, b)).map((b) => [a, b]))
    .find(([a, b]) => lined(a, b));
  await drag(page, from, to);
  await expect(page.locator("#score")).toHaveText("90点");
  // 使える単語は1つだけなので、もう作れる入れ替えはない
  await expect(page.getByRole("dialog")).toContainText("もう作れません");
  await expect(page.getByRole("dialog")).toContainText("ねこと");
});

test("1手で8語できても略さずにすべて並び、画面に触れると畳み、押すとまた広がる", async ({ page }) => {
  // 8つの駒で囲んだ真ん中に「ん」を置くと、8つの向きに1語ずつできる
  const ring = { あ: [1, 3], い: [3, 3], う: [2, 4], え: [2, 2], お: [1, 4], か: [3, 2], き: [1, 2], く: [3, 4] };
  const words = ["あんい", "いんあ", "うんえ", "えんう", "おんか", "かんお", "きんく", "くんき"];
  await open(page, { letters: [...Object.keys(ring), "ん"], words, rules: withoutTiles });
  await setRules(page, { 操作: "置く", 駒の補充: "なし" });
  await begin(page);
  const write = async (letter, [column, row]) => {
    await ready(page);
    const { x, y } = await cellPoint(page, column, row);
    await page.mouse.click(x, y);
    await page.locator(".key", { hasText: letter }).click();
    await page.locator("#confirm").click();
  };
  for (const [letter, at] of Object.entries(ring)) await write(letter, at);
  const before = await page.locator("#board").boundingBox();
  await write("ん", [2, 3]);
  await expect(page.locator("#score")).toHaveText("720点");
  const made = page.locator("#message .made");
  for (const word of words) await expect(made).toContainText(`「${word}」 +90点`);
  await expect(made).not.toContainText("など");
  // 広げた一覧は、切れずに全部見え、盤面を動かさない
  const cut = () => made.evaluate((element) => element.scrollWidth > element.clientWidth || element.scrollHeight > element.clientHeight);
  expect(await cut()).toBe(false);
  expect(await page.locator("#board").boundingBox()).toEqual(before);
  await expect(page.locator("#message")).toHaveClass(/unfolded/);
  await ready(page);
  await page.locator("#word").click();
  await expect(page.locator("#message")).not.toHaveClass(/unfolded/);
  await made.click();
  await expect(page.locator("#message")).toHaveClass(/unfolded/);
});

test("置いた1個で、縦、横、斜め、逆向きの単語がまとめてできる。縦と横だけにもできる", async ({ page }) => {
  await open(page, { letters: ["ね", "こ", "と"], words: ["とこね", "ねこと"], rules: withoutTiles });
  await setRules(page, { 操作: "置く", 駒の補充: "なし" });
  await expect(page.locator("#summary")).toContainText("単語の向き 斜めと逆向きも");
  await begin(page);
  const write = async (column, row, letter) => {
    await ready(page);
    const { x, y } = await cellPoint(page, column, row);
    await page.mouse.click(x, y);
    await page.locator(".key", { hasText: letter }).click();
    await page.locator("#confirm").click();
  };
  const fill = async () => {
    await write(2, 4, "こ");
    await write(3, 4, "と");
    await write(2, 3, "こ");
    await write(3, 2, "ね");
    await write(1, 4, "ね");
  };
  // 「ね」を置くと、右へ「ねこと」、左へ「とこね」が並ぶ
  await fill();
  await expect(page.locator("#score")).toHaveText("180点");
  await expect(page.locator("#message")).toHaveText("「ねこと」 +90点 「とこね」 +90点");
  await expect(page.locator(".tile")).toHaveCount(2);

  await press(page, "pause", "to-title");
  await setRules(page, { 単語の向き: "縦と横" });
  await press(page, "start", "yes");
  await fill();
  await expect(page.locator("#score")).toHaveText("90点");
});

test("操作を置くに変え、タップでも引きずっても置ける", async ({ page }) => {
  await open(page, { letters: ["ね"], words: ["ねねね"], rules: withoutTiles });
  await setRules(page, { 操作: "置く" });
  await begin(page);
  const hand = page.locator(".hand-tile");
  await expect(hand).toHaveCount(5);

  await hand.nth(1).click();
  const first = await cellPoint(page, 0, 5);
  await page.mouse.click(first.x, first.y);
  await expect(page.locator(".tile")).toHaveCount(1);
  await ready(page);

  for (const column of [1, 2]) {
    const box = await hand.nth(0).boundingBox();
    await drag(page, { x: box.x + 20, y: box.y + 20 }, await cellPoint(page, column, 5));
    await ready(page);
  }
  await expect(page.locator("#score")).toHaveText("90点");
  await expect(page.locator(".tile")).toHaveCount(0);
  await expect(hand).toHaveCount(5);
  await expect(page.locator("#refill")).toHaveText("補充 残り27個");
});

test("自分で終わると結果が出て、タイトルへ戻れる", async ({ page }) => {
  await openWithCats(page);
  await makeCat(page);
  await ready(page);
  await press(page, "pause", "quit", "no", "quit", "yes");
  await expect(page.locator("#result")).toHaveText("40点");
  await page.locator("#to-title").click();
  await expect(page.locator("#start")).toBeVisible();
});

test("設定に誤りがあれば、始めずにファイル名と項目名を出す", async ({ page }) => {
  await page.route("**/config/ui.json*", (route) => route.fulfill({ json: { moveMs: "速い" } }));
  await page.goto("./");
  await expect(page.locator("#failure")).toContainText("config/ui.json の moveMs");
  await expect(page.locator("#board")).toHaveCount(0);
});

test("設定と一覧は、中身の印が付いた URL から、1度ずつ読む", async ({ page }) => {
  const asked = [];
  page.on("request", (request) => {
    const { pathname, search } = new URL(request.url());
    if (/\/(config|dict)\//.test(pathname)) asked.push(pathname + search);
  });
  await page.goto("./");
  await expect.poll(() => asked.some((url) => url.includes("meanings.txt"))).toBe(true);
  expect(asked.filter((url) => url.includes("/config/"))).toHaveLength(11);
  for (const url of asked) expect(url).toMatch(/\?v=[0-9a-f]{8}$/);
  expect(new Set(asked).size).toBe(asked.length);
});

for (const [name, path, old] of [
  ["設定", "config/display.json", "{}"],
  ["単語の一覧", "dict/words.txt", "a1"],
])
  test(`${name}がプログラムと合わなければ、1度だけ開き直して始まる`, async ({ page }) => {
    let visits = 0;
    page.on("request", (request) => void (visits += request.isNavigationRequest() ? 1 : 0));
    await page.route(`**/${path}*`, (route) => (visits > 1 ? route.continue() : route.fulfill({ body: old })));
    await page.goto("./");
    await expect.poll(() => visits).toBe(2);
    await begin(page);
    await ready(page);
    await expect(page.locator("#failure")).toHaveCount(0);
    expect(visits).toBe(2);
  });

test("題名画面は単語の一覧を待たずに出て、先に押した「始める」は、届くと始まる", async ({ page }) => {
  let arrive;
  const arrived = new Promise((resolve) => (arrive = resolve));
  await page.route("**/dict/words.txt*", async (route) => {
    await arrived;
    await route.continue();
  });
  await page.goto("./");
  await begin(page);
  await expect(page.locator("#loading-words")).toBeVisible();
  // 待つのをやめると題名に戻り、もう一度押せる
  await press(page, "close", "start");
  await expect(page.locator("#loading-words")).toBeVisible();
  await expect(page.locator("#board")).toHaveCount(0);
  arrive();
  await ready(page);
  await expect(page.locator("#loading-words")).toHaveCount(0);
});

test("単語の一覧を読めなければ、理由を出す", async ({ page }) => {
  await page.route("**/dict/words.txt*", (route) => route.abort());
  await page.goto("./");
  await expect(page.locator("#failure")).toContainText("dict/words.txt を読み込めません");
});

test("文言のファイルを読めなくても、理由を出す", async ({ page }) => {
  await page.route("**/config/text.json*", (route) => route.abort());
  await page.goto("./");
  await expect(page.getByRole("heading")).toHaveText("設定を読み込めませんでした");
  await expect(page.locator("#failure")).toContainText("config/text.json を読み込めません");
});

for (const control of ["なぞる", "隣と入替え", "置く"])
  test(`${control}の画面が、スクロールなしで収まり、駒は指で押せる大きさになる`, async ({ page }) => {
    await page.goto("./");
    await setRules(page, { 操作: control, 制限時間: "3分" });
    await begin(page);
    await expect(page.locator(".tile").first()).toBeVisible();
    const size = await page.evaluate(() => {
      const root = document.documentElement;
      return {
        overflowX: root.scrollWidth - root.clientWidth,
        overflowY: root.scrollHeight - root.clientHeight,
        tile: document.querySelector(".tile").offsetWidth,
      };
    });
    expect(size.overflowX).toBe(0);
    expect(size.overflowY).toBe(0);
    expect(size.tile).toBeGreaterThanOrEqual(44);
  });

test("時間切れになると、なぞっている途中の文字列を1度だけ判定して終わる", async ({ page }) => {
  await openWithCats(page, (rules) => ({
    ...withDefaults({ timeLimitSeconds: 3, refill: "unlimited" })(rules),
    choices: { ...rules.choices, timeLimitSeconds: [null, 3] },
  }));
  await expect(page.locator("#time")).toContainText("残り 0:0");
  await expect(page.locator("#refill")).toHaveText("補充 無制限");
  await hold(page, ...(await findCat(page)));
  await expect(page.getByRole("dialog")).toContainText("時間切れです");
  await expect(page.locator("#result")).toHaveText("40点");
  await page.mouse.up();
  await expect(page.locator("#result")).toHaveText("40点");
});

test("中断している間は、時計が止まり、盤面が見えない", async ({ page }) => {
  await openWithCats(page, withDefaults({ timeLimitSeconds: 60 }));
  await page.locator("#pause").click();
  const left = await page.locator("#time").textContent();
  await page.waitForTimeout(1300);
  await expect(page.locator("#time")).toHaveText(left);
  await expect(page.locator(".cover")).toHaveCSS("background-color", "rgb(125, 26, 34)");
  await page.locator("#back").click();
  await expect(page.locator("#time")).not.toHaveText(left);
});

test("別のアプリに切り替えると、時間のあるプレイは中断する", async ({ page }) => {
  await openWithCats(page, withDefaults({ timeLimitSeconds: 60 }));
  await page.evaluate(() => {
    Object.defineProperty(document, "visibilityState", { value: "hidden" });
    document.dispatchEvent(new Event("visibilitychange"));
  });
  await expect(page.getByRole("dialog")).toContainText("中断しています");
});

test("補充の無制限は、制限時間があるときだけ選べる", async ({ page }) => {
  await page.goto("./");
  await page.locator("#open-rules").click();
  const unlimited = page.getByRole("group", { name: "駒の補充" }).getByLabel("無制限");
  await expect(unlimited).toBeDisabled();
  await expect(page.locator("#refill")).toContainText("制限時間があるときだけ");
  await choose(page, "制限時間", "2分");
  await unlimited.check();
  await expect(page.locator("#summary")).toContainText("駒の補充 無制限");
  await choose(page, "制限時間", "なし");
  await expect(page.locator("#summary")).toContainText("駒の補充 30個");
  await choose(page, "盤面", "4×4");
  await page.reload();
  await expect(page.locator("#summary")).toContainText("4×4");
});

test("つながった駒を残すときは、駒の補充を変えられず、消えるに戻すと変えられる", async ({ page }) => {
  await page.goto("./");
  await page.locator("#open-rules").click();
  const refill = page.locator("#refill");
  await choose(page, "駒の補充", "なし");
  for (const control of ["なぞる", "置く"]) {
    await choose(page, "操作", control);
    await choose(page, "つながった駒", "残す");
    await expect(refill.locator("input:enabled")).toHaveCount(0);
    await expect(refill).toContainText("変えられません");
    await expect(refill.getByLabel("なし")).toBeChecked();
    await choose(page, "つながった駒", "消える");
    await expect(refill.getByLabel("30個")).toBeEnabled();
    await expect(refill).not.toContainText("変えられません");
  }
});

test("ヒントは作れる単語の最初の2文字を光らせ、使うと回数が減る", async ({ page }) => {
  await openWithCats(page);
  await expect(page.locator("#hint")).toHaveText("ヒント(3)");
  await page.locator("#hint").click();
  await expect(page.locator("#hint")).toHaveText("ヒント(2)");
  expect((await page.locator(".tile.hinted").allTextContents()).sort()).toEqual(["こ", "ね"]);
  await expect(page.locator("#hint")).toBeDisabled();
  await makeCat(page);
  await expect(page.locator("#hint")).toBeEnabled();
  await expect(page.locator(".tile.hinted")).toHaveCount(0);
});

test("閉じて開き直しても、続きから遊べる。新しく始めるときは確かめる", async ({ page }) => {
  await openWithCats(page);
  await makeCat(page);
  // 駒が動いている間に閉じても、消した単語は残る
  await page.reload();
  await page.locator("#resume").click();
  await expect(page.locator("#score")).toHaveText("40点");
  await expect(page.locator("#refill")).toHaveText("補充 残り28個");
  await press(page, "pause", "to-title", "start", "no", "start", "yes");
  await expect(page.locator("#score")).toHaveText("0点");
});

test("記録は、終わると残り、開き直しても見え、設定から消せる", async ({ page }) => {
  await openWithCats(page);
  await makeCat(page);
  await ready(page);
  await press(page, "pause", "quit", "yes");
  await expect(page.locator("#new-best")).toBeVisible();
  await page.locator("#again").click();
  await expect(page.locator("#best")).toHaveText("最高 40点");
  // 最初からやり直した分は、記録しない
  await makeCat(page);
  await ready(page);
  await press(page, "pause", "restart", "yes");
  await expect(page.locator("#score")).toHaveText("0点");
  await page.reload();
  await expect(page.locator("#records li")).toHaveCount(1);
  await expect(page.locator("#records li")).toContainText("40点(1語、最長は「ねこ」)");
  await press(page, "open-prefs", "clear-records", "no", "clear-records", "yes");
  await expect(page.getByRole("dialog")).toContainText("記録を消しました");
  await page.locator("#close").click();
  await expect(page.locator("#records li")).toHaveCount(0);
});

test("遊び方は、その操作で初めて遊ぶときだけ自動で開く。プレイ中に開くと中断に戻る", async ({ page }) => {
  await openWithCats(page);
  await press(page, "pause", "how-to");
  await expect(page.getByRole("dialog").last()).toContainText("なぞって単語を作ります");
  await press(page, "close", "to-title", "start", "yes");
  await expect(page.locator("#pause")).toBeVisible();
  await expect(page.getByRole("dialog")).toHaveCount(0);
});

test("効果音の入と切を覚える", async ({ page }) => {
  await page.addInitScript(() => localStorage.getItem("letterclear.prefs") ?? localStorage.setItem("letterclear.prefs", '{"settings":null,"sound":true,"seenHowTo":[],"music":"off"}'));
  await countNotes(page);
  await openWithCats(page);
  const before = await notes(page);
  expect(before).toBeGreaterThan(0);
  await makeCat(page);
  await ready(page);
  const after = await notes(page);
  expect(after).toBeGreaterThan(before);
  await press(page, "pause", "prefs");
  await choose(page, "効果音", "切");
  await press(page, "close", "restart", "yes");
  await makeCat(page);
  await expect(page.locator("#score")).toHaveText("40点");
  expect(await notes(page)).toBe(after);
  await expectKept(page, "効果音", "切");
});

test("曲は最初に触れたときに始まり、選んだ曲を覚える", async ({ page }) => {
  await countNotes(page);
  await page.goto("./");
  await expect(page.getByRole("heading", { name: "ことばつなぎ" })).toBeVisible();
  expect(await notes(page)).toBe(0);
  await page.locator("#open-prefs").click();
  await expect(page.getByRole("group", { name: "音楽" }).getByLabel("順に流す")).toBeChecked();
  await expect.poll(() => notes(page)).toBeGreaterThan(0);
  await choose(page, "音楽", "切");
  const stopped = await notes(page);
  // 曲の続きを予約する間隔より長く待つ
  await page.waitForTimeout(1200);
  expect(await notes(page)).toBe(stopped);
  await choose(page, "音楽", "祭りばやし");
  await expect.poll(() => notes(page)).toBeGreaterThan(stopped);
  await expectKept(page, "音楽", "祭りばやし");
});

test("保存できない環境や、壊れた保存があっても遊べる", async ({ page }) => {
  await page.addInitScript(() => {
    localStorage.setItem("letterclear.prefs", "{");
    localStorage.setItem("letterclear.game", '{"state":1}');
    Storage.prototype.setItem = () => {
      throw new Error("保存できない");
    };
  });
  await openWithCats(page);
  await makeCat(page);
  await expect(page.locator("#score")).toHaveText("40点");
});

test("盤面の形を選ぶと、欠けたマスは描かれず、駒も入らない", async ({ page }) => {
  await open(page, { letters: ["ね", "こ"], words: ["ねこ"] });
  await setRules(page, { 盤面の形: "凸" });
  await expect(page.locator("#summary")).toContainText("5×6 凸");
  await begin(page);
  await settled(page);
  // 上の2段は、左右の端が欠けている
  const corners = (list) => list.filter(({ column, row }) => (column === 0 || column === 4) && row >= 4);
  const tiles = await readTiles(page);
  expect(tiles).toHaveLength(26);
  expect(corners(tiles)).toHaveLength(0);
  await expect(page.locator(".cell")).toHaveCount(26);
});

// 好きな文字を置く遊び方。制限時間も付けて、画面に出るものがいちばん多い状態にする
const free = { 操作: "置く", 駒の補充: "なし", 制限時間: "3分" };

test("補充なしの置く操作は、好きな文字を選び直して置け、単語になると消える", async ({ page }) => {
  await open(page, { letters: ["ね", "こ"], words: ["ねねね"], rules: (rules) => withoutTiles(withPlace({ lettersPerGap: 0.2 })(rules)) });
  await setRules(page, free);
  await begin(page);
  await expect(page.locator(".hand-tile")).toHaveCount(0);
  await expect(page.locator("#refill")).toHaveText("あと6個");
  const write = async (column, ...letters) => {
    const { x, y } = await cellPoint(page, column, 5);
    await page.mouse.click(x, y);
    await expect(page.locator("#confirm")).toBeDisabled();
    for (const letter of letters) await page.locator(".key", { hasText: letter }).click();
    await expect(page.locator(".draft")).toHaveText(letters.at(-1));
    await page.locator("#confirm").click();
    await expect(page.locator("#keys")).toHaveCount(0);
  };
  await write(0, "こ", "ね");
  await expect(page.locator(".tile")).toHaveText(["ね"]);
  await ready(page);
  await write(1, "ね");
  await ready(page);
  await write(2, "ね");
  await expect(page.locator("#score")).toHaveText("90点");
  await expect(page.locator(".tile")).toHaveCount(0);
  await expect(page.locator("#refill")).toHaveText("あと3個");
  // 使った単語は、もう消えない。決めた数を置くと終わる
  for (const column of [0, 1, 2]) {
    await ready(page);
    await write(column, "ね");
  }
  await expect(page.locator("#result")).toHaveText("90点");
});

// 小さい「ゃ」と大きい「や」で、別の単語になる盤面を開く
const openWithGuests = (page) =>
  open(page, { letters: ["き", "く", "や", "ゃ"], words: ["きゃく", "きやく"], small: { ゃ: "や" }, rules: withoutTiles });

// 好きな文字を選んで、上から row 段目に左から並べる
const writeLine = async (page, row, letters) => {
  for (const [column, letter] of [...letters].entries()) {
    await ready(page);
    const { x, y } = await cellPoint(page, column, 5 - row);
    await page.mouse.click(x, y);
    await page.locator(".key", { hasText: letter }).click();
    await page.locator("#confirm").click();
  }
};

test("小さい「ゃ」と大きい「や」は別の駒で、別の単語になる", async ({ page }) => {
  await openWithGuests(page);
  await setRules(page, free);
  await expect(page.locator("#summary")).toContainText("小さい「っゃゅょ」 あり");
  await begin(page);
  await writeLine(page, 0, "きやく");
  await expect(page.locator("#message")).toContainText("「きやく」 +90点");
  await writeLine(page, 2, "きゃく");
  await expect(page.locator("#message")).toContainText("「きゃく」 +90点");
  await expect(page.locator("#score")).toHaveText("180点");
});

test("小さい「っゃゅょ」を「なし」にすると、その駒が出ず、大きい駒は大きい文字の単語だけになる", async ({ page }) => {
  await openWithGuests(page);
  await setRules(page, { ...free, "小さい「っゃゅょ」": "なし" });
  await expect(page.locator("#summary")).toContainText("小さい「っゃゅょ」 なし");
  await page.locator("#start").click();
  await expect(page.getByRole("dialog")).toContainText("小さい「っゃゅょ」の駒は出ず");
  await page.locator("#close").click();
  await ready(page);
  const { x, y } = await cellPoint(page, 0, 0);
  await page.mouse.click(x, y);
  await expect(page.locator(".key")).toHaveText(["き", "く", "や"]);
  await page.locator("#stop-writing").click();
  await writeLine(page, 0, "きやく");
  await expect(page.locator("#message")).toContainText("「きやく」 +90点");
  // 選んだものは、次に開いたときも残っている
  await page.reload();
  await expect(page.locator("#summary")).toContainText("小さい「っゃゅょ」 なし");
});

test("文字の一覧は、選んだマスを隠さず、スクロールなしで収まり、濁点の文字と小さい文字に切り替えられる", async ({ page }) => {
  await page.goto("./");
  await setRules(page, free);
  await begin(page);
  await expect(page.locator("#refill")).toHaveText("あと15個");
  const taken = new Set((await readTiles(page)).map(({ column, row }) => `${column},${row}`));
  const pick = async (column, row) => {
    const { x, y } = await cellPoint(page, column, row);
    await page.mouse.click(x, y);
  };
  for (let row = 0; row < 6; row++) {
    const column = [0, 1, 2, 3, 4].find((n) => !taken.has(`${n},${row}`));
    if (column === undefined) continue;
    await pick(column, row);
    const keys = await page.locator("#keys").boundingBox();
    const cell = await page.locator(".draft").boundingBox();
    expect(cell.y + cell.height <= keys.y + 1 || cell.y >= keys.y + keys.height - 1).toBe(true);
    await page.locator("#stop-writing").click();
    await expect(page.locator("#keys")).toHaveCount(0);
  }
  const [column, row] = [0, 1, 2, 3, 4].flatMap((c) => [0, 1, 2, 3, 4, 5].map((r) => [c, r])).find((p) => !taken.has(p.join()));
  await pick(column, row);
  await expect(page.locator(".key")).toHaveCount(45);
  await page.locator(".turn").click();
  await expect(page.locator(".key")).toHaveCount(29);
  for (const letter of "っゃゅょ") await expect(page.locator(".key", { hasText: letter })).toHaveCount(1);
  await page.locator(".key", { hasText: "ぱ" }).click();
  await expect(page.locator(".draft")).toHaveText("ぱ");
  const overflow = await page.evaluate(() => [document.documentElement.scrollHeight - innerHeight, document.documentElement.scrollWidth - innerWidth]);
  expect(overflow).toEqual([0, 0]);
});

test("背景を選ぶと変わり、開き直しても残る", async ({ page }) => {
  await page.goto("./");
  await page.locator("#open-prefs").click();
  await expect(page.locator("#background input")).toHaveCount(26);
  const picture = () => page.locator("#backdrop").evaluate((element) => getComputedStyle(element).backgroundImage);
  expect(await picture()).toBe("none");
  await choose(page, "背景", "青海波");
  expect(await picture()).toContain("/backgrounds/seigaiha.svg");
  await expect(page.locator("#backdrop")).toHaveCSS("background-color", "rgb(23, 64, 107)");
  await page.reload();
  await expect(page.locator("#backdrop")).toHaveCSS("background-color", "rgb(23, 64, 107)");
});

test("明るい背景では、文字が濃い色になる", async ({ page }) => {
  await page.goto("./");
  await expect(page.locator("#summary")).toHaveCSS("color", "rgb(255, 243, 220)");
  await page.locator("#open-prefs").click();
  await choose(page, "背景", "金魚");
  await page.locator("#close").click();
  await expect(page.locator("#backdrop")).toHaveCSS("background-color", "rgb(226, 245, 248)");
  await expect(page.locator("#summary")).toHaveCSS("color", "rgb(15, 47, 66)");
  await expect(page.locator("#start")).toHaveCSS("color", "rgb(15, 47, 66)");
});

test("盤面の柄を選ぶと変わり、開き直しても残る", async ({ page }) => {
  await openWithCats(page);
  const board = page.locator(".cell").first();
  await expect(board).toHaveCSS("background-color", "rgb(201, 141, 61)");
  await press(page, "pause", "prefs");
  await expect(page.locator("#surface input")).toHaveCount(11);
  await choose(page, "盤面の柄", "藍染");
  await expect(board).toHaveCSS("background-color", "rgb(44, 90, 138)");
  await expect(board).toHaveCSS("background-image", /\/surfaces\/aizome\.svg/);
  await expectKept(page, "盤面の柄", "藍染");
});

test("駒の柄を選ぶと変わり、開き直しても残る。取り混ぜでは駒ごとに違う", async ({ page }) => {
  await openWithCats(page);
  const faces = () =>
    page.locator(".tile > span").evaluateAll((all) => [...new Set(all.map((one) => getComputedStyle(one).backgroundImage))]);
  const first = await faces();
  expect(first).toHaveLength(1);
  await press(page, "pause", "prefs");
  await expect(page.locator("#design input")).toHaveCount(designs.length + 1);
  await choose(page, "駒の柄", "波");
  const second = await faces();
  expect(second).toHaveLength(1);
  expect(second).not.toEqual(first);
  await choose(page, "駒の柄", "取り混ぜ");
  expect(await faces()).toHaveLength(designs.length);
  await expectKept(page, "駒の柄", "取り混ぜ");
});

test("音楽と効果音の音量を変えられ、開き直しても残る", async ({ page }) => {
  await page.addInitScript(() => {
    window.gains = [];
    const connect = AudioNode.prototype.connect;
    AudioNode.prototype.connect = function (...rest) {
      if (this instanceof GainNode) window.gains.push(this);
      return connect.apply(this, rest);
    };
  });
  await countNotes(page);
  await page.goto("./");
  await page.locator("#open-prefs").click();
  // 最初につながる GainNode が、曲全体の音量
  const music = () => page.evaluate(() => window.gains[0].gain.value);
  await expect.poll(music).toBeCloseTo(0.3);
  await page.getByLabel("音楽の音量").fill("0");
  await expect.poll(music).toBeCloseTo(0);
  await page.getByLabel("音楽の音量").fill("100");
  await expect.poll(music).toBeCloseTo(0.6);
  await choose(page, "音楽", "切");
  const before = await notes(page);
  await page.getByLabel("効果音の音量").fill("9");
  await expect.poll(() => notes(page)).toBeGreaterThan(before);
  const after = await notes(page);
  await page.getByLabel("効果音の音量").fill("0");
  await page.waitForTimeout(100);
  expect(await notes(page)).toBe(after);
  await page.reload();
  await page.locator("#open-prefs").click();
  await expect(page.getByLabel("音楽の音量")).toHaveValue("100");
  await expect(page.getByLabel("効果音の音量")).toHaveValue("0");
});

test("駒は明朝体、それ以外は丸ゴシックで出る", async ({ page }) => {
  await openWithCats(page);
  const family = (selector) => page.locator(selector).first().evaluate((element) => getComputedStyle(element).fontFamily);
  expect(await family("#score")).toContain("Zen Maru Gothic");
  expect(await family("#word")).toContain("Zen Maru Gothic");
  expect(await family("#pause")).toContain("Zen Maru Gothic");
  expect(await family(".tile > span")).not.toContain("Zen Maru Gothic");
  // 意味だけに出る漢字のファイルは、まだ読まない
  const loaded = await page.evaluate(async () => {
    await document.fonts.ready;
    return [...document.fonts].filter((font) => font.status !== "unloaded").map((font) => `${font.weight} ${font.status}`);
  });
  expect(loaded).toEqual(["400 loaded", "700 loaded"]);
});

test("単語の意味も、設定にない漢字まで丸ゴシックで出る", async ({ page }) => {
  await page.route("**/dict/meanings.txt*", (route) => route.fulfill({ body: "ねこ 猫:齧歯類を捕る哺乳類の獣\n" }));
  await openWithCats(page);
  await makeCat(page);
  await expect(page.locator("#word p")).toHaveCount(1);
  // 指定ではなく、実際に描いた書体を調べる
  const session = await page.context().newCDPSession(page);
  await session.send("DOM.enable");
  await session.send("CSS.enable");
  const { root } = await session.send("DOM.getDocument");
  const { nodeId } = await session.send("DOM.querySelector", { nodeId: root.nodeId, selector: "#word p" });
  await expect
    .poll(async () => (await session.send("CSS.getPlatformFontsForNode", { nodeId })).fonts.map((font) => font.familyName))
    .toEqual([expect.stringContaining("Zen Maru Gothic")]);
});

// 1つの辺が64マスの盤面で始める。どの駒も「ね」か「こ」
async function openLarge(page, choices) {
  await open(page, { letters: ["ね", "こ"], words: ["こねこね", "ねこ"] });
  await setRules(page, { ...choices, 盤面: "64×64" });
  await expect(page.locator("#summary")).toContainText("64×64");
  await begin(page);
  await ready(page);
}
const scrolled = (page) => page.locator("#view").evaluate((view) => [view.scrollLeft, view.scrollTop]);
// 枠の真ん中に近い、見えている駒
const inView = async (page) => {
  const { x, y, width, height } = await page.locator("#view").boundingBox();
  return (await readTiles(page)).filter((tile) => tile.x > x + 60 && tile.x < x + width - 60 && tile.y > y + 60 && tile.y < y + height - 60);
};

test("縦と横を1マスずつ選べ、64×64でも画面に収まり、見えている駒だけを描く", async ({ page }) => {
  await openLarge(page, {});
  await settled(page);
  expect(await page.locator(".tile").count()).toBeLessThan(2000);
  expect(await page.evaluate(() => [document.documentElement.scrollHeight - innerHeight, document.documentElement.scrollWidth - innerWidth])).toEqual([0, 0]);

  // 矢印で動かした先でも、なぞって単語を作れる
  const before = await scrolled(page);
  await press(page, "pan-right", "pan-up");
  await expect.poll(async () => (await scrolled(page))[0]).toBeGreaterThan(before[0] + 100);
  await expect.poll(async () => (await scrolled(page))[1]).toBeLessThan(before[1] - 100);
  await page.waitForTimeout(500);
  const tiles = await inView(page);
  const from = tiles.find((a) => a.letter === "ね" && tiles.some((b) => b.letter === "こ" && isNext(a, b)));
  await drag(page, from, tiles.find((b) => b.letter === "こ" && isNext(from, b)));
  await expect(page.locator("#score")).toHaveText("40点");

  await press(page, "pause", "to-title", "open-rules");
  await page.locator("#board-columns").fill("37");
  await page.locator("#board-rows").fill("9");
  await page.locator("#close-rules").click();
  await expect(page.locator("#summary")).toContainText("37×9");
});

test("ルールの設定の「戻る」は、選んだものをやめて、開く前の設定で閉じる", async ({ page }) => {
  await page.goto("./");
  await setRules(page, { 盤面: "5×5" });
  const before = await page.locator("#summary").textContent();
  await press(page, "open-rules");
  await choose(page, "操作", "置く");
  await expect(page.locator("#summary")).not.toHaveText(before);
  await press(page, "cancel-rules");
  await expect(page.locator(".panel")).toHaveCount(0);
  await expect(page.locator("#summary")).toHaveText(before);
  await page.reload();
  await expect(page.locator("#summary")).toHaveText(before);
});

test("大きな盤面では、ヒントの駒が見える所まで動く", async ({ page }) => {
  await openLarge(page, {});
  await press(page, "hint");
  await page.waitForTimeout(700);
  await expect(page.locator(".tile.hinted")).toHaveCount(2);
  await expect(page.locator(".tile.hinted").first()).toBeInViewport({ ratio: 1 });
});

test("大きな盤面は、2本の指で動かせ、選びかけの駒は手放す", async ({ page, isMobile }) => {
  test.skip(!isMobile, "指のある端末だけ");
  await openLarge(page, {});
  const client = await page.context().newCDPSession(page);
  const touch = (type, ...points) => client.send("Input.dispatchTouchEvent", { type, touchPoints: points.map(([x, y], id) => ({ x, y, id })) });
  const [left, top] = await scrolled(page);
  await touch("touchStart", [100, 300]);
  await touch("touchStart", [100, 300], [200, 300]);
  await touch("touchMove", [70, 260], [170, 260]);
  await touch("touchMove", [40, 220], [140, 220]);
  await touch("touchEnd");
  expect(await scrolled(page)).toEqual([left + 60, top + 80]);
  await expect(page.locator(".tile.selected")).toHaveCount(0);
  await expect(page.locator("#score")).toHaveText("0点");
});

test("置く操作の大きな盤面は、1本の指で動かせる", async ({ page, isMobile }) => {
  test.skip(!isMobile, "指のある端末だけ");
  await openLarge(page, { 操作: "置く" });
  const client = await page.context().newCDPSession(page);
  const touch = (type, ...points) => client.send("Input.dispatchTouchEvent", { type, touchPoints: points.map(([x, y]) => ({ x, y })) });
  const [, top] = await scrolled(page);
  await touch("touchStart", [150, 320]);
  for (const y of [300, 270, 240, 210]) await touch("touchMove", [150, y]);
  await touch("touchEnd");
  await expect.poll(async () => (await scrolled(page))[1]).toBeGreaterThan(top + 40);
});

const tileWidth = (page) => page.locator(".tile").first().evaluate((tile) => tile.getBoundingClientRect().width);
// 指している所にあるマス。端数も含めて、盤面の左上から数える
const cellUnder = (page, x, y) =>
  page.evaluate(([x, y]) => {
    const box = document.querySelector("#board").getBoundingClientRect();
    const size = document.querySelector(".tile").getBoundingClientRect().width;
    return [(x - box.x) / size, (y - box.y) / size];
  }, [x, y]);
const expectSame = (now, before) => now.forEach((value, index) => expect(Math.abs(value - before[index])).toBeLessThan(0.1));

test("「＋」で拡大した盤面でも単語を作れ、「－」で始めの大きさに戻る", async ({ page }) => {
  await openWithCats(page);
  await settled(page);
  const before = await tileWidth(page);
  await expect(page.locator("#zoom-out")).toHaveAttribute("aria-disabled", "true");
  await expect(page.locator("#pan-left")).toHaveCount(0);

  // タップで選んだ駒は、拡大しても選んだまま
  await page.locator(".tile").first().click({ force: true });
  await press(page, "zoom-in", "zoom-in");
  await expect(page.locator(".tile.selected")).toHaveCount(1);
  expect(await tileWidth(page)).toBeCloseTo(before * 1.25 ** 2, 0);
  await expect(page.locator("#pan-left")).toBeVisible();
  expect(await page.evaluate(() => document.documentElement.scrollWidth - innerWidth)).toBe(0);

  const tiles = await inView(page);
  const from = tiles.find((a) => a.letter === "ね" && tiles.some((b) => b.letter === "こ" && isNext(a, b)));
  await drag(page, from, tiles.find((b) => b.letter === "こ" && isNext(from, b)));
  await expect(page.locator("#score")).toHaveText("40点");
  await ready(page);

  await press(page, "zoom-out", "zoom-out");
  expect(await tileWidth(page)).toBeCloseTo(before, 1);
  await expect(page.locator("#pan-left")).toHaveCount(0);
});

// 盤面のうち、枠に収まらない幅と高さ
const hiddenBoard = (page) =>
  page.locator("#view").evaluate((view) => [view.scrollWidth - view.clientWidth, view.scrollHeight - view.clientHeight]);

for (const control of ["なぞる", "置く"])
  test(`始めは、文字が読める大きさで収まる限り、盤面の全体が見える(${control})`, async ({ page }) => {
    await page.goto("./");
    const { width, height } = page.viewportSize();
    for (const [columns, rows] of [[4, 4], [8, 8], [10, 9], [64, 64]]) {
      await press(page, "open-rules");
      await choose(page, "操作", control);
      await page.locator("#board-columns").fill(`${columns}`);
      await page.locator("#board-rows").fill(`${rows}`);
      await press(page, "close-rules", "start");
      // 2度目からは、遊び方ではなく、前のプレイを捨てるかの確認が出る
      await page.locator("#close, #yes").first().click();
      await ready(page);
      const size = await tileWidth(page);
      const hidden = await hiddenBoard(page);
      if (columns === 64) {
        expect(size).toBeCloseTo(26, 0);
        expect(Math.min(...hidden)).toBeGreaterThan(0);
      } else {
        expect(hidden, `${columns}×${rows} ${width}×${height}`).toEqual([0, 0]);
        expect(size).toBeGreaterThanOrEqual(26);
      }
      if (control === "置く") expect((await page.locator(".hand-tile").first().boundingBox()).width).toBeGreaterThanOrEqual(44);
      expect(await pageOverflow(page)).toEqual([0, 0]);
      await press(page, "pause", "to-title");
    }
  });

test("拡大した後に最初からやり直すと、始めの大きさに戻る", async ({ page }) => {
  await openWithCats(page);
  const before = await tileWidth(page);
  await press(page, "zoom-in");
  expect(await tileWidth(page)).toBeGreaterThan(before * 1.2);
  await press(page, "pause", "restart", "yes");
  await ready(page);
  expect(await tileWidth(page)).toBeCloseTo(before, 1);
});

test("大きな盤面を限りまで縮小しても、見えている所がすべて描かれる", async ({ page }) => {
  await openLarge(page, {});
  for (let count = 0; count < 3; count++) await press(page, "zoom-out");
  await expect(page.locator("#zoom-out")).toHaveAttribute("aria-disabled", "true");
  expect(await tileWidth(page)).toBeCloseTo(16, 0);
  const missing = await page.evaluate(() => {
    const view = document.querySelector("#view").getBoundingClientRect();
    const board = document.querySelector("#board").getBoundingClientRect();
    const drawn = new Set([...document.querySelectorAll(".tile")].map((tile) => `${tile.dataset.column},${tile.dataset.row}`));
    let lost = 0;
    for (let x = Math.max(view.left, board.left) + 1; x < Math.min(view.right, board.right); x += 8)
      for (let y = Math.max(view.top, board.top) + 1; y < Math.min(view.bottom, board.bottom); y += 8)
        if (!drawn.has(`${Math.floor((x - board.left) / 16)},${Math.floor((board.bottom - y) / 16)}`)) lost++;
    return lost;
  });
  expect(missing).toBe(0);
});

for (const control of ["なぞる", "置く"])
  test(`2本の指の間を広げると、指の下のマスを保って拡大する(${control})`, async ({ page, isMobile }) => {
    test.skip(!isMobile, "指のある端末だけ");
    await openLarge(page, { 操作: control });
    const client = await page.context().newCDPSession(page);
    const touch = (type, ...points) => client.send("Input.dispatchTouchEvent", { type, touchPoints: points.map(([x, y], id) => ({ x, y, id })) });
    const [size, cell] = [await tileWidth(page), await cellUnder(page, 170, 300)];
    await touch("touchStart", [130, 300]);
    await touch("touchStart", [130, 300], [210, 300]);
    await touch("touchMove", [120, 290], [220, 290]);
    await touch("touchMove", [110, 280], [230, 280]);
    await touch("touchEnd");
    expect(await tileWidth(page)).toBeCloseTo(size * 1.5, 0);
    expectSame(await cellUnder(page, 170, 280), cell);
    await expect(page.locator(".tile.selected")).toHaveCount(0);
    await expect(page.locator("#score")).toHaveText("0点");
    // ページそのものは拡大しない
    expect(await page.evaluate(() => visualViewport.scale)).toBe(1);
  });

test("Ctrl を押しながらのホイールで、指している所を保って拡大と縮小をする", async ({ page, isMobile }) => {
  test.skip(isMobile, "PC だけ");
  await openLarge(page, {});
  const { x, y } = await page.locator("#view").boundingBox();
  await page.mouse.move(x + 200, y + 100);
  const [size, cell] = [await tileWidth(page), await cellUnder(page, x + 200, y + 100)];
  await page.keyboard.down("Control");
  await page.mouse.wheel(0, -100);
  await expect.poll(() => tileWidth(page)).toBeGreaterThan(size * 1.2);
  expectSame(await cellUnder(page, x + 200, y + 100), cell);
  await page.mouse.wheel(0, 100);
  await expect.poll(async () => Math.abs((await tileWidth(page)) - size)).toBeLessThan(0.1);
  await page.keyboard.up("Control");
});

test("手持ちを64個まで増やせ、置く操作だけの最短を2文字にできる", async ({ page }) => {
  await open(page, { letters: ["ね"], words: ["ねね"], rules: withoutTiles });
  await setRules(page, { 操作: "置く", 単語の最短: "2文字", 手持ち: "64個" });
  await expect(page.locator("#summary")).toContainText("手持ち 64個");
  await begin(page);
  const hand = page.locator(".hand-tile");
  await expect(hand).toHaveCount(64);
  for (const [column, tile] of [[0, 0], [1, 3]]) {
    await hand.nth(tile).click();
    const { x, y } = await cellPoint(page, column, 5);
    await page.mouse.click(x, y);
    await ready(page);
  }
  await expect(page.locator("#score")).toHaveText("40点");
  // 横にはみ出した最後の駒も選べる
  await hand.last().scrollIntoViewIfNeeded();
  await hand.last().click();
  await expect(hand.last()).toHaveClass(/selected/);
  await press(page, "pause", "to-title", "open-rules");
  await page.locator("#hand-count").fill("33");
  await page.locator("#close-rules").click();
  await expect(page.locator("#summary")).toContainText("手持ち 33個");
});

test("「置く」で始めに置いてある駒を、盤面の5%から50%まで選べ、開き直しても残る", async ({ page }) => {
  // どう置いても単語が並ばない文字だけにして、選んだ割合のとおりの数を置けるようにする
  await open(page, { letters: ["ね"], words: ["ねねねねねねねね"] });
  await page.locator("#open-rules").click();
  await expect(page.locator("#filled")).toHaveCount(0);
  await choose(page, "操作", "置く");
  const level = page.locator("#filled");
  const shown = page.locator("label.level", { has: level });
  await expect(level).toHaveAttribute("min", "5");
  await expect(level).toHaveAttribute("max", "50");
  // 初期値は、選べるようになる前と同じ半分。5×6の盤面では15個
  await expect(level).toHaveValue("50");
  await expect(shown).toContainText("50%(15個)");
  await level.fill("20");
  await expect(shown).toContainText("20%(6個)");
  // 盤面を変えると、割合はそのままで、数だけが変わる
  await choose(page, "盤面", "8×8");
  await expect(shown).toContainText("20%(12個)");
  await page.locator("#close-rules").click();
  await expect(page.locator("#summary")).toContainText("始めに置いてある駒 20%");
  await page.reload();
  await expect(page.locator("#summary")).toContainText("始めに置いてある駒 20%");
  await begin(page);
  await expect(page.locator(".tile")).toHaveCount(12);
});

for (const [percent, count] of [[5, 1], [50, 15]])
  test(`始めに置いてある駒を${percent}%にしても、手持ちを置いて単語を作れる`, async ({ page }) => {
    await open(page, { letters: ["ね"], words: ["ねねねね"], rules: withDefaults({ control: "place", directions: "straight" }) });
    await page.locator("#open-rules").click();
    await page.locator("#filled").fill(String(percent));
    await page.locator("#close-rules").click();
    await begin(page);
    await expect(page.locator(".tile")).toHaveCount(count);
    // 真ん中の段の空きマスに、左から順に置く。段がすべて埋まるまでには、必ず「ねねねね」が並ぶ
    for (let turn = 0; turn < 5 && (await page.locator("#score").textContent()) === "0点"; turn++) {
      await settled(page);
      const taken = new Set((await readTiles(page)).map(({ column, row }) => `${column},${row}`));
      const [column, row] = [0, 1, 2, 3, 4].map((c) => [c, 2]).find((cell) => !taken.has(cell.join()));
      await page.locator(".hand-tile").first().click();
      const { x, y } = await cellPoint(page, column, row);
      await page.mouse.click(x, y);
      await ready(page);
    }
    await expect(page.locator("#score")).not.toHaveText("0点");
  });

test("全文字を1個ずつ持つと、補充なしでも手持ちを置き、駒は減っていく", async ({ page }) => {
  await page.goto("./");
  await setRules(page, { 操作: "置く", 駒の補充: "なし", 手持ち: "全文字を1個ずつ" });
  await begin(page);
  const hand = page.locator(".hand-tile");
  await expect(hand).toHaveCount(74);
  expect(new Set(await hand.allTextContents()).size).toBe(74);
  expect(await page.evaluate(() => [document.documentElement.scrollHeight - innerHeight, document.documentElement.scrollWidth - innerWidth])).toEqual([0, 0]);
  const taken = new Set((await readTiles(page)).map(({ column, row }) => `${column},${row}`));
  // 縦の短い画面では上下の端の段が隠れるので、真ん中の段に置く
  const [column, row] = [0, 1, 2, 3, 4].flatMap((c) => [2, 3].map((r) => [c, r])).find((p) => !taken.has(p.join()));
  await hand.first().click();
  const { x, y } = await cellPoint(page, column, row);
  await page.mouse.click(x, y);
  await expect(hand).toHaveCount(73);
});

test("つながった駒を残す設定では、単語を作っても駒が減らず、補充も使わない", async ({ page }) => {
  await open(page, { letters: ["ね", "こ"], words: ["こねこね", "ねこ"] });
  await setRules(page, { つながった駒: "残す" });
  await expect(page.locator("#summary")).toContainText("つながった駒 残す");
  await begin(page);
  await ready(page);
  const letters = async () => (await readTiles(page)).map((tile) => tile.letter).join("");
  const before = await letters();
  const joined = page.locator(".tile.joined");
  await expect(joined).toHaveCount(0);
  const cat = await findCat(page);
  await drag(page, ...cat);
  await expect(page.locator("#score")).toHaveText("40点");
  await ready(page);
  expect(await letters()).toBe(before);
  // 単語になった駒だけ、柄を残したまま見た目が変わり、選ぶと、選んだ駒の見た目になる
  await expect(joined).toHaveCount(2);
  await expect(joined.first().locator("span")).toHaveCSS("border-top-color", "rgb(168, 40, 30)");
  await expect(joined.first().locator("span")).toHaveCSS("background-color", "rgb(255, 191, 95)");
  await expect(joined.first().locator("span")).toHaveCSS("background-image", /\/designs\//);
  await hold(page, ...cat);
  await expect(page.locator(".tile.joined.selected span").first()).toHaveCSS("background-color", "rgb(23, 74, 124)");
  await page.mouse.up();
  await ready(page);
  // 開き直して続けても、そのまま
  await page.reload();
  await page.locator("#resume").click();
  await ready(page);
  await expect(joined).toHaveCount(2);
  await expect(page.locator("#refill")).toHaveText("");
  await expect(page.locator("#left")).toContainText("作れます");
});

// 「設定」の、表示の出し方を選ぶ。choices は { "hand-place": "盤面の上" } のように書く
async function setDisplay(page, choices) {
  for (const [name, label] of Object.entries(choices)) {
    const part = page.locator(`#display-${name.split("-")[0]}`);
    if (!(await part.evaluate((element) => element.open))) await part.locator("summary").click();
    await page.locator(`#${name}`).getByLabel(label, { exact: true }).check();
  }
}
// 表示時間を「時間を決める」にして、つまみで選ぶ。tenths は、0.1秒を1とする数
async function setSeconds(page, name, tenths) {
  await setDisplay(page, { [`${name}-seconds`]: "時間を決める" });
  await page.locator(`#${name}-tenths`).fill(String(tenths));
}
const boxes = async (page, ...ids) => Object.fromEntries(await Promise.all(ids.map(async (id) => [id, await page.locator(`#${id}`).boundingBox()])));
const pageOverflow = (page) =>
  page.evaluate(() => [document.documentElement.scrollHeight - innerHeight, document.documentElement.scrollWidth - innerWidth]);

test("語数と補充、得点、意味の位置を、プレイの途中でも変えられ、開き直しても残る", async ({ page }) => {
  await openWithCats(page);
  const usual = await boxes(page, "refill", "word", "message", "view");
  expect(usual.refill.y).toBeLessThan(usual.word.y);
  expect(usual.word.y).toBeLessThan(usual.message.y);
  expect(usual.message.y).toBeLessThan(usual.view.y);

  await press(page, "pause", "prefs");
  await setDisplay(page, { "counts-place": "盤面の下", "score-place": "いちばん上", "meaning-place": "いちばん下" });
  await press(page, "close", "back");
  const check = async () => {
    const now = await boxes(page, "message", "score", "view", "refill", "pause", "word");
    const order = ["message", "score", "view", "refill", "pause", "word"].map((id) => now[id].y);
    expect(order).toEqual([...order].sort((a, b) => a - b));
    expect(await pageOverflow(page)).toEqual([0, 0]);
  };
  await check();
  // 盤面の要素は同じままなので、位置を変えた後もなぞれる
  await makeCat(page);
  await expect(page.locator("#score")).toHaveText("40点");
  await expect(page.locator("#refill")).toHaveText("補充 残り28個");
  await expect(page.locator("#word-count")).toHaveText("1語");
  await ready(page);

  await page.reload();
  await press(page, "resume");
  await ready(page);
  await check();
  await press(page, "pause", "prefs");
  await expect(page.locator("#counts-place").getByLabel("盤面の下", { exact: true })).toBeChecked();
  await press(page, "reset-display", "close", "back");
  expect(await boxes(page, "refill", "word", "message", "view")).toEqual(usual);
});

for (const control of ["なぞる", "置く"])
  for (const [name, choices] of Object.entries({
    上に集める: { "counts-place": "いちばん上", "hand-place": "いちばん上", "score-place": "いちばん上", "meaning-place": "いちばん上" },
    下に集める: { "counts-place": "いちばん下", "hand-place": "いちばん下", "score-place": "いちばん下", "meaning-place": "いちばん下" },
    盤面の上に集める: { "counts-place": "盤面の上", "hand-place": "盤面の上", "score-rows": "2行", "meaning-place": "盤面の上" },
    盤面の下に集める: { "counts-place": "盤面の下", "hand-rows": "2行", "score-place": "盤面の下", "meaning-place": "盤面の下" },
  }))
    test(`${control}で表示を${name}と、どの部品も重ならず、盤面の全体が見える`, async ({ page }) => {
      await page.goto("./");
      await press(page, "open-prefs");
      await setDisplay(page, choices);
      await press(page, "close");
      await setRules(page, { 操作: control, 制限時間: "3分" });
      await begin(page);
      await ready(page);
      const overlaps = await page.locator(".play").evaluate((play) => {
        const parts = [...play.children].map((part) => [part.id || part.tagName, part.getBoundingClientRect()]).sort(([, a], [, b]) => a.top - b.top);
        // 盤面の枠は、縁の分(10px)だけ外へ広げてある
        return parts.slice(1).flatMap(([id, box], index) => (box.top < parts[index][1].bottom - 11 ? [`${parts[index][0]} と ${id}`] : []));
      });
      expect(overlaps).toEqual([]);
      expect(await pageOverflow(page)).toEqual([0, 0]);
      expect(await hiddenBoard(page)).toEqual([0, 0]);
      expect(await tileWidth(page)).toBeGreaterThanOrEqual(26);
    });

test("持ち駒の位置と行の数を選べ、選んだ行に並べて置ける", async ({ page }) => {
  await open(page, { letters: ["ね"], words: ["ねねね"], rules: withoutTiles });
  await press(page, "open-prefs");
  await setDisplay(page, { "hand-place": "盤面の上", "hand-rows": "2行" });
  await press(page, "close");
  await setRules(page, { 操作: "置く" });
  await begin(page);
  const lines = () => page.locator(".hand-tile").evaluateAll((all) => new Set(all.map((one) => one.getBoundingClientRect().top)).size);
  expect(await lines()).toBe(2);
  const { hand, view } = await boxes(page, "hand", "view");
  expect(hand.y + hand.height).toBeLessThanOrEqual(view.y + 12);
  await page.locator(".hand-tile").first().click();
  const { x, y } = await cellPoint(page, 0, 5);
  await page.mouse.click(x, y);
  await expect(page.locator(".tile")).toHaveCount(1);
  await ready(page);

  // 64個を1行にすると、横になぞって見る
  await press(page, "pause", "prefs");
  await setDisplay(page, { "hand-rows": "1行" });
  await press(page, "close", "back", "pause", "to-title");
  await setRules(page, { 手持ち: "64個" });
  await press(page, "start", "yes");
  await expect(page.locator(".hand-tile")).toHaveCount(64);
  expect(await lines()).toBe(1);
  expect(await pageOverflow(page)).toEqual([0, 0]);
  await page.locator(".hand-tile").last().scrollIntoViewIfNeeded();
  await page.locator(".hand-tile").last().click();
  await expect(page.locator(".hand-tile").last()).toHaveClass(/selected/);
});

test("得点と意味の行の数を選ぶと、欄の高さが変わり、画面に収まる", async ({ page }) => {
  await openWithCats(page);
  const before = await boxes(page, "word", "message");
  await press(page, "pause", "prefs");
  await setDisplay(page, { "score-rows": "3行", "meaning-rows": "5行" });
  await press(page, "close", "back");
  const after = await boxes(page, "word", "message");
  expect(before.message.height).toBe(24);
  expect(after.message.height).toBe(72);
  expect(after.word.height).toBe(117);
  expect(await pageOverflow(page)).toEqual([0, 0]);
  await press(page, "pause", "prefs");
  await setDisplay(page, { "meaning-rows": "1行" });
  await press(page, "close", "back");
  expect((await boxes(page, "word")).word.height).toBe(29);
  // つないでいる途中の文字も、1行の欄に収まる
  await hold(page, ...(await findCat(page)));
  const [letters, room] = await page.locator("#word").evaluate((word) => [parseFloat(getComputedStyle(word.querySelector(".spelled")).fontSize), word.clientHeight]);
  expect(letters).toBeLessThanOrEqual(room);
  await page.mouse.up();
});

test("得点と意味は、選んだ時間が過ぎると消え、次の単語でまた出る", async ({ page }) => {
  await page.route("**/dict/meanings.txt*", (route) => route.fulfill({ body: "こねこね こな:こねる\nねこ 猫:動物\n" }));
  await openWithCats(page);
  await press(page, "pause", "prefs");
  await setSeconds(page, "score", 10);
  await setSeconds(page, "meaning", 30);
  await press(page, "close", "back");
  const board = await page.locator("#board").boundingBox();
  await makeCat(page);
  await expect(page.locator("#message")).toHaveText("「ねこ」 +40点");
  await expect(page.locator("#word")).toHaveText("猫: 動物");
  await expect(page.locator("#message")).toHaveText("", { timeout: 2500 });
  await expect(page.locator("#word")).toHaveText("猫: 動物");
  await expect(page.locator("#word")).toHaveText("", { timeout: 4000 });
  expect(await page.locator("#board").boundingBox()).toEqual(board);

  // 消えた後も、次の単語ではまた出る
  await settled(page);
  const tiles = await readTiles(page);
  const next = (path) => (path.length === 4 ? path : tiles.filter((tile) => tile.letter === (path.length % 2 ? "ね" : "こ") && !path.includes(tile) && (!path.length || isNext(tile, path.at(-1)))).map((tile) => next([...path, tile])).find(Boolean));
  const path = next([]);
  await page.mouse.move(path[0].x, path[0].y);
  await page.mouse.down();
  for (const tile of path.slice(1)) await page.mouse.move(tile.x, tile.y, { steps: 5 });
  await page.mouse.up();
  await expect(page.locator("#message")).toHaveText("「こねこね」 +160点");
  await expect(page.locator("#word")).toHaveText("こな: こねる");
});

test("得点と意味の時間を0.1秒ずつ選べ、開き直しても残る。前に秒数で選んだ保存も使える", async ({ page }) => {
  await page.goto("./");
  await press(page, "open-prefs");
  await setSeconds(page, "score", 13);
  await setSeconds(page, "meaning", 299);
  const shown = (name) => page.locator(`#${name}-tenths`).getAttribute("aria-valuetext");
  await press(page, "score-more", "score-more", "score-less", "meaning-more");
  expect([await shown("score"), await shown("meaning")]).toEqual(["1.4秒", "30.0秒"]);
  // 範囲の端では、その先へは動かない
  await expect(page.locator("#meaning-more")).toBeDisabled();
  await page.reload();
  await press(page, "open-prefs");
  expect([await shown("score"), await shown("meaning")]).toEqual(["1.4秒", "30.0秒"]);

  await page.evaluate(() => {
    const name = Object.keys(localStorage).find((key) => key.endsWith("prefs"));
    const prefs = JSON.parse(localStorage[name]);
    prefs.display.score.seconds = 5;
    prefs.display.meaning.seconds = null;
    localStorage[name] = JSON.stringify(prefs);
  });
  await page.reload();
  await press(page, "open-prefs");
  expect(await shown("score")).toBe("5.0秒");
  await expect(page.locator("#meaning-seconds").getByLabel("次の単語まで", { exact: true })).toBeChecked();
  expect(await pageOverflow(page)).toEqual([0, 0]);
});

// 意味の欄に出たものを、替わった時刻と一緒に window.shown に残す
const watchMeaning = (page) =>
  page.evaluate(() => {
    window.shown = [];
    const word = document.querySelector("#word");
    const note = () => {
      const meaning = word.querySelector(".meaning");
      const words = meaning ? meaning.textContent : "(つないでいる途中)";
      if (words !== window.shown.at(-1)?.words) window.shown.push({ words, at: performance.now(), hidden: meaning ? meaning.scrollHeight - meaning.clientHeight : 0 });
    };
    new MutationObserver(note).observe(word, { childList: true, subtree: true, characterData: true });
  });
const sentences = (counts) => Array.from(counts, (count) => `これは猫の説明の${count}番目の文で、読み終わる前に続きへ替わる。`).join("");
const catMeans = (page, words) => page.route("**/dict/meanings.txt*", (route) => route.fulfill({ body: `ねこ 猫:${words}\n` }));

test("収まらない意味は、選んだ時間ごとに続きに切り替わり、最後まで出すと消える", async ({ page }) => {
  const long = sentences("一二三四五六七八九十");
  await catMeans(page, long);
  await openWithCats(page);
  await press(page, "pause", "prefs");
  await setSeconds(page, "meaning", 7);
  await press(page, "close", "back");
  await watchMeaning(page);
  await makeCat(page);
  await page.waitForFunction(() => window.shown.at(-1)?.words === "" && window.shown.length > 2, null, { timeout: 20000 });
  const shown = (await page.evaluate(() => window.shown)).filter(({ words }) => words !== "(つないでいる途中)" && !words.startsWith("作った単語"));
  expect(shown.map(({ words }) => words).join("")).toBe(`猫: ${long}`);
  // どの画面も欄に収まり、文の終わりか読点で切れている
  for (const { words, hidden } of shown.slice(0, -1)) {
    expect(hidden).toBeLessThanOrEqual(0);
    expect(words).toMatch(/[。、]$/);
  }
  const lasting = shown.slice(1).map(({ at }, index) => at - shown[index].at);
  for (const ms of lasting) expect(ms).toBeGreaterThan(600);
  expect(lasting.toSorted((a, b) => a - b)[Math.floor(lasting.length / 2)]).toBeLessThan(1000);
});

test("次の単語まで出すときは、長い意味を先頭からくり返し、つなぐ間は止まり、次の単語で先頭に戻る", async ({ page }) => {
  await catMeans(page, sentences("一二三四五"));
  await page.route("**/config/ui.json*", async (route) => {
    const response = await route.fetch();
    await route.fulfill({ json: { ...(await response.json()), turnMs: 2000 } });
  });
  await openWithCats(page, (rules) => ({ ...rules, allowRepeatedWords: true }));
  const meaning = page.locator("#word .meaning");
  const first = /^猫: /;
  await makeCat(page);
  await expect(meaning).toHaveText(first);
  await ready(page);
  await expect(meaning).not.toHaveText(first);
  // つないでいる間は、時間が進まない
  const cat = await findCat(page);
  const before = await meaning.textContent();
  await hold(page, ...cat);
  await page.waitForTimeout(2200);
  await page.locator("#view").dispatchEvent("pointercancel");
  expect(await meaning.textContent()).toBe(before);
  await page.mouse.up();
  await expect(meaning).not.toHaveText(before);
  // 次の単語では、続きの途中からでも先頭に戻る
  await makeCat(page);
  await expect(meaning).toHaveText(first);
  await ready(page);
  await expect(meaning).not.toHaveText(first);
  await expect(meaning).toHaveText(first, { timeout: 20000 });
});

test("盤面の下に出した得点は、上へ広がり、画面からはみ出さない", async ({ page }) => {
  const ring = { あ: [1, 3], い: [3, 3], う: [2, 4], え: [2, 2], お: [1, 4], か: [3, 2], き: [1, 2], く: [3, 4] };
  const words = ["あんい", "いんあ", "うんえ", "えんう", "おんか", "かんお", "きんく", "くんき"];
  await open(page, { letters: [...Object.keys(ring), "ん"], words, rules: withoutTiles });
  await press(page, "open-prefs");
  await setDisplay(page, { "score-place": "盤面の下", "score-rows": "2行" });
  await press(page, "close");
  await setRules(page, free);
  await begin(page);
  const write = async (letter, [column, row]) => {
    await ready(page);
    const { x, y } = await cellPoint(page, column, row);
    await page.mouse.click(x, y);
    await page.locator(".key", { hasText: letter }).click();
    await page.locator("#confirm").click();
  };
  for (const [letter, at] of Object.entries(ring)) await write(letter, at);
  await write("ん", [2, 3]);
  const made = page.locator("#message .made");
  await expect(page.locator("#message")).toHaveClass(/unfolded/);
  await ready(page);
  for (const word of words) await expect(made).toContainText(`「${word}」 +90点`);
  const [opened, room] = [await made.boundingBox(), await page.locator("#message").boundingBox()];
  expect(opened.y + opened.height).toBeLessThanOrEqual(room.y + room.height + 1);
  await page.locator("#word").click();
  // 畳むと、選んだ2行になる
  expect((await made.boundingBox()).height).toBe(48);
  expect(await pageOverflow(page)).toEqual([0, 0]);
});

test("ずらすマスに置くと駒が矢印の向きにずれ、仕掛けのマスは開き直しても残る", async ({ page }) => {
  await open(page, { letters: ["ね"], words: ["ねねねねねねねね"], rules: withoutTiles });
  await setRules(page, { 操作: "置く", 駒の補充: "なし", ずらすマス: "あり", 回すマス: "あり" });
  await expect(page.locator("#summary")).toContainText("ずらすマス あり / 回すマス あり");
  await begin(page);
  await ready(page);
  await expect(page.locator(".cell .warp")).not.toHaveCount(0);
  await expect(page.locator(".warp-clockwise")).not.toHaveCount(0);

  const sign = page.locator(".warp-right").first();
  const from = await sign.boundingBox();
  await page.mouse.click(from.x + from.width / 2, from.y + from.height / 2);
  await page.locator(".key", { hasText: "ね" }).click();
  await page.locator("#confirm").click();
  await ready(page);
  await settled(page);
  // 置いた行がマスごと右へ1マスずれる。右端からはみ出れば、盤面が1列広がる
  const [tile] = await readTiles(page);
  const board = await page.locator("#board").boundingBox();
  const columns = await page.locator("#board").evaluate((element) => Number(getComputedStyle(element).getPropertyValue("--columns")));
  const size = board.width / columns;
  const cell = Math.floor((tile.x - board.x) / size);
  expect(cell).toBe(tile.column);
  await expect(page.locator(".cell")).toHaveCount(30);
  const signs = () => page.locator(".warp").evaluateAll((found) => found.map((one) => one.className));
  const before = await signs();
  await page.reload();
  await page.locator("#resume").click();
  await ready(page);
  expect(await signs()).toEqual(before);
});
