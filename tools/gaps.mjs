// 意味のない語を探して、書いた意味を入れる。元の辞書がなくても、リポジトリのファイルだけで動く。
// 使い方:
//   npm run gaps -- count                    意味のない語の数を数える
//   npm run gaps -- list [始めの読み] [数]   意味のない語を並べる。省くと tools/settings.json の gaps の値を使う
//   npm run gaps -- blank [japanese|katakana] 意味のない語を全部、表計算でも開けるタブ区切りで出す
//   npm run gaps -- add <下書き> ...         下書きの意味を確かめて、dict/ のファイルと公開用の一覧に入れる
//   npm run gaps -- sync                     dict/ に手で書いた意味を、公開用の一覧に写す
//
// 出てくるファイル:
//   dict/meanings.txt、loanwords.txt、japanese.txt  手で書いた意味。先に挙げたものほど優先する
//   public/dict/meanings.txt                        ゲームが読む一覧。1行が「読み 書き方:意味/書き方:意味」で、
//                                                   意味がなければ「読み 書き方/書き方」
//   下書き                                          1行が「書き方=意味」。始めが # の行は読み飛ばす
//
// 全部を作り直す tools/meanings.mjs は、大きな辞書のファイルが5つ要る。意味を足すだけなら、こちらで足りる。
import { readFile, writeFile } from "node:fs/promises";

const json = async (path) => JSON.parse(await readFile(path, "utf8"));
// 空の行と、# で始まる説明の行を除いた、行の一覧
const rows = async (path) => (await readFile(path, "utf8")).split("\n").filter((line) => line && !line.startsWith("#"));

const settings = (await json("tools/settings.json")).gaps;
const source = await json("dict/meanings.json");
const { wordList, meaningList } = await json("public/config/dictionary.json");
const publicPath = `public/${meaningList}`;

// ------------------------------------------------------------ 行の読み書き

// 「読み 書き方:意味/書き方」を、読みと、書き方ごとの { form, meaning } に分ける。
// 意味の中には「/」と「:」を書かない決まりなので、記号で切るだけでよい
function parse(line) {
  const space = line.indexOf(" ");
  const items = line
    .slice(space + 1)
    .split("/")
    .map((item) => {
      const colon = item.indexOf(":");
      return colon < 0 ? { form: item } : { form: item.slice(0, colon), meaning: item.slice(colon + 1) };
    });
  return { word: line.slice(0, space), items };
}

const isBlank = ({ items }) => items.every(({ meaning }) => meaning === undefined);

// 漢字かひらがなが1つでも入る書き方があれば「日本語の語」、なければ「カタカナの語」とみなす(「AI」なども後のほうに入る)
const kinds = {
  japanese: ({ items }) => items.some(({ form }) => /[\p{Script=Han}\p{Script=Hiragana}]/u.test(form)),
  katakana: (entry) => !kinds.japanese(entry),
};

// 読み → 行。一覧の順番は文字コード順なので、「<」で比べれば前後が分かる
const published = new Map((await rows(publicPath)).map((line) => [parse(line).word, line]));
const blanks = [...published.values()].map(parse).filter(isBlank);

const show = ({ word, items }) => `${word} ${items.map(({ form }) => form).join("/")}`;

// ------------------------------------------------------------------ 命令

function count() {
  const japanese = blanks.filter(kinds.japanese);
  const rest = japanese.filter(({ word }) => word >= settings.from).length;
  console.log(`一覧の語 ${published.size}、意味のない語 ${blanks.length}`);
  console.log(`  日本語の語 ${japanese.length} (「${settings.from}」から後の、まだ見ていない語 ${rest}、見たうえで空けた語 ${japanese.length - rest})`);
  console.log(`  カタカナの語 ${blanks.length - japanese.length}`);
}

function list(from = settings.from, size = settings.count) {
  const waiting = blanks.filter(kinds.japanese).filter(({ word }) => word >= from);
  const [shown, next] = [waiting.slice(0, Number(size)), waiting[Number(size)]];
  for (const entry of shown) console.log(show(entry));
  // 始めが # の行は、下書きに貼ってしまっても読み飛ばされる
  console.log(next ? `# 次は ${next.word} から。残り ${waiting.length - shown.length}語` : "# これで終わり");
}

function blank(kind = "japanese") {
  if (!(kind in kinds)) throw new Error(`種類は ${Object.keys(kinds).join(" か ")} で書いてください`);
  console.log("読み\t書き方");
  for (const { word, items } of blanks.filter(kinds[kind])) console.log(`${word}\t${items.map(({ form }) => form).join("、")}`);
}

// 下書きの1行の「書き方」に「<読み>」を付けると、その読みにだけ使う。
// 「台頭」が「たいとう」と「だいがしら」で違うように、同じ書き方でも、読みで意味の変わる語があるため
const keyOf = (form, word) => (word ? `${form}<${word}>` : form);

// 下書きを読んで、書き方 → 意味 の対応を作る。おかしな行は、直す人が一度に見られるよう、全部を problems に集める
async function readDrafts(paths, problems) {
  const drafts = new Map();
  for (const path of paths)
    for (const line of await rows(path)) {
      const equal = line.indexOf("=");
      const key = line.slice(0, equal);
      // 一覧の意味には、終わりの「。」を付けない
      const meaning = line.slice(equal + 1).replace(/。$/, "");
      const wrong = (reason) => problems.push(`${reason}: ${line}`);
      if (equal < 1 || !meaning) wrong("「書き方=意味」の形でない");
      if (/[/:@|=<>]/.test(meaning)) wrong("意味に、区切りの記号がある");
      if (source.avoid.some((phrase) => meaning.includes(phrase))) wrong("意味に、避ける言葉がある");
      if (meaning.length > settings.longest) wrong(`意味が ${settings.longest}文字より長い`);
      if (drafts.has(key) && drafts.get(key) !== meaning) wrong("同じ書き方に、別の意味がある(「書き方<読み>=意味」で分ける)");
      drafts.set(key, meaning);
    }
  return drafts;
}

async function add(...paths) {
  if (paths.length === 0) throw new Error("下書きのファイルの場所を書いてください");
  const problems = [];
  const drafts = await readDrafts(paths, problems);

  // 書き方 → 意味を入れた読みの一覧。使われなかった下書きと、2つ以上の読みに入ったものを知らせるために覚えておく
  const used = new Map([...drafts.keys()].map((key) => [key, []]));
  const added = new Map();
  for (const { word, items } of blanks) {
    const explained = items.flatMap(({ form }) => {
      const key = [keyOf(form, word), keyOf(form)].find((one) => drafts.has(one));
      if (!key) return [];
      used.get(key).push(word);
      return [`${form}:${drafts.get(key)}`];
    });
    // 書き方が2つあって片方にしか意味がなければ、意味のあるほうだけを残す
    if (explained.length > 0) added.set(word, `${word} ${explained.slice(0, source.maxForms).join("/")}`);
  }
  for (const [key, words] of used) if (words.length === 0) problems.push(`意味のない語の中に、この書き方がない: ${key}`);

  // 1つでもおかしければ、何も書き換えずに終える
  if (problems.length > 0) throw new Error(`${problems.length}件を直してください\n${problems.join("\n")}`);

  for (const [key, words] of used) if (words.length > 1) console.log(`2つ以上の読みに入れた: ${key}(${words.join("、")})`);

  // 日本語の語とカタカナの語は、別のファイルに入れる。どちらに入れるかは、書き方の文字で決まる
  for (const [kind, path] of Object.entries(settings.targets)) {
    const lines = blanks.filter((entry) => added.has(entry.word) && kinds[kind](entry)).map(({ word }) => added.get(word));
    if (lines.length > 0) await insert(path, lines);
  }
  await sync();
}

// 手で書いた意味のファイルに行を足す。ファイルの始めの説明を残して、読みの順に並べ直す
async function insert(path, lines) {
  const text = await readFile(path, "utf8");
  const header = text.split("\n").filter((line) => line.startsWith("#"));
  const body = [...(await rows(path)), ...lines];
  body.sort((one, other) => (parse(one).word < parse(other).word ? -1 : 1));
  await writeFile(path, `${[...header, ...body].join("\n")}\n`);
  console.log(`${path} に ${lines.length}語を足した`);
}

// 手で書いた意味を、公開用の一覧に写す。tools/meanings.mjs も手で書いた行をそのまま使うので、結果は同じになる。
// 手で書いた行を消したときは、元の行が分からないので戻せない。そのときは git で前の行を探すか、全部を作り直す
async function sync() {
  const words = await rows(`public/${wordList}`);
  const known = new Set(words);
  const handwritten = new Map();
  for (const path of source.handwritten)
    for (const line of await rows(path)) {
      const { word } = parse(line);
      if (!known.has(word)) throw new Error(`${path} に、単語の一覧にない読みがあります: ${line}`);
      if (!handwritten.has(word)) handwritten.set(word, line);
    }
  const lines = words.map((word) => handwritten.get(word) ?? published.get(word)).filter(Boolean);
  const changed = lines.filter((line) => published.get(parse(line).word) !== line).length;
  await writeFile(publicPath, `${lines.join("\n")}\n`);
  console.log(`${publicPath} の ${changed}行を直した`);
}

const commands = { count, list, blank, add, sync };
const [name, ...rest] = process.argv.slice(2);
try {
  if (!(name in commands)) throw new Error(`命令は ${Object.keys(commands).join("、")} のどれかを書いてください`);
  await commands[name](...rest);
} catch (error) {
  // 書き間違いの知らせは、プログラムの場所を出さずに、文だけを見せる
  console.error(error.message);
  process.exitCode = 1;
}
