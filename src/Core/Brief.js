// 単語の意味を、決まった手順で短くする計算。
//
// 言い換えはせず、元の文の一部を省くだけにする。省くと違う意味になる所は残す。
// 始めの1文だけにし、かっこの中の補足、原語や名前の由来、「である」のような結びを省く。

// かっこの中の補足と、その前後の空白。入れ子は1重まで
const aside = /\s*[（(]((?:[^（）()]|[（(][^（）()]*[）)])*)[）)]\s*/g;
// 省くと意味が変わる補足: 例外、打ち消し、「少し（も）」のように前の語に続くもの
const needed = /除|限|ない|なく|せず|以外|ただし|但し|のみ|だけ|^(?:に|も|で|と|な|の|は|を|が|た|る|れる|する|した|して|せる)$/;
// 始めに断ってある読み
const spoken = /^[（(][ぁ-ゖァ-ヺー、,・／\s]+[）)]\s*/;
// 始めのかっこ。「（水中を泳ぐ）魚の群れ」のように後の文に続くものは、かっこだけを外す
const leading = /^[（(]([^（）()]*[ぁ-ん])[）)]\s*/;
// 後の文に続かない、読み、書き方、使われ方、由来、例の断り
const remark = /^[ぁ-ゖ]+[\s、,]|^(?:又は|または)|以下|[：:「【]|打ち?消し|用い|用法|用字|(?:とも|から|より|まれ|など)$/;
// 別の呼び名だけを言う始まり
const alias = /^[^、「」]{1,20}とも(?:呼ばれる?|よばれる?|呼び|呼ぶ|いい|いう|言い|言う|称され|書き)、/;
// 原語や名前の由来だけの文
const origin = /^[^「」、]{0,12}(?:語|学名|人名|地名|商標|名前|者の名)(?:の|で)?[^、]*(?:から|より)$/;
// 略す前の形や、分野だけの文。これだけでは分かりにくいので、短ければ次の文も残す
const bare = /(?:の略|の略称|の略語|の用語)$/;
const extra = /^(?:また|または|特に|とくに|別名|旧称|学名|記号|対義|転じて|代名詞|もとは|元は|名は|[^、]*(?:とも|参照|季語))/;
const together = 40;
// 文の結び。「すること」の「こと」は残す
const closing = /(?:(?<=[^ぁ-ん]|など|たち|もの)のこと(?:である|をいう|を言う|を指す|をさす)?|である|であった|をいう|を言う|を指す|をさす|、?という意味(?:の言葉)?)$/;
// 「、またはその状態」のような、付け足した2つ目の意味
const second = /(?<=.{6})、?(?:また|または|あるいは|もしくは|および|及び)、?(?:その|それらの)[^、をにがで]{1,12}$/;
// 長い文は、始めの「〇〇の一種で、」までにする。何の仲間か分からなくなる言葉のときは、切らない
const long = 45;
const kind = /^([^、]{4,}(?<!分類|類型|概念|特性|名称|形態|項目|考え|説|方式|単語|用語|言葉)(?:の一つ|の一種|のひとつ|の1つ|の1種|の総称))(?:で|であり|であって)、(?!かつ|その中)/;

// 「」やかっこの中の「。」では切らずに、文に分ける
function sentences(text) {
  const found = [];
  let depth = 0;
  let from = 0;
  for (let at = 0; at < text.length; at++) {
    if ("「『（(".includes(text[at])) depth++;
    else if ("」』）)".includes(text[at])) depth = Math.max(0, depth - 1);
    else if (text[at] === "。" && depth === 0) {
      found.push(text.slice(from, at));
      from = at + 1;
    }
  }
  return [...found, text.slice(from)].map((one) => one.trim()).filter((one) => one !== "");
}

// 読みを比べるための形。カタカナをひらがなに、小さい文字を大きい文字にする
const sound = (text) =>
  text
    .replace(/[ァ-ヶ]/g, (letter) => String.fromCharCode(letter.charCodeAt(0) - 0x60))
    .replace(/[ぁぃぅぇぉっゃゅょゎ]/g, (letter) => String.fromCharCode(letter.charCodeAt(0) + 1));

// one の終わりの2文字以上が、next の始めと同じか。「（人が）人が集まること」のかっこを外すと、くり返しになる
const overlaps = (one, next) => [...one].some((_, at) => at < one.length - 1 && next.startsWith(one.slice(at)));

// word はその語の読み。「豚」の「ぶた。偶蹄目…」のように、読みをくり返すだけの文は使わない
export const briefImpl = (word, meaning) => {
  const plain = meaning
    .replace(spoken, "")
    .replace(leading, (whole, inside, at, all) => (remark.test(inside) ? "" : overlaps(inside, all.slice(whole.length)) ? whole : inside))
    .replace(aside, (whole, inside) => (needed.test(inside) ? whole : ""))
    .trim();
  const said = sentences(plain);
  const at = said.findIndex((one) => !origin.test(one) && sound(one) !== sound(word));
  if (at < 0) return meaning;
  const next = said[at + 1];
  const first = said[at].replace(alias, "");
  const family = first.length > long ? first.match(kind) : null;
  const short = family ? family[1] : first.replace(closing, "").replace(second, "") || first;
  if (next === undefined) return short;
  // 例外を断る文は、いつも残す
  if (/^(?:ただし|但し)/.test(next)) return `${first}。${next}`;
  const more = bare.test(first) && !origin.test(next) && !extra.test(next) && first.length + next.length <= together;
  return more ? `${short}。${next}` : short;
};
