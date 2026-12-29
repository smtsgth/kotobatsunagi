// SudachiDict の CSV から、名詞の読みを取り出す。単語の一覧(Tools.Dict)と意味の一覧(tools/meanings.mjs)で
// 同じ読みを使うよう、読みの決め方はここにだけ書く。
// PureScript からは src/Tools/Readings.purs で使う。
//
// ゲームでは小さい「っゃゅょ」と大きい「つやゆよ」を別の駒にするので、読みでも区別する。辞書には、
// 小さい文字を大きく書く古い書き方(「キヤツプ」)や、語の途中の形(「数学」の「スウガッ」)も
// 入っているので、次のように直す。
//   1. dict/source.json の readings に書いた見出しは、そこに書いた読みにする
//   2. 代表の書き方がかなで、読みと「っゃゅょ」の大小だけが違えば、代表の書き方に合わせる(「キヤツプ」は「キャップ」)
//   3. 小さい文字で始まる読みと、「っ」で終わる途中の形は除く
//   4. 同じ語に、大小だけが違う読みがいくつもあれば、小さいほうだけにする(「けつこん」と「けっこん」なら「けっこん」)

// カタカナをひらがなに直す。文字コードでは、カタカナはひらがなの 0x60 後ろに同じ順で並ぶ
export const hiragana = (text) => text.replace(/[ァ-ヶ]/g, (letter) => String.fromCharCode(letter.charCodeAt(0) - 0x60));

const katakana = (text) => text.replace(/[ぁ-ゖ]/g, (letter) => String.fromCharCode(letter.charCodeAt(0) + 0x60));

const isKana = (text) => /^[ぁ-ゖァ-ヺー・]+$/.test(text);

// texts は CSV の中身。返すものの word は、駒にない小さい文字(ぁぃぅぇぉゎ)を大きい文字に直した、ひらがなの読み。
// spoken は、ぁぃぅぇぉゎ も残したカタカナの読み
export const nounReadings = (source, { small, enlarge }, texts) => {
  const spelled = (kana) => [...hiragana(kana)].map((letter) => enlarge[letter] ?? letter);
  const large = (letter) => small[letter] ?? letter;
  const inverse = Object.fromEntries(Object.entries(small).map(([from, to]) => [to, from]));
  const given = new Map(Object.entries(source.readings));

  // 代表の書き方と、大小だけが違う所を、代表の書き方に合わせる
  const fitted = (word, normal) => {
    if (!isKana(normal)) return word;
    const model = spelled(normal.replace(/[ー・]/g, ""));
    if (model.length !== word.length) return word;
    return word.map((letter, index) => (large(letter) === large(model[index]) ? model[index] : letter));
  };

  const found = [];
  // 大小の区別をなくした読みと、代表の書き方 → その読みの全部
  const variants = new Map();
  for (const text of texts)
    for (const line of text.split("\n")) {
      const fields = line.split(",");
      if ([source.category, source.kind].some(({ column, value }) => fields[column] !== value)) continue;
      const form = fields[source.formColumn];
      const normal = fields[source.normalFormColumn];
      const said = given.get(form) ?? fields[source.readingColumn];
      const word = given.has(form) ? spelled(said) : fitted(spelled(said), normal);
      if (word[0] in small) continue;
      if (word.at(-1) === "っ" && !/[っッ]$/.test(normal)) continue;
      const key = `${word.map(large).join("")} ${normal}`;
      variants.set(key, (variants.get(key) ?? new Set()).add(word.join("")));
      // 辞書の読みの「っゃゅょ」の大小だけを、直した読みに合わせる。ほかの小さい文字は残す
      const spoken = [...said].map((letter, index) => (large(word[index]) in inverse ? katakana(word[index]) : letter)).join("");
      found.push({ word: word.join(""), form, normal, spoken, key, fields });
    }

  // 大きい文字の所だけが違い、そこが小さい、別の読みがあるか
  const outdated = ({ word, form, key }) => {
    if (given.has(form)) return false;
    const letters = [...word];
    return [...variants.get(key)].some(
      (other) => other !== word && [...other].every((letter, index) => letter === letters[index] || letter in small),
    );
  };
  return found.filter((one) => !outdated(one)).map(({ key, ...one }) => one);
};
