// 約10万語の一覧を調べる、繰り返しの多い計算。1手ごとに何千回も呼ばれるので、JavaScript で書いて速くする。
//
// 文字列の < は、PureScript の比べ方と同じ文字コード順になる。

// 並べ替え済みの list の中で、word 以上になる最初の位置
export const lowerBoundImpl = (list, word) => {
  let low = 0;
  let high = list.length;
  while (low < high) {
    const middle = (low + high) >>> 1;
    if (list[middle] < word) low = middle + 1;
    else high = middle;
  }
  return low;
};

// 並べ替え済みの list を、1文字進むごとに枝分かれする木にする。1つの節が「ここまでの文字で始まる語」を表す。
//
// 探すたびに文字列をつないで二分探索する代わりに、節の番号だけを進めればよいので、ずっと速い。
// 節には浅い順に番号を付ける。同じ節から出る枝は番号が続き、文字コードの小さい順に並ぶ。
//
// - units: 節に入る枝の文字コード
// - first: 最初の枝の節。次の節の first の手前までが、その節の枝
// - ends: その節で終わる語があれば 1
const grow = (list) => {
  const size = list.reduce((sum, word) => sum + word.length, 1);
  const units = new Uint16Array(size);
  const first = new Int32Array(size + 1);
  const ends = new Uint8Array(size);
  // 節ごとの、当てはまる語の範囲と、そこまでの文字数
  const low = new Int32Array(size);
  const high = new Int32Array(size);
  const depth = new Int32Array(size);
  high[0] = list.length;
  let count = 1;
  for (let node = 0; node < count; node++) {
    const at = depth[node];
    const stop = high[node];
    let n = low[node];
    first[node] = count;
    // ちょうどここで終わる語は、範囲の先頭にしかない
    if (n < stop && list[n].length === at) {
      ends[node] = 1;
      n++;
    }
    while (n < stop) {
      const unit = list[n].charCodeAt(at);
      units[count] = unit;
      depth[count] = at + 1;
      low[count] = n;
      while (n < stop && list[n].charCodeAt(at) === unit) n++;
      high[count] = n;
      count++;
    }
  }
  first[count] = count;
  return walker(units.slice(0, count), first.slice(0, count + 1), ends.slice(0, count));
};

// 根と、その枝の先の節は、枝が多く、最もよく通る。文字コードから次の節をすぐに引ける表にしておく。
// 文字の種類が多く、表が大きくなりすぎるときは作らない(枝を二分探索する)
const denseSpan = 1024;
const shortcut = (units, first) => {
  let least = 0xffff;
  let most = 0;
  for (let node = 1; node < units.length; node++) {
    least = Math.min(least, units[node]);
    most = Math.max(most, units[node]);
  }
  const span = most - least + 1;
  const nodes = span > 0 && span <= denseSpan ? first[1] : 0;
  const next = new Int32Array(nodes * span).fill(-1);
  for (let node = 0; node < nodes; node++)
    for (let branch = first[node]; branch < first[node + 1]; branch++) next[node * span + units[branch] - least] = branch;
  return { nodes, least, span, next };
};

// 木と、そのたどり方。根は 0
const walker = (units, first, ends) => {
  const { nodes, least, span, next } = shortcut(units, first);
  // unit の枝の先の節。枝がなければ -1
  const branch = (node, unit) => {
    if (node < nodes) return unit >= least && unit < least + span ? next[node * span + unit - least] : -1;
    const stop = first[node + 1];
    let low = first[node];
    let high = stop;
    while (low < high) {
      const middle = (low + high) >>> 1;
      if (units[middle] < unit) low = middle + 1;
      else high = middle;
    }
    return low < stop && units[low] === unit ? low : -1;
  };
  return {
    // その節で終わる語があるか
    isWord: (node) => ends[node] === 1,
    // その節から、さらに続く語があるか
    goesOn: (node) => first[node] < first[node + 1],
    // 節から letter の分だけ進んだ節。そう続く語がなければ -1
    follow: (from, letter) => {
      let node = from;
      for (let n = 0; n < letter.length && node >= 0; n++) node = branch(node, letter.charCodeAt(n));
      return node;
    },
  };
};

// 木は大きいので、初めて使うときに1度だけ作る
export const treeOf = (list) => {
  let tree = null;
  return () => (tree ??= grow(list));
};

export const primeImpl = (tree) => () => void tree();

export const containsImpl = (tree, word) => {
  const { follow, isWord } = tree();
  const node = follow(0, word);
  return node >= 0 && isWord(node);
};

export const hasPrefixImpl = (tree, word) => tree().follow(0, word) >= 0;

// 前の行以下になっている、最初の行の位置。正しく並んでいれば -1
export const firstDescent = (list) => {
  for (let n = 1; n < list.length; n++) if (list[n - 1] >= list[n]) return n;
  return -1;
};

// 出てくる文字を、重複なしで並べたもの。UTF-16 で2つに分かれる文字は、分かれたまま並ぶ
export const distinctUnits = (source) => {
  const seen = new Uint8Array(0x10000);
  for (let n = 0; n < source.length; n++) seen[source.charCodeAt(n)] = 1;
  const units = [];
  seen.forEach((found, code) => found && units.push(String.fromCharCode(code)));
  return units;
};

// 条件に合う語だけの一覧
export const onlyImpl = (keep, list) => list.filter((word, index) => keep(index, word));

// 文字数。UTF-16 で2つに分かれる文字も1文字と数える
export const letterCount = (word) => {
  let count = word.length;
  for (let n = 1; n < word.length; n++) {
    const before = word.charCodeAt(n - 1);
    const after = word.charCodeAt(n);
    if (before >= 0xd800 && before <= 0xdbff && after >= 0xdc00 && after <= 0xdfff) count--;
  }
  return count;
};
