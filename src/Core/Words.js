// 盤面から単語を探す、繰り返しの多い計算。CPU が1手ごとに何万回も使うので、JavaScript で書いて速くする。
//
// 盤面は letterAt(列, 段) で読む。駒のない所と盤面の外は空の文字列になる。
// tree は Core.Dictionary の木を返す関数で、木の根の節は 0。読む向き steps は Core.Words が渡す。

// pos からその向きに、途切れるか most 個になるまで並んだ文字を返す関数。
// 逆向きにも読む設定では同じ所を2度使うので、1度読んだら覚えておく
const runs = (letterAt, pos, most) => {
  const known = [];
  return (column, row) => {
    const key = (column + 1) * 3 + row + 1;
    if (known[key] === undefined) {
      const letters = [];
      for (let n = 1; n <= most; n++) {
        const letter = letterAt(pos.column + column * n, pos.row + row * n);
        if (letter === "") break;
        letters.push(letter);
      }
      known[key] = letters;
    }
    return known[key];
  };
};

// 1つの駒から8方向へ、辞書の語の続きになる間だけ伸ばす深さ優先探索。
// 見つけた順(短いものが先、列と段の小さい隣が先)に並べる
export const searchImpl = (tree, range, accept, letterAt, start) => {
  const { follow, isWord, goesOn } = tree();
  const found = [];
  const path = [];
  const extend = (before, prefix, column, row) => {
    const letter = letterAt(column, row);
    if (letter === "") return;
    const node = follow(before, letter);
    if (node < 0) return;
    for (const passed of path) if (passed.column === column && passed.row === row) return;
    const word = prefix + letter;
    path.push({ column, row });
    if (path.length >= range.min && isWord(node) && accept(word)) found.push({ word, path: path.slice() });
    // 枝のない節からは伸ばさない
    if (path.length < range.max && goesOn(node))
      for (let x = column - 1; x <= column + 1; x++)
        for (let y = row - 1; y <= row + 1; y++) if (x !== column || y !== row) extend(node, word, x, y);
    path.pop();
  };
  extend(0, "", start.column, start.row);
  return found;
};

// step の向きに進むと、along は1マスごとに1ずつ増え、across は変わらない。
// 斜めでは1マス進むと内積が2増えるので、割って1にそろえる
const along = (pos, { column, row }) => (pos.column * column + pos.row * row) / (column * column + row * row);
const across = (pos, { column, row }) => pos.row * column - pos.column * row;

// cells のどれかを通る、辞書にある単語と、そのマス。
// steps の向きごとに、段(縦なら列)の小さい順、始まりの早い順、短い順に並べる
export const linesImpl = (tree, range, steps, letterAt, cells) => {
  const { follow, isWord } = tree();
  const found = [];
  for (const step of steps) {
    const { column, row } = step;
    const lines = new Map();
    for (const pos of cells) {
      if (letterAt(pos.column, pos.row) === "") continue;
      const line = across(pos, step);
      if (!lines.has(line)) lines.set(line, []);
      lines.get(line).push(pos);
    }
    for (const line of [...lines.keys()].sort((a, b) => a - b)) {
      const touched = lines.get(line).sort((a, b) => along(a, step) - along(b, step));
      const base = touched[0];
      // base から n マス進んだ所。文字は1度だけ読む
      const at = (n) => ({ column: base.column + column * n, row: base.row + row * n });
      const letters = new Map();
      const read = (n) => {
        let letter = letters.get(n);
        if (letter === undefined) letters.set(n, (letter = letterAt(base.column + column * n, base.row + row * n)));
        return letter;
      };
      // 次に調べる始まりの位置。同じ始まりを2度調べない
      let next = 1 - range.max;
      for (const pos of touched) {
        const here = along(pos, step) - along(base, step);
        let start = here;
        while (start > next && start > here - range.max + 1 && read(start - 1) !== "") start--;
        for (; start <= here; start++) {
          let node = 0;
          for (let length = 1; length <= range.max; length++) {
            const letter = read(start + length - 1);
            node = letter === "" ? -1 : follow(node, letter);
            if (node < 0) break;
            // pos か、その手前から始めたので、pos まで届けば cells を含む
            if (start + length > here && length >= range.min && isWord(node)) {
              const path = Array.from({ length }, (_, n) => at(start + n));
              found.push({ word: path.map((_, n) => read(start + n)).join(""), path, step });
            }
          }
        }
        next = here + 1;
      }
    }
  }
  return found;
};

// 一度に成り立つ並びを選ぶ。連鎖で多くの駒がずれると、並びは何百にもなる。
// 並べる順は linesImpl と同じで、長いものを先にする。ways は、読む向きのすべて
export const togetherImpl = (ways, lines) => {
  const located = lines.map((line) => {
    const { path, step } = line;
    const way = ways.findIndex((one) => one.column === step.column && one.row === step.row);
    return { line, way, track: across(path[0], step), start: along(path[0], step), length: path.length };
  });
  located.sort((a, b) => b.length - a.length || a.way - b.way || a.track - b.track || a.start - b.start);
  const words = new Set();
  // 向きと直線ごとの、選んだ並び。駒を共有するのは、同じ直線の上の並びだけ
  const taken = new Map();
  return located
    .filter(({ line, way, track, start, length }) => {
      const key = `${way} ${track}`;
      const others = taken.get(key) ?? [];
      if (words.has(line.word) || others.some((one) => start < one.start + one.length && one.start < start + length)) return false;
      words.add(line.word);
      taken.set(key, [...others, { start, length }]);
      return true;
    })
    .map(({ line }) => line);
};

// pos に letter を置いたときに、そこを通る単語。周りを読むのは、letter を渡す前の1度だけ
export const spelledImpl = (tree, range, steps, letterAt, pos) => {
  const { follow, isWord } = tree();
  // 単語の始め方ごとの、letter の手前までの節と文字、後に続く文字
  const starts = [];
  const reach = runs(letterAt, pos, range.max - 1);
  for (const { column, row } of steps) {
    const after = reach(column, row);
    const before = reach(-column, -row);
    for (let length = Math.max(0, range.min - 1 - after.length); length <= before.length; length++) {
      let node = 0;
      let word = "";
      for (let n = length - 1; n >= 0 && node >= 0; n--) {
        node = follow(node, before[n]);
        word += before[n];
      }
      if (node >= 0) starts.push({ node, word, length, after });
    }
  }
  return (letter) => {
    const found = [];
    for (const { node: before, word: prefix, length: count, after } of starts) {
      let node = follow(before, letter);
      let word = prefix + letter;
      for (let length = count + 1, n = 0; node >= 0; length++, n++) {
        if (length >= range.min && isWord(node)) found.push(word);
        if (length >= range.max || n >= after.length) break;
        node = follow(node, after[n]);
        word += after[n];
      }
    }
    return found;
  };
};

// pos に letter を置いたときに、続きを置けば単語になりうる並びの長さ。向きごとの長さを足したもの
export const growingImpl = (tree, steps, letterAt, vacant, pos) => {
  const { follow } = tree();
  const lines = [];
  const reach = runs(letterAt, pos, Infinity);
  for (const { column, row } of steps) {
    const after = reach(column, row);
    const before = reach(-column, -row);
    const length = before.length + 1 + after.length;
    const next = { column: pos.column + column * (after.length + 1), row: pos.row + row * (after.length + 1) };
    if (length < 2 || !vacant(next)) continue;
    let node = 0;
    for (let n = before.length - 1; n >= 0 && node >= 0; n--) node = follow(node, before[n]);
    if (node >= 0) lines.push({ node, after, length });
  }
  return (letter) => {
    let sum = 0;
    for (const { node: before, after, length } of lines) {
      let node = follow(before, letter);
      for (let n = 0; n < after.length && node >= 0; n++) node = follow(node, after[n]);
      if (node >= 0) sum += length;
    }
    return sum;
  };
};
