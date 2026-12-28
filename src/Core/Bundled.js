// 組み込みのデータ。ビルドで中に入るので、通信に失敗しても使える。
//
// このファイルは output/Core.Bundled/ に写されるので、そこからも届く道筋で書く
import constants from "../../src/constants.json" with { type: "json" };
import files from "../../src/files.json" with { type: "json" };
import limits from "../../src/limits.json" with { type: "json" };
import messages from "../../src/messages.json" with { type: "json" };

export { constants, files, limits, messages };
