// 決め方は tools/readings.mjs にある。
//
// このファイルは output/Tools.Readings/ に写されるので、そこからも届く道筋で書く
import { nounReadings } from "../../tools/readings.mjs";

export const nounReadingsImpl = (source, tiles, texts) => nounReadings(source, tiles, texts).map(({ word }) => word);
