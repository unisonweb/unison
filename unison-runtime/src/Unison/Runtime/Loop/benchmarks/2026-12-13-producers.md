# The lowering by producers

Both benchmark transcripts with the lowering by producers (`IR/Producer.hs`, now the default) and
with the old one alone (`UNISON_LOOP_PRODUCERS=off`), optimized build, Apple M6, JIT on and off. Picoseconds
per element, the lower of the runs (JIT on: two or three; off: one or two). The levels transcript's
producer columns include the rewrite that takes a Boolean of the enclosing block as true in a loop's
block where the loop having a slot implies it (`holding`, `IR/Rewrite.hs`).

## [loop-levels-benchmarks.md](../../../../../../unison-src/transcripts-manual/loop-levels-benchmarks.md)

| Pipeline | Producers, on | Old, on | Producers, off | Old, off |
| --- | --- | --- | --- | --- |
| matrix times vector, the vector read at the column | 92 | 92 | 514 | 508 |
| matrix times vector, both loops (across) | 93 | 93 | 508 | 505 |
| matrix times vector, rows a flatMap of their numbers | 93 | 94 | 512 | 514 |
| a new array of the matrix | 482 | 483 | 485 | 491 |
| a new array of the matrix flattened | 498 | 501 | 486 | 491 |
| floats summed: each row's sum, summed | 73 | 73 | 271 | 273 |
| floats summed: flattened | 257 | 260 | 255 | 258 |
| Nats summed: each row's sum, summed | 94 | 93 | 277 | 272 |
| Nats summed: flattened | 90 | 94 | 269 | 268 |
| a scan of each row, summed (Nats) | 241 | 241 | 505 | 501 |
| a scan of the matrix flattened, summed (Nats) | 485 | 486 | 505 | 500 |
| a scan by Float.+ of the matrix flattened, summed | 458 | 474 | 467 | 476 |
| a scanLeft by Float.+ of the matrix flattened, folded | 457 | 472 | 2,454 | 2,476 |
| a fold of the matrix flattened | 844 | 842 | 1,046 | 1,067 |
| index of the matrix flattened, summed | 11 | 11 | 529 | 530 |
| the matrix flattened, times an array (zipWith), summed: floats | 584 | 623 | 623 | 588 |
| the matrix flattened, times an array (zipWith), summed: Nats | 230 | 230 | 648 | 682 |
| two flattened loops of different rows (zipWith), summed: floats | 855 | 746 | 873 | 780 |
| two flattened loops of different rows (zipWith), summed: Nats | 874 | 770 | 949 | 851 |
| the matrix flattened and an array (alignWith), summed: Nats | 835 | 749 | 2,237 | 2,182 |
| a reduce of pairs of each row, reduced | 167 | 169 | 15,692 | 16,181 |
| a reduce of pairs along the matrix flattened | 17,137 | 17,140 | 16,882 | 17,370 |
| a takeThrough along the matrix flattened that never passes, folded | 886 | 885 | 2,170 | 2,157 |
| three levels flattened twice, summed: floats | 415 | 416 | 429 | 428 |
| three levels flattened twice, summed: Nats | 83 | 84 | 600 | 600 |
| three levels: each sum, summed: floats | 83 | 84 | 598 | 596 |
| a fold of three levels flattened twice | 879 | 876 | 1,130 | 1,162 |
| rows with no last slot, flattened, a million slots to the cut, folded | 385 | 679 | 2,404 | 2,001 |
| Optional values of the matrix flattened, somes, summed: Nats | 1,331 | 1,361 | 6,402 | 6,311 |
| the least element of the matrix flattened and its place (reduce of an Optional pair) | 34,543 | 32,624 | 35,899 | 33,260 |
| the least element of each row and its place, the least of those | 376 | 378 | 35,794 | 32,923 |
| a scanLeft with an Either running value along the matrix flattened, summed | 3,516 | 3,523 | 23,364 | 22,222 |
| Optional values of two flattened loops of different rows, somes, summed | 2,037 | 1,922 | 7,882 | 7,654 |

## [loop-readme-benchmarks.md](../../../../../../unison-src/transcripts-manual/loop-readme-benchmarks.md)

(Before the `holding` rewrite, which no row of it is changed by.)

| Example | Producers, on | Old, on | Producers, off | Old, off |
| --- | --- | --- | --- | --- |
| range | 14 | 14 | 125 | 129 |
| expand | 195 | 193 | 1,149 | 1,146 |
| read | 101 | 100 | 64 | 62 |
| gather | 586 | 588 | 1,082 | 1,100 |
| search | 7,742 | 7,749 | 7,818 | 7,802 |
| map | 105 | 105 | 332 | 330 |
| mapCollect | 347 | 355 | 520 | 531 |
| filter | 456 | 458 | 2,027 | 2,031 |
| somes | 1,360 | 1,377 | 6,154 | 6,154 |
| takeThrough | 217 | 218 | 1,157 | 1,169 |
| scan | 388 | 395 | 429 | 419 |
| scanLeft | 307 | 308 | 4,256 | 4,208 |
| dot | 129 | 129 | 252 | 252 |
| dotShorter | 129 | 129 | 253 | 254 |
| zipRows | 223 | 224 | 1,327 | 1,436 |
| align | 131 | 130 | 254 | 256 |
| alignLonger | 887 | 887 | 4,392 | 3,991 |
| orElse | 357 | 357 | 3,447 | 3,474 |
| exact | 129 | 129 | 254 | 253 |
| reduce | 65 | 65 | 71 | 71 |
| reduceRows | 187 | 187 | 1,099 | 1,092 |
| fold | 146 | 150 | 2,129 | 2,160 |
| foldText | 323,236 | 323,494 | 303,951 | 307,079 |
| generic | 514,033 | 515,548 | 489,284 | 494,028 |
| centered | 474 | 482 | 870 | 1,001 |
| expandWith | 52 | 52 | 574 | 572 |
| filterCollect | 795 | 809 | 1,795 | 1,817 |
| into | 138 | 138 | 314 | 325 |
| histogram | 1,108 | 1,113 | 1,170 | 1,165 |
| twoResults | 623 | 622 | 1,875 | 1,883 |
| simpleExample | 281 | 282 | 3,511 | 3,516 |
| mean | 98 | 100 | 461 | 588 |
| slidingMean | 353 | 362 | 2,771 | 2,745 |
| csr | 2,697 | 2,731 | 4,145 | 3,710 |
| minIndex | 401 | 403 | 32,626 | 33,838 |

## What is different

- Rows with no last slot, flattened and cut: 385 against 679 with the JIT on.
- Two flattened loops of different rows: 855 and 874 against 746 and 770 with the JIT on. Each step of
  the stepping block (a run of the two rows' overlap, about 1,500 for a million slots) costs some
  350 ns, interpreted, against 230 ps an element of the same zip of rows of one length; the producers'
  step is a few statements longer. Compiling stepping blocks is what is next.
- With the JIT off, the same rows are within 12% (873 against 780) after `holding`, from 1,280:
  the gate of each element of the run, which its slots imply, was a select in the loop.
- A reduce along a flattened loop whose running value is more than one word (an Optional pair:
  34,543; pairs: 17,137) is the interpreter's in both: the JIT compiles a total carried from row
  to row only if it is one fold or scanLeft.
- The rest is within the noise of the runs.
