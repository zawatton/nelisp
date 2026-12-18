# guicensus1 GUI 時間 census（2026-12-18）

実装変更はない。r150 pin の固定バイナリ・dump を使用した。**native 化が必須の関数や、その実測改善量をこの census だけから断定することはできない。** 下表の占有時間と関数順位を、次の compiler/evalcost 測定の候補とする。

## 比較対象と測定範囲

- GNU は PATH の **GNU Emacs 31.1 / PGTK**。`GDK_BACKEND=x11` で Xvfb に接続した。GNU 純 Xlib ビルドはインストールされていない。したがって GNU/Xlib と同速か、という結論は未検証。NeLisp は XCB (`window-system=x`)、NeLisp の PGTK frontend は利用できず、測定していない。
- 最終採用走行は全モードとも同じ専用 **Xvfb :94**, 1024×768×24、GLX 無効。GLX 有効では NVIDIA/DRM 初期化が `munmap_chunk(): invalid pointer` で終了した。サンドボックス外の試行は承認系で拒否されたが、GLX 無効のサンドボックス内実行は成功した。先行の :97/:98/:96/:95 走行は採用していない。他セッションには接続していない。
- CPU の初回2秒観測: 22=100%, 23=3.0%, 24=0.0%, 26=0.5% busy。GUI は24、Xvfb は26、driver は24/26に固定。各プロセスは仮想メモリ8 GiB以下。ビルドなし、GUIは1プロセスずつ。
- `-Q`、HOME/TMPDIR は tree 内 `.lane-tmp`。所有者設定・geo-tree・所有者のGUIファイルは使っていない。合成ファイルは各2,000行。Elisp は短い setq、Org は10行に1見出しと強調・リンク。SKKはロードせず、許容された代替として `(insert "日本語")` を測定した。
- フォント DejaVu Sans Mono 12、frame 80×36。GNU body は80×34、NeLisp は初期80×34、その後おおむね80×33。chrome実装差により本文行数は完全一致しない。default `-Q` mode line は変更していない。
- それぞれ3回warm-up後、15回の中央値。全675測定（9シナリオ×5モード×15）。モード順は GNU → NeLisp無トレース → trace → profile → foreign-call probe。同一サーバーだが交互ペアではないため、時間経過による負荷変動を含む。
- F6 に合成dispatcherを割り当て、対象コマンド関数を呼び、`redisplay t` が戻るまでを内部wall時間とした。これは通常の x/C-v/M-> の keymap探索・interactive spec 自体を測っていない。外部ACK値は xdotool起動前から完了ファイルの検出までで、subprocess/pollの費用を含む。**画面提示完了の時刻は検証していない。** dispatcher後の通常event-loopの追加paintも内部値には含まれない。
- 大ジャンプは毎回、逆端へ戻し redisplay してから計測。splitは反復のための delete-other-windows も時間内に含む。モードラインは `set-buffer-modified-p` を反転し `force-mode-line-update t`。状態を変えない単なるforceの予備走行は採用していない。
- 完了通知は `write-region ... silent`。NeLispログには出力先の echo メッセージが現れる。通知は内部計時の後だが、次フレームのecho状態や外部ACKには影響し得る。trace出力も同じI/Oを使うため、trace内訳を無トレース値に比例換算しない。

## 無トレースの比較（ms / operation）

| 操作 | GNU31.1 PGTK/X11 | NeLisp XCB | 差 | NeLisp IQR | GNU外部ACK | NeLisp外部ACK |
|---|---:|---:|---:|---:|---:|---:|
| Elisp self-insert | 1.883 | 13.757 | 11.874 | 2.085 | 4.861 | 19.728 |
| Org self-insert + font-lock | 3.270 | 19.170 | 15.900 | 2.797 | 6.870 | 28.805 |
| next-line | 0.428 | 13.839 | 13.411 | 1.924 | 4.132 | 25.417 |
| scroll-up-command (C-v相当) | 5.542 | 65.661 | 60.119 | 1.384 | 9.595 | 75.231 |
| M-> 相当 | 2.120 | 49.876 | 47.756 | 1.765 | 4.784 | 67.340 |
| M-< 相当 | 1.515 | 65.660 | 64.145 | 1.252 | 4.428 | 86.717 |
| split-window + other-window | 10.757 | 75.488 | 64.731 | 3.011 | 14.201 | 88.824 |
| 日本語3文字 insert | 2.000 | 32.653 | 30.653 | 1.257 | 4.919 | 45.797 |
| default mode line の modified 表示更新 | 9.592 | 19.284 | 9.692 | 0.643 | 12.474 | 42.822 |

## NeLisp trace 内訳（ms / operation）

既存 `NELISP_REDISPLAY_TRACE`、`NELISP_GUI_TIMING`、emacs-redisplay と Pango frontend の spans を使用。各operationのBEGIN/ENDに入ったレコードのみ採用。splitの共通paint fieldsは1回だけ数え、window別mode_evalだけ合計した。

| 操作 | wall | command | matrix※ | rows | mode line | paint残り | GC全体 | other | foreign別走行 |
|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| Elisp self-insert | 70.720 | 1.269 | 22.253 | 7.786 | 0.000 | 18.418 | 0.000 | 16.892 | 0.644 |
| Org self-insert + font-lock | 91.537 | 6.360 | 22.050 | 2.286 | 0.000 | 24.365 | 0.000 | 34.116 | 0.575 |
| next-line | 96.944 | 0.278 | 16.982 | 0.000 | 0.667 | 24.066 | 0.000 | 55.563 | 0.175 |
| scroll-up-command (C-v相当) | 183.243 | 0.188 | 84.564 | 40.712 | 5.264 | 15.684 | 0.000 | 40.092 | 3.853 |
| M-> 相当 | 114.859 | 5.489 | 45.554 | 4.680 | 2.603 | 11.797 | 0.000 | 31.334 | 1.323 |
| M-< 相当 | 85.415 | 3.219 | 43.763 | 4.778 | 2.614 | 8.102 | 0.000 | 22.310 | 1.428 |
| split-window + other-window | 99.090 | 1.279 | 36.289 | 4.608 | 5.019 | 26.715 | 0.000 | 24.957 | 6.208 |
| 日本語3文字 insert | 50.459 | 0.785 | 17.689 | 2.618 | 0.000 | 7.884 | 0.000 | 21.464 | 1.190 |
| default mode line の modified 表示更新 | 38.453 | 0.028 | 6.782 | 0.000 | 2.737 | 5.981 | 0.000 | 23.055 | 0.244 |

※ matrix は既存matrix_msから各windowのmode_eval_msを除いたもの。mode line = mode_eval + mode_paint。paint残り = paint_ms − matrix_ms − text_rows_ms − mode_paint_ms（chrome、fringes、flush等を含む）。other = 内部wall − command − paint_ms（frontend前後・trace I/O等）。**paint_ms は matrix を含む包括時間**なので別加算しない。各列は独立の中央値であり、中央値の合計はwallと一致するとは限らない。

GCはgc-elapsed差分の全体値で、他spanにも含まれるoverlay。GC列を再加算しない。foreignは別走行で nl-ffi-call / ptr-call の外側呼出しだけを計時した合計。Pango/Cairo/XCBのforeign境界を含むが、wrapper・apply・時計の費用も含み、library別分離はしていない。foreignはcommand/matrix/paintと重複し、上表の合計には加えない。無トレースへの比率換算もしない。

prior handoff の所有者設定における mode line約14ms、rebuild約6ms、paint約8ms、frame_other約4.6msは、今回の `-Q`/合成入力へ転用していない。plain-string leaf約50µsという主張も今回の単独leaf benchmarkでは再測定していない。

## native-compilation 候補の順位

以下は既存activation profilerの **自己時間 / 15キー** が大きいGUI Lisp関数を、最大自己時間順に並べたもの。短縮量の比較実験は行っていない。表示値はprofile負荷を含む占有時間であり、無トレースでそのmsを節約できるという予測ではない。① evaluator費用と②関数本体の費用をこのプロファイラだけで分離できないため、②にも①が混在する。

| 順位 | 関数 | live tier | 最大scenario | profile自己時間 ms/key | 所有分類 | 実測短縮量 |
|---:|---|---|---|---:|---|---|
| 1 | `emacs-redisplay--ml-constant-strings` | bytecode | insert-elisp | 10.670 | ②（①混在） | 未測定 |
| 2 | `emacs-redisplay--measure-pixel-font` | bytecode | jump-end | 10.518 | ②（①混在） | 未測定 |
| 3 | `emacs-redisplay--row-hash` | bytecode | jump-end | 8.215 | ②（①混在） | 未測定 |
| 4 | `nelisp-gui-xcb-call` | bytecode | jump-start | 7.774 | ②（①混在） | 未測定 |
| 5 | `emacs-redisplay--token-rows` | bytecode | jump-end | 6.912 | ②（①混在） | 未測定 |
| 6 | `emacs-redisplay--glyph-list-vector` | bytecode | jump-end | 6.897 | ②（①混在） | 未測定 |
| 7 | `emacs-redisplay--plain-ascii-tokens` | bytecode | jump-end | 4.446 | ②（①混在） | 未測定 |
| 8 | `nelisp-gui-pango--row-runs` | bytecode | scroll-up | 4.285 | ②（①混在） | 未測定 |
| 9 | `emacs-redisplay--bidi-levels-for-glyphs` | bytecode | jump-end | 2.281 | ②（①混在） | 未測定 |
| 10 | `emacs-redisplay--remember-visible-text-faces` | bytecode | jump-end | 2.002 | ②（①混在） | 未測定 |
| 11 | `emacs-redisplay--ascii-glyph-vector-p` | bytecode | jump-end | 1.820 | ②（①混在） | 未測定 |
| 12 | `emacs-redisplay--redisplay-window-rebuild` | bytecode | jump-end | 1.457 | ②（①混在） | 未測定 |
| 13 | `nelisp-gui-pango--paint-frame` | bytecode | jump-end | 1.426 | ②（①混在） | 未測定 |
| 14 | `emacs-redisplay--fill-row` | bytecode | jump-end | 1.234 | ②（①混在） | 未測定 |
| 15 | `emacs-redisplay--standard-buffer-p` | bytecode | jump-start | 0.978 | ②（①混在） | 未測定 |

① **generic evaluator / evalcost1**: 上記 bytecode/tree/FX 関数の実行費用、および引数・型検査・等価比較等の呼出し費用。すでにnativeなtype-ofやtagged-object primitiveの自己時間も現れるので、関数名だけを見て新native追加の対象にはしない。独立した①のmsは未測定。

② **GUI Lisp / general compiler**: 上表。共有compiler/compall/natcostによる昇格候補で、専用の手書きnativeを要求する証拠ではない。matrix/rows/paintの包括spanと関数自己時間を加算して候補の総節約量を作らない。

③ **shared native kit primitive**: 今回、新しいkit wordが必要と判定できたものは0。foreign境界の計測費用は上表に記録済みだが、既存native呼出しを高速化した改善量は未測定。nkit1 catalogの nk-text（nl_gb_dec / nl_gb_leads / nl_gb_c2b / nl_gb_substring等）、nk-chars、nk-allocを参照した。今回の結果から重複実装やGUI専用m5_*を正当化しない。catalog自体もcandidate集でありAPI保証ではない。

新規・変更native word: **なし**。利用共有helper・再利用性の変更: **なし**。Lisp runtime / GUI / compilerの修正、再ビルドはしていない。

## 関数別 top 15 と tier

組み込み `nelisp--profiler-control` を使用（統計samplerではなくactivation profiler）。各scenarioに対し15キーの別走行。F8 start〜F9 stopには入力待ち、loopの追加paint、jumpの位置戻しも入るため、その自己時間を内部wall表と足し合わせない。`nl-nanosleep` はidle waitであり、native昇格候補から除外する。

tierは `$S/tiertool/tools/ai/selfgate/tier-map.el` のlive callable分類を使用。subrはnative primitive、bytecodeはbytecode、treeはtree。FX VMは実際に別tierなので **fx-vm（非native）** と明記した。profile自身がsubrをtree等と記録する場合があり、profile.tsvに両分類を保存した。tier-mapはGUI frontendをrequireしbuffer warm-upした独立dump snapshotで、GUI中の全lazy provider遷移を証明しない。

### Elisp self-insert

profiler: dropped_calls=11333 / recorded_calls=1481239, dropped_edges=0, accounting=853.0ms, elapsed=2375.3ms。取りこぼしがあるため厳密な全体割合ではない。

| 関数 | tier | 自己 ms/key | 包括 ms/key |
|---|---|---:|---:|
| `emacs-redisplay--ml-constant-strings` | bytecode | 10.670 | 10.776 |
| `type-of` | native | 1.399 | 1.535 |
| `emacs-redisplay--measure-pixel-font` | bytecode | 1.378 | 2.491 |
| `nl-nanosleep` | native | 1.355 | 1.355 |
| `nelisp-gui-xcb-call` | bytecode | 1.105 | 2.439 |
| `nelisp--tp-build-range` | native | 1.051 | 8.607 |
| `ptr-call` | native | 0.954 | 0.954 |
| `nelisp-gui-pango--paint-frame` | bytecode | 0.776 | 48.429 |
| `equal` | native | 0.730 | 0.730 |
| `boundp` | native | 0.717 | 0.718 |
| `nelisp--tp-copy-clipped` | native | 0.698 | 3.446 |
| `memq` | native | 0.627 | 0.648 |
| `fboundp` | native | 0.618 | 0.618 |
| `nelisp--tp-node` | native | 0.580 | 0.887 |
| `cdr` | native | 0.578 | 0.578 |

### Org self-insert + font-lock

profiler: dropped_calls=9349 / recorded_calls=1504350, dropped_edges=0, accounting=829.2ms, elapsed=2103.8ms。取りこぼしがあるため厳密な全体割合ではない。

| 関数 | tier | 自己 ms/key | 包括 ms/key |
|---|---|---:|---:|
| `nelisp--tp-build-range` | native | 2.397 | 23.858 |
| `nelisp--tp-copy-clipped` | native | 1.541 | 7.673 |
| `nelisp--tp-node` | native | 1.342 | 2.086 |
| `emacs-redisplay--measure-pixel-font` | bytecode | 0.982 | 1.896 |
| `nelisp-gui-xcb-call` | bytecode | 0.826 | 1.927 |
| `ptr-call` | native | 0.817 | 0.817 |
| `type-of` | native | 0.802 | 0.884 |
| `boundp` | native | 0.617 | 0.618 |
| `*` | native | 0.614 | 0.614 |
| `equal` | native | 0.607 | 0.607 |
| `nelisp-gui-pango--paint-frame` | bytecode | 0.590 | 28.105 |
| `nelisp--tp-list` | native | 0.572 | 0.580 |
| `nelisp--tp-fix` | native | 0.550 | 0.550 |
| `nelisp--display-table-ascii-plain-p` | fx-vm | 0.513 | 2.242 |
| `vector` | native | 0.495 | 0.495 |

### next-line

profiler: dropped_calls=7464 / recorded_calls=1607601, dropped_edges=0, accounting=892.1ms, elapsed=2258.6ms。取りこぼしがあるため厳密な全体割合ではない。

| 関数 | tier | 自己 ms/key | 包括 ms/key |
|---|---|---:|---:|
| `nelisp--tp-build-range` | native | 3.869 | 41.592 |
| `nelisp--tp-copy-clipped` | native | 2.465 | 12.330 |
| `nelisp--tp-node` | native | 2.194 | 3.467 |
| `nl-nanosleep` | native | 1.645 | 1.645 |
| `*` | native | 1.017 | 1.017 |
| `nelisp--tp-list` | native | 0.937 | 0.951 |
| `emacs-redisplay--measure-pixel-font` | bytecode | 0.871 | 1.505 |
| `nelisp--tp-fix` | native | 0.864 | 0.864 |
| `vector` | native | 0.783 | 0.784 |
| `nelisp-gui-xcb-call` | bytecode | 0.641 | 1.201 |
| `nreverse` | native | 0.634 | 0.634 |
| `boundp` | native | 0.601 | 0.601 |
| `nelisp--display-table-ascii-plain-p` | fx-vm | 0.537 | 2.377 |
| `equal` | native | 0.481 | 0.521 |
| `copy-sequence` | native | 0.445 | 0.685 |

### scroll-up-command (C-v相当)

profiler: dropped_calls=147857 / recorded_calls=4373151, dropped_edges=0, accounting=2348.9ms, elapsed=6013.4ms。取りこぼしがあるため厳密な全体割合ではない。

| 関数 | tier | 自己 ms/key | 包括 ms/key |
|---|---|---:|---:|
| `type-of` | native | 6.928 | 6.928 |
| `nelisp--tp-build-range` | native | 5.688 | 63.924 |
| `nelisp-gui-xcb-call` | bytecode | 4.942 | 9.352 |
| `nelisp-gui-pango--row-runs` | bytecode | 4.285 | 9.614 |
| `emacs-redisplay--measure-pixel-font` | bytecode | 4.007 | 6.925 |
| `emacs-redisplay--row-hash` | bytecode | 3.933 | 6.848 |
| `nelisp--tp-copy-clipped` | native | 3.459 | 17.535 |
| `equal` | native | 3.163 | 3.163 |
| `nelisp--tp-node` | native | 3.135 | 4.944 |
| `ptr-call` | native | 2.704 | 2.704 |
| `emacs-redisplay--glyph-list-vector` | bytecode | 2.490 | 3.778 |
| `emacs-redisplay--token-rows` | bytecode | 2.480 | 8.757 |
| `cl--position` | fx-vm | 2.130 | 3.590 |
| `*` | native | 1.625 | 1.625 |
| `emacs-redisplay--plain-ascii-tokens` | bytecode | 1.571 | 7.967 |

### M-> 相当

profiler: dropped_calls=63689 / recorded_calls=8332662, dropped_edges=0, accounting=4530.6ms, elapsed=11538.4ms。取りこぼしがあるため厳密な全体割合ではない。

| 関数 | tier | 自己 ms/key | 包括 ms/key |
|---|---|---:|---:|
| `nelisp--tp-copy-clipped` | native | 18.581 | 53.652 |
| `nelisp--tp-build-range` | native | 14.154 | 169.171 |
| `type-of` | native | 10.810 | 10.810 |
| `emacs-redisplay--measure-pixel-font` | bytecode | 10.518 | 18.369 |
| `emacs-redisplay--row-hash` | bytecode | 8.215 | 14.462 |
| `nelisp--tp-node` | native | 7.618 | 12.174 |
| `emacs-redisplay--token-rows` | bytecode | 6.912 | 24.525 |
| `emacs-redisplay--glyph-list-vector` | bytecode | 6.897 | 10.505 |
| `nelisp-gui-xcb-call` | bytecode | 6.363 | 11.375 |
| `cl--position` | fx-vm | 4.544 | 7.603 |
| `emacs-redisplay--plain-ascii-tokens` | bytecode | 4.446 | 22.716 |
| `*` | native | 4.050 | 4.050 |
| `gethash` | native | 3.827 | 5.381 |
| `nelisp--tp-list` | native | 3.417 | 3.445 |
| `memq` | native | 3.347 | 3.347 |

### M-< 相当

profiler: dropped_calls=71328 / recorded_calls=9129442, dropped_edges=0, accounting=4903.9ms, elapsed=12620.0ms。取りこぼしがあるため厳密な全体割合ではない。

| 関数 | tier | 自己 ms/key | 包括 ms/key |
|---|---|---:|---:|
| `nelisp--tp-copy-clipped` | native | 19.988 | 58.557 |
| `nelisp--tp-build-range` | native | 15.189 | 188.683 |
| `nelisp--write-stdout-bytes` | native | 13.876 | 13.876 |
| `emacs-redisplay--measure-pixel-font` | bytecode | 9.791 | 17.054 |
| `type-of` | native | 9.084 | 9.084 |
| `nelisp--tp-node` | native | 8.357 | 13.728 |
| `nelisp-gui-xcb-call` | bytecode | 7.774 | 13.090 |
| `emacs-redisplay--token-rows` | bytecode | 6.560 | 22.895 |
| `emacs-redisplay--glyph-list-vector` | bytecode | 6.553 | 9.754 |
| `emacs-redisplay--row-hash` | bytecode | 5.930 | 10.369 |
| `*` | native | 4.627 | 4.627 |
| `cl--position` | fx-vm | 4.521 | 7.355 |
| `nelisp--tp-list` | native | 4.262 | 4.289 |
| `emacs-redisplay--plain-ascii-tokens` | bytecode | 4.239 | 21.315 |
| `gethash` | native | 4.059 | 5.229 |

### split-window + other-window

profiler: dropped_calls=21631 / recorded_calls=5020127, dropped_edges=0, accounting=2757.5ms, elapsed=7108.3ms。取りこぼしがあるため厳密な全体割合ではない。

| 関数 | tier | 自己 ms/key | 包括 ms/key |
|---|---|---:|---:|
| `nelisp--tp-build-range` | native | 10.074 | 123.679 |
| `nelisp--tp-copy-clipped` | native | 7.167 | 32.163 |
| `nelisp-gui-xcb-call` | bytecode | 6.197 | 13.331 |
| `nelisp--tp-node` | native | 5.542 | 8.708 |
| `ptr-call` | native | 4.620 | 4.620 |
| `type-of` | native | 4.054 | 4.115 |
| `emacs-redisplay--measure-pixel-font` | bytecode | 3.877 | 6.739 |
| `nl-nanosleep` | native | 3.250 | 3.250 |
| `nelisp--tp-list` | native | 2.912 | 2.929 |
| `*` | native | 2.657 | 2.657 |
| `emacs-redisplay--token-rows` | bytecode | 2.427 | 8.433 |
| `emacs-redisplay--row-hash` | bytecode | 2.419 | 4.213 |
| `emacs-redisplay--glyph-list-vector` | bytecode | 2.374 | 3.576 |
| `nelisp--tp-fix` | native | 2.246 | 2.246 |
| `equal` | native | 2.156 | 2.263 |

### 日本語3文字 insert

profiler: dropped_calls=21889 / recorded_calls=3284538, dropped_edges=0, accounting=1791.0ms, elapsed=4454.2ms。取りこぼしがあるため厳密な全体割合ではない。

| 関数 | tier | 自己 ms/key | 包括 ms/key |
|---|---|---:|---:|
| `nelisp--tp-build-range` | native | 9.730 | 119.796 |
| `nelisp--tp-copy-clipped` | native | 6.254 | 30.323 |
| `nelisp--tp-node` | native | 5.248 | 8.348 |
| `*` | native | 2.508 | 2.508 |
| `nelisp--tp-list` | native | 2.306 | 2.309 |
| `nelisp--tp-fix` | native | 2.155 | 2.155 |
| `vector` | native | 1.962 | 1.962 |
| `type-of` | native | 1.806 | 2.029 |
| `nelisp-gui-xcb-call` | bytecode | 1.625 | 3.303 |
| `nreverse` | native | 1.325 | 1.325 |
| `emacs-redisplay--measure-pixel-font` | bytecode | 1.303 | 2.935 |
| `ptr-call` | native | 1.070 | 1.070 |
| `emacs-redisplay--remember-visible-text-faces` | bytecode | 1.063 | 1.780 |
| `copy-sequence` | native | 1.023 | 1.146 |
| `emacs-redisplay--make-glyph` | bytecode | 0.900 | 1.872 |

### default mode line の modified 表示更新

profiler: dropped_calls=14495 / recorded_calls=3137458, dropped_edges=0, accounting=1718.8ms, elapsed=4516.6ms。取りこぼしがあるため厳密な全体割合ではない。

| 関数 | tier | 自己 ms/key | 包括 ms/key |
|---|---|---:|---:|
| `nelisp--tp-build-range` | native | 8.900 | 110.656 |
| `ptr-call` | native | 7.402 | 7.402 |
| `nelisp-gui-xcb-call` | bytecode | 7.216 | 17.435 |
| `nelisp--tp-copy-clipped` | native | 5.849 | 28.385 |
| `nelisp--tp-node` | native | 4.876 | 7.961 |
| `*` | native | 2.463 | 2.463 |
| `nelisp--tp-list` | native | 2.259 | 2.268 |
| `nl-nanosleep` | native | 2.031 | 2.031 |
| `vector` | native | 1.986 | 1.986 |
| `nelisp--tp-fix` | native | 1.986 | 1.986 |
| `equal` | native | 1.866 | 1.866 |
| `nreverse` | native | 1.344 | 1.344 |
| `float` | native | 1.039 | 1.039 |
| `emacs-redisplay--measure-pixel-font` | bytecode | 0.929 | 1.614 |
| `copy-sequence` | native | 0.903 | 1.108 |

## 証跡・再現・検証

- census.tsv: 各中央値。samples.tsv: 全675キーの内部wall/command/redisplay/GC/point/外部ACK。trace-components.tsv: 各キーの派生spanとbranch。paired-trace.trace.gz: 生trace。profile.tsv: 全関数の自己・包括時間、live tier/provider、profileのtier。profile-metadata.json: profilerの欠落・accounting。manifest.json: pin、fixture、probe、tier tool、catalogのSHA256。
- 再現: repository rootから `ulimit -v 8388608`、`taskset -c 24,26 python3 docs/census/guicensus1/reproduce.py > .lane-tmp/guicensus1-replay.log 2>&1`。CPU空きは実行前に再確認すること。scriptは未使用の94〜98から専用Xvfbを選び、終了時に自身のGUI/Xvfbだけ停止する。合成入力と出力は `.lane-tmp/guicensus1-replay`。通常X11のsocket/lockはXvfbが自動作成するが、調査用artifactを /tmp には置かない。
- 検証: 各モード各scenarioが15測定、計675行であること、trace BEGIN/ENDとキー番号の対応、splitの共通paint fieldsの一致、TSVの式と内部command+redisplay=wall、Python構文、Elisp括弧、git diff --checkを確認。pinのbinary/dump SHA256はr150pinと一致。
- census/evidence以外のtracked実行コードを変更していないため、mutation target行なし。gate mutation、full self-gate、parity、SKK/init/anvil統合テストは再実行していない。元binaryの合格を新たに保証する報告ではない。
- 追加token消費は概算2〜3万（既存system/contextを除く、厳密カウンタなし）。主な消費先はGUI起動障害・GNU PGTK差・計測ハーネスとspan重複の調査。実行ログと全profileをcontextへ流さず、artifactに保存した。

残る不足: GNU純Xlibとの比較、通常キーdispatchから画面提示までの厳密latency、library別foreign分離、profiler欠落のない自己時間、native化前後の実測改善量。これらを満たした完全な因果的native化計画としては扱わない。
