# slowcensus1 — r150 日常操作の時間内訳

2026-12-18。基点 `dde45ee19`。31/31 行を両実装で測定し、元の比率の 0.5–2 倍に入ったのは 17 行。ソース変更なし。今回の fixture に対する census であり、元ハーネスの再現を保証しない。

**計測上の制限：要求された「互いに重ならない subsystem 別 inclusive 時間」は、この既存プロファイラから正確には復元できない。** 表(a)は観測された self 時間のコード所在による分類で、inclusive な呼び出し元への再配賦ではない。各行の public 関数の inclusive 実測値を別表に残した。内部 GC と evaluator の処理は呼び出し元に含まれるため、その独立割合は NA。GC/alloc 列は明示的に観測できた allocation 関数だけの下限相当である。数値を満たすための推測配分はしていない。

## 実行条件と再現性

全実行の cwd はこの worktree。実行ファイルと dump は r150 pin と SHA-256 が一致した。GNU は 31.1、`--batch -Q`、HOME と XDG と TMPDIR は `.lane-tmp` 内。NeLisp は同じ HOME、`NELISP_HOME=$PWD`、`NELISP_GNU_LISP=$PWD/vendor/emacs-lisp` で dump reinit 後に同じハーネスをロードした。所有者の init/config は読み込まない。ただし baked runtime の定義集合は GNU -Q と同一ではない。orderless-empty の候補は GNU 3180、NeLisp 3772 であり、この母集団差を含む比較である。

CPU 12 を taskset で固定。開始前の 1 秒差分では CPU 12/13/17 が idle 100%、14 は 99%、16 は 0%。禁止 CPU は使っていない。各子プロセスは address-space 8 GiB、watchdog 150 秒。build、自己 gate、integration、mutation、parity suite は実行していない。単一の測定ジョブのみ実行し、/tmp は使用していない。初期 MemAvailable は約 35.6 GiB。

通常時間は同一プロセスで setup→明示 GC→操作を 3 回行った中央値。profile は独立したプロセスで操作を測定外に一度実行し、setup をやり直して明示 GC 後の 1 回を記録する。変更系 fixture は setup で戻す。これは warm provider/cache の比較であり、初回起動や package load の費用を含めない。SKK は中央値が辞書ロード後なので profile も辞書ロード後に揃えた。cold profile は `.lane-tmp/cold-profile` に隔離した。

subr.el は `/usr/local/share/emacs/31.1/lisp/subr.el.gz` の展開コピー、argparse.py は system Python stdlib のコピー。Org は 150 親 + 150 子の 300 headings、TODO・タグ・予定日を含む約 20 KB。SKK は UTF-8 の sorted jisyo 86,034 bytes、候補「仮名」を両実装で照合。500 個の `.el` ファイル、150 defuns の small.el、300 行変更の synthetic Git repo を生成。追加 package は orderless 1.2、vertico、ddskk、magit と依存ライブラリを `.lane-tmp/packages` へコピーし、そのライブラリだけをロード。外部 package の .elc は無く、source load と runtime の実 tier を観測した。既存 baked .elc は 383 個。

操作の詳細：orderless-forw は全 3000 候補が `forward-command-NNNN`。font-subr は先頭 200 行、jit-subr は 500 文字ずつ 5 chunks。font-org/python は全 buffer。comment/uncomment と Lisp indent は subr.el の先頭 3000 行、Python indent は全 argparse.py。re-search は全 subr.el を走査。string-match は 20000 文字列 × 12 patterns。Org agenda は 2026-12-18 起点 7 日、tags は work。flymake-start は開始関数の戻りまでで、非同期診断の完了時間ではない。scroll は window-start を末尾へ置いて 20 回実行する batch window の測定であり、GUI redisplay は測っていない。

| artifact | SHA-256 |
|---|---|
| target/nelisp | 6bb1e11b9475d9b04eb17629b21016ee031148afc39b82fa4021d6e477c73a2d |
| build/nemacs-runtime.dump | 463805345ff1bd01b333859164c4ebe29cb210f6cbeb8bef68ced2aac2e0932e |
| .lane-tmp/rows.el | a2298c3c2c3d13664437525a97c4369d2d6e2dbfce14ea58448982f332a2f589 |
| .lane-tmp/subr.el | a51d2fb5d52749133cc95904d24aaceb6887a591b0f6c07ee255c1e876d20b96 |
| .lane-tmp/argparse.py | 536e65df75b5dae9d11d0fec05cb1faee86b41cf9fba4e7f2c3f54dbd7405488 |
| .lane-tmp/gen.org | a286c1f5d9f41b3a77ae33ed0f80a5247d30765e66931be36adbd1b7e048f2de |
| .lane-tmp/SKK-JISYO | c6dd8b87966e63af47cdf27af2f2d94f3bc7761548e978b08842f8b3c47e4c5f |

追加 package の全 source SHA は `.lane-tmp/package-sha256.json`。生データは `ROW.ENGINE.out/.err/.json`、warm native profile は `ROW.raw`。profile の renderer は同じ tree の `tools/dev/nelisp-profiler.py`。

## (a) 行別の時間・比率・self 時間分類 (%)

再現 YES は比率だけの判定であり、絶対時間・候補集合・意味的同一性の証明ではない。表の百分率は instrumentation overhead を除いた recorded self 時間を分母にする。regexp は matcher、Lisp backtracker、native 適用可否の検査、match-data 等を含む。syntax は構文解析、buffer は文字・text properties・marker、symbols は補完・obarray、eval は観測された special forms/dispatch/binding、alloc は観測された明示 allocation、display は command/window、IO は process/file、other は未分類・共通の算術/list 操作と未命名 activation。

| row | NeLisp ms | GNU ms | ratio | lead ratio | 再現 | rx | syntax | buffer | symbols | eval* | alloc* | display | IO | other |
|---|---|---|---|---|---|---|---|---|---|---|---|---|---|---|
| completion-files | 19.45 | 0.67 | 29.01 | 125.00 | NO | 30.68 | 0.00 | 0.01 | 1.70 | 20.64 | 0.39 | 0.00 | 7.19 | 39.37 |
| orderless-forw | 191.13 | 13.08 | 14.62 | 90.00 | NO | 10.15 | 0.00 | 26.70 | 2.35 | 1.56 | 0.72 | 0.00 | 0.00 | 58.52 |
| orderless-empty | 103.44 | 6.05 | 17.08 | 11.17 | YES | 0.06 | 0.00 | 0.00 | 71.17 | 0.49 | 0.03 | 0.00 | 0.00 | 28.25 |
| obarray-empty | 28.82 | 3.01 | 9.56 | 5.00 | YES | 0.09 | 0.00 | 0.01 | 83.22 | 1.09 | 0.08 | 0.00 | 0.00 | 15.51 |
| vertico-empty | 129.03 | 6.46 | 19.96 | 6.48 | NO | 0.05 | 0.00 | 0.00 | 57.87 | 15.91 | 0.05 | 0.00 | 0.09 | 26.02 |
| skk | 1.66 | 0.05 | 32.31 | 70.00 | NO | 23.71 | 0.00 | 2.94 | 0.00 | 24.95 | 1.18 | 0.00 | 3.75 | 43.48 |
| font-subr | 206.34 | 3.63 | 56.82 | 40.77 | YES | 27.20 | 18.18 | 27.49 | 0.12 | 3.25 | 0.51 | 0.00 | 0.00 | 23.24 |
| jit-subr | 41.85 | 0.78 | 53.53 | 57.25 | YES | 15.21 | 17.50 | 35.13 | 0.12 | 3.64 | 0.59 | 0.00 | 0.00 | 27.81 |
| font-org | 746.97 | 16.68 | 44.77 | 25.00 | YES | 11.47 | 1.11 | 58.06 | 0.10 | 2.22 | 0.35 | 0.01 | 0.03 | 26.65 |
| font-python | 6612.96 | 341.30 | 19.38 | 7.92 | NO | 32.87 | 6.90 | 37.73 | 0.01 | 2.61 | 0.84 | 0.00 | 0.00 | 19.04 |
| comment | 175.62 | 9.36 | 18.77 | 40.92 | NO | 26.31 | 0.01 | 19.55 | 7.44 | 2.25 | 0.12 | 0.00 | 0.00 | 44.32 |
| uncomment | 2723.91 | 118.15 | 23.06 | 21.22 | YES | 18.01 | 28.00 | 18.88 | 0.04 | 3.31 | 0.30 | 0.00 | 0.00 | 31.46 |
| indent-subr | 4356.70 | 269.16 | 16.19 | 33.35 | NO | 11.43 | 32.56 | 20.45 | 0.05 | 2.80 | 0.30 | 0.00 | 0.00 | 32.40 |
| indent-python | 8359.83 | 723.24 | 11.56 | 16.15 | YES | 8.36 | 48.76 | 15.76 | 0.00 | 2.95 | 0.47 | 0.00 | 0.00 | 23.70 |
| kbd | 432.48 | 26.63 | 16.24 | 12.32 | YES | 0.00 | 1.64 | 21.21 | 1.10 | 7.39 | 1.22 | 7.32 | 0.00 | 60.12 |
| replace | 130.65 | 5.45 | 23.99 | 54.00 | NO | 10.96 | 1.02 | 42.88 | 0.01 | 2.29 | 0.35 | 0.00 | 0.00 | 42.50 |
| occur | 334.50 | 20.78 | 16.10 | 49.35 | NO | 3.74 | 0.02 | 55.64 | 0.01 | 2.39 | 0.78 | 0.08 | 0.01 | 37.33 |
| re-search | 7903.67 | 87.99 | 89.82 | 8.87 | NO | 68.76 | 2.24 | 5.91 | 0.00 | 6.28 | 0.71 | 0.00 | 0.00 | 16.10 |
| string-match | 960.54 | 217.87 | 4.41 | 6.25 | YES | 59.34 | 3.63 | 0.00 | 0.00 | 6.22 | 0.00 | 0.00 | 0.00 | 30.81 |
| org-global | 232.46 | 11.13 | 20.88 | 27.88 | YES | 4.82 | 0.02 | 21.24 | 0.01 | 0.41 | 0.21 | 0.01 | 0.00 | 73.28 |
| org-cycle | 8.23 | 0.21 | 39.32 | 16.41 | NO | 46.34 | 0.38 | 2.98 | 0.08 | 0.86 | 0.37 | 0.11 | 0.06 | 48.82 |
| org-parse | 1063.50 | 91.12 | 11.67 | 18.70 | YES | 22.90 | 1.26 | 22.35 | 0.13 | 3.98 | 0.48 | 0.01 | 0.04 | 48.84 |
| org-export | 3514.14 | 279.37 | 12.58 | 16.38 | YES | 11.44 | 0.58 | 29.08 | 0.13 | 1.90 | 1.44 | 0.38 | 0.16 | 54.90 |
| org-agenda | 1666.49 | 166.61 | 10.00 | 17.82 | YES | 12.66 | 0.57 | 18.05 | 0.18 | 2.03 | 0.26 | 0.28 | 0.10 | 65.87 |
| org-tags | 1743.92 | 169.12 | 10.31 | 15.57 | YES | 9.08 | 0.16 | 34.26 | 0.15 | 1.75 | 0.86 | 0.73 | 0.02 | 52.99 |
| byte-compile | 264.10 | 8.99 | 29.37 | 27.50 | YES | 2.53 | 0.02 | 5.55 | 1.00 | 2.92 | 0.88 | 0.07 | 4.74 | 82.29 |
| flymake | 712.41 | 32.81 | 21.71 | 36.89 | YES | 21.63 | 37.09 | 7.26 | 0.18 | 3.26 | 0.41 | 0.02 | 0.03 | 30.13 |
| describe | 111.77 | 52.18 | 2.14 | 5.00 | NO | 26.92 | 0.52 | 7.64 | 0.10 | 2.66 | 0.36 | 1.09 | 0.44 | 60.25 |
| scroll | 14.10 | 0.61 | 23.29 | 8.50 | NO | 2.73 | 0.00 | 1.24 | 0.15 | 4.52 | 0.50 | 7.64 | 0.00 | 83.22 |
| syntax | 172.87 | 15.88 | 10.89 | 5.69 | YES | 1.22 | 54.68 | 40.41 | 0.01 | 0.25 | 0.06 | 0.00 | 0.00 | 3.37 |
| magit | 184.05 | 9.98 | 18.44 | 80.80 | NO | 11.76 | 0.03 | 29.15 | 0.13 | 7.51 | 0.24 | 0.34 | 12.01 | 38.84 |

eval* は evaluator 内部の全コストではない。alloc* に内部 GC 時間を含むと解釈しない。内部 GC の独立時間は全行 NA。native/FX 内に inline された primitive の費用は親関数に残るため、コード分類は実際の subsystem 費用と異なり得る。

## (b) NeLisp ms で重み付けした総計

profile と両側通常時間が揃った行の合計 43147.57 ms。各行の self 分類割合 × 通常 NeLisp 中央値を合算した推計。異質な workload を 1 回ずつ実行する仮想の混合であり、日常の利用頻度ではない。

| class | 換算 ms | share % |
|---|---|---|
| regexp | 11357.45 | 26.32 |
| syntax | 7393.04 | 17.13 |
| buffer_text | 9015.13 | 20.89 |
| symbols | 216.14 | 0.50 |
| evaluator | 1511.33 | 3.50 |
| gc_alloc | 268.03 | 0.62 |
| redisplay_command | 66.30 | 0.15 |
| process_io | 45.14 | 0.10 |
| other | 13275.02 | 30.77 |
| internal GC | NA | NA |

## (c) 正規表現が GNU 相当になった場合の試算

public regexp 関数（re-search-forward/backward、looking-at/p、string-match/p）の inclusive 時間について、最大値と和を別々に取り、profile wall − measured accounting windows で割った値を p とした。和は入れ子で重複し、最大値は並列の関数を落とす。さらに inline と clock/hook overhead が残るため、**厳密な上下限ではなく感度分析の二つの proxy** である。100% で飽和させた。

R を通常時間比として、主列は `R×(1−p)+p`。これは GNU 側の regexp 割合も p と仮定する Amdahl シナリオであり、GNU matcher の実測置換効果ではない。GNU の CPU sample が 30 以上あれば、stack に public regexp がある割合 q を使った `R×(1−p)+q` も併記する。少ない sample は NA。natrx1 は matcher を native 化する lane なので、wrapper・syntax proof・buffer snapshot の全費用を GNU 相当にするというこの仮定より改善が小さい可能性がある。

| row | 現在 R | rx inclusive proxy % (max / sum) | GNU相当シナリオ | GNU samples / rx % | sample q シナリオ | rx-exec self % | Lisp backtracker incl ms |
|---|---|---|---|---|---|---|---|
| completion-files | 29.01 | 26.16 / 26.16 | 21.68–21.68 | 0 / NA | NA–NA | 4.44 | 0.00 |
| orderless-forw | 14.62 | 3.34 / 3.34 | 14.16–14.16 | 5 / 0.00 | NA–NA | 3.00 | 0.00 |
| orderless-empty | 17.08 | 0.00 / 0.00 | 17.08–17.08 | 1 / 0.00 | NA–NA | 0.01 | 0.00 |
| obarray-empty | 9.56 | 0.00 / 0.00 | 9.56–9.56 | 0 / NA | NA–NA | 0.01 | 0.00 |
| vertico-empty | 19.96 | 0.00 / 0.00 | 19.96–19.96 | 2 / 0.00 | NA–NA | 0.00 | 0.00 |
| skk | 32.31 | 20.03 / 20.03 | 26.04–26.04 | 0 / NA | NA–NA | 7.41 | 0.13 |
| font-subr | 56.82 | 19.48 / 21.71 | 44.70–45.95 | 0 / NA | NA–NA | 0.24 | 43.39 |
| jit-subr | 53.53 | 7.66 / 9.07 | 48.76–49.51 | 0 / NA | NA–NA | 1.14 | 0.38 |
| font-org | 44.77 | 27.66 / 31.95 | 30.78–32.67 | 8 / 0.00 | NA–NA | 1.87 | 0.00 |
| font-python | 19.38 | 22.32 / 23.46 | 15.06–15.27 | 169 / 52.07 | 15.35–15.57 | 1.25 | 0.00 |
| comment | 18.77 | 15.88 / 15.98 | 15.93–15.94 | 4 / 0.00 | NA–NA | 0.02 | 0.13 |
| uncomment | 23.06 | 7.16 / 13.75 | 20.02–21.48 | 58 / 0.00 | 19.89–21.41 | 2.40 | 0.00 |
| indent-subr | 16.19 | 8.86 / 10.17 | 14.64–14.84 | 133 / 0.00 | 14.54–14.75 | 0.70 | 0.00 |
| indent-python | 11.56 | 5.23 / 7.38 | 10.78–11.01 | 377 / 1.06 | 10.72–10.97 | 0.17 | 0.00 |
| kbd | 16.24 | 0.00 / 0.00 | 16.24–16.24 | 7 / 0.00 | NA–NA | 0.00 | 0.00 |
| replace | 23.99 | 3.50 / 3.50 | 23.18–23.18 | 0 / NA | NA–NA | 2.29 | 0.00 |
| occur | 16.10 | 1.17 / 2.09 | 15.78–15.92 | 7 / 0.00 | NA–NA | 1.17 | 0.00 |
| re-search | 89.82 | 52.79 / 52.79 | 42.93–42.93 | 27 / 100.00 | NA–NA | 0.00 | 2031.96 |
| string-match | 4.41 | 34.72 / 34.72 | 3.23–3.23 | 103 / 34.95 | 3.23–3.23 | 12.88 | 0.00 |
| org-global | 20.88 | 1.27 / 3.25 | 20.24–20.63 | 4 / 0.00 | NA–NA | 0.65 | 0.00 |
| org-cycle | 39.32 | 43.43 / 43.85 | 22.52–22.68 | 0 / NA | NA–NA | 0.62 | 0.00 |
| org-parse | 11.67 | 9.56 / 15.80 | 9.99–10.65 | 53 / 32.08 | 10.15–10.88 | 2.30 | 0.00 |
| org-export | 12.58 | 2.96 / 7.05 | 11.76–12.24 | 163 / 21.47 | 11.91–12.42 | 1.91 | 0.00 |
| org-agenda | 10.00 | 4.02 / 7.23 | 9.35–9.64 | 104 / 26.92 | 9.55–9.87 | 3.52 | 0.00 |
| org-tags | 10.31 | 2.11 / 4.73 | 9.87–10.12 | 106 / 43.40 | 10.26–10.53 | 3.46 | 0.05 |
| byte-compile | 29.37 | 1.46 / 1.53 | 28.94–28.96 | 3 / 0.00 | NA–NA | 0.51 | 0.00 |
| flymake | 21.71 | 8.62 / 18.11 | 17.96–19.93 | 14 / 28.57 | NA–NA | 0.39 | 13.36 |
| describe | 2.14 | 26.88 / 28.65 | 1.81–1.84 | 24 / 100.00 | NA–NA | 0.34 | 46.12 |
| scroll | 23.29 | 0.18 / 0.18 | 23.26–23.26 | 0 / NA | NA–NA | 0.36 | 0.00 |
| syntax | 10.89 | 0.47 / 0.47 | 10.84–10.84 | 7 / 0.00 | NA–NA | 0.89 | 0.00 |
| magit | 18.44 | 8.19 / 8.46 | 16.97–17.02 | 4 / 50.00 | NA–NA | 1.02 | 0.13 |

rx-exec 列は native matcher エントリ `nelisp--rx-exec` の self 時間のみ。Lisp backtracker 列は `nlre--string-match-lisp-1` の inclusive 時間で、単位も分母も異なり両列を足せない。Lisp matcher が native/FX tier に compile されても、アルゴリズムとしては Lisp backtracker に分類する。native wrapper の残りと inline 経路があるため、regexp 全体をこの二つだけへ完全分離することもできない。

## 行別 top 5 self 関数と inclusive 実測

self ms は通常時間へ換算していない profile 実測。tier は最大 self を持つ観測 engine（native/FX/bytecode/tree/subr）。subr を native と混同しない。file:line は定義の静的候補で、inline machine word の PC 帰属ではない。

### completion-files

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `string-match` | 1.46 | 10.98 | tree | packages/emacs-lib-core/src/emacs-search-builtins.el:100, packages/emacs-lib-core/src/emacs-stub.el:1228 |
| `let*` | 1.01 | 7.59 | tree | runtime / inline / anonymous |
| `nlre--nat-sm` | 0.98 | 7.34 | native | lisp/nelisp-stdlib-regexp.el:4349 |
| `nelisp--rris` | 0.85 | 6.35 | fx | scripts/nelisp-stdlib-prelude.el:27785 |
| `let` | 0.71 | 5.35 | tree | runtime / inline / anonymous |

public inclusive ms: `string-match`=7.449。重複・再帰を含むため合算不可。

### orderless-forw

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `orderless--highlight` | 23.92 | 15.56 | fx | .lane-tmp/packages/orderless/orderless.el:332 |
| `[unattributed]` | 16.61 | 10.80 | native | runtime / inline / anonymous |
| `emacs-minibuffer-builtins--completion-match-p` | 10.70 | 6.96 | native | packages/emacs-lib-core/src/emacs-minibuffer-builtins.el:101 |
| `add-face-text-property` | 9.62 | 6.25 | bytecode | packages/emacs-lib-core/src/emacs-cc-face-text-1.el:13 |
| `nelisp--tp-add` | 6.85 | 4.46 | native | scripts/nelisp-stdlib-prelude.el:14436 |

public inclusive ms: `string-match-p`=0.023; `string-match`=9.671。重複・再帰を含むため合算不可。

### orderless-empty

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `nelisp--intern-table-symbols` | 54.77 | 37.77 | tree | runtime / inline / anonymous |
| `commandp` | 44.30 | 30.55 | tree | runtime / inline / anonymous |
| `orderless--highlight` | 13.91 | 9.59 | fx | .lane-tmp/packages/orderless/orderless.el:332 |
| `[unattributed]` | 9.08 | 6.26 | native | runtime / inline / anonymous |
| `orderless-all-completions` | 3.92 | 2.70 | fx | .lane-tmp/packages/orderless/orderless.el:545 |

public inclusive ms: 該当 activation なし。重複・再帰を含むため合算不可。

### obarray-empty

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `nelisp--intern-table-symbols` | 27.81 | 82.74 | subr | runtime / inline / anonymous |
| `[unattributed]` | 0.83 | 2.47 | fx | runtime / inline / anonymous |
| `emacs-minibuffer-builtins--completion-match-p` | 0.41 | 1.21 | native | packages/emacs-lib-core/src/emacs-minibuffer-builtins.el:101 |
| `aref` | 0.37 | 1.10 | tree | runtime / inline / anonymous |
| `interactive-form` | 0.27 | 0.80 | fx | scripts/nelisp-stdlib-prelude.el:10598 |

public inclusive ms: 該当 activation なし。重複・再帰を含むため合算不可。

### vertico-empty

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `nelisp--intern-table-symbols` | 34.83 | 33.76 | tree | runtime / inline / anonymous |
| `commandp` | 24.68 | 23.92 | tree | runtime / inline / anonymous |
| `let*` | 7.25 | 7.02 | tree | runtime / inline / anonymous |
| `let` | 4.69 | 4.55 | tree | runtime / inline / anonymous |
| `vertico-sort-history-length-alpha` | 3.19 | 3.09 | fx | runtime / inline / anonymous |

public inclusive ms: 該当 activation なし。重複・再帰を含むため合算不可。

### skk

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `nelisp-ec-buffer-p` | 0.10 | 8.07 | fx | runtime / inline / anonymous |
| `let` | 0.09 | 7.50 | tree | runtime / inline / anonymous |
| `nelisp--rx-exec` | 0.09 | 7.41 | subr | runtime / inline / anonymous |
| `let*` | 0.09 | 6.83 | tree | runtime / inline / anonymous |
| `[unattributed]` | 0.05 | 4.23 | tree | runtime / inline / anonymous |

public inclusive ms: `string-match`=0.323。重複・再帰を含むため合算不可。

### font-subr

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `nlre--match-list` | 8.49 | 4.32 | native | lisp/nelisp-stdlib-regexp.el:2631 |
| `nelisp--gb-char` | 8.42 | 4.28 | subr | runtime / inline / anonymous |
| `emacs-syntax-table--parse-ascii-run` | 8.22 | 4.18 | native | packages/emacs-lib-core/src/emacs-syntax-table.el:538 |
| `nlre--string-match-lisp-1` | 7.18 | 3.65 | bytecode | lisp/nelisp-stdlib-regexp.el:5074 |
| `nelisp--gb-substring` | 5.44 | 2.77 | subr | runtime / inline / anonymous |

public inclusive ms: `syntax-ppss`=24.893; `re-search-forward`=76.587; `forward-sexp`=23.890; `looking-at`=8.747; `parse-partial-sexp`=37.095; `syntax-propertize`=2.088; `string-match`=0.017。重複・再帰を含むため合算不可。

### jit-subr

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `nelisp--gb-substring` | 3.75 | 9.60 | subr | runtime / inline / anonymous |
| `emacs-syntax-table-parse-partial-sexp` | 1.67 | 4.29 | native | packages/emacs-lib-core/src/emacs-syntax-table.el:747 |
| `[unattributed]` | 1.21 | 3.11 | fx | runtime / inline / anonymous |
| `nlre--nat-syntax-proof-intervals` | 1.08 | 2.76 | native | lisp/nelisp-stdlib-regexp.el:3899 |
| `emacs-syntax-table--parse-ascii-run` | 1.04 | 2.66 | native | packages/emacs-lib-core/src/emacs-syntax-table.el:538 |

public inclusive ms: `syntax-ppss`=2.380; `re-search-forward`=5.625; `forward-sexp`=0.938; `looking-at`=1.025; `parse-partial-sexp`=6.768; `syntax-propertize`=1.207; `string-match`=0.016。重複・再帰を含むため合算不可。

### font-org

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `nelisp--w202-property-find` | 202.75 | 33.07 | native | scripts/nelisp-stdlib-prelude.el:23149 |
| `[unattributed]` | 22.37 | 3.65 | native | runtime / inline / anonymous |
| `nelisp--tp-add` | 21.43 | 3.50 | native | scripts/nelisp-stdlib-prelude.el:14436 |
| `nelisp--tp-cut` | 13.54 | 2.21 | native | scripts/nelisp-stdlib-prelude.el:14146 |
| `nelisp--rx-exec` | 11.47 | 1.87 | subr | runtime / inline / anonymous |

public inclusive ms: `re-search-forward`=244.781; `looking-at`=15.377; `string-match`=22.665。重複・再帰を含むため合算不可。

### font-python

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `nlre--nat-syntax-proof-intervals` | 3631.07 | 29.96 | native | lisp/nelisp-stdlib-regexp.el:3899 |
| `emacs-buffer-builtins--native-text-properties-at` | 447.53 | 3.69 | native | packages/emacs-lib-core/src/emacs-buffer-builtins.el:2012 |
| `emacs-buffer-builtins--text-properties-at-around` | 419.48 | 3.46 | native | packages/emacs-lib-core/src/emacs-buffer-builtins.el:1960 |
| `emacs-buffer--copy-buffer-properties-to-string` | 412.82 | 3.41 | bytecode | packages/emacs-lib-core/src/emacs-buffer.el:2448 |
| `nelisp--tp-build-range` | 374.48 | 3.09 | native | scripts/nelisp-stdlib-prelude.el:14236 |

public inclusive ms: `syntax-ppss`=986.049; `re-search-forward`=3924.730; `forward-sexp`=44.962; `looking-at`=199.235; `parse-partial-sexp`=916.801; `syntax-propertize`=18.554; `string-match`=0.498。重複・再帰を含むため合算不可。

### comment

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `nelisp--bytecode-end-of-line` | 21.28 | 18.58 | fx | runtime / inline / anonymous |
| `nlre--nat-looking-at-horizontal-space-eol` | 14.27 | 12.47 | fx | lisp/nelisp-stdlib-regexp.el:4784 |
| `char-after` | 10.55 | 9.21 | tree | packages/emacs-lib-core/src/files-standalone-buffer.el:1901, packages/emacs-lib-core/src/emacs-buffer-builtins.el:3616 |
| `comment-region-internal` | 8.51 | 7.43 | bytecode | vendor/emacs-lisp/newcomment.el:1133 |
| `[unattributed]` | 6.49 | 5.67 | tree | runtime / inline / anonymous |

public inclusive ms: `looking-at`=40.448; `string-match`=0.251。重複・再帰を含むため合算不可。

### uncomment

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `emacs-syntax-table--parse-interval` | 111.73 | 5.36 | native | packages/emacs-lib-core/src/emacs-syntax-table.el:602 |
| `[unattributed]` | 94.98 | 4.55 | native | runtime / inline / anonymous |
| `syntax-propertize` | 66.32 | 3.18 | bytecode | vendor/emacs-lisp/emacs-lisp/syntax.el:395 |
| `emacs-syntax-table-parse-partial-sexp` | 57.56 | 2.76 | native | packages/emacs-lib-core/src/emacs-syntax-table.el:747 |
| `emacs-buffer-builtins--public-change` | 55.57 | 2.66 | fx | packages/emacs-lib-core/src/emacs-buffer-builtins.el:886 |

public inclusive ms: `syntax-ppss`=266.391; `re-search-forward`=107.372; `looking-at`=250.679; `parse-partial-sexp`=1214.565; `syntax-propertize`=780.957; `string-match`=123.502。重複・再帰を含むため合算不可。

### indent-subr

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `emacs-syntax-table--parse-interval` | 321.38 | 9.49 | native | packages/emacs-lib-core/src/emacs-syntax-table.el:602 |
| `emacs-syntax-table-parse-partial-sexp` | 124.67 | 3.68 | native | packages/emacs-lib-core/src/emacs-syntax-table.el:747 |
| `[unattributed]` | 114.02 | 3.37 | native | runtime / inline / anonymous |
| `nelisp--tp-find` | 106.18 | 3.14 | native | scripts/nelisp-stdlib-prelude.el:14189 |
| `emacs-syntax-table--parse-ascii-run` | 102.93 | 3.04 | native | packages/emacs-lib-core/src/emacs-syntax-table.el:538 |

public inclusive ms: `syntax-ppss`=678.586; `re-search-forward`=76.251; `forward-sexp`=705.434; `looking-at`=515.086; `parse-partial-sexp`=2128.174; `syntax-propertize`=1097.413; `string-match`=0.029。重複・再帰を含むため合算不可。

### indent-python

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `emacs-syntax-table--parse-interval` | 1379.92 | 21.76 | native | packages/emacs-lib-core/src/emacs-syntax-table.el:602 |
| `emacs-syntax-table-parse-partial-sexp` | 322.76 | 5.09 | native | packages/emacs-lib-core/src/emacs-syntax-table.el:747 |
| `emacs-syntax-table-set-current` | 206.43 | 3.26 | bytecode | packages/emacs-lib-core/src/emacs-syntax-table.el:300 |
| `[unattributed]` | 203.36 | 3.21 | native | runtime / inline / anonymous |
| `aref` | 175.84 | 2.77 | subr | runtime / inline / anonymous |

public inclusive ms: `syntax-ppss`=3300.342; `re-search-backward`=211.326; `re-search-forward`=14.387; `forward-sexp`=118.584; `looking-at`=547.655; `parse-partial-sexp`=2557.133; `syntax-propertize`=64.713。重複・再帰を含むため合算不可。

### kbd

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `emacs-keymap--active-minor-mode-maps` | 20.25 | 7.93 | fx | packages/emacs-lib-core/src/emacs-keymap.el:971 |
| `[unattributed]` | 12.52 | 4.90 | native | runtime / inline / anonymous |
| `emacs-buffer-builtins--public-insert-char` | 10.58 | 4.14 | fx | packages/emacs-lib-core/src/emacs-buffer-builtins.el:1274 |
| `boundp` | 7.79 | 3.05 | subr | packages/emacs-lib-core/src/emacs-cc-variable-alias-1.el:71, packages/emacs-lib-core/src/emacs-parity-makunbound.el:53 |
| `run-hooks` | 5.67 | 2.22 | native | scripts/nelisp-stdlib-prelude.el:30145, lisp/nelisp-stdlib-misc.el:1426 |

public inclusive ms: 該当 activation なし。重複・再帰を含むため合算不可。

### replace

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `emacs-buffer-builtins--run-change-hook` | 4.95 | 7.11 | fx | packages/emacs-lib-core/src/emacs-buffer-builtins.el:3738 |
| `[unattributed]` | 4.76 | 6.85 | native | runtime / inline / anonymous |
| `emacs-buffer-builtins--public-delete-region` | 3.00 | 4.31 | fx | packages/emacs-lib-core/src/emacs-buffer-builtins.el:1143 |
| `emacs-buffer-builtins--replace-match-around` | 2.45 | 3.52 | fx | packages/emacs-lib-core/src/emacs-buffer-builtins.el:3671 |
| `nelisp--rx-exec` | 1.59 | 2.29 | subr | runtime / inline / anonymous |

public inclusive ms: `re-search-forward`=4.350。重複・再帰を含むため合算不可。

### occur

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `[unattributed]` | 13.33 | 7.29 | native | runtime / inline / anonymous |
| `occur-engine` | 8.80 | 4.81 | bytecode | vendor/emacs-lisp/replace.el:2080 |
| `emacs-buffer--native-propertize` | 6.81 | 3.72 | fx | packages/emacs-lib-core/src/emacs-buffer.el:2785 |
| `nelisp--tp-add` | 5.79 | 3.16 | native | scripts/nelisp-stdlib-prelude.el:14436 |
| `nelisp--tp-build-range` | 5.07 | 2.77 | native | scripts/nelisp-stdlib-prelude.el:14236 |

public inclusive ms: `re-search-forward`=4.098; `string-match`=3.212。重複・再帰を含むため合算不可。

### re-search

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `nlre--string-match-lisp-1` | 311.93 | 6.97 | bytecode | lisp/nelisp-stdlib-regexp.el:5074 |
| `nlre--nat-syntax-properties-safe-p` | 306.66 | 6.86 | fx | lisp/nelisp-stdlib-regexp.el:3941 |
| `nlre--match-atom1` | 290.49 | 6.49 | native | lisp/nelisp-stdlib-regexp.el:2527 |
| `nlre--window-search` | 268.53 | 6.00 | native | lisp/nelisp-stdlib-regexp.el:5632 |
| `nlre--match-list` | 194.90 | 4.36 | native | lisp/nelisp-stdlib-regexp.el:2631 |

public inclusive ms: `re-search-forward`=4455.845。重複・再帰を含むため合算不可。

### string-match

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `nlre--nat-sm` | 175.79 | 23.71 | native | lisp/nelisp-stdlib-regexp.el:4349 |
| `[unattributed]` | 140.06 | 18.89 | fx | runtime / inline / anonymous |
| `nelisp--rx-exec` | 95.49 | 12.88 | subr | runtime / inline / anonymous |
| `string-match-p` | 82.03 | 11.07 | native | packages/emacs-lib-core/src/emacs-search-builtins.el:119, packages/emacs-lib-core/src/nemacs-runtime-stdlib-extra.el:34 |
| `gethash` | 31.74 | 4.28 | subr | lisp/nelisp-stdlib-hash.el:176 |

public inclusive ms: `string-match-p`=570.207。重複・再帰を含むため合算不可。

### org-global

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `[unattributed]` | 13.98 | 7.91 | native | runtime / inline / anonymous |
| `org-fold-region` | 12.44 | 7.03 | bytecode | vendor/emacs-lisp/org/org-fold.el:301 |
| `org-fold-core-get-folding-spec` | 9.64 | 5.45 | bytecode | vendor/emacs-lisp/org/org-fold-core.el:787 |
| `org-fold-core-get-regions` | 6.01 | 3.40 | bytecode | runtime / inline / anonymous |
| `alist-get` | 5.82 | 3.29 | subr | scripts/nelisp-stdlib-prelude.el:3489, vendor/emacs-lisp/subr.el:1114 |

public inclusive ms: `re-search-backward`=4.234; `re-search-forward`=2.387; `looking-at`=4.126; `string-match`=0.043。重複・再帰を含むため合算不可。

### org-cycle

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `aref` | 1.19 | 18.50 | subr | runtime / inline / anonymous |
| `nlre--posix-class-p` | 0.51 | 7.97 | native | lisp/nelisp-stdlib-regexp.el:1885 |
| `nlre--set-match` | 0.37 | 5.77 | native | lisp/nelisp-stdlib-regexp.el:1975 |
| `aset` | 0.25 | 3.85 | subr | runtime / inline / anonymous |
| `nlre--syntax-p` | 0.22 | 3.39 | native | lisp/nelisp-stdlib-regexp.el:1854 |

public inclusive ms: `re-search-forward`=0.021; `looking-at`=4.638; `string-match`=0.025。重複・再帰を含むため合算不可。

### org-parse

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `[unattributed]` | 69.31 | 8.59 | native | runtime / inline / anonymous |
| `org-element-create` | 23.69 | 2.94 | bytecode | packages/emacs-lib-core/src/emacs-org-outline.el:2651, vendor/emacs-lisp/org/org-element-ast.el:723 |
| `org-element--deferred-resolve-force-rec` | 23.10 | 2.86 | bytecode | vendor/emacs-lisp/org/org-element-ast.el:625 |
| `nelisp--rx-exec` | 18.58 | 2.30 | subr | runtime / inline / anonymous |
| `nlre--nat-looking-at-program` | 14.07 | 1.74 | native | lisp/nelisp-stdlib-regexp.el:4795 |

public inclusive ms: `re-search-backward`=0.102; `re-search-forward`=144.068; `looking-at`=81.699; `string-match`=12.210。重複・再帰を含むため合算不可。

### org-export

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `[unattributed]` | 320.15 | 11.43 | native | runtime / inline / anonymous |
| `nelisp--tp-build-range` | 107.06 | 3.82 | native | scripts/nelisp-stdlib-prelude.el:14236 |
| `nelisp--tp-node` | 77.19 | 2.75 | native | scripts/nelisp-stdlib-prelude.el:14096 |
| `nelisp--format-full` | 73.39 | 2.62 | fx | scripts/nelisp-stdlib-prelude.el:29281 |
| `nelisp--rx-exec` | 53.53 | 1.91 | subr | runtime / inline / anonymous |

public inclusive ms: `re-search-backward`=0.194; `re-search-forward`=154.619; `looking-at`=97.134; `string-match`=115.900; `looking-at-p`=0.310。重複・再帰を含むため合算不可。

### org-agenda

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `[unattributed]` | 186.39 | 13.22 | bytecode | runtime / inline / anonymous |
| `nelisp--rx-exec` | 49.65 | 3.52 | subr | runtime / inline / anonymous |
| `org-element-type` | 42.11 | 2.99 | bytecode | packages/emacs-lib-core/src/emacs-org-outline.el:2998, vendor/emacs-lisp/org/org-element-ast.el:216 |
| `org-element-cache-map` | 38.73 | 2.75 | bytecode | runtime / inline / anonymous |
| `org-element--parse-to` | 35.40 | 2.51 | bytecode | vendor/emacs-lisp/org/org-element.el:6985 |

public inclusive ms: `re-search-backward`=0.142; `re-search-forward`=108.377; `looking-at`=32.042; `string-match`=54.325。重複・再帰を含むため合算不可。

### org-tags

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `[unattributed]` | 126.40 | 9.23 | native | runtime / inline / anonymous |
| `nelisp--tp-pl-find` | 56.18 | 4.10 | native | scripts/nelisp-stdlib-prelude.el:14272 |
| `nelisp--rx-exec` | 47.36 | 3.46 | subr | runtime / inline / anonymous |
| `nelisp--tp-add-props` | 44.95 | 3.28 | native | scripts/nelisp-stdlib-prelude.el:14380 |
| `nelisp--tp-add` | 42.54 | 3.11 | native | scripts/nelisp-stdlib-prelude.el:14436 |

public inclusive ms: `re-search-backward`=0.140; `re-search-forward`=20.472; `looking-at`=56.047; `string-match`=48.810。重複・再帰を含むため合算不可。

### byte-compile

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `[unattributed]` | 12.31 | 6.17 | fx | runtime / inline / anonymous |
| `nelisp--valid-print-stream-p` | 6.37 | 3.19 | fx | scripts/nelisp-stdlib-prelude.el:29831 |
| `nelisp--rd-one` | 5.54 | 2.77 | fx | scripts/nelisp-stdlib-prelude.el:24371 |
| `byte-compile-file-form-defmumble` | 4.96 | 2.49 | bytecode | vendor/emacs-lisp/emacs-lisp/bytecomp.el:2786 |
| `byte-compile-fdefinition` | 4.85 | 2.43 | native | vendor/emacs-lisp/emacs-lisp/bytecomp.el:1447 |

public inclusive ms: `re-search-backward`=0.077; `re-search-forward`=0.010; `string-match-p`=0.042; `looking-at`=0.109; `string-match`=4.837。重複・再帰を含むため合算不可。

### flymake

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `emacs-syntax-table--parse-interval` | 83.86 | 14.64 | native | packages/emacs-lib-core/src/emacs-syntax-table.el:602 |
| `[unattributed]` | 16.59 | 2.90 | native | runtime / inline / anonymous |
| `emacs-syntax-table-parse-partial-sexp` | 15.41 | 2.69 | native | packages/emacs-lib-core/src/emacs-syntax-table.el:747 |
| `nlre--match-list` | 15.16 | 2.65 | native | lisp/nelisp-stdlib-regexp.el:2631 |
| `scan-sexps` | 13.82 | 2.41 | fx | scripts/nelisp-stdlib-prelude.el:19108, packages/emacs-lib-core/src/emacs-edit-builtins.el:3320 |

public inclusive ms: `syntax-ppss`=160.653; `re-search-backward`=83.028; `re-search-forward`=47.687; `forward-sexp`=123.393; `looking-at`=43.776; `parse-partial-sexp`=121.166; `syntax-propertize`=0.387; `string-match`=0.050。重複・再帰を含むため合算不可。

### describe

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `nlre--match-list` | 7.96 | 8.87 | native | lisp/nelisp-stdlib-regexp.el:2631 |
| `aref` | 4.72 | 5.26 | subr | runtime / inline / anonymous |
| `[unattributed]` | 4.48 | 5.00 | fx | runtime / inline / anonymous |
| `emacs-char-table--owned-ascii-ref` | 2.78 | 3.10 | native | packages/emacs-lib-core/src/emacs-char-table.el:891 |
| `member` | 2.55 | 2.84 | subr | scripts/nelisp-stdlib-prelude.el:7580, lisp/nelisp-stdlib-search.el:15 |

public inclusive ms: `re-search-backward`=1.606; `re-search-forward`=49.675; `looking-at`=0.503; `string-match`=1.172。重複・再帰を含むため合算不可。

### scroll

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `nelisp--fxc-comp` | 2.20 | 9.19 | fx | scripts/nelisp-stdlib-prelude.el:33680 |
| `nelisp--fxc-emit` | 1.19 | 4.97 | fx | scripts/nelisp-stdlib-prelude.el:33595 |
| `memq` | 1.05 | 4.39 | subr | scripts/nelisp-stdlib-prelude.el:7571, lisp/nelisp-stdlib-search.el:6 |
| `consp` | 0.71 | 2.97 | subr | lisp/nelisp-stdlib.el:297 |
| `nelisp--motion-eol` | 0.68 | 2.85 | fx | scripts/nelisp-stdlib-prelude.el:16804, packages/emacs-lib-core/src/emacs-search-builtins.el:75 |

public inclusive ms: `string-match-p`=0.106。重複・再帰を含むため合算不可。

### syntax

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `nelisp--gb-char` | 92.20 | 39.01 | subr | runtime / inline / anonymous |
| `emacs-syntax-table--parse-ascii-run` | 66.79 | 28.26 | native | packages/emacs-lib-core/src/emacs-syntax-table.el:538 |
| `emacs-syntax-table--parse-interval` | 54.10 | 22.89 | native | packages/emacs-lib-core/src/emacs-syntax-table.el:602 |
| `nelisp--rx-exec` | 2.10 | 0.89 | subr | runtime / inline / anonymous |
| `emacs-syntax-table--parse-comment-style` | 1.55 | 0.66 | fx | packages/emacs-lib-core/src/emacs-syntax-table.el:481 |

public inclusive ms: `syntax-ppss`=293.527; `re-search-forward`=2.774; `parse-partial-sexp`=221.864; `syntax-propertize`=68.398。重複・再帰を含むため合算不可。

### magit

| function | self ms | self % | tier | definition candidate |
|---|---|---|---|---|
| `emacs-buffer-builtins--public-change` | 15.99 | 7.59 | fx | packages/emacs-lib-core/src/emacs-buffer-builtins.el:886 |
| `nelisp-process-read-output` | 12.82 | 6.09 | subr | runtime / inline / anonymous |
| `[unattributed]` | 11.18 | 5.30 | fx | runtime / inline / anonymous |
| `nelisp-process-start` | 7.54 | 3.58 | subr | runtime / inline / anonymous |
| `function` | 4.24 | 2.01 | tree | runtime / inline / anonymous |

public inclusive ms: `re-search-forward`=0.250; `string-match-p`=0.076; `looking-at`=28.407; `string-match`=0.613。重複・再帰を含むため合算不可。

## (d) 非 regexp の候補原因ランキング

通常 NeLisp 時間に self 割合を掛けて全行で合算した順。因果的な改善可能時間を保証する順位ではない。未命名 activation と共通 primitive は原因を特定できないこと自体を明示する。

| rank | function | 換算 self ms | tier | file:line |
|---|---|---|---|---|
| 1 | `emacs-syntax-table--parse-interval` | 2699.45 | native | packages/emacs-lib-core/src/emacs-syntax-table.el:602 |
| 2 | `[unattributed]` | 1984.04 | fx | runtime/inlined: unresolved |
| 3 | `boundp` | 774.80 | subr | packages/emacs-lib-core/src/emacs-cc-variable-alias-1.el:71, packages/emacs-lib-core/src/emacs-parity-makunbound.el:53 |
| 4 | `emacs-syntax-table-parse-partial-sexp` | 749.20 | native | packages/emacs-lib-core/src/emacs-syntax-table.el:747 |
| 5 | `aref` | 614.10 | tree | runtime/inlined: unresolved |
| 6 | `nelisp--w202-property-find` | 485.38 | native | scripts/nelisp-stdlib-prelude.el:23149 |
| 7 | `emacs-syntax-table--parse-ascii-run` | 479.94 | native | packages/emacs-lib-core/src/emacs-syntax-table.el:538 |
| 8 | `emacs-syntax-table-current` | 413.90 | native | packages/emacs-lib-core/src/emacs-syntax-table.el:273 |
| 9 | `emacs-syntax-table-set-current` | 411.56 | bytecode | packages/emacs-lib-core/src/emacs-syntax-table.el:300 |
| 10 | `nelisp--tp-build-range` | 410.47 | native | scripts/nelisp-stdlib-prelude.el:14236 |
| 11 | `fboundp` | 365.64 | subr | packages/emacs-lib-core/src/emacs-stub.el:3996 |
| 12 | `gethash` | 362.84 | subr | lisp/nelisp-stdlib-hash.el:176 |
| 13 | `nelisp--tp-find` | 351.70 | native | scripts/nelisp-stdlib-prelude.el:14189 |
| 14 | `string=` | 338.36 | fx | lisp/nelisp-stdlib-misc.el:960, vendor/emacs-lisp/subr.el:2290 |
| 15 | `nelisp--tp-node` | 287.10 | native | scripts/nelisp-stdlib-prelude.el:14096 |
| 16 | `emacs-buffer-builtins--text-properties-at-around` | 281.66 | native | packages/emacs-lib-core/src/emacs-buffer-builtins.el:1960 |
| 17 | `emacs-buffer-builtins--native-text-properties-at` | 280.18 | native | packages/emacs-lib-core/src/emacs-buffer-builtins.el:2012 |
| 18 | `get-text-property` | 278.16 | native | scripts/nelisp-stdlib-prelude.el:22861, lisp/nelisp-stdlib-misc.el:1834 |
| 19 | `nelisp--char-table-epoch` | 263.02 | tree | runtime/inlined: unresolved |
| 20 | `funcall` | 251.98 | tree | runtime/inlined: unresolved |

次の 3 lanes は、(1) syntax-interval1：parse-partial-sexp / emacs-syntax-table--parse-interval の走査・cache と cold syntax-ppss、indent、uncomment を調査、(2) textprops1：property-find、tp-build-range、buffer properties の string copy と Org font-lock/export の相互作用を調査、(3) binding-dispatch1：boundp/fboundp、bytecode fallback と dynamic binding の費用を evaluator/GC の直接カウンタで分離し、一般 compiler/runtime の改善対象を決める。いずれも今回の順位は調査の優先度であり、新しい手書き native を追加する根拠にはしない。

## 未再現・失敗・観測誤差

- completion-files: NO、今回 29.01× / lead 125.00×。
- orderless-forw: NO、今回 14.62× / lead 90.00×。
- vertico-empty: NO、今回 19.96× / lead 6.48×。
- skk: NO、今回 32.31× / lead 70.00×。
- font-python: NO、今回 19.38× / lead 7.92×。
- comment: NO、今回 18.77× / lead 40.92×。
- indent-subr: NO、今回 16.19× / lead 33.35×。
- replace: NO、今回 23.99× / lead 54.00×。
- occur: NO、今回 16.10× / lead 49.35×。
- re-search: NO、今回 89.82× / lead 8.87×。
- org-cycle: NO、今回 39.32× / lead 16.41×。
- describe: NO、今回 2.14× / lead 5.00×。
- scroll: NO、今回 23.29× / lead 8.50×。
- magit: NO、今回 18.44× / lead 80.80×。

専用 profiler は全 activation で時計を読み、observer 費用が大きい。measured accounting 以外の hook/clock と cache 変化は除去できない。プロフィールを通常 ms へ機械的に同一視しない。GC は allocating activation に含まれ、匿名 closure と inlined 呼び出しは別離できない。GNU の cheap CPU profile は batch の C/短時間関数を解像できない場合がある。

| row | profile wall ms | recorded self ms | accounting ms | unnamed calls | dropped edges | recovered |
|---|---|---|---|---|---|---|
| completion-files | 46.93 | 13.33 | 18.46 | 540 | 0 | 0 |
| orderless-forw | 459.69 | 153.75 | 169.84 | 18010 | 0 | 0 |
| orderless-empty | 280.43 | 145.03 | 78.98 | 11448 | 0 | 0 |
| obarray-empty | 44.58 | 33.61 | 6.75 | 375 | 0 | 0 |
| vertico-empty | 224.28 | 103.17 | 68.45 | 2150 | 0 | 0 |
| skk | 2.91 | 1.26 | 1.30 | 16 | 0 | 0 |
| font-subr | 652.28 | 196.79 | 259.17 | 4944 | 0 | 0 |
| jit-subr | 117.96 | 39.05 | 44.49 | 1085 | 0 | 0 |
| font-org | 1252.47 | 613.04 | 367.38 | 18420 | 0 | 0 |
| font-python | 26122.29 | 12121.27 | 8541.40 | 245920 | 0 | 0 |
| comment | 419.33 | 114.48 | 164.67 | 25986 | 0 | 0 |
| uncomment | 5222.14 | 2085.98 | 1719.27 | 79543 | 0 | 0 |
| indent-subr | 8983.54 | 3385.23 | 3170.78 | 132232 | 0 | 0 |
| indent-python | 15952.20 | 6341.76 | 5471.32 | 166247 | 0 | 0 |
| kbd | 791.55 | 255.30 | 303.42 | 9018 | 0 | 0 |
| replace | 191.44 | 69.54 | 67.27 | 4199 | 0 | 0 |
| occur | 552.25 | 183.01 | 201.72 | 9906 | 0 | 0 |
| re-search | 13347.41 | 4472.91 | 4907.25 | 3 | 0 | 0 |
| string-match | 2785.10 | 741.29 | 1143.01 | 5 | 0 | 0 |
| org-global | 518.62 | 176.77 | 186.39 | 20117 | 0 | 0 |
| org-cycle | 17.82 | 6.45 | 7.14 | 121 | 0 | 0 |
| org-parse | 2346.50 | 806.40 | 840.09 | 52289 | 0 | 0 |
| org-export | 8354.73 | 2802.16 | 3135.84 | 190171 | 0 | 0 |
| org-agenda | 4261.63 | 1409.77 | 1567.54 | 251960 | 0 | 0 |
| org-tags | 4233.32 | 1369.22 | 1578.83 | 140193 | 0 | 0 |
| byte-compile | 498.77 | 199.70 | 167.63 | 8927 | 0 | 0 |
| flymake | 1458.11 | 572.88 | 494.44 | 13067 | 0 | 0 |
| describe | 311.19 | 89.75 | 126.36 | 5004 | 0 | 0 |
| scroll | 106.73 | 23.89 | 46.17 | 645 | 0 | 0 |
| syntax | 1078.65 | 236.37 | 484.61 | 518 | 0 | 0 |
| magit | 514.76 | 210.74 | 168.00 | 6857 | 0 | 27 |

## 再実行レシピ

下記 scratch scripts をこの tree の `.lane-tmp/` に復元し、冒頭の package ライブラリを同じ場所へ置く。既存結果を skip するため再測定対象の JSON だけ退避する。通常 `python3 .lane-tmp/run.py`、warm native profile のみ `PROFILE_ONLY=1 python3 .lane-tmp/run.py`、GNU sampling のみ `GNU_PROFILE_ONLY=1 python3 .lane-tmp/run.py`。`python3 .lane-tmp/analyze.py` で TSV と集計 JSON を再生成する。watchdog と memory cap は runner 内にある。

### run.py

```python
import os,sys,gzip,shutil,subprocess,resource,json,time,hashlib
from pathlib import Path
root=Path.cwd(); d=root/'.lane-tmp'
rows='completion-files orderless-forw orderless-empty obarray-empty vertico-empty skk font-subr jit-subr font-org font-python comment uncomment indent-subr indent-python kbd replace occur re-search string-match org-global org-cycle org-parse org-export org-agenda org-tags byte-compile flymake describe scroll syntax magit'.split()
env=dict(os.environ,HOME=str(d/'home'),TMPDIR=str(d/'tmp'),NELISP_HOME=str(root),NELISP_GNU_LISP=str(root/'vendor/emacs-lisp'),CENSUS_ROOT=str(root),LC_ALL='C.UTF-8',TZ='UTC',XDG_CONFIG_HOME=str(d/'home/.config'),XDG_CACHE_HOME=str(d/'home/.cache'),GIT_CONFIG_GLOBAL=os.devnull,GIT_CONFIG_NOSYSTEM='1')
def limit(): resource.setrlimit(resource.RLIMIT_AS,(8388608*1024,8388608*1024))
if not (d/'subr.el').exists():
 (d/'subr.el').write_bytes(gzip.decompress(Path('/usr/local/share/emacs/31.1/lisp/subr.el.gz').read_bytes()))
 import argparse
 shutil.copyfile(argparse.__file__,d/'argparse.py')
 (d/'gen.org').write_text('#+TITLE: Census\n'+''.join(f'* TODO Heading {i} :work:tag{i%5}:\nSCHEDULED: <2026-12-{18+i%7:02d}>\nBody with *bold*, /italic/, [[https://example.org][link]].\n** Child {i}\nMore text.\n' for i in range(150)))
 (d/'small.el').write_text(';;; -*- lexical-binding: t; -*-\n'+''.join(f'(defun census-small-{i} (x) (+ x {i}))\n' for i in range(150)))
 # Valid sorted okuri-nasi dictionary; target exists near midpoint.
 lines=[';; okuri-ari entries.\n',';; okuri-nasi entries.\n']
 entries=[f'あ{i:05d} /候補{i}/仮名/\n' for i in range(2300)]+['かな /仮名/佳奈/\n']
 payload=''.join(lines)+''.join(sorted(entries))
 while len(payload.encode())<86000: payload+=';; padding for synthetic dictionary\n'
 (d/'SKK-JISYO').write_text(payload)
 (d/'d500').mkdir(exist_ok=True)
 for i in range(500): (d/'d500'/f'file-{i:04d}.el').touch()
 repo=d/'repo';repo.mkdir(exist_ok=True)
 for args in [['init','-q'],['config','user.name','Census'],['config','user.email','census@example.invalid']]: subprocess.run(['git','-C',str(repo),*args],check=True,env=env)
 (repo/'sample.el').write_text('(message "old")\n'*300)
 subprocess.run(['git','-C',str(repo),'add','sample.el'],check=True)
 subprocess.run(['git','-C',str(repo),'commit','-qm','fixture'],check=True)
 (repo/'sample.el').write_text('(message "new")\n'*300)
manifest={str(p.relative_to(root)):hashlib.sha256(p.read_bytes()).hexdigest() for p in [root/'target/nelisp',root/'build/nemacs-runtime.dump',d/'rows.el',d/'subr.el',d/'argparse.py',d/'gen.org',d/'SKK-JISYO']}
(d/'identity.json').write_text(json.dumps(manifest,indent=2))
for row in (sys.argv[1:] or rows):
 for engine,profile in ([('gnu',True)] if os.getenv('GNU_PROFILE_ONLY') else [('nelisp',True)] if os.getenv('PROFILE_ONLY') else [('gnu',False),('nelisp',False),('nelisp',True)]):
  tag=f'{row}.{engine}'+('.profile' if profile else '')
  if (d/(tag+'.json')).exists(): continue
  e=env|{'CENSUS_ROW':row}
  if profile:e['CENSUS_PROFILE']='1'
  prefix=['taskset','-c','12']
  if engine=='gnu':cmd=prefix+['emacs','--batch','-Q','--load',str(d/'rows.el')]
  else:cmd=prefix+[str(root/'target/nelisp'),'--cold-load-from',str(root/'build/nemacs-runtime.dump'),'--eval',f'(progn (nemacs-runtime-dump-reinit) (load "{d}/rows.el" nil t t))']
  t=time.monotonic()
  try:
   with (d/(tag+'.out')).open('w') as out,(d/(tag+'.err')).open('w') as err:
    p=subprocess.run(cmd,env=e,stdout=out,stderr=err,preexec_fn=limit,timeout=150)
   rc=p.returncode
  except subprocess.TimeoutExpired:rc='timeout'
  result={'row':row,'engine':engine,'profile':profile,'rc':rc,'seconds':time.monotonic()-t,'command':cmd}
  (d/(tag+'.json')).write_text(json.dumps(result))
  print(tag,rc,round(result['seconds'],2),flush=True)
```

### rows.el

```elisp
;;; -*- lexical-binding: t; -*-
(defvar census-root (getenv "CENSUS_ROOT"))
(defvar census-dir (expand-file-name ".lane-tmp/" census-root))
(defvar census-row (getenv "CENSUS_ROW"))
(defvar census-native (fboundp 'nelisp--profiler-control))
(setq user-emacs-directory (expand-file-name "home/.emacs.d/" census-dir)
      temporary-file-directory (expand-file-name "tmp/" census-dir)
      inhibit-message t make-backup-files nil create-lockfiles nil)
(dolist (p '("orderless" "vertico" "ddskk" "magit/lisp" "compat" "cond-let" "transient/lisp" "with-editor/lisp" "llama" "dash.el"))
  (add-to-list 'load-path (expand-file-name (concat "packages/" p) census-dir)))
(unless census-native
  (dolist (p '("" "emacs-lisp" "progmodes" "textmodes" "org" "vc"))
    (add-to-list 'load-path (expand-file-name p (expand-file-name "vendor/emacs-lisp/" census-root)) t)))
(require 'cl-lib)
(defvar census-work nil)
(defvar census-setup nil)
(defvar census-sink nil)
(defun census-file (name mode &optional strip)
  (switch-to-buffer (get-buffer-create " *census*"))
  (erase-buffer)
  (insert-file-contents (expand-file-name name census-dir))
  (when strip (goto-char (point-min)) (while (re-search-forward "^[ \t]+" nil t) (replace-match "")))
  (funcall mode) (setq buffer-file-name (expand-file-name name census-dir))
  (font-lock-mode 1)
  (goto-char (point-min)))
(cond
 ((equal census-row "completion-files")
  (setq default-directory (expand-file-name "d500/" census-dir)
        census-work (lambda () (completion-all-completions "" #'read-file-name-internal nil 0))))
 ((equal census-row "orderless-forw")
  (require 'orderless)
  (defvar census-candidates nil)
  (dotimes (i 3000) (push (format "forward-command-%04d" i) census-candidates))
  (setq census-work (lambda () (orderless-all-completions "forw" census-candidates nil 4))))
 ((member census-row '("orderless-empty" "obarray-empty" "vertico-empty"))
  (require 'orderless)
  (when (equal census-row "vertico-empty") (require 'vertico))
  (setq census-work
        (cond ((equal census-row "orderless-empty") (lambda () (orderless-all-completions "" obarray #'commandp 0)))
              ((equal census-row "obarray-empty") (lambda () (all-completions "" obarray #'commandp)))
              (t (lambda () (let ((minibuffer-completion-table obarray)
                                  (minibuffer-completion-predicate #'commandp)
                                  (minibuffer-completion-confirm nil)
                                  (completion-styles '(orderless basic))
                                  (vertico--input nil) (vertico--candidates nil)
                                  (vertico--index -1) (vertico--total 0))
                             (vertico--recompute 0 "")))))))
 ((equal census-row "skk")
  (require 'skk) (require 'skk-num)
  (setq skk-jisyo-code 'utf-8-unix skk-large-jisyo (cons (expand-file-name "SKK-JISYO" census-dir) 'utf-8-unix)
        skk-henkan-key "かな" skk-henkan-okurigana nil skk-okuri-char nil)
  (setq census-work (lambda () (skk-search-jisyo-file skk-large-jisyo 0))))
 ((member census-row '("font-subr" "jit-subr" "font-org" "font-python"))
  (require 'font-lock) (require 'jit-lock)
  (let ((orgp (equal census-row "font-org")) (pyp (equal census-row "font-python")))
    (require (cond (orgp 'org) (pyp 'python) (t 'lisp-mode)))
    (setq census-setup (lambda () (census-file (cond (orgp "gen.org") (pyp "argparse.py") (t "subr.el"))
                                             (cond (orgp #'org-mode) (pyp #'python-mode) (t #'emacs-lisp-mode)))
                               (when (equal census-row "jit-subr")
                                 (font-lock-set-defaults)
                                 (setq-local jit-lock-functions '(font-lock-fontify-region))))
          census-work (cond ((equal census-row "jit-subr")
                             (lambda () (dotimes (i 5) (jit-lock-fontify-now (+ 1 (* i 500)) (+ 501 (* i 500))))))
                            ((equal census-row "font-subr")
                             (lambda () (font-lock-ensure (point-min) (save-excursion (forward-line 200) (point)))))
                            (t (lambda () (font-lock-ensure (point-min) (point-max))))))))
 ((member census-row '("comment" "uncomment" "indent-subr" "indent-python"))
  (require 'newcomment) (require 'lisp-mode) (require 'python)
  (setq census-setup
        (lambda ()
          (census-file (if (equal census-row "indent-python") "argparse.py" "subr.el")
                       (if (equal census-row "indent-python") #'python-mode #'emacs-lisp-mode)
                       (equal census-row "indent-subr"))
          (unless (equal census-row "indent-python")
            (goto-char (point-min)) (forward-line 3000) (delete-region (point) (point-max)))
          (when (equal census-row "uncomment") (comment-region (point-min) (point-max))))
        census-work (cond ((equal census-row "comment") (lambda () (comment-region (point-min) (point-max))))
                          ((equal census-row "uncomment") (lambda () (uncomment-region (point-min) (point-max))))
                          (t (lambda () (indent-region (point-min) (point-max)))))))
 ((equal census-row "kbd")
  (setq census-setup (lambda () (switch-to-buffer (get-buffer-create " *census*")) (erase-buffer) (fundamental-mode))
        census-work (lambda () (execute-kbd-macro (make-string 1000 ?a)))))
 ((member census-row '("replace" "occur" "re-search" "syntax" "scroll"))
  (require 'replace) (require 'lisp-mode)
  (setq census-setup (lambda () (census-file "subr.el" #'emacs-lisp-mode))
        census-work
        (cond ((equal census-row "replace") (lambda () (perform-replace "defun" "DEFUN" nil nil nil)))
              ((equal census-row "occur") (lambda () (occur "defun")))
              ((equal census-row "re-search") (lambda () (while (re-search-forward "\\_<[a-z-]+\\_>" nil t))))
              ((equal census-row "syntax") (lambda () (dotimes (i 20) (syntax-ppss (+ 1 (/ (* i (1- (point-max))) 20))))))
              (t (lambda () (goto-char (point-max))
                   (set-window-start (selected-window) (point-max))
                   (dotimes (_ 20) (scroll-down-command)))))))
 ((equal census-row "string-match")
  (defvar census-strings nil)
  (dotimes (i 20000) (push (format "forward-command-%d.el" i) census-strings))
  (setq census-work (lambda () (dolist (s census-strings)
                               (dolist (r '("forw" "^forward" "command" "[0-9]+" "\\.el$" "a.*d" "[-a-z]+" "x+" "\\_<command\\_>" "[aeiou]" "foo\\|bar" "d-[0-9]"))
                                 (setq census-sink (string-match-p r s)))))))
 ((member census-row '("org-global" "org-cycle" "org-parse" "org-export" "org-agenda" "org-tags"))
  (require 'org) (require 'org-agenda) (require 'ox-html)
  (setq org-agenda-files (list (expand-file-name "gen.org" census-dir)) org-agenda-span 7
        org-export-use-babel nil org-confirm-babel-evaluate nil org-agenda-start-day "2026-12-18"
        census-setup (lambda () (census-file "gen.org" #'org-mode))
        census-work
        (cond ((equal census-row "org-global") (lambda () (dotimes (_ 3) (org-global-cycle))))
              ((equal census-row "org-cycle") (lambda () (org-cycle)))
              ((equal census-row "org-parse") (lambda () (org-element-parse-buffer)))
              ((equal census-row "org-export") (lambda () (org-export-as 'html nil nil t)))
              ((equal census-row "org-agenda") (lambda () (org-agenda-list nil "2026-12-18" 7)))
              (t (lambda () (org-tags-view nil "work"))))))
 ((equal census-row "byte-compile")
  (require 'bytecomp)
  (setq census-work (lambda () (byte-compile-file (expand-file-name "small.el" census-dir)))))
 ((equal census-row "flymake")
  (require 'flymake) (require 'elisp-mode)
  (setq census-setup (lambda () (census-file "small.el" #'emacs-lisp-mode) (flymake-mode 1))
        census-work (lambda () (flymake-start))))
 ((equal census-row "describe")
  (require 'help-fns)
  (setq census-work (lambda () (describe-function 'forward-char))))
 ((equal census-row "magit")
  (require 'magit)
  (setq default-directory (expand-file-name "repo/" census-dir)
        census-work (lambda () (magit-diff-unstaged))))
 (t (error "Unknown row %s" census-row)))
(defvar census-times nil)
(when (and (getenv "CENSUS_PROFILE") (not census-native)) (require 'profiler))
(when (getenv "CENSUS_PROFILE")
  (when census-setup (funcall census-setup))
  (funcall census-work))
(dotimes (_ (if (getenv "CENSUS_PROFILE") 1 3))
  (when census-setup (funcall census-setup))
  (garbage-collect)
  (let ((profile (getenv "CENSUS_PROFILE")))
    (when (and profile census-native) (nelisp--profiler-control 0))
    (when (and profile (not census-native)) (profiler-start 'cpu))
    (let ((start (float-time)))
      (setq census-sink (funcall census-work))
      (push (* 1000 (- (float-time) start)) census-times))
    (when (and profile (not census-native))
      (profiler-stop)
      (with-temp-file (expand-file-name (concat census-row ".gnu-samples.el") census-dir)
        (let ((log profiler-cpu-log) (total 0) (rx 0))
          (maphash (lambda (stack count)
                     (setq total (+ total count))
                     (when (cl-some (lambda (fn)
                                      (and (symbolp fn)
                                           (string-match-p "\\`\\(re-search-\\|looking-at\\|string-match\\)" (symbol-name fn))))
                                    stack)
                       (setq rx (+ rx count)))
                     (prin1 (list (mapcar (lambda (fn) (if (symbolp fn) fn '[closure])) stack) count) (current-buffer))
                     (terpri (current-buffer))) log)
          (princ (format "GNU-SAMPLES\t%d\t%d\n" total rx)))))
    (when (and profile census-native)
      (nelisp--profiler-control 1)
      (nelisp--profiler-control 2 (expand-file-name (concat census-row ".raw") census-dir)))))
(princ (format "CENSUS\t%s\t%S\n" census-row (reverse census-times)))
(princ (format "RESULT\t%S\tbuffer=%d\n"
               (if (stringp census-sink) (list 'string (length census-sink))
                 (if (listp census-sink) (list 'list (safe-length census-sink))
                   (type-of census-sink))) (buffer-size)))
(when (equal census-row "skk")
  (unless (member "仮名" census-sink) (error "SKK fixture lookup failed: %S" census-sink)))
(kill-emacs 0)
```

### analyze.py

```python
import csv,json,re,statistics,importlib.util,collections
from pathlib import Path
d=Path('.lane-tmp');root=Path.cwd()
sp=importlib.util.spec_from_file_location('prof',root/'tools/dev/nelisp-profiler.py');p=importlib.util.module_from_spec(sp);sp.loader.exec_module(p)
lead=[('completion-files',50,.4),('orderless-forw',72,.8),('orderless-empty',268,24),('obarray-empty',85,17),('vertico-empty',162,25),('skk',1.4,.02),('font-subr',265,6.5),('jit-subr',395,6.9),('font-org',160,6.4),('font-python',190,24),('comment',532,13),('uncomment',5283,249),('indent-subr',4702,141),('indent-python',2874,178),('kbd',2427,197),('replace',270,5),('occur',227,4.6),('re-search',266,30),('string-match',844,135),('org-global',145,5.2),('org-cycle',128,7.8),('org-parse',2637,141),('org-export',9879,603),('org-agenda',4828,271),('org-tags',1074,69),('byte-compile',374,13.6),('flymake',867,23.5),('describe',160,32),('scroll',3.4,.4),('syntax',91,16),('magit',703,8.7)]
classes=['regexp','syntax','buffer_text','symbols','evaluator','gc_alloc','redisplay_command','process_io','other']
evalnames=set('let let* if cond while progn prog1 prog2 and or setq quote function lambda closure funcall apply eval catch throw unwind-protect condition-case save-excursion save-restriction save-current-buffer defvar defconst interactive boundp fboundp symbol-value set makunbound'.split())
def cls(n):
 if re.search(r'^(nlre|nelisp-rx|nelisp--rx)|^(re-search|looking-at|string-match|search-forward|search-backward|posix-|set-match-data|match-|regexp-)',n):return 'regexp'
 if re.search(r'syntax|parse-partial-sexp|forward-sexp|backward-sexp|scan-sexps|scan-lists',n):return 'syntax'
 if re.search(r'property|properties|nelisp--tp|nelisp--gb|marker|emacs-buffer|buffer-substring|buffer-string|char-after|char-before|char-equal|insert|delete-region|delete-char|goto-char|point-|^point$|forward-char|forward-line|line-beginning|line-end|current-column',n):return 'buffer_text'
 if re.search(r'intern|mapatoms|obarray|all-completions|commandp|symbol-name',n):return 'symbols'
 if n in evalnames or re.search(r'^byte-code|^nelisp--eval|^nelisp--funcall',n):return 'evaluator'
 if re.search(r'garbage|^cons$|^list$|make-vector|make-string|^vector$|^make-hash-table$',n):return 'gc_alloc'
 if re.search(r'redisplay|window|scroll|command-execute|command-loop|execute-kbd|self-insert',n):return 'redisplay_command'
 if re.search(r'process|file-|directory|read-file|write-region|read-region|syscall|ptr-read|ptr-write',n):return 'process_io'
 return 'other'
def timing(row,engine):
 path=d/f'{row}.{engine}.out';meta=d/f'{row}.{engine}.json'
 if not meta.exists() or json.loads(meta.read_text())['rc']!=0:return None
 m=re.search(r'CENSUS\t[^\t]+\t\(([^)]+)\)',path.read_text())
 return statistics.median(map(float,m[1].split())) if m else None
index={}
for folder in ['scripts','lisp','src','packages','vendor/emacs-lisp','.lane-tmp/packages']:
 for path in (root/folder).rglob('*.el'):
  if not path.is_file():continue
  if path.stat().st_size>5000000:continue
  for i,line in enumerate(path.read_text(errors='replace').splitlines(),1):
   m=re.search(r'\(def(?:un|subst|macro|alias)\s+\x27?([^\s()]+)',line)
   if m:index.setdefault(m[1],[]).append(f'{path.relative_to(root)}:{i}')
out=[];details={};rank=collections.defaultdict(float);sources={};total=0;weighted=collections.Counter()
for row,ln,lg in lead:
 n=timing(row,'nelisp');g=timing(row,'gnu');r=n/g if n is not None and g else None
 record={'row':row,'nelisp_ms':n,'gnu_ms':g,'ratio':r,'lead_ratio':ln/lg,'reproduced':('YES' if .5<=r/(ln/lg)<=2 else 'NO') if r is not None else 'ERROR'}
 raw=d/f'{row}.raw'
 if raw.exists() and n is not None:
  fs,es,*meta=p.read_profile(raw);s=sum(f[2] for f in fs);c=collections.Counter()
  for name,calls,selfns,inc,tiers in fs:
   c[cls(name)]+=selfns
   if cls(name)!='regexp':rank[name]+=n*selfns/s;sources[name]=(p.TIERS[max(range(5),key=tiers.__getitem__)],index.get(name,['runtime/inlined: unresolved']))
  for k in classes:record[k+'_self_pct']=100*c[k]/s;weighted[k]+=n*c[k]/s
  record['gc_actual_pct']='NA: charged to allocating activation'
  # Inclusive public boundary times: report separately; overlapping by design.
  roots=['re-search-forward','re-search-backward','looking-at','looking-at-p','string-match','string-match-p','syntax-ppss','parse-partial-sexp','forward-sexp','syntax-propertize']
  inclusive={f[0]:f[3]/1e6 for f in fs if f[0] in roots}
  # Regex inclusive interval: greatest root is a lower proxy; summed roots an overlapping upper proxy.
  rx=[f[3] for f in fs if f[0] in roots[:6]]
  wall=meta[3]-meta[2]
  low=min(1,max(rx,default=0)/max(wall,1));high=min(1,sum(rx)/max(wall,1))
  record.update(rx_inclusive_proxy_low_pct=100*low,rx_inclusive_proxy_high_pct=100*high,
    ratio_gnu_rx_scenario_low=(r*(1-high)+high) if r is not None else None,
    ratio_gnu_rx_scenario_high=(r*(1-low)+low) if r is not None else None,
    rx_exec_self_pct=100*sum(f[2] for f in fs if f[0]=='nelisp--rx-exec')/s,
    lisp_backtracker_inclusive_ms=sum(f[3] for f in fs if f[0]=='nlre--string-match-lisp-1')/1e6,
    profile_self_ms=s/1e6,profile_wall_ms=meta[3]/1e6,profile_accounting_ms=meta[2]/1e6,
    profile_unnamed_calls=meta[0],profile_dropped_edges=meta[1],profile_recovered=meta[5])
  gp=d/f'{row}.gnu.profile.out'
  if gp.exists():
   gm=re.search(r'GNU-SAMPLES\t(\d+)\t(\d+)',gp.read_text())
   if gm:
    ns,nrx=map(int,gm.groups());record['gnu_samples']=ns;record['gnu_rx_sample_pct']=100*nrx/ns if ns else None
    if ns>=30 and r is not None:
     record['ratio_gnu_rx_sample_scenario_low']=r*(1-high)+nrx/ns
     record['ratio_gnu_rx_sample_scenario_high']=r*(1-low)+nrx/ns
  total+=n
  details[row]={'top':[(f[0],f[2]/1e6,100*f[2]/s,p.TIERS[max(range(5),key=f[4].__getitem__)],index.get(f[0],[])) for f in sorted(fs,key=lambda x:-x[2])[:5]],'inclusive':inclusive}
 out.append(record)
headers=list(dict.fromkeys(k for rec in out for k in rec))
with (d/'census.tsv').open('w') as f:
 w=csv.DictWriter(f,fieldnames=headers,delimiter='\t',lineterminator='\n');w.writeheader();w.writerows([{k:('NA' if rec.get(k) is None else round(rec[k],5) if isinstance(rec[k],float) else rec[k]) for k in headers} for rec in out])
(d/'analysis.json').write_text(json.dumps({'rows':out,'details':details,'weighted_ms':dict(weighted),'total_ms':total,'rank':[(k,v,sources[k]) for k,v in sorted(rank.items(),key=lambda kv:-kv[1])[:40]]},indent=2))
print('Measured',sum(x['ratio'] is not None for x in out),'of',len(out),'profiles',len(details),'reproduced',sum(x['reproduced']=='YES' for x in out))
print('Weighted',total,{k:round(100*v/total,1) for k,v in weighted.items()})
print('Top',[(k,round(v,1)) for k,v in sorted(rank.items(),key=lambda kv:-kv[1])[:12]])
```
