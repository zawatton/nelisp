;;; ir-rjp-row.el --- Japanese category search with a literal suffix -*- lexical-binding: t; -*-

(defconst selfgate-rjp-patterns '("\\cj+日本語" "\\cj日本語" "\\cj+"))

(defconst selfgate-rjp-prose
  "朝から細い雨が降っていたので、駅前の店で温かいお茶を飲んだ。通りには傘をさした人たちが行き交い、古い時計の音が聞こえてきた。
海辺の図書館では、旅人が日本語の地図を広げて帰りの道を調べていた。窓の向こうに白い船が見え、カモメが低く飛んでいった。
裏山の小道を歩くと、青いアジサイの葉に朝露が残っていた。石段の上には木のベンチがあり、風が吹くたびに枝が揺れた。
夕方になって市場へ出かけると、魚屋の前に小さな列ができていた。店の奥からラジオの声と、包丁で板をたたく音がした。
子どもたちは公園で拾った木の実を、色と大きさで分けて遊んだ。砂場のそばでは、茶色い犬が水を飲んでから草の上に座った。
博物館の展示室には、古いカメラや手作りのレンズが並んでいた。日本語の案内には日本語の見本が添えられ、客は順番にのぞきこんだ。
橋の下を流れる川は雪解けの水で増え、普段よりも深い音を立てた。水面の向こうで、黒い鳥が小石の間を歩き回っていた。
坂の途中にあるパン屋は、晴れた日には窓を開けて商品を並べる。焼きたてのクロワッサンの香りが角を曲がるところまで届いた。
田んぼのあぜ道には水路があり、丸い石のそばに小さなカエルがいた。夕日を浴びた水は金色に光り、遠くで電車が通り過ぎた。
庭に出て草を抜いていると、先週植えたばかりの種が芽を出していた。じょうろで水をやると、柔らかい土がゆっくり色を変えた。
商店街の向かいにある店では、棚の上に古いポスターが貼ってあった。通りの端に立つ花屋は、朝になるとバケツに水をくんだ。
夜の広場では街灯がともり、屋台の人たちが仕事を終えて帰っていった。公園の入り口に残った自転車のベルが風でかすかに鳴った。
山あいの駅で降りた乗客は、木の階段を上ってバスの時刻を調べた。冷たい風に乗って、どこかの家から夕食の香りが流れてきた。
工房の屋根では雪が少しずつとけ、軒先に並んだつららから水が落ちていた。職人は戸を開けて道具を運び出し、机の上を片付けた。
港の近くの喫茶店では、自家製のジャムを添えたトーストが運ばれていた。明るい窓辺の席から、船に荷物を積む作業が見えた。
")

(defun selfgate-rjp-insert (copies)
  (dotimes (_ copies) (insert selfgate-rjp-prose)))

(defun selfgate-rjp-step ()
  (byte-compile
   '(lambda (regexp)
      (goto-char (point-min))
      (let ((count 0))
        (while (re-search-forward regexp nil t)
          (setq count (1+ count)))
        count))))

(defun selfgate-rjp (n)
  "Scan about 30 KB of Japanese prose with three category regexps."
  (with-temp-buffer
    (selfgate-rjp-insert 12)
    (let ((step (selfgate-rjp-step)))
      (unless (byte-code-function-p step)
        (error "The Japanese search step must be byte-compiled"))
      (dotimes (_ n)
        (let ((expected '(24 36 180)))
          (dolist (regexp selfgate-rjp-patterns)
            (unless (= (funcall step regexp) (pop expected))
              (error "Unexpected Japanese category match count for %S" regexp)))))))
  (princ "IR-ROW-COMPLETE\n"))
