none t bare insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t bare insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t bare insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t bare insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo nil
 hooks t nil
none t bare inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t bare delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo nil
 hooks t nil
none t bare delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo nil
 hooks t nil
none t bare delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo nil
 hooks t nil
none t bare delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t bare delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t bare region: ok "01236789" 5 nil
 log ((global 5 7))
 undo nil
 hooks t nil
none t bare region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo nil
 hooks t nil
none t bare region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t bare region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t bare region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t read-only insert: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t read-only insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t read-only insert-multi: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t read-only insert-prop: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t read-only inherit: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t read-only delete: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t read-only delete-back: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t read-only delete-3: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t read-only delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t read-only delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t read-only region: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t read-only region-back: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t read-only region-away: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t read-only region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t read-only region-marker: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t inhibit-read-only insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t inhibit-read-only insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t inhibit-read-only insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t inhibit-read-only insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo nil
 hooks t nil
none t inhibit-read-only inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t inhibit-read-only delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo nil
 hooks t nil
none t inhibit-read-only delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo nil
 hooks t nil
none t inhibit-read-only delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo nil
 hooks t nil
none t inhibit-read-only delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t inhibit-read-only delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t inhibit-read-only region: ok "01236789" 5 nil
 log ((global 5 7))
 undo nil
 hooks t nil
none t inhibit-read-only region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo nil
 hooks t nil
none t inhibit-read-only region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t inhibit-read-only region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t inhibit-read-only region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t combine insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t combine insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t combine insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t combine insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo nil
 hooks t nil
none t combine inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t combine delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo nil
 hooks t nil
none t combine delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo nil
 hooks t nil
none t combine delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo nil
 hooks t nil
none t combine delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t combine delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t combine region: ok "01236789" 5 nil
 log ((global 5 7))
 undo nil
 hooks t nil
none t combine region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo nil
 hooks t nil
none t combine region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t combine region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t combine region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t overlay insert: ok "0123xy456789" 7 nil
 log ((global 5 5) (ov nil 5 5 nil) (ov t 5 7 0))
 undo nil
 hooks t nil
none t overlay insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t overlay insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5) (ov nil 5 5 nil) (ov t 5 7 0))
 undo nil
 hooks t nil
none t overlay insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5) (ov nil 5 5 nil) (ov t 5 7 0))
 undo nil
 hooks t nil
none t overlay inherit: ok "0123xy456789" 7 nil
 log ((global 5 5) (ov nil 5 5 nil) (ov t 5 7 0))
 undo nil
 hooks t nil
none t overlay delete: ok "012356789" 5 nil
 log ((global 5 6) (ov nil 5 6 nil) (ov t 5 5 1))
 undo nil
 hooks t nil
none t overlay delete-back: ok "012456789" 4 nil
 log ((global 4 5) (ov nil 4 5 nil) (ov t 4 4 1))
 undo nil
 hooks t nil
none t overlay delete-3: ok "0123789" 5 nil
 log ((global 5 8) (ov nil 5 8 nil) (ov t 5 5 3))
 undo nil
 hooks t nil
none t overlay delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t overlay delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t overlay region: ok "01236789" 5 nil
 log ((global 5 7) (ov nil 5 7 nil) (ov t 5 5 2))
 undo nil
 hooks t nil
none t overlay region-back: ok "01456789" 3 nil
 log ((global 3 5) (ov nil 3 5 nil) (ov t 3 3 2))
 undo nil
 hooks t nil
none t overlay region-away: ok "03456789" 3 nil
 log ((global 2 4) (ov nil 2 4 nil) (ov t 2 2 2))
 undo nil
 hooks t nil
none t overlay region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t overlay region-marker: ok "03456789" 3 nil
 log ((global 2 4) (ov nil 2 4 nil) (ov t 2 2 2))
 undo nil
 hooks t nil
none t unmodified insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t unmodified insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t unmodified insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t unmodified insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo nil
 hooks t nil
none t unmodified inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t unmodified delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo nil
 hooks t nil
none t unmodified delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo nil
 hooks t nil
none t unmodified delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo nil
 hooks t nil
none t unmodified delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t unmodified delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t unmodified region: ok "01236789" 5 nil
 log ((global 5 7))
 undo nil
 hooks t nil
none t unmodified region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo nil
 hooks t nil
none t unmodified region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t unmodified region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t unmodified region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t first-change insert: ok "0123xy456789" 7 nil
 log ((first) (global 5 5))
 undo nil
 hooks t nil
none t first-change insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t first-change insert-multi: ok "0123é日456789" 7 nil
 log ((first) (global 5 5))
 undo nil
 hooks t nil
none t first-change insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((first) (global 5 5))
 undo nil
 hooks t nil
none t first-change inherit: ok "0123xy456789" 7 nil
 log ((first) (global 5 5))
 undo nil
 hooks t nil
none t first-change delete: ok "012356789" 5 nil
 log ((first) (global 5 6))
 undo nil
 hooks t nil
none t first-change delete-back: ok "012456789" 4 nil
 log ((first) (global 4 5))
 undo nil
 hooks t nil
none t first-change delete-3: ok "0123789" 5 nil
 log ((first) (global 5 8))
 undo nil
 hooks t nil
none t first-change delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t first-change delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t first-change region: ok "01236789" 5 nil
 log ((first) (global 5 7))
 undo nil
 hooks t nil
none t first-change region-back: ok "01456789" 3 nil
 log ((first) (global 3 5))
 undo nil
 hooks t nil
none t first-change region-away: ok "03456789" 3 nil
 log ((first) (global 2 4))
 undo nil
 hooks t nil
none t first-change region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t first-change region-marker: ok "03456789" 3 nil
 log ((first) (global 2 4))
 undo nil
 hooks t nil
none t text-read-only insert: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t text-read-only insert-empty: ok "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t text-read-only insert-multi: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t text-read-only insert-prop: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t text-read-only inherit: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t text-read-only delete: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t text-read-only delete-back: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t text-read-only delete-3: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t text-read-only delete-0: ok "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t text-read-only delete-far: end-of-buffer "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t text-read-only region: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t text-read-only region-back: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t text-read-only region-away: ok "03456789" 3 ((2 5 (read-only t)))
 log ((global 4 7) (global 2 4))
 undo nil
 hooks t nil
none t text-read-only region-empty: ok "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t text-read-only region-marker: ok "03456789" 3 ((2 5 (read-only t)))
 log ((global 4 7) (global 2 4))
 undo nil
 hooks t nil
none t text-hooks insert: ok "0123xy456789" 7 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))) (7 9 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (global 5 5))
 undo nil
 hooks t nil
none t text-hooks insert-empty: ok "0123456789" 5 ((4 7 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7))
 undo nil
 hooks t nil
none t text-hooks insert-multi: ok "0123é日456789" 7 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))) (7 9 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (global 5 5))
 undo nil
 hooks t nil
none t text-hooks insert-prop: ok "0123pq456789" 7 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))) (5 7 (zz 1)) (7 9 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (global 5 5))
 undo nil
 hooks t nil
none t text-hooks inherit: ok "0123xy456789" 7 ((4 9 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (global 5 5))
 undo nil
 hooks t nil
none t text-hooks delete: ok "012356789" 5 ((4 6 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (mod 5 6) (global 5 6))
 undo nil
 hooks t nil
none t text-hooks delete-back: ok "012456789" 4 ((4 6 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (mod 4 5) (global 4 5))
 undo nil
 hooks t nil
none t text-hooks delete-3: ok "0123789" 5 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (mod 5 8) (global 5 8))
 undo nil
 hooks t nil
none t text-hooks delete-0: ok "0123456789" 5 ((4 7 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7))
 undo nil
 hooks t nil
none t text-hooks delete-far: end-of-buffer "0123456789" 5 ((4 7 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7))
 undo nil
 hooks t nil
none t text-hooks region: ok "01236789" 5 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (mod 5 7) (global 5 7))
 undo nil
 hooks t nil
none t text-hooks region-back: ok "01456789" 3 ((3 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (mod 3 5) (global 3 5))
 undo nil
 hooks t nil
none t text-hooks region-away: ok "03456789" 3 ((2 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (global 2 4))
 undo nil
 hooks t nil
none t text-hooks region-empty: ok "0123456789" 5 ((4 7 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7))
 undo nil
 hooks t nil
none t text-hooks region-marker: ok "03456789" 3 ((2 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (global 2 4))
 undo nil
 hooks t nil
none t behind insert: ok "0123xy456789" 7 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5) (global 5 5) (behind 5 7))
 undo nil
 hooks t nil
none t behind insert-empty: ok "0123456789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5))
 undo nil
 hooks t nil
none t behind insert-multi: ok "0123é日456789" 7 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5) (global 5 5) (behind 5 7))
 undo nil
 hooks t nil
none t behind insert-prop: ok "0123pq456789" 7 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))) (5 7 (zz 1)))
 log ((global 3 5) (global 5 5) (behind 5 7))
 undo nil
 hooks t nil
none t behind inherit: ok "0123xy456789" 7 ((3 7 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5) (global 5 5) (behind 5 7))
 undo nil
 hooks t nil
none t behind delete: ok "012356789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5) (global 5 6))
 undo nil
 hooks t nil
none t behind delete-back: ok "012456789" 4 ((3 4 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5) (global 4 5))
 undo nil
 hooks t nil
none t behind delete-3: ok "0123789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5) (global 5 8))
 undo nil
 hooks t nil
none t behind delete-0: ok "0123456789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5))
 undo nil
 hooks t nil
none t behind delete-far: end-of-buffer "0123456789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5))
 undo nil
 hooks t nil
none t behind region: ok "01236789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5) (global 5 7))
 undo nil
 hooks t nil
none t behind region-back: ok "01456789" 3 nil
 log ((global 3 5) (global 3 5))
 undo nil
 hooks t nil
none t behind region-away: ok "03456789" 3 ((2 3 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5) (global 2 4))
 undo nil
 hooks t nil
none t behind region-empty: ok "0123456789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5))
 undo nil
 hooks t nil
none t behind region-marker: ok "03456789" 3 ((2 3 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5) (global 2 4))
 undo nil
 hooks t nil
none t in-front insert: ok "0123xy456789" 7 ((7 9 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7) (global 5 5) (in-front 5 7))
 undo nil
 hooks t nil
none t in-front insert-empty: ok "0123456789" 5 ((5 7 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7))
 undo nil
 hooks t nil
none t in-front insert-multi: ok "0123é日456789" 7 ((7 9 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7) (global 5 5) (in-front 5 7))
 undo nil
 hooks t nil
none t in-front insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)) (7 9 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7) (global 5 5) (in-front 5 7))
 undo nil
 hooks t nil
none t in-front inherit: ok "0123xy456789" 7 ((7 9 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7) (global 5 5) (in-front 5 7))
 undo nil
 hooks t nil
none t in-front delete: ok "012356789" 5 ((5 6 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7) (global 5 6))
 undo nil
 hooks t nil
none t in-front delete-back: ok "012456789" 4 ((4 6 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7) (global 4 5))
 undo nil
 hooks t nil
none t in-front delete-3: ok "0123789" 5 nil
 log ((global 5 7) (global 5 8))
 undo nil
 hooks t nil
none t in-front delete-0: ok "0123456789" 5 ((5 7 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7))
 undo nil
 hooks t nil
none t in-front delete-far: end-of-buffer "0123456789" 5 ((5 7 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7))
 undo nil
 hooks t nil
none t in-front region: ok "01236789" 5 nil
 log ((global 5 7) (global 5 7))
 undo nil
 hooks t nil
none t in-front region-back: ok "01456789" 3 ((3 5 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7) (global 3 5))
 undo nil
 hooks t nil
none t in-front region-away: ok "03456789" 3 ((3 5 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7) (global 2 4))
 undo nil
 hooks t nil
none t in-front region-empty: ok "0123456789" 5 ((5 7 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7))
 undo nil
 hooks t nil
none t in-front region-marker: ok "03456789" 3 ((3 5 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7) (global 2 4))
 undo nil
 hooks t nil
none t category insert: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t category insert-empty: ok "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t category insert-multi: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t category insert-prop: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t category inherit: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t category delete: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t category delete-back: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t category delete-3: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t category delete-0: ok "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t category delete-far: end-of-buffer "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t category region: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t category region-back: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t category region-away: ok "03456789" 3 ((2 5 (category se-cat)))
 log ((global 4 7) (global 2 4))
 undo nil
 hooks t nil
none t category region-empty: ok "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none t category region-marker: ok "03456789" 3 ((2 5 (category se-cat)))
 log ((global 4 7) (global 2 4))
 undo nil
 hooks t nil
none t default-props insert: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none t default-props insert-empty: ok "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none t default-props insert-multi: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none t default-props insert-prop: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none t default-props inherit: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none t default-props delete: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none t default-props delete-back: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none t default-props delete-3: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none t default-props delete-0: ok "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none t default-props delete-far: end-of-buffer "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none t default-props region: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none t default-props region-back: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none t default-props region-away: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none t default-props region-empty: ok "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none t default-props region-marker: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none t face-around insert: ok "0123xy456789" 7 ((2 5 (face bold)) (7 11 (face bold)))
 log ((global 2 9) (global 5 5))
 undo nil
 hooks t nil
none t face-around insert-empty: ok "0123456789" 5 ((2 9 (face bold)))
 log ((global 2 9))
 undo nil
 hooks t nil
none t face-around insert-multi: ok "0123é日456789" 7 ((2 5 (face bold)) (7 11 (face bold)))
 log ((global 2 9) (global 5 5))
 undo nil
 hooks t nil
none t face-around insert-prop: ok "0123pq456789" 7 ((2 5 (face bold)) (5 7 (zz 1)) (7 11 (face bold)))
 log ((global 2 9) (global 5 5))
 undo nil
 hooks t nil
none t face-around inherit: ok "0123xy456789" 7 ((2 11 (face bold)))
 log ((global 2 9) (global 5 5))
 undo nil
 hooks t nil
none t face-around delete: ok "012356789" 5 ((2 8 (face bold)))
 log ((global 2 9) (global 5 6))
 undo nil
 hooks t nil
none t face-around delete-back: ok "012456789" 4 ((2 8 (face bold)))
 log ((global 2 9) (global 4 5))
 undo nil
 hooks t nil
none t face-around delete-3: ok "0123789" 5 ((2 6 (face bold)))
 log ((global 2 9) (global 5 8))
 undo nil
 hooks t nil
none t face-around delete-0: ok "0123456789" 5 ((2 9 (face bold)))
 log ((global 2 9))
 undo nil
 hooks t nil
none t face-around delete-far: end-of-buffer "0123456789" 5 ((2 9 (face bold)))
 log ((global 2 9))
 undo nil
 hooks t nil
none t face-around region: ok "01236789" 5 ((2 7 (face bold)))
 log ((global 2 9) (global 5 7))
 undo nil
 hooks t nil
none t face-around region-back: ok "01456789" 3 ((2 7 (face bold)))
 log ((global 2 9) (global 3 5))
 undo nil
 hooks t nil
none t face-around region-away: ok "03456789" 3 ((2 7 (face bold)))
 log ((global 2 9) (global 2 4))
 undo nil
 hooks t nil
none t face-around region-empty: ok "0123456789" 5 ((2 9 (face bold)))
 log ((global 2 9))
 undo nil
 hooks t nil
none t face-around region-marker: ok "03456789" 3 ((2 7 (face bold)))
 log ((global 2 9) (global 2 4))
 undo nil
 hooks t nil
none t face-ends insert: ok "0123xy456789" 7 ((3 5 (face bold)) (7 10 (zz 2)))
 log ((global 3 5) (global 5 8) (global 5 5))
 undo nil
 hooks t nil
none t face-ends insert-empty: ok "0123456789" 5 ((3 5 (face bold)) (5 8 (zz 2)))
 log ((global 3 5) (global 5 8))
 undo nil
 hooks t nil
none t face-ends insert-multi: ok "0123é日456789" 7 ((3 5 (face bold)) (7 10 (zz 2)))
 log ((global 3 5) (global 5 8) (global 5 5))
 undo nil
 hooks t nil
none t face-ends insert-prop: ok "0123pq456789" 7 ((3 5 (face bold)) (5 7 (zz 1)) (7 10 (zz 2)))
 log ((global 3 5) (global 5 8) (global 5 5))
 undo nil
 hooks t nil
none t face-ends inherit: ok "0123xy456789" 7 ((3 7 (face bold)) (7 10 (zz 2)))
 log ((global 3 5) (global 5 8) (global 5 5))
 undo nil
 hooks t nil
none t face-ends delete: ok "012356789" 5 ((3 5 (face bold)) (5 7 (zz 2)))
 log ((global 3 5) (global 5 8) (global 5 6))
 undo nil
 hooks t nil
none t face-ends delete-back: ok "012456789" 4 ((3 4 (face bold)) (4 7 (zz 2)))
 log ((global 3 5) (global 5 8) (global 4 5))
 undo nil
 hooks t nil
none t face-ends delete-3: ok "0123789" 5 ((3 5 (face bold)))
 log ((global 3 5) (global 5 8) (global 5 8))
 undo nil
 hooks t nil
none t face-ends delete-0: ok "0123456789" 5 ((3 5 (face bold)) (5 8 (zz 2)))
 log ((global 3 5) (global 5 8))
 undo nil
 hooks t nil
none t face-ends delete-far: end-of-buffer "0123456789" 5 ((3 5 (face bold)) (5 8 (zz 2)))
 log ((global 3 5) (global 5 8))
 undo nil
 hooks t nil
none t face-ends region: ok "01236789" 5 ((3 5 (face bold)) (5 6 (zz 2)))
 log ((global 3 5) (global 5 8) (global 5 7))
 undo nil
 hooks t nil
none t face-ends region-back: ok "01456789" 3 ((3 6 (zz 2)))
 log ((global 3 5) (global 5 8) (global 3 5))
 undo nil
 hooks t nil
none t face-ends region-away: ok "03456789" 3 ((2 3 (face bold)) (3 6 (zz 2)))
 log ((global 3 5) (global 5 8) (global 2 4))
 undo nil
 hooks t nil
none t face-ends region-empty: ok "0123456789" 5 ((3 5 (face bold)) (5 8 (zz 2)))
 log ((global 3 5) (global 5 8))
 undo nil
 hooks t nil
none t face-ends region-marker: ok "03456789" 3 ((2 3 (face bold)) (3 6 (zz 2)))
 log ((global 3 5) (global 5 8) (global 2 4))
 undo nil
 hooks t nil
none t face-one insert: ok "0123xy456789" 7 ((7 8 (face bold)))
 log ((global 5 6) (global 5 5))
 undo nil
 hooks t nil
none t face-one insert-empty: ok "0123456789" 5 ((5 6 (face bold)))
 log ((global 5 6))
 undo nil
 hooks t nil
none t face-one insert-multi: ok "0123é日456789" 7 ((7 8 (face bold)))
 log ((global 5 6) (global 5 5))
 undo nil
 hooks t nil
none t face-one insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)) (7 8 (face bold)))
 log ((global 5 6) (global 5 5))
 undo nil
 hooks t nil
none t face-one inherit: ok "0123xy456789" 7 ((7 8 (face bold)))
 log ((global 5 6) (global 5 5))
 undo nil
 hooks t nil
none t face-one delete: ok "012356789" 5 nil
 log ((global 5 6) (global 5 6))
 undo nil
 hooks t nil
none t face-one delete-back: ok "012456789" 4 ((4 5 (face bold)))
 log ((global 5 6) (global 4 5))
 undo nil
 hooks t nil
none t face-one delete-3: ok "0123789" 5 nil
 log ((global 5 6) (global 5 8))
 undo nil
 hooks t nil
none t face-one delete-0: ok "0123456789" 5 ((5 6 (face bold)))
 log ((global 5 6))
 undo nil
 hooks t nil
none t face-one delete-far: end-of-buffer "0123456789" 5 ((5 6 (face bold)))
 log ((global 5 6))
 undo nil
 hooks t nil
none t face-one region: ok "01236789" 5 nil
 log ((global 5 6) (global 5 7))
 undo nil
 hooks t nil
none t face-one region-back: ok "01456789" 3 ((3 4 (face bold)))
 log ((global 5 6) (global 3 5))
 undo nil
 hooks t nil
none t face-one region-away: ok "03456789" 3 ((3 4 (face bold)))
 log ((global 5 6) (global 2 4))
 undo nil
 hooks t nil
none t face-one region-empty: ok "0123456789" 5 ((5 6 (face bold)))
 log ((global 5 6))
 undo nil
 hooks t nil
none t face-one region-marker: ok "03456789" 3 ((3 4 (face bold)))
 log ((global 5 6) (global 2 4))
 undo nil
 hooks t nil
none t markers insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t markers insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t markers insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t markers insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo nil
 hooks t nil
none t markers inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t markers delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo nil
 hooks t nil
none t markers delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo nil
 hooks t nil
none t markers delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo nil
 hooks t nil
none t markers delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t markers delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t markers region: ok "01236789" 5 nil
 log ((global 5 7))
 undo nil
 hooks t nil
none t markers region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo nil
 hooks t nil
none t markers region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t markers region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t markers region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t narrow insert: ok "23xy456" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t narrow insert-empty: ok "23456" 5 nil
 log nil
 undo nil
 hooks t nil
none t narrow insert-multi: ok "23é日456" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t narrow insert-prop: ok "23pq456" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo nil
 hooks t nil
none t narrow inherit: ok "23xy456" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t narrow delete: ok "2356" 5 nil
 log ((global 5 6))
 undo nil
 hooks t nil
none t narrow delete-back: ok "2456" 4 nil
 log ((global 4 5))
 undo nil
 hooks t nil
none t narrow delete-3: ok "23" 5 nil
 log ((global 5 8))
 undo nil
 hooks t nil
none t narrow delete-0: ok "23456" 5 nil
 log nil
 undo nil
 hooks t nil
none t narrow delete-far: end-of-buffer "23456" 5 nil
 log nil
 undo nil
 hooks t nil
none t narrow region: ok "236" 5 nil
 log ((global 5 7))
 undo nil
 hooks t nil
none t narrow region-back: ok "456" 3 nil
 log ((global 3 5))
 undo nil
 hooks t nil
none t narrow region-away: args-out-of-range "23456" 5 nil
 log nil
 undo nil
 hooks t nil
none t narrow region-empty: ok "23456" 5 nil
 log nil
 undo nil
 hooks t nil
none t narrow region-marker: args-out-of-range "23456" 5 nil
 log nil
 undo nil
 hooks t nil
none t no-undo-head insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7) (2 . 3))
 hooks t nil
none t no-undo-head insert-empty: ok "0123456789" 5 nil
 log nil
 undo ((2 . 3))
 hooks t nil
none t no-undo-head insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7) (2 . 3))
 hooks t nil
none t no-undo-head insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo ((5 . 7) (2 . 3))
 hooks t nil
none t no-undo-head inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7) (2 . 3))
 hooks t nil
none t no-undo-head delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo (("4" 5) (2 . 3))
 hooks t nil
none t no-undo-head delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo (("3" -4) (2 . 3))
 hooks t nil
none t no-undo-head delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo (("456" 5) (2 . 3))
 hooks t nil
none t no-undo-head delete-0: ok "0123456789" 5 nil
 log nil
 undo ((2 . 3))
 hooks t nil
none t no-undo-head delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo ((2 . 3))
 hooks t nil
none t no-undo-head region: ok "01236789" 5 nil
 log ((global 5 7))
 undo (("45" 5) (2 . 3))
 hooks t nil
none t no-undo-head region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo (("23" -3) (2 . 3))
 hooks t nil
none t no-undo-head region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2) (2 . 3))
 hooks t nil
none t no-undo-head region-empty: ok "0123456789" 5 nil
 log nil
 undo ((2 . 3))
 hooks t nil
none t no-undo-head region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2) (2 . 3))
 hooks t nil
none t boundary-head insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7) nil (2 . 3))
 hooks t nil
none t boundary-head insert-empty: ok "0123456789" 5 nil
 log nil
 undo (nil (2 . 3))
 hooks t nil
none t boundary-head insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7) nil (2 . 3))
 hooks t nil
none t boundary-head insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo ((5 . 7) nil (2 . 3))
 hooks t nil
none t boundary-head inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7) nil (2 . 3))
 hooks t nil
none t boundary-head delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo (("4" 5) nil (2 . 3))
 hooks t nil
none t boundary-head delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo (("3" -4) nil (2 . 3))
 hooks t nil
none t boundary-head delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo (("456" 5) nil (2 . 3))
 hooks t nil
none t boundary-head delete-0: ok "0123456789" 5 nil
 log nil
 undo (nil (2 . 3))
 hooks t nil
none t boundary-head delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo (nil (2 . 3))
 hooks t nil
none t boundary-head region: ok "01236789" 5 nil
 log ((global 5 7))
 undo (("45" 5) nil (2 . 3))
 hooks t nil
none t boundary-head region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo (("23" -3) nil (2 . 3))
 hooks t nil
none t boundary-head region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2) nil (2 . 3))
 hooks t nil
none t boundary-head region-empty: ok "0123456789" 5 nil
 log nil
 undo (nil (2 . 3))
 hooks t nil
none t boundary-head region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2) nil (2 . 3))
 hooks t nil
none t hook-moves insert: ok "01234567xy89" 11 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-moves insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-moves insert-multi: ok "01234567é日89" 11 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-moves insert-prop: ok "01234567pq89" 11 ((9 11 (zz 1)))
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-moves inherit: ok "01234567xy89" 11 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-moves delete: ok "012356789" 8 nil
 log ((global 5 6))
 undo nil
 hooks t nil
none t hook-moves delete-back: ok "012456789" 8 nil
 log ((global 4 5))
 undo nil
 hooks t nil
none t hook-moves delete-3: ok "0123789" 6 nil
 log ((global 5 8))
 undo nil
 hooks t nil
none t hook-moves delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-moves delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-moves region: ok "01236789" 7 nil
 log ((global 5 7))
 undo nil
 hooks t nil
none t hook-moves region-back: ok "01456789" 7 nil
 log ((global 3 5))
 undo nil
 hooks t nil
none t hook-moves region-away: ok "03456789" 7 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t hook-moves region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-moves region-marker: ok "03456789" 7 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t hook-edits insert: ok "0123xy456789!" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-edits insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-edits insert-multi: ok "0123é日456789!" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-edits insert-prop: ok "0123pq456789!" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-edits inherit: ok "0123xy456789!" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-edits delete: ok "012356789!" 5 nil
 log ((global 5 6))
 undo nil
 hooks t nil
none t hook-edits delete-back: ok "012456789!" 4 nil
 log ((global 4 5))
 undo nil
 hooks t nil
none t hook-edits delete-3: ok "0123789!" 5 nil
 log ((global 5 8))
 undo nil
 hooks t nil
none t hook-edits delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-edits delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-edits region: ok "01236789!" 5 nil
 log ((global 5 7))
 undo nil
 hooks t nil
none t hook-edits region-back: ok "01456789!" 3 nil
 log ((global 3 5))
 undo nil
 hooks t nil
none t hook-edits region-away: ok "03456789!" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t hook-edits region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-edits region-marker: ok "03456789!" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t hook-read-only insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-read-only insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-read-only insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-read-only insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-read-only inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-read-only delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo nil
 hooks t nil
none t hook-read-only delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo nil
 hooks t nil
none t hook-read-only delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo nil
 hooks t nil
none t hook-read-only delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-read-only delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-read-only region: ok "01236789" 5 nil
 log ((global 5 7))
 undo nil
 hooks t nil
none t hook-read-only region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo nil
 hooks t nil
none t hook-read-only region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t hook-read-only region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-read-only region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t hook-overlay insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-overlay insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-overlay insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-overlay insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-overlay inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-overlay delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo nil
 hooks t nil
none t hook-overlay delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo nil
 hooks t nil
none t hook-overlay delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo nil
 hooks t nil
none t hook-overlay delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-overlay delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-overlay region: ok "01236789" 5 nil
 log ((global 5 7))
 undo nil
 hooks t nil
none t hook-overlay region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo nil
 hooks t nil
none t hook-overlay region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t hook-overlay region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-overlay region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t hook-combine insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-combine insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-combine insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-combine insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-combine inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-combine delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo nil
 hooks t nil
none t hook-combine delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo nil
 hooks t nil
none t hook-combine delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo nil
 hooks t nil
none t hook-combine delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-combine delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-combine region: ok "01236789" 5 nil
 log ((global 5 7))
 undo nil
 hooks t nil
none t hook-combine region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo nil
 hooks t nil
none t hook-combine region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t hook-combine region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-combine region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t hook-property insert: ok "0123xy456789" 7 ((1 2 (zz 3)))
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-property insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-property insert-multi: ok "0123é日456789" 7 ((1 2 (zz 3)))
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-property insert-prop: ok "0123pq456789" 7 ((1 2 (zz 3)) (5 7 (zz 1)))
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-property inherit: ok "0123xy456789" 7 ((1 2 (zz 3)))
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-property delete: ok "012356789" 5 ((1 2 (zz 3)))
 log ((global 5 6))
 undo nil
 hooks t nil
none t hook-property delete-back: ok "012456789" 4 ((1 2 (zz 3)))
 log ((global 4 5))
 undo nil
 hooks t nil
none t hook-property delete-3: ok "0123789" 5 ((1 2 (zz 3)))
 log ((global 5 8))
 undo nil
 hooks t nil
none t hook-property delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-property delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-property region: ok "01236789" 5 ((1 2 (zz 3)))
 log ((global 5 7))
 undo nil
 hooks t nil
none t hook-property region-back: ok "01456789" 3 ((1 2 (zz 3)))
 log ((global 3 5))
 undo nil
 hooks t nil
none t hook-property region-away: ok "03456789" 3 ((1 2 (zz 3)))
 log ((global 2 4))
 undo nil
 hooks t nil
none t hook-property region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-property region-marker: ok "03456789" 3 ((1 2 (zz 3)))
 log ((global 2 4))
 undo nil
 hooks t nil
none t hook-other insert: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-other insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-other insert-multi: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-other insert-prop: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-other inherit: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-other delete: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-other delete-back: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-other delete-3: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-other delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-other delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-other region: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-other region-back: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-other region-away: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-other region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-other region-marker: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-signals insert: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none t hook-signals insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-signals insert-multi: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none t hook-signals insert-prop: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none t hook-signals inherit: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none t hook-signals delete: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none t hook-signals delete-back: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none t hook-signals delete-3: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none t hook-signals delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-signals delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-signals region: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none t hook-signals region-back: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none t hook-signals region-away: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none t hook-signals region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-signals region-marker: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none t after-signals insert: error "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t after-signals insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
none t after-signals insert-multi: error "0123é日456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t after-signals insert-prop: error "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo nil
 hooks t nil
none t after-signals inherit: error "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t after-signals delete: error "012356789" 5 nil
 log ((global 5 6))
 undo nil
 hooks t nil
none t after-signals delete-back: error "012456789" 4 nil
 log ((global 4 5))
 undo nil
 hooks t nil
none t after-signals delete-3: error "0123789" 5 nil
 log ((global 5 8))
 undo nil
 hooks t nil
none t after-signals delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
none t after-signals delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
none t after-signals region: error "01236789" 5 nil
 log ((global 5 7))
 undo nil
 hooks t nil
none t after-signals region-back: error "01456789" 3 nil
 log ((global 3 5))
 undo nil
 hooks t nil
none t after-signals region-away: error "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t after-signals region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
none t after-signals region-marker: error "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t hook-adds insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-adds insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-adds insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-adds insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-adds inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo nil
 hooks t nil
none t hook-adds delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo nil
 hooks t nil
none t hook-adds delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo nil
 hooks t nil
none t hook-adds delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo nil
 hooks t nil
none t hook-adds delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-adds delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-adds region: ok "01236789" 5 nil
 log ((global 5 7))
 undo nil
 hooks t nil
none t hook-adds region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo nil
 hooks t nil
none t hook-adds region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t hook-adds region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-adds region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo nil
 hooks t nil
none t hook-removes insert: ok "0123xy456789" 7 nil
 log ((late 5 5) (global 5 5))
 undo nil
 hooks t nil
none t hook-removes insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-removes insert-multi: ok "0123é日456789" 7 nil
 log ((late 5 5) (global 5 5))
 undo nil
 hooks t nil
none t hook-removes insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((late 5 5) (global 5 5))
 undo nil
 hooks t nil
none t hook-removes inherit: ok "0123xy456789" 7 nil
 log ((late 5 5) (global 5 5))
 undo nil
 hooks t nil
none t hook-removes delete: ok "012356789" 5 nil
 log ((late 5 6) (global 5 6))
 undo nil
 hooks t nil
none t hook-removes delete-back: ok "012456789" 4 nil
 log ((late 4 5) (global 4 5))
 undo nil
 hooks t nil
none t hook-removes delete-3: ok "0123789" 5 nil
 log ((late 5 8) (global 5 8))
 undo nil
 hooks t nil
none t hook-removes delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-removes delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-removes region: ok "01236789" 5 nil
 log ((late 5 7) (global 5 7))
 undo nil
 hooks t nil
none t hook-removes region-back: ok "01456789" 3 nil
 log ((late 3 5) (global 3 5))
 undo nil
 hooks t nil
none t hook-removes region-away: ok "03456789" 3 nil
 log ((late 2 4) (global 2 4))
 undo nil
 hooks t nil
none t hook-removes region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-removes region-marker: ok "03456789" 3 nil
 log ((late 2 4) (global 2 4))
 undo nil
 hooks t nil
none t hook-symbol insert: ok "0123xy456789" 7 nil
 log ((late 5 5))
 undo nil
 hooks t nil
none t hook-symbol insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-symbol insert-multi: ok "0123é日456789" 7 nil
 log ((late 5 5))
 undo nil
 hooks t nil
none t hook-symbol insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((late 5 5))
 undo nil
 hooks t nil
none t hook-symbol inherit: ok "0123xy456789" 7 nil
 log ((late 5 5))
 undo nil
 hooks t nil
none t hook-symbol delete: ok "012356789" 5 nil
 log ((late 5 6))
 undo nil
 hooks t nil
none t hook-symbol delete-back: ok "012456789" 4 nil
 log ((late 4 5))
 undo nil
 hooks t nil
none t hook-symbol delete-3: ok "0123789" 5 nil
 log ((late 5 8))
 undo nil
 hooks t nil
none t hook-symbol delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-symbol delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-symbol region: ok "01236789" 5 nil
 log ((late 5 7))
 undo nil
 hooks t nil
none t hook-symbol region-back: ok "01456789" 3 nil
 log ((late 3 5))
 undo nil
 hooks t nil
none t hook-symbol region-away: ok "03456789" 3 nil
 log ((late 2 4))
 undo nil
 hooks t nil
none t hook-symbol region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t hook-symbol region-marker: ok "03456789" 3 nil
 log ((late 2 4))
 undo nil
 hooks t nil
none t inhibit-hooks insert: ok "0123xy456789" 7 nil
 log nil
 undo nil
 hooks t nil
none t inhibit-hooks insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t inhibit-hooks insert-multi: ok "0123é日456789" 7 nil
 log nil
 undo nil
 hooks t nil
none t inhibit-hooks insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log nil
 undo nil
 hooks t nil
none t inhibit-hooks inherit: ok "0123xy456789" 7 nil
 log nil
 undo nil
 hooks t nil
none t inhibit-hooks delete: ok "012356789" 5 nil
 log nil
 undo nil
 hooks t nil
none t inhibit-hooks delete-back: ok "012456789" 4 nil
 log nil
 undo nil
 hooks t nil
none t inhibit-hooks delete-3: ok "0123789" 5 nil
 log nil
 undo nil
 hooks t nil
none t inhibit-hooks delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t inhibit-hooks delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t inhibit-hooks region: ok "01236789" 5 nil
 log nil
 undo nil
 hooks t nil
none t inhibit-hooks region-back: ok "01456789" 3 nil
 log nil
 undo nil
 hooks t nil
none t inhibit-hooks region-away: ok "03456789" 3 nil
 log nil
 undo nil
 hooks t nil
none t inhibit-hooks region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none t inhibit-hooks region-marker: ok "03456789" 3 nil
 log nil
 undo nil
 hooks t nil
none nil bare insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil bare insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil bare insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil bare insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil bare inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil bare delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo (("4" 5))
 hooks t nil
none nil bare delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo (("3" -4))
 hooks t nil
none nil bare delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo (("456" 5))
 hooks t nil
none nil bare delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil bare delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil bare region: ok "01236789" 5 nil
 log ((global 5 7))
 undo (("45" 5))
 hooks t nil
none nil bare region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo (("23" -3))
 hooks t nil
none nil bare region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil bare region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil bare region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil read-only insert: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil read-only insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil read-only insert-multi: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil read-only insert-prop: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil read-only inherit: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil read-only delete: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil read-only delete-back: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil read-only delete-3: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil read-only delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil read-only delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil read-only region: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil read-only region-back: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil read-only region-away: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil read-only region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil read-only region-marker: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil inhibit-read-only insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil inhibit-read-only insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil inhibit-read-only insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil inhibit-read-only insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil inhibit-read-only inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil inhibit-read-only delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo (("4" 5))
 hooks t nil
none nil inhibit-read-only delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo (("3" -4))
 hooks t nil
none nil inhibit-read-only delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo (("456" 5))
 hooks t nil
none nil inhibit-read-only delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil inhibit-read-only delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil inhibit-read-only region: ok "01236789" 5 nil
 log ((global 5 7))
 undo (("45" 5))
 hooks t nil
none nil inhibit-read-only region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo (("23" -3))
 hooks t nil
none nil inhibit-read-only region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil inhibit-read-only region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil inhibit-read-only region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil combine insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil combine insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil combine insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil combine insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil combine inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil combine delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo (("4" 5))
 hooks t nil
none nil combine delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo (("3" -4))
 hooks t nil
none nil combine delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo (("456" 5))
 hooks t nil
none nil combine delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil combine delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil combine region: ok "01236789" 5 nil
 log ((global 5 7))
 undo (("45" 5))
 hooks t nil
none nil combine region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo (("23" -3))
 hooks t nil
none nil combine region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil combine region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil combine region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil overlay insert: ok "0123xy456789" 7 nil
 log ((global 5 5) (ov nil 5 5 nil) (ov t 5 7 0))
 undo ((5 . 7))
 hooks t nil
none nil overlay insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil overlay insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5) (ov nil 5 5 nil) (ov t 5 7 0))
 undo ((5 . 7))
 hooks t nil
none nil overlay insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5) (ov nil 5 5 nil) (ov t 5 7 0))
 undo ((5 . 7))
 hooks t nil
none nil overlay inherit: ok "0123xy456789" 7 nil
 log ((global 5 5) (ov nil 5 5 nil) (ov t 5 7 0))
 undo ((5 . 7))
 hooks t nil
none nil overlay delete: ok "012356789" 5 nil
 log ((global 5 6) (ov nil 5 6 nil) (ov t 5 5 1))
 undo (("4" 5))
 hooks t nil
none nil overlay delete-back: ok "012456789" 4 nil
 log ((global 4 5) (ov nil 4 5 nil) (ov t 4 4 1))
 undo (("3" -4))
 hooks t nil
none nil overlay delete-3: ok "0123789" 5 nil
 log ((global 5 8) (ov nil 5 8 nil) (ov t 5 5 3))
 undo (("456" 5))
 hooks t nil
none nil overlay delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil overlay delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil overlay region: ok "01236789" 5 nil
 log ((global 5 7) (ov nil 5 7 nil) (ov t 5 5 2))
 undo (("45" 5))
 hooks t nil
none nil overlay region-back: ok "01456789" 3 nil
 log ((global 3 5) (ov nil 3 5 nil) (ov t 3 3 2))
 undo (("23" -3))
 hooks t nil
none nil overlay region-away: ok "03456789" 3 nil
 log ((global 2 4) (ov nil 2 4 nil) (ov t 2 2 2))
 undo (("12" 2))
 hooks t nil
none nil overlay region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil overlay region-marker: ok "03456789" 3 nil
 log ((global 2 4) (ov nil 2 4 nil) (ov t 2 2 2))
 undo (("12" 2))
 hooks t nil
none nil unmodified insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7) first-change)
 hooks t nil
none nil unmodified insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil unmodified insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7) first-change)
 hooks t nil
none nil unmodified insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo ((5 . 7) first-change)
 hooks t nil
none nil unmodified inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7) first-change)
 hooks t nil
none nil unmodified delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo (("4" 5) first-change)
 hooks t nil
none nil unmodified delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo (("3" -4) first-change)
 hooks t nil
none nil unmodified delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo (("456" 5) first-change)
 hooks t nil
none nil unmodified delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil unmodified delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil unmodified region: ok "01236789" 5 nil
 log ((global 5 7))
 undo (("45" 5) first-change)
 hooks t nil
none nil unmodified region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo (("23" -3) first-change)
 hooks t nil
none nil unmodified region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2) first-change)
 hooks t nil
none nil unmodified region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil unmodified region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2) first-change)
 hooks t nil
none nil first-change insert: ok "0123xy456789" 7 nil
 log ((first) (global 5 5))
 undo ((5 . 7) first-change)
 hooks t nil
none nil first-change insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil first-change insert-multi: ok "0123é日456789" 7 nil
 log ((first) (global 5 5))
 undo ((5 . 7) first-change)
 hooks t nil
none nil first-change insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((first) (global 5 5))
 undo ((5 . 7) first-change)
 hooks t nil
none nil first-change inherit: ok "0123xy456789" 7 nil
 log ((first) (global 5 5))
 undo ((5 . 7) first-change)
 hooks t nil
none nil first-change delete: ok "012356789" 5 nil
 log ((first) (global 5 6))
 undo (("4" 5) first-change)
 hooks t nil
none nil first-change delete-back: ok "012456789" 4 nil
 log ((first) (global 4 5))
 undo (("3" -4) first-change)
 hooks t nil
none nil first-change delete-3: ok "0123789" 5 nil
 log ((first) (global 5 8))
 undo (("456" 5) first-change)
 hooks t nil
none nil first-change delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil first-change delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil first-change region: ok "01236789" 5 nil
 log ((first) (global 5 7))
 undo (("45" 5) first-change)
 hooks t nil
none nil first-change region-back: ok "01456789" 3 nil
 log ((first) (global 3 5))
 undo (("23" -3) first-change)
 hooks t nil
none nil first-change region-away: ok "03456789" 3 nil
 log ((first) (global 2 4))
 undo (("12" 2) first-change)
 hooks t nil
none nil first-change region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil first-change region-marker: ok "03456789" 3 nil
 log ((first) (global 2 4))
 undo (("12" 2) first-change)
 hooks t nil
none nil text-read-only insert: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil text-read-only insert-empty: ok "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil text-read-only insert-multi: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil text-read-only insert-prop: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil text-read-only inherit: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil text-read-only delete: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil text-read-only delete-back: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil text-read-only delete-3: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil text-read-only delete-0: ok "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil text-read-only delete-far: end-of-buffer "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil text-read-only region: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil text-read-only region-back: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil text-read-only region-away: ok "03456789" 3 ((2 5 (read-only t)))
 log ((global 4 7) (global 2 4))
 undo (("12" 2))
 hooks t nil
none nil text-read-only region-empty: ok "0123456789" 5 ((4 7 (read-only t)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil text-read-only region-marker: ok "03456789" 3 ((2 5 (read-only t)))
 log ((global 4 7) (global 2 4))
 undo (("12" 2))
 hooks t nil
none nil text-hooks insert: ok "0123xy456789" 7 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))) (7 9 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil text-hooks insert-empty: ok "0123456789" 5 ((4 7 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil text-hooks insert-multi: ok "0123é日456789" 7 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))) (7 9 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil text-hooks insert-prop: ok "0123pq456789" 7 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))) (5 7 (zz 1)) (7 9 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil text-hooks inherit: ok "0123xy456789" 7 ((4 9 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil text-hooks delete: ok "012356789" 5 ((4 6 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (mod 5 6) (global 5 6))
 undo (("4" 5))
 hooks t nil
none nil text-hooks delete-back: ok "012456789" 4 ((4 6 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (mod 4 5) (global 4 5))
 undo (("3" -4))
 hooks t nil
none nil text-hooks delete-3: ok "0123789" 5 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (mod 5 8) (global 5 8))
 undo (("456" 5))
 hooks t nil
none nil text-hooks delete-0: ok "0123456789" 5 ((4 7 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil text-hooks delete-far: end-of-buffer "0123456789" 5 ((4 7 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil text-hooks region: ok "01236789" 5 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (mod 5 7) (global 5 7))
 undo (("45" 5))
 hooks t nil
none nil text-hooks region-back: ok "01456789" 3 ((3 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (mod 3 5) (global 3 5))
 undo (("23" -3))
 hooks t nil
none nil text-hooks region-away: ok "03456789" 3 ((2 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (global 2 4))
 undo (("12" 2))
 hooks t nil
none nil text-hooks region-empty: ok "0123456789" 5 ((4 7 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil text-hooks region-marker: ok "03456789" 3 ((2 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((global 4 7) (global 2 4))
 undo (("12" 2))
 hooks t nil
none nil behind insert: ok "0123xy456789" 7 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5) (global 5 5) (behind 5 7))
 undo ((5 . 7))
 hooks t nil
none nil behind insert-empty: ok "0123456789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5))
 undo nil
 hooks t nil
none nil behind insert-multi: ok "0123é日456789" 7 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5) (global 5 5) (behind 5 7))
 undo ((5 . 7))
 hooks t nil
none nil behind insert-prop: ok "0123pq456789" 7 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))) (5 7 (zz 1)))
 log ((global 3 5) (global 5 5) (behind 5 7))
 undo ((5 . 7))
 hooks t nil
none nil behind inherit: ok "0123xy456789" 7 ((3 7 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5) (global 5 5) (behind 5 7))
 undo ((5 . 7))
 hooks t nil
none nil behind delete: ok "012356789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5) (global 5 6))
 undo (("4" 5))
 hooks t nil
none nil behind delete-back: ok "012456789" 4 ((3 4 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5) (global 4 5))
 undo (("3" -4))
 hooks t nil
none nil behind delete-3: ok "0123789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5) (global 5 8))
 undo (("456" 5))
 hooks t nil
none nil behind delete-0: ok "0123456789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5))
 undo nil
 hooks t nil
none nil behind delete-far: end-of-buffer "0123456789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5))
 undo nil
 hooks t nil
none nil behind region: ok "01236789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5) (global 5 7))
 undo (("45" 5))
 hooks t nil
none nil behind region-back: ok "01456789" 3 nil
 log ((global 3 5) (global 3 5))
 undo (("23" -3))
 hooks t nil
none nil behind region-away: ok "03456789" 3 ((2 3 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5) (global 2 4))
 undo (("12" 2))
 hooks t nil
none nil behind region-empty: ok "0123456789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5))
 undo nil
 hooks t nil
none nil behind region-marker: ok "03456789" 3 ((2 3 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((global 3 5) (global 2 4))
 undo (("12" 2))
 hooks t nil
none nil in-front insert: ok "0123xy456789" 7 ((7 9 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7) (global 5 5) (in-front 5 7))
 undo ((5 . 7))
 hooks t nil
none nil in-front insert-empty: ok "0123456789" 5 ((5 7 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7))
 undo nil
 hooks t nil
none nil in-front insert-multi: ok "0123é日456789" 7 ((7 9 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7) (global 5 5) (in-front 5 7))
 undo ((5 . 7))
 hooks t nil
none nil in-front insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)) (7 9 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7) (global 5 5) (in-front 5 7))
 undo ((5 . 7))
 hooks t nil
none nil in-front inherit: ok "0123xy456789" 7 ((7 9 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7) (global 5 5) (in-front 5 7))
 undo ((5 . 7))
 hooks t nil
none nil in-front delete: ok "012356789" 5 ((5 6 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7) (global 5 6))
 undo (("4" 5))
 hooks t nil
none nil in-front delete-back: ok "012456789" 4 ((4 6 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7) (global 4 5))
 undo (("3" -4))
 hooks t nil
none nil in-front delete-3: ok "0123789" 5 nil
 log ((global 5 7) (global 5 8))
 undo (("456" 5))
 hooks t nil
none nil in-front delete-0: ok "0123456789" 5 ((5 7 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7))
 undo nil
 hooks t nil
none nil in-front delete-far: end-of-buffer "0123456789" 5 ((5 7 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7))
 undo nil
 hooks t nil
none nil in-front region: ok "01236789" 5 nil
 log ((global 5 7) (global 5 7))
 undo (("45" 5))
 hooks t nil
none nil in-front region-back: ok "01456789" 3 ((3 5 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7) (global 3 5))
 undo (("23" -3))
 hooks t nil
none nil in-front region-away: ok "03456789" 3 ((3 5 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7) (global 2 4))
 undo (("12" 2))
 hooks t nil
none nil in-front region-empty: ok "0123456789" 5 ((5 7 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7))
 undo nil
 hooks t nil
none nil in-front region-marker: ok "03456789" 3 ((3 5 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((global 5 7) (global 2 4))
 undo (("12" 2))
 hooks t nil
none nil category insert: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil category insert-empty: ok "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil category insert-multi: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil category insert-prop: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil category inherit: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil category delete: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil category delete-back: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil category delete-3: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil category delete-0: ok "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil category delete-far: end-of-buffer "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil category region: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil category region-back: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil category region-away: ok "03456789" 3 ((2 5 (category se-cat)))
 log ((global 4 7) (global 2 4))
 undo (("12" 2))
 hooks t nil
none nil category region-empty: ok "0123456789" 5 ((4 7 (category se-cat)))
 log ((global 4 7))
 undo nil
 hooks t nil
none nil category region-marker: ok "03456789" 3 ((2 5 (category se-cat)))
 log ((global 4 7) (global 2 4))
 undo (("12" 2))
 hooks t nil
none nil default-props insert: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none nil default-props insert-empty: ok "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none nil default-props insert-multi: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none nil default-props insert-prop: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none nil default-props inherit: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none nil default-props delete: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none nil default-props delete-back: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none nil default-props delete-3: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none nil default-props delete-0: ok "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none nil default-props delete-far: end-of-buffer "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none nil default-props region: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none nil default-props region-back: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none nil default-props region-away: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none nil default-props region-empty: ok "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none nil default-props region-marker: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((global 9 10))
 undo nil
 hooks t nil
none nil face-around insert: ok "0123xy456789" 7 ((2 5 (face bold)) (7 11 (face bold)))
 log ((global 2 9) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil face-around insert-empty: ok "0123456789" 5 ((2 9 (face bold)))
 log ((global 2 9))
 undo nil
 hooks t nil
none nil face-around insert-multi: ok "0123é日456789" 7 ((2 5 (face bold)) (7 11 (face bold)))
 log ((global 2 9) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil face-around insert-prop: ok "0123pq456789" 7 ((2 5 (face bold)) (5 7 (zz 1)) (7 11 (face bold)))
 log ((global 2 9) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil face-around inherit: ok "0123xy456789" 7 ((2 11 (face bold)))
 log ((global 2 9) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil face-around delete: ok "012356789" 5 ((2 8 (face bold)))
 log ((global 2 9) (global 5 6))
 undo (("4" 5))
 hooks t nil
none nil face-around delete-back: ok "012456789" 4 ((2 8 (face bold)))
 log ((global 2 9) (global 4 5))
 undo (("3" -4))
 hooks t nil
none nil face-around delete-3: ok "0123789" 5 ((2 6 (face bold)))
 log ((global 2 9) (global 5 8))
 undo (("456" 5))
 hooks t nil
none nil face-around delete-0: ok "0123456789" 5 ((2 9 (face bold)))
 log ((global 2 9))
 undo nil
 hooks t nil
none nil face-around delete-far: end-of-buffer "0123456789" 5 ((2 9 (face bold)))
 log ((global 2 9))
 undo nil
 hooks t nil
none nil face-around region: ok "01236789" 5 ((2 7 (face bold)))
 log ((global 2 9) (global 5 7))
 undo (("45" 5))
 hooks t nil
none nil face-around region-back: ok "01456789" 3 ((2 7 (face bold)))
 log ((global 2 9) (global 3 5))
 undo (("23" -3))
 hooks t nil
none nil face-around region-away: ok "03456789" 3 ((2 7 (face bold)))
 log ((global 2 9) (global 2 4))
 undo (("12" 2))
 hooks t nil
none nil face-around region-empty: ok "0123456789" 5 ((2 9 (face bold)))
 log ((global 2 9))
 undo nil
 hooks t nil
none nil face-around region-marker: ok "03456789" 3 ((2 7 (face bold)))
 log ((global 2 9) (global 2 4))
 undo (("12" 2))
 hooks t nil
none nil face-ends insert: ok "0123xy456789" 7 ((3 5 (face bold)) (7 10 (zz 2)))
 log ((global 3 5) (global 5 8) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil face-ends insert-empty: ok "0123456789" 5 ((3 5 (face bold)) (5 8 (zz 2)))
 log ((global 3 5) (global 5 8))
 undo nil
 hooks t nil
none nil face-ends insert-multi: ok "0123é日456789" 7 ((3 5 (face bold)) (7 10 (zz 2)))
 log ((global 3 5) (global 5 8) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil face-ends insert-prop: ok "0123pq456789" 7 ((3 5 (face bold)) (5 7 (zz 1)) (7 10 (zz 2)))
 log ((global 3 5) (global 5 8) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil face-ends inherit: ok "0123xy456789" 7 ((3 7 (face bold)) (7 10 (zz 2)))
 log ((global 3 5) (global 5 8) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil face-ends delete: ok "012356789" 5 ((3 5 (face bold)) (5 7 (zz 2)))
 log ((global 3 5) (global 5 8) (global 5 6))
 undo (("4" 5))
 hooks t nil
none nil face-ends delete-back: ok "012456789" 4 ((3 4 (face bold)) (4 7 (zz 2)))
 log ((global 3 5) (global 5 8) (global 4 5))
 undo (("3" -4))
 hooks t nil
none nil face-ends delete-3: ok "0123789" 5 ((3 5 (face bold)))
 log ((global 3 5) (global 5 8) (global 5 8))
 undo (("456" 5))
 hooks t nil
none nil face-ends delete-0: ok "0123456789" 5 ((3 5 (face bold)) (5 8 (zz 2)))
 log ((global 3 5) (global 5 8))
 undo nil
 hooks t nil
none nil face-ends delete-far: end-of-buffer "0123456789" 5 ((3 5 (face bold)) (5 8 (zz 2)))
 log ((global 3 5) (global 5 8))
 undo nil
 hooks t nil
none nil face-ends region: ok "01236789" 5 ((3 5 (face bold)) (5 6 (zz 2)))
 log ((global 3 5) (global 5 8) (global 5 7))
 undo (("45" 5))
 hooks t nil
none nil face-ends region-back: ok "01456789" 3 ((3 6 (zz 2)))
 log ((global 3 5) (global 5 8) (global 3 5))
 undo (("23" -3))
 hooks t nil
none nil face-ends region-away: ok "03456789" 3 ((2 3 (face bold)) (3 6 (zz 2)))
 log ((global 3 5) (global 5 8) (global 2 4))
 undo (("12" 2))
 hooks t nil
none nil face-ends region-empty: ok "0123456789" 5 ((3 5 (face bold)) (5 8 (zz 2)))
 log ((global 3 5) (global 5 8))
 undo nil
 hooks t nil
none nil face-ends region-marker: ok "03456789" 3 ((2 3 (face bold)) (3 6 (zz 2)))
 log ((global 3 5) (global 5 8) (global 2 4))
 undo (("12" 2))
 hooks t nil
none nil face-one insert: ok "0123xy456789" 7 ((7 8 (face bold)))
 log ((global 5 6) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil face-one insert-empty: ok "0123456789" 5 ((5 6 (face bold)))
 log ((global 5 6))
 undo nil
 hooks t nil
none nil face-one insert-multi: ok "0123é日456789" 7 ((7 8 (face bold)))
 log ((global 5 6) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil face-one insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)) (7 8 (face bold)))
 log ((global 5 6) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil face-one inherit: ok "0123xy456789" 7 ((7 8 (face bold)))
 log ((global 5 6) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil face-one delete: ok "012356789" 5 nil
 log ((global 5 6) (global 5 6))
 undo (("4" 5))
 hooks t nil
none nil face-one delete-back: ok "012456789" 4 ((4 5 (face bold)))
 log ((global 5 6) (global 4 5))
 undo (("3" -4))
 hooks t nil
none nil face-one delete-3: ok "0123789" 5 nil
 log ((global 5 6) (global 5 8))
 undo (("456" 5))
 hooks t nil
none nil face-one delete-0: ok "0123456789" 5 ((5 6 (face bold)))
 log ((global 5 6))
 undo nil
 hooks t nil
none nil face-one delete-far: end-of-buffer "0123456789" 5 ((5 6 (face bold)))
 log ((global 5 6))
 undo nil
 hooks t nil
none nil face-one region: ok "01236789" 5 nil
 log ((global 5 6) (global 5 7))
 undo (("45" 5))
 hooks t nil
none nil face-one region-back: ok "01456789" 3 ((3 4 (face bold)))
 log ((global 5 6) (global 3 5))
 undo (("23" -3))
 hooks t nil
none nil face-one region-away: ok "03456789" 3 ((3 4 (face bold)))
 log ((global 5 6) (global 2 4))
 undo (("12" 2))
 hooks t nil
none nil face-one region-empty: ok "0123456789" 5 ((5 6 (face bold)))
 log ((global 5 6))
 undo nil
 hooks t nil
none nil face-one region-marker: ok "03456789" 3 ((3 4 (face bold)))
 log ((global 5 6) (global 2 4))
 undo (("12" 2))
 hooks t nil
none nil markers insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil markers insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil markers insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil markers insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil markers inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil markers delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo (("4" 5))
 hooks t nil
none nil markers delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo (("3" -4))
 hooks t nil
none nil markers delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo (("456" 5) (marker 2) (marker -2))
 hooks t nil
none nil markers delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil markers delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil markers region: ok "01236789" 5 nil
 log ((global 5 7))
 undo (("45" 5) (marker 1) (marker -2))
 hooks t nil
none nil markers region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo (("23" -3) (marker -1))
 hooks t nil
none nil markers region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2) (marker -2))
 hooks t nil
none nil markers region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil markers region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2) (marker -2))
 hooks t nil
none nil narrow insert: ok "23xy456" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil narrow insert-empty: ok "23456" 5 nil
 log nil
 undo nil
 hooks t nil
none nil narrow insert-multi: ok "23é日456" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil narrow insert-prop: ok "23pq456" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil narrow inherit: ok "23xy456" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil narrow delete: ok "2356" 5 nil
 log ((global 5 6))
 undo (("4" 5))
 hooks t nil
none nil narrow delete-back: ok "2456" 4 nil
 log ((global 4 5))
 undo (("3" -4))
 hooks t nil
none nil narrow delete-3: ok "23" 5 nil
 log ((global 5 8))
 undo (("456" 5))
 hooks t nil
none nil narrow delete-0: ok "23456" 5 nil
 log nil
 undo nil
 hooks t nil
none nil narrow delete-far: end-of-buffer "23456" 5 nil
 log nil
 undo nil
 hooks t nil
none nil narrow region: ok "236" 5 nil
 log ((global 5 7))
 undo (("45" 5))
 hooks t nil
none nil narrow region-back: ok "456" 3 nil
 log ((global 3 5))
 undo (("23" -3))
 hooks t nil
none nil narrow region-away: args-out-of-range "23456" 5 nil
 log nil
 undo nil
 hooks t nil
none nil narrow region-empty: ok "23456" 5 nil
 log nil
 undo nil
 hooks t nil
none nil narrow region-marker: args-out-of-range "23456" 5 nil
 log nil
 undo nil
 hooks t nil
none nil no-undo-head insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7) (2 . 3))
 hooks t nil
none nil no-undo-head insert-empty: ok "0123456789" 5 nil
 log nil
 undo ((2 . 3))
 hooks t nil
none nil no-undo-head insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7) (2 . 3))
 hooks t nil
none nil no-undo-head insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo ((5 . 7) (2 . 3))
 hooks t nil
none nil no-undo-head inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7) (2 . 3))
 hooks t nil
none nil no-undo-head delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo (("4" 5) (2 . 3))
 hooks t nil
none nil no-undo-head delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo (("3" -4) (2 . 3))
 hooks t nil
none nil no-undo-head delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo (("456" 5) (2 . 3))
 hooks t nil
none nil no-undo-head delete-0: ok "0123456789" 5 nil
 log nil
 undo ((2 . 3))
 hooks t nil
none nil no-undo-head delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo ((2 . 3))
 hooks t nil
none nil no-undo-head region: ok "01236789" 5 nil
 log ((global 5 7))
 undo (("45" 5) (2 . 3))
 hooks t nil
none nil no-undo-head region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo (("23" -3) (2 . 3))
 hooks t nil
none nil no-undo-head region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2) (2 . 3))
 hooks t nil
none nil no-undo-head region-empty: ok "0123456789" 5 nil
 log nil
 undo ((2 . 3))
 hooks t nil
none nil no-undo-head region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2) (2 . 3))
 hooks t nil
none nil boundary-head insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7) nil (2 . 3))
 hooks t nil
none nil boundary-head insert-empty: ok "0123456789" 5 nil
 log nil
 undo (nil (2 . 3))
 hooks t nil
none nil boundary-head insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7) nil (2 . 3))
 hooks t nil
none nil boundary-head insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo ((5 . 7) nil (2 . 3))
 hooks t nil
none nil boundary-head inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7) nil (2 . 3))
 hooks t nil
none nil boundary-head delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo (("4" 5) nil (2 . 3))
 hooks t nil
none nil boundary-head delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo (("3" -4) nil (2 . 3))
 hooks t nil
none nil boundary-head delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo (("456" 5) nil (2 . 3))
 hooks t nil
none nil boundary-head delete-0: ok "0123456789" 5 nil
 log nil
 undo (nil (2 . 3))
 hooks t nil
none nil boundary-head delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo (nil (2 . 3))
 hooks t nil
none nil boundary-head region: ok "01236789" 5 nil
 log ((global 5 7))
 undo (("45" 5) nil (2 . 3))
 hooks t nil
none nil boundary-head region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo (("23" -3) nil (2 . 3))
 hooks t nil
none nil boundary-head region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2) nil (2 . 3))
 hooks t nil
none nil boundary-head region-empty: ok "0123456789" 5 nil
 log nil
 undo (nil (2 . 3))
 hooks t nil
none nil boundary-head region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2) nil (2 . 3))
 hooks t nil
none nil hook-moves insert: ok "01234567xy89" 11 nil
 log ((global 5 5))
 undo ((9 . 11))
 hooks t nil
none nil hook-moves insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-moves insert-multi: ok "01234567é日89" 11 nil
 log ((global 5 5))
 undo ((9 . 11))
 hooks t nil
none nil hook-moves insert-prop: ok "01234567pq89" 11 ((9 11 (zz 1)))
 log ((global 5 5))
 undo ((9 . 11))
 hooks t nil
none nil hook-moves inherit: ok "01234567xy89" 11 nil
 log ((global 5 5))
 undo ((9 . 11))
 hooks t nil
none nil hook-moves delete: ok "012356789" 8 nil
 log ((global 5 6))
 undo (("4" 5))
 hooks t nil
none nil hook-moves delete-back: ok "012456789" 8 nil
 log ((global 4 5))
 undo (("3" 4))
 hooks t nil
none nil hook-moves delete-3: ok "0123789" 6 nil
 log ((global 5 8))
 undo (("456" 5))
 hooks t nil
none nil hook-moves delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-moves delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-moves region: ok "01236789" 7 nil
 log ((global 5 7))
 undo (("45" 5))
 hooks t nil
none nil hook-moves region-back: ok "01456789" 7 nil
 log ((global 3 5))
 undo (("23" 3))
 hooks t nil
none nil hook-moves region-away: ok "03456789" 7 nil
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil hook-moves region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-moves region-marker: ok "03456789" 7 nil
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil hook-edits insert: ok "0123xy456789!" 7 nil
 log ((global 5 5))
 undo ((5 . 7) (11 . 12))
 hooks t nil
none nil hook-edits insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-edits insert-multi: ok "0123é日456789!" 7 nil
 log ((global 5 5))
 undo ((5 . 7) (11 . 12))
 hooks t nil
none nil hook-edits insert-prop: ok "0123pq456789!" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo ((5 . 7) (11 . 12))
 hooks t nil
none nil hook-edits inherit: ok "0123xy456789!" 7 nil
 log ((global 5 5))
 undo ((5 . 7) (11 . 12))
 hooks t nil
none nil hook-edits delete: ok "012356789!" 5 nil
 log ((global 5 6))
 undo (("4" 5) (11 . 12))
 hooks t nil
none nil hook-edits delete-back: ok "012456789!" 4 nil
 log ((global 4 5))
 undo (("3" -4) (11 . 12))
 hooks t nil
none nil hook-edits delete-3: ok "0123789!" 5 nil
 log ((global 5 8))
 undo (("456" 5) (11 . 12))
 hooks t nil
none nil hook-edits delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-edits delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-edits region: ok "01236789!" 5 nil
 log ((global 5 7))
 undo (("45" 5) (11 . 12))
 hooks t nil
none nil hook-edits region-back: ok "01456789!" 3 nil
 log ((global 3 5))
 undo (("23" -3) (11 . 12))
 hooks t nil
none nil hook-edits region-away: ok "03456789!" 3 nil
 log ((global 2 4))
 undo (("12" 2) (11 . 12))
 hooks t nil
none nil hook-edits region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-edits region-marker: ok "03456789!" 3 nil
 log ((global 2 4))
 undo (("12" 2) (11 . 12))
 hooks t nil
none nil hook-read-only insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-read-only insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-read-only insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-read-only insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-read-only inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-read-only delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo (("4" 5))
 hooks t nil
none nil hook-read-only delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo (("3" -4))
 hooks t nil
none nil hook-read-only delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo (("456" 5))
 hooks t nil
none nil hook-read-only delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-read-only delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-read-only region: ok "01236789" 5 nil
 log ((global 5 7))
 undo (("45" 5))
 hooks t nil
none nil hook-read-only region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo (("23" -3))
 hooks t nil
none nil hook-read-only region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil hook-read-only region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-read-only region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil hook-overlay insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-overlay insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-overlay insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-overlay insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-overlay inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-overlay delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo (("4" 5))
 hooks t nil
none nil hook-overlay delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo (("3" -4))
 hooks t nil
none nil hook-overlay delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo (("456" 5))
 hooks t nil
none nil hook-overlay delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-overlay delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-overlay region: ok "01236789" 5 nil
 log ((global 5 7))
 undo (("45" 5))
 hooks t nil
none nil hook-overlay region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo (("23" -3))
 hooks t nil
none nil hook-overlay region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil hook-overlay region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-overlay region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil hook-combine insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-combine insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-combine insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-combine insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-combine inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-combine delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo (("4" 5))
 hooks t nil
none nil hook-combine delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo (("3" -4))
 hooks t nil
none nil hook-combine delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo (("456" 5))
 hooks t nil
none nil hook-combine delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-combine delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-combine region: ok "01236789" 5 nil
 log ((global 5 7))
 undo (("45" 5))
 hooks t nil
none nil hook-combine region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo (("23" -3))
 hooks t nil
none nil hook-combine region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil hook-combine region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-combine region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil hook-property insert: ok "0123xy456789" 7 ((1 2 (zz 3)))
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-property insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-property insert-multi: ok "0123é日456789" 7 ((1 2 (zz 3)))
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-property insert-prop: ok "0123pq456789" 7 ((1 2 (zz 3)) (5 7 (zz 1)))
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-property inherit: ok "0123xy456789" 7 ((1 2 (zz 3)))
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-property delete: ok "012356789" 5 ((1 2 (zz 3)))
 log ((global 5 6))
 undo (("4" 5))
 hooks t nil
none nil hook-property delete-back: ok "012456789" 4 ((1 2 (zz 3)))
 log ((global 4 5))
 undo (("3" -4))
 hooks t nil
none nil hook-property delete-3: ok "0123789" 5 ((1 2 (zz 3)))
 log ((global 5 8))
 undo (("456" 5))
 hooks t nil
none nil hook-property delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-property delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-property region: ok "01236789" 5 ((1 2 (zz 3)))
 log ((global 5 7))
 undo (("45" 5))
 hooks t nil
none nil hook-property region-back: ok "01456789" 3 ((1 2 (zz 3)))
 log ((global 3 5))
 undo (("23" -3))
 hooks t nil
none nil hook-property region-away: ok "03456789" 3 ((1 2 (zz 3)))
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil hook-property region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-property region-marker: ok "03456789" 3 ((1 2 (zz 3)))
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil hook-other insert: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-other insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-other insert-multi: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-other insert-prop: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-other inherit: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-other delete: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-other delete-back: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-other delete-3: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-other delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-other delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-other region: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-other region-back: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-other region-away: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-other region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-other region-marker: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-signals insert: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none nil hook-signals insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-signals insert-multi: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none nil hook-signals insert-prop: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none nil hook-signals inherit: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none nil hook-signals delete: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none nil hook-signals delete-back: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none nil hook-signals delete-3: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none nil hook-signals delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-signals delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-signals region: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none nil hook-signals region-back: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none nil hook-signals region-away: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none nil hook-signals region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-signals region-marker: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil nil
none nil after-signals insert: error "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil after-signals insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
none nil after-signals insert-multi: error "0123é日456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil after-signals insert-prop: error "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil after-signals inherit: error "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil after-signals delete: error "012356789" 5 nil
 log ((global 5 6))
 undo (("4" 5))
 hooks t nil
none nil after-signals delete-back: error "012456789" 4 nil
 log ((global 4 5))
 undo (("3" -4))
 hooks t nil
none nil after-signals delete-3: error "0123789" 5 nil
 log ((global 5 8))
 undo (("456" 5))
 hooks t nil
none nil after-signals delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
none nil after-signals delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
none nil after-signals region: error "01236789" 5 nil
 log ((global 5 7))
 undo (("45" 5))
 hooks t nil
none nil after-signals region-back: error "01456789" 3 nil
 log ((global 3 5))
 undo (("23" -3))
 hooks t nil
none nil after-signals region-away: error "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil after-signals region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
none nil after-signals region-marker: error "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil hook-adds insert: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-adds insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-adds insert-multi: ok "0123é日456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-adds insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-adds inherit: ok "0123xy456789" 7 nil
 log ((global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-adds delete: ok "012356789" 5 nil
 log ((global 5 6))
 undo (("4" 5))
 hooks t nil
none nil hook-adds delete-back: ok "012456789" 4 nil
 log ((global 4 5))
 undo (("3" -4))
 hooks t nil
none nil hook-adds delete-3: ok "0123789" 5 nil
 log ((global 5 8))
 undo (("456" 5))
 hooks t nil
none nil hook-adds delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-adds delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-adds region: ok "01236789" 5 nil
 log ((global 5 7))
 undo (("45" 5))
 hooks t nil
none nil hook-adds region-back: ok "01456789" 3 nil
 log ((global 3 5))
 undo (("23" -3))
 hooks t nil
none nil hook-adds region-away: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil hook-adds region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-adds region-marker: ok "03456789" 3 nil
 log ((global 2 4))
 undo (("12" 2))
 hooks t nil
none nil hook-removes insert: ok "0123xy456789" 7 nil
 log ((late 5 5) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-removes insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-removes insert-multi: ok "0123é日456789" 7 nil
 log ((late 5 5) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-removes insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((late 5 5) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-removes inherit: ok "0123xy456789" 7 nil
 log ((late 5 5) (global 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-removes delete: ok "012356789" 5 nil
 log ((late 5 6) (global 5 6))
 undo (("4" 5))
 hooks t nil
none nil hook-removes delete-back: ok "012456789" 4 nil
 log ((late 4 5) (global 4 5))
 undo (("3" -4))
 hooks t nil
none nil hook-removes delete-3: ok "0123789" 5 nil
 log ((late 5 8) (global 5 8))
 undo (("456" 5))
 hooks t nil
none nil hook-removes delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-removes delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-removes region: ok "01236789" 5 nil
 log ((late 5 7) (global 5 7))
 undo (("45" 5))
 hooks t nil
none nil hook-removes region-back: ok "01456789" 3 nil
 log ((late 3 5) (global 3 5))
 undo (("23" -3))
 hooks t nil
none nil hook-removes region-away: ok "03456789" 3 nil
 log ((late 2 4) (global 2 4))
 undo (("12" 2))
 hooks t nil
none nil hook-removes region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-removes region-marker: ok "03456789" 3 nil
 log ((late 2 4) (global 2 4))
 undo (("12" 2))
 hooks t nil
none nil hook-symbol insert: ok "0123xy456789" 7 nil
 log ((late 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-symbol insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-symbol insert-multi: ok "0123é日456789" 7 nil
 log ((late 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-symbol insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((late 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-symbol inherit: ok "0123xy456789" 7 nil
 log ((late 5 5))
 undo ((5 . 7))
 hooks t nil
none nil hook-symbol delete: ok "012356789" 5 nil
 log ((late 5 6))
 undo (("4" 5))
 hooks t nil
none nil hook-symbol delete-back: ok "012456789" 4 nil
 log ((late 4 5))
 undo (("3" -4))
 hooks t nil
none nil hook-symbol delete-3: ok "0123789" 5 nil
 log ((late 5 8))
 undo (("456" 5))
 hooks t nil
none nil hook-symbol delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-symbol delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-symbol region: ok "01236789" 5 nil
 log ((late 5 7))
 undo (("45" 5))
 hooks t nil
none nil hook-symbol region-back: ok "01456789" 3 nil
 log ((late 3 5))
 undo (("23" -3))
 hooks t nil
none nil hook-symbol region-away: ok "03456789" 3 nil
 log ((late 2 4))
 undo (("12" 2))
 hooks t nil
none nil hook-symbol region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil hook-symbol region-marker: ok "03456789" 3 nil
 log ((late 2 4))
 undo (("12" 2))
 hooks t nil
none nil inhibit-hooks insert: ok "0123xy456789" 7 nil
 log nil
 undo ((5 . 7))
 hooks t nil
none nil inhibit-hooks insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil inhibit-hooks insert-multi: ok "0123é日456789" 7 nil
 log nil
 undo ((5 . 7))
 hooks t nil
none nil inhibit-hooks insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log nil
 undo ((5 . 7))
 hooks t nil
none nil inhibit-hooks inherit: ok "0123xy456789" 7 nil
 log nil
 undo ((5 . 7))
 hooks t nil
none nil inhibit-hooks delete: ok "012356789" 5 nil
 log nil
 undo (("4" 5))
 hooks t nil
none nil inhibit-hooks delete-back: ok "012456789" 4 nil
 log nil
 undo (("3" -4))
 hooks t nil
none nil inhibit-hooks delete-3: ok "0123789" 5 nil
 log nil
 undo (("456" 5))
 hooks t nil
none nil inhibit-hooks delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil inhibit-hooks delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil inhibit-hooks region: ok "01236789" 5 nil
 log nil
 undo (("45" 5))
 hooks t nil
none nil inhibit-hooks region-back: ok "01456789" 3 nil
 log nil
 undo (("23" -3))
 hooks t nil
none nil inhibit-hooks region-away: ok "03456789" 3 nil
 log nil
 undo (("12" 2))
 hooks t nil
none nil inhibit-hooks region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t nil
none nil inhibit-hooks region-marker: ok "03456789" 3 nil
 log nil
 undo (("12" 2))
 hooks t nil
local t bare insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t bare insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t bare insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t bare insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t bare inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t bare delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t bare delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t bare delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t bare delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t bare delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t bare region: ok "01236789" 5 nil
 log ((before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t bare region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t bare region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t bare region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t bare region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t read-only insert: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t read-only insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t read-only insert-multi: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t read-only insert-prop: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t read-only inherit: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t read-only delete: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t read-only delete-back: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t read-only delete-3: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t read-only delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t read-only delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t read-only region: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t read-only region-back: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t read-only region-away: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t read-only region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t read-only region-marker: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t inhibit-read-only insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t inhibit-read-only insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t inhibit-read-only insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t inhibit-read-only insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t inhibit-read-only inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t inhibit-read-only delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t inhibit-read-only delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t inhibit-read-only delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t inhibit-read-only delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t inhibit-read-only delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t inhibit-read-only region: ok "01236789" 5 nil
 log ((before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t inhibit-read-only region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t inhibit-read-only region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t inhibit-read-only region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t inhibit-read-only region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t combine insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t combine insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t combine insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t combine insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t combine inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t combine delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t combine delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t combine delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t combine delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t combine delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t combine region: ok "01236789" 5 nil
 log ((before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t combine region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t combine region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t combine region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t combine region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t overlay insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (ov nil 5 5 nil) (after 5 7 0) (ov t 5 7 0))
 undo nil
 hooks t t
local t overlay insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t overlay insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (global 5 5) (ov nil 5 5 nil) (after 5 7 0) (ov t 5 7 0))
 undo nil
 hooks t t
local t overlay insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (global 5 5) (ov nil 5 5 nil) (after 5 7 0) (ov t 5 7 0))
 undo nil
 hooks t t
local t overlay inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (ov nil 5 5 nil) (after 5 7 0) (ov t 5 7 0))
 undo nil
 hooks t t
local t overlay delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (global 5 6) (ov nil 5 6 nil) (after 5 5 1) (ov t 5 5 1))
 undo nil
 hooks t t
local t overlay delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (global 4 5) (ov nil 4 5 nil) (after 4 4 1) (ov t 4 4 1))
 undo nil
 hooks t t
local t overlay delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (global 5 8) (ov nil 5 8 nil) (after 5 5 3) (ov t 5 5 3))
 undo nil
 hooks t t
local t overlay delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t overlay delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t overlay region: ok "01236789" 5 nil
 log ((before 5 7 "45") (global 5 7) (ov nil 5 7 nil) (after 5 5 2) (ov t 5 5 2))
 undo nil
 hooks t t
local t overlay region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (global 3 5) (ov nil 3 5 nil) (after 3 3 2) (ov t 3 3 2))
 undo nil
 hooks t t
local t overlay region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (ov nil 2 4 nil) (after 2 2 2) (ov t 2 2 2))
 undo nil
 hooks t t
local t overlay region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t overlay region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (ov nil 2 4 nil) (after 2 2 2) (ov t 2 2 2))
 undo nil
 hooks t t
local t unmodified insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t unmodified insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t unmodified insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t unmodified insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t unmodified inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t unmodified delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t unmodified delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t unmodified delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t unmodified delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t unmodified delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t unmodified region: ok "01236789" 5 nil
 log ((before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t unmodified region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t unmodified region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t unmodified region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t unmodified region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t first-change insert: ok "0123xy456789" 7 nil
 log ((first) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t first-change insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t first-change insert-multi: ok "0123é日456789" 7 nil
 log ((first) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t first-change insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((first) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t first-change inherit: ok "0123xy456789" 7 nil
 log ((first) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t first-change delete: ok "012356789" 5 nil
 log ((first) (before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t first-change delete-back: ok "012456789" 4 nil
 log ((first) (before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t first-change delete-3: ok "0123789" 5 nil
 log ((first) (before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t first-change delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t first-change delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t first-change region: ok "01236789" 5 nil
 log ((first) (before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t first-change region-back: ok "01456789" 3 nil
 log ((first) (before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t first-change region-away: ok "03456789" 3 nil
 log ((first) (before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t first-change region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t first-change region-marker: ok "03456789" 3 nil
 log ((first) (before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t text-read-only insert: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t text-read-only insert-empty: ok "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t text-read-only insert-multi: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t text-read-only insert-prop: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t text-read-only inherit: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t text-read-only delete: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t text-read-only delete-back: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t text-read-only delete-3: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t text-read-only delete-0: ok "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t text-read-only delete-far: end-of-buffer "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t text-read-only region: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t text-read-only region-back: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t text-read-only region-away: ok "03456789" 3 ((2 5 (read-only t)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3) (before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t text-read-only region-empty: ok "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t text-read-only region-marker: ok "03456789" 3 ((2 5 (read-only t)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3) (before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t text-hooks insert: ok "0123xy456789" 7 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))) (7 9 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t text-hooks insert-empty: ok "0123456789" 5 ((4 7 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t text-hooks insert-multi: ok "0123é日456789" 7 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))) (7 9 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t text-hooks insert-prop: ok "0123pq456789" 7 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))) (5 7 (zz 1)) (7 9 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t text-hooks inherit: ok "0123xy456789" 7 ((4 9 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t text-hooks delete: ok "012356789" 5 ((4 6 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3) (mod 5 6) (before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t text-hooks delete-back: ok "012456789" 4 ((4 6 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3) (mod 4 5) (before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t text-hooks delete-3: ok "0123789" 5 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3) (mod 5 8) (before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t text-hooks delete-0: ok "0123456789" 5 ((4 7 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t text-hooks delete-far: end-of-buffer "0123456789" 5 ((4 7 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t text-hooks region: ok "01236789" 5 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3) (mod 5 7) (before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t text-hooks region-back: ok "01456789" 3 ((3 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3) (mod 3 5) (before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t text-hooks region-away: ok "03456789" 3 ((2 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3) (before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t text-hooks region-empty: ok "0123456789" 5 ((4 7 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t text-hooks region-marker: ok "03456789" 3 ((2 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3) (before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t behind insert: ok "0123xy456789" 7 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 5 "") (global 5 5) (after 5 7 0) (behind 5 7))
 undo nil
 hooks t t
local t behind insert-empty: ok "0123456789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2))
 undo nil
 hooks t t
local t behind insert-multi: ok "0123é日456789" 7 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 5 "") (global 5 5) (after 5 7 0) (behind 5 7))
 undo nil
 hooks t t
local t behind insert-prop: ok "0123pq456789" 7 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))) (5 7 (zz 1)))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 5 "") (global 5 5) (after 5 7 0) (behind 5 7))
 undo nil
 hooks t t
local t behind inherit: ok "0123xy456789" 7 ((3 7 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 5 "") (global 5 5) (after 5 7 0) (behind 5 7))
 undo nil
 hooks t t
local t behind delete: ok "012356789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t behind delete-back: ok "012456789" 4 ((3 4 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t behind delete-3: ok "0123789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t behind delete-0: ok "0123456789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2))
 undo nil
 hooks t t
local t behind delete-far: end-of-buffer "0123456789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2))
 undo nil
 hooks t t
local t behind region: ok "01236789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t behind region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t behind region-away: ok "03456789" 3 ((2 3 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t behind region-empty: ok "0123456789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2))
 undo nil
 hooks t t
local t behind region-marker: ok "03456789" 3 ((2 3 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t in-front insert: ok "0123xy456789" 7 ((7 9 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (global 5 7) (after 5 7 2) (before 5 5 "") (global 5 5) (after 5 7 0) (in-front 5 7))
 undo nil
 hooks t t
local t in-front insert-empty: ok "0123456789" 5 ((5 7 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (global 5 7) (after 5 7 2))
 undo nil
 hooks t t
local t in-front insert-multi: ok "0123é日456789" 7 ((7 9 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (global 5 7) (after 5 7 2) (before 5 5 "") (global 5 5) (after 5 7 0) (in-front 5 7))
 undo nil
 hooks t t
local t in-front insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)) (7 9 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (global 5 7) (after 5 7 2) (before 5 5 "") (global 5 5) (after 5 7 0) (in-front 5 7))
 undo nil
 hooks t t
local t in-front inherit: ok "0123xy456789" 7 ((7 9 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (global 5 7) (after 5 7 2) (before 5 5 "") (global 5 5) (after 5 7 0) (in-front 5 7))
 undo nil
 hooks t t
local t in-front delete: ok "012356789" 5 ((5 6 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (global 5 7) (after 5 7 2) (before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t in-front delete-back: ok "012456789" 4 ((4 6 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (global 5 7) (after 5 7 2) (before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t in-front delete-3: ok "0123789" 5 nil
 log ((before 5 7 "45") (global 5 7) (after 5 7 2) (before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t in-front delete-0: ok "0123456789" 5 ((5 7 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (global 5 7) (after 5 7 2))
 undo nil
 hooks t t
local t in-front delete-far: end-of-buffer "0123456789" 5 ((5 7 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (global 5 7) (after 5 7 2))
 undo nil
 hooks t t
local t in-front region: ok "01236789" 5 nil
 log ((before 5 7 "45") (global 5 7) (after 5 7 2) (before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t in-front region-back: ok "01456789" 3 ((3 5 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (global 5 7) (after 5 7 2) (before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t in-front region-away: ok "03456789" 3 ((3 5 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (global 5 7) (after 5 7 2) (before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t in-front region-empty: ok "0123456789" 5 ((5 7 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (global 5 7) (after 5 7 2))
 undo nil
 hooks t t
local t in-front region-marker: ok "03456789" 3 ((3 5 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (global 5 7) (after 5 7 2) (before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t category insert: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t category insert-empty: ok "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t category insert-multi: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t category insert-prop: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t category inherit: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t category delete: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t category delete-back: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t category delete-3: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t category delete-0: ok "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t category delete-far: end-of-buffer "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t category region: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t category region-back: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t category region-away: ok "03456789" 3 ((2 5 (category se-cat)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3) (before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t category region-empty: ok "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3))
 undo nil
 hooks t t
local t category region-marker: ok "03456789" 3 ((2 5 (category se-cat)))
 log ((before 4 7 "345") (global 4 7) (after 4 7 3) (before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t default-props insert: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (global 9 10) (after 9 10 1))
 undo nil
 hooks t t
local t default-props insert-empty: ok "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (global 9 10) (after 9 10 1))
 undo nil
 hooks t t
local t default-props insert-multi: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (global 9 10) (after 9 10 1))
 undo nil
 hooks t t
local t default-props insert-prop: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (global 9 10) (after 9 10 1))
 undo nil
 hooks t t
local t default-props inherit: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (global 9 10) (after 9 10 1))
 undo nil
 hooks t t
local t default-props delete: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (global 9 10) (after 9 10 1))
 undo nil
 hooks t t
local t default-props delete-back: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (global 9 10) (after 9 10 1))
 undo nil
 hooks t t
local t default-props delete-3: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (global 9 10) (after 9 10 1))
 undo nil
 hooks t t
local t default-props delete-0: ok "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (global 9 10) (after 9 10 1))
 undo nil
 hooks t t
local t default-props delete-far: end-of-buffer "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (global 9 10) (after 9 10 1))
 undo nil
 hooks t t
local t default-props region: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (global 9 10) (after 9 10 1))
 undo nil
 hooks t t
local t default-props region-back: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (global 9 10) (after 9 10 1))
 undo nil
 hooks t t
local t default-props region-away: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (global 9 10) (after 9 10 1))
 undo nil
 hooks t t
local t default-props region-empty: ok "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (global 9 10) (after 9 10 1))
 undo nil
 hooks t t
local t default-props region-marker: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (global 9 10) (after 9 10 1))
 undo nil
 hooks t t
local t face-around insert: ok "0123xy456789" 7 ((2 5 (face bold)) (7 11 (face bold)))
 log ((before 2 9 "1234567") (global 2 9) (after 2 9 7) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t face-around insert-empty: ok "0123456789" 5 ((2 9 (face bold)))
 log ((before 2 9 "1234567") (global 2 9) (after 2 9 7))
 undo nil
 hooks t t
local t face-around insert-multi: ok "0123é日456789" 7 ((2 5 (face bold)) (7 11 (face bold)))
 log ((before 2 9 "1234567") (global 2 9) (after 2 9 7) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t face-around insert-prop: ok "0123pq456789" 7 ((2 5 (face bold)) (5 7 (zz 1)) (7 11 (face bold)))
 log ((before 2 9 "1234567") (global 2 9) (after 2 9 7) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t face-around inherit: ok "0123xy456789" 7 ((2 11 (face bold)))
 log ((before 2 9 "1234567") (global 2 9) (after 2 9 7) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t face-around delete: ok "012356789" 5 ((2 8 (face bold)))
 log ((before 2 9 "1234567") (global 2 9) (after 2 9 7) (before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t face-around delete-back: ok "012456789" 4 ((2 8 (face bold)))
 log ((before 2 9 "1234567") (global 2 9) (after 2 9 7) (before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t face-around delete-3: ok "0123789" 5 ((2 6 (face bold)))
 log ((before 2 9 "1234567") (global 2 9) (after 2 9 7) (before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t face-around delete-0: ok "0123456789" 5 ((2 9 (face bold)))
 log ((before 2 9 "1234567") (global 2 9) (after 2 9 7))
 undo nil
 hooks t t
local t face-around delete-far: end-of-buffer "0123456789" 5 ((2 9 (face bold)))
 log ((before 2 9 "1234567") (global 2 9) (after 2 9 7))
 undo nil
 hooks t t
local t face-around region: ok "01236789" 5 ((2 7 (face bold)))
 log ((before 2 9 "1234567") (global 2 9) (after 2 9 7) (before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t face-around region-back: ok "01456789" 3 ((2 7 (face bold)))
 log ((before 2 9 "1234567") (global 2 9) (after 2 9 7) (before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t face-around region-away: ok "03456789" 3 ((2 7 (face bold)))
 log ((before 2 9 "1234567") (global 2 9) (after 2 9 7) (before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t face-around region-empty: ok "0123456789" 5 ((2 9 (face bold)))
 log ((before 2 9 "1234567") (global 2 9) (after 2 9 7))
 undo nil
 hooks t t
local t face-around region-marker: ok "03456789" 3 ((2 7 (face bold)))
 log ((before 2 9 "1234567") (global 2 9) (after 2 9 7) (before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t face-ends insert: ok "0123xy456789" 7 ((3 5 (face bold)) (7 10 (zz 2)))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 8 "456") (global 5 8) (after 5 8 3) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t face-ends insert-empty: ok "0123456789" 5 ((3 5 (face bold)) (5 8 (zz 2)))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 8 "456") (global 5 8) (after 5 8 3))
 undo nil
 hooks t t
local t face-ends insert-multi: ok "0123é日456789" 7 ((3 5 (face bold)) (7 10 (zz 2)))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 8 "456") (global 5 8) (after 5 8 3) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t face-ends insert-prop: ok "0123pq456789" 7 ((3 5 (face bold)) (5 7 (zz 1)) (7 10 (zz 2)))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 8 "456") (global 5 8) (after 5 8 3) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t face-ends inherit: ok "0123xy456789" 7 ((3 7 (face bold)) (7 10 (zz 2)))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 8 "456") (global 5 8) (after 5 8 3) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t face-ends delete: ok "012356789" 5 ((3 5 (face bold)) (5 7 (zz 2)))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 8 "456") (global 5 8) (after 5 8 3) (before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t face-ends delete-back: ok "012456789" 4 ((3 4 (face bold)) (4 7 (zz 2)))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 8 "456") (global 5 8) (after 5 8 3) (before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t face-ends delete-3: ok "0123789" 5 ((3 5 (face bold)))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 8 "456") (global 5 8) (after 5 8 3) (before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t face-ends delete-0: ok "0123456789" 5 ((3 5 (face bold)) (5 8 (zz 2)))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 8 "456") (global 5 8) (after 5 8 3))
 undo nil
 hooks t t
local t face-ends delete-far: end-of-buffer "0123456789" 5 ((3 5 (face bold)) (5 8 (zz 2)))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 8 "456") (global 5 8) (after 5 8 3))
 undo nil
 hooks t t
local t face-ends region: ok "01236789" 5 ((3 5 (face bold)) (5 6 (zz 2)))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 8 "456") (global 5 8) (after 5 8 3) (before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t face-ends region-back: ok "01456789" 3 ((3 6 (zz 2)))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 8 "456") (global 5 8) (after 5 8 3) (before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t face-ends region-away: ok "03456789" 3 ((2 3 (face bold)) (3 6 (zz 2)))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 8 "456") (global 5 8) (after 5 8 3) (before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t face-ends region-empty: ok "0123456789" 5 ((3 5 (face bold)) (5 8 (zz 2)))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 8 "456") (global 5 8) (after 5 8 3))
 undo nil
 hooks t t
local t face-ends region-marker: ok "03456789" 3 ((2 3 (face bold)) (3 6 (zz 2)))
 log ((before 3 5 "23") (global 3 5) (after 3 5 2) (before 5 8 "456") (global 5 8) (after 5 8 3) (before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t face-one insert: ok "0123xy456789" 7 ((7 8 (face bold)))
 log ((before 5 6 "4") (global 5 6) (after 5 6 1) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t face-one insert-empty: ok "0123456789" 5 ((5 6 (face bold)))
 log ((before 5 6 "4") (global 5 6) (after 5 6 1))
 undo nil
 hooks t t
local t face-one insert-multi: ok "0123é日456789" 7 ((7 8 (face bold)))
 log ((before 5 6 "4") (global 5 6) (after 5 6 1) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t face-one insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)) (7 8 (face bold)))
 log ((before 5 6 "4") (global 5 6) (after 5 6 1) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t face-one inherit: ok "0123xy456789" 7 ((7 8 (face bold)))
 log ((before 5 6 "4") (global 5 6) (after 5 6 1) (before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t face-one delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (global 5 6) (after 5 6 1) (before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t face-one delete-back: ok "012456789" 4 ((4 5 (face bold)))
 log ((before 5 6 "4") (global 5 6) (after 5 6 1) (before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t face-one delete-3: ok "0123789" 5 nil
 log ((before 5 6 "4") (global 5 6) (after 5 6 1) (before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t face-one delete-0: ok "0123456789" 5 ((5 6 (face bold)))
 log ((before 5 6 "4") (global 5 6) (after 5 6 1))
 undo nil
 hooks t t
local t face-one delete-far: end-of-buffer "0123456789" 5 ((5 6 (face bold)))
 log ((before 5 6 "4") (global 5 6) (after 5 6 1))
 undo nil
 hooks t t
local t face-one region: ok "01236789" 5 nil
 log ((before 5 6 "4") (global 5 6) (after 5 6 1) (before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t face-one region-back: ok "01456789" 3 ((3 4 (face bold)))
 log ((before 5 6 "4") (global 5 6) (after 5 6 1) (before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t face-one region-away: ok "03456789" 3 ((3 4 (face bold)))
 log ((before 5 6 "4") (global 5 6) (after 5 6 1) (before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t face-one region-empty: ok "0123456789" 5 ((5 6 (face bold)))
 log ((before 5 6 "4") (global 5 6) (after 5 6 1))
 undo nil
 hooks t t
local t face-one region-marker: ok "03456789" 3 ((3 4 (face bold)))
 log ((before 5 6 "4") (global 5 6) (after 5 6 1) (before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t markers insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t markers insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t markers insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t markers insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t markers inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t markers delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t markers delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t markers delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t markers delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t markers delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t markers region: ok "01236789" 5 nil
 log ((before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t markers region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t markers region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t markers region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t markers region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t narrow insert: ok "23xy456" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t narrow insert-empty: ok "23456" 5 nil
 log nil
 undo nil
 hooks t t
local t narrow insert-multi: ok "23é日456" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t narrow insert-prop: ok "23pq456" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t narrow inherit: ok "23xy456" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t narrow delete: ok "2356" 5 nil
 log ((before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t narrow delete-back: ok "2456" 4 nil
 log ((before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t narrow delete-3: ok "23" 5 nil
 log ((before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t narrow delete-0: ok "23456" 5 nil
 log nil
 undo nil
 hooks t t
local t narrow delete-far: end-of-buffer "23456" 5 nil
 log nil
 undo nil
 hooks t t
local t narrow region: ok "236" 5 nil
 log ((before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t narrow region-back: ok "456" 3 nil
 log ((before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t narrow region-away: args-out-of-range "23456" 5 nil
 log nil
 undo nil
 hooks t t
local t narrow region-empty: ok "23456" 5 nil
 log nil
 undo nil
 hooks t t
local t narrow region-marker: args-out-of-range "23456" 5 nil
 log nil
 undo nil
 hooks t t
local t no-undo-head insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo ((5 . 7) (2 . 3))
 hooks t t
local t no-undo-head insert-empty: ok "0123456789" 5 nil
 log nil
 undo ((2 . 3))
 hooks t t
local t no-undo-head insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo ((5 . 7) (2 . 3))
 hooks t t
local t no-undo-head insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo ((5 . 7) (2 . 3))
 hooks t t
local t no-undo-head inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo ((5 . 7) (2 . 3))
 hooks t t
local t no-undo-head delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (global 5 6) (after 5 5 1))
 undo (("4" 5) (2 . 3))
 hooks t t
local t no-undo-head delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (global 4 5) (after 4 4 1))
 undo (("3" -4) (2 . 3))
 hooks t t
local t no-undo-head delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (global 5 8) (after 5 5 3))
 undo (("456" 5) (2 . 3))
 hooks t t
local t no-undo-head delete-0: ok "0123456789" 5 nil
 log nil
 undo ((2 . 3))
 hooks t t
local t no-undo-head delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo ((2 . 3))
 hooks t t
local t no-undo-head region: ok "01236789" 5 nil
 log ((before 5 7 "45") (global 5 7) (after 5 5 2))
 undo (("45" 5) (2 . 3))
 hooks t t
local t no-undo-head region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (global 3 5) (after 3 3 2))
 undo (("23" -3) (2 . 3))
 hooks t t
local t no-undo-head region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo (("12" 2) (2 . 3))
 hooks t t
local t no-undo-head region-empty: ok "0123456789" 5 nil
 log nil
 undo ((2 . 3))
 hooks t t
local t no-undo-head region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo (("12" 2) (2 . 3))
 hooks t t
local t boundary-head insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo ((5 . 7) nil (2 . 3))
 hooks t t
local t boundary-head insert-empty: ok "0123456789" 5 nil
 log nil
 undo (nil (2 . 3))
 hooks t t
local t boundary-head insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo ((5 . 7) nil (2 . 3))
 hooks t t
local t boundary-head insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo ((5 . 7) nil (2 . 3))
 hooks t t
local t boundary-head inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo ((5 . 7) nil (2 . 3))
 hooks t t
local t boundary-head delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (global 5 6) (after 5 5 1))
 undo (("4" 5) nil (2 . 3))
 hooks t t
local t boundary-head delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (global 4 5) (after 4 4 1))
 undo (("3" -4) nil (2 . 3))
 hooks t t
local t boundary-head delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (global 5 8) (after 5 5 3))
 undo (("456" 5) nil (2 . 3))
 hooks t t
local t boundary-head delete-0: ok "0123456789" 5 nil
 log nil
 undo (nil (2 . 3))
 hooks t t
local t boundary-head delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo (nil (2 . 3))
 hooks t t
local t boundary-head region: ok "01236789" 5 nil
 log ((before 5 7 "45") (global 5 7) (after 5 5 2))
 undo (("45" 5) nil (2 . 3))
 hooks t t
local t boundary-head region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (global 3 5) (after 3 3 2))
 undo (("23" -3) nil (2 . 3))
 hooks t t
local t boundary-head region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo (("12" 2) nil (2 . 3))
 hooks t t
local t boundary-head region-empty: ok "0123456789" 5 nil
 log nil
 undo (nil (2 . 3))
 hooks t t
local t boundary-head region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo (("12" 2) nil (2 . 3))
 hooks t t
local t hook-moves insert: ok "01234567xy89" 11 nil
 log ((before 5 5 "") (global 5 5) (after 5 11 0))
 undo nil
 hooks t t
local t hook-moves insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-moves insert-multi: ok "01234567é日89" 11 nil
 log ((before 5 5 "") (global 5 5) (after 5 11 0))
 undo nil
 hooks t t
local t hook-moves insert-prop: ok "01234567pq89" 11 ((9 11 (zz 1)))
 log ((before 5 5 "") (global 5 5) (after 5 11 0))
 undo nil
 hooks t t
local t hook-moves inherit: ok "01234567xy89" 11 nil
 log ((before 5 5 "") (global 5 5) (after 5 11 0))
 undo nil
 hooks t t
local t hook-moves delete: ok "012356789" 8 nil
 log ((before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t hook-moves delete-back: ok "012456789" 8 nil
 log ((before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t hook-moves delete-3: ok "0123789" 6 nil
 log ((before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t hook-moves delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-moves delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-moves region: ok "01236789" 7 nil
 log ((before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t hook-moves region-back: ok "01456789" 7 nil
 log ((before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t hook-moves region-away: ok "03456789" 7 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t hook-moves region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-moves region-marker: ok "03456789" 7 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t hook-edits insert: ok "0123xy456789!" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-edits insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-edits insert-multi: ok "0123é日456789!" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-edits insert-prop: ok "0123pq456789!" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-edits inherit: ok "0123xy456789!" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-edits delete: ok "012356789!" 5 nil
 log ((before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t hook-edits delete-back: ok "012456789!" 4 nil
 log ((before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t hook-edits delete-3: ok "0123789!" 5 nil
 log ((before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t hook-edits delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-edits delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-edits region: ok "01236789!" 5 nil
 log ((before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t hook-edits region-back: ok "01456789!" 3 nil
 log ((before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t hook-edits region-away: ok "03456789!" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t hook-edits region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-edits region-marker: ok "03456789!" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t hook-read-only insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-read-only insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-read-only insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-read-only insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-read-only inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-read-only delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t hook-read-only delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t hook-read-only delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t hook-read-only delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-read-only delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-read-only region: ok "01236789" 5 nil
 log ((before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t hook-read-only region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t hook-read-only region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t hook-read-only region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-read-only region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t hook-overlay insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-overlay insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-overlay insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-overlay insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-overlay inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-overlay delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t hook-overlay delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t hook-overlay delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t hook-overlay delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-overlay delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-overlay region: ok "01236789" 5 nil
 log ((before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t hook-overlay region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t hook-overlay region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t hook-overlay region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-overlay region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t hook-combine insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-combine insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-combine insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-combine insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-combine inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-combine delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t hook-combine delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t hook-combine delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t hook-combine delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-combine delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-combine region: ok "01236789" 5 nil
 log ((before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t hook-combine region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t hook-combine region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t hook-combine region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-combine region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t hook-property insert: ok "0123xy456789" 7 ((1 2 (zz 3)))
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-property insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-property insert-multi: ok "0123é日456789" 7 ((1 2 (zz 3)))
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-property insert-prop: ok "0123pq456789" 7 ((1 2 (zz 3)) (5 7 (zz 1)))
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-property inherit: ok "0123xy456789" 7 ((1 2 (zz 3)))
 log ((before 5 5 "") (global 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-property delete: ok "012356789" 5 ((1 2 (zz 3)))
 log ((before 5 6 "4") (global 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t hook-property delete-back: ok "012456789" 4 ((1 2 (zz 3)))
 log ((before 4 5 "3") (global 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t hook-property delete-3: ok "0123789" 5 ((1 2 (zz 3)))
 log ((before 5 8 "456") (global 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t hook-property delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-property delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-property region: ok "01236789" 5 ((1 2 (zz 3)))
 log ((before 5 7 "45") (global 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t hook-property region-back: ok "01456789" 3 ((1 2 (zz 3)))
 log ((before 3 5 "23") (global 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t hook-property region-away: ok "03456789" 3 ((1 2 (zz 3)))
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t hook-property region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-property region-marker: ok "03456789" 3 ((1 2 (zz 3)))
 log ((before 2 4 "12") (global 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t hook-other insert: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-other insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-other insert-multi: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-other insert-prop: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-other inherit: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-other delete: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-other delete-back: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-other delete-3: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-other delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-other delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-other region: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-other region-back: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-other region-away: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-other region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-other region-marker: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-signals insert: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local t hook-signals insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-signals insert-multi: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local t hook-signals insert-prop: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local t hook-signals inherit: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local t hook-signals delete: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local t hook-signals delete-back: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local t hook-signals delete-3: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local t hook-signals delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-signals delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-signals region: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local t hook-signals region-back: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local t hook-signals region-away: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local t hook-signals region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-signals region-marker: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local t after-signals insert: error "0123xy456789" 7 nil
 log ((before 5 5 ""))
 undo nil
 hooks t nil
local t after-signals insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t after-signals insert-multi: error "0123é日456789" 7 nil
 log ((before 5 5 ""))
 undo nil
 hooks t nil
local t after-signals insert-prop: error "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 ""))
 undo nil
 hooks t nil
local t after-signals inherit: error "0123xy456789" 7 nil
 log ((before 5 5 ""))
 undo nil
 hooks t nil
local t after-signals delete: error "012356789" 5 nil
 log ((before 5 6 "4"))
 undo nil
 hooks t nil
local t after-signals delete-back: error "012456789" 4 nil
 log ((before 4 5 "3"))
 undo nil
 hooks t nil
local t after-signals delete-3: error "0123789" 5 nil
 log ((before 5 8 "456"))
 undo nil
 hooks t nil
local t after-signals delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t after-signals delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t after-signals region: error "01236789" 5 nil
 log ((before 5 7 "45"))
 undo nil
 hooks t nil
local t after-signals region-back: error "01456789" 3 nil
 log ((before 3 5 "23"))
 undo nil
 hooks t nil
local t after-signals region-away: error "03456789" 3 nil
 log ((before 2 4 "12"))
 undo nil
 hooks t nil
local t after-signals region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t after-signals region-marker: error "03456789" 3 nil
 log ((before 2 4 "12"))
 undo nil
 hooks t nil
local t hook-adds insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo nil
 hooks t t
local t hook-adds insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-adds insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo nil
 hooks t t
local t hook-adds insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (after 5 7 0))
 undo nil
 hooks t t
local t hook-adds inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo nil
 hooks t t
local t hook-adds delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (after 5 5 1))
 undo nil
 hooks t t
local t hook-adds delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (after 4 4 1))
 undo nil
 hooks t t
local t hook-adds delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (after 5 5 3))
 undo nil
 hooks t t
local t hook-adds delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-adds delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-adds region: ok "01236789" 5 nil
 log ((before 5 7 "45") (after 5 5 2))
 undo nil
 hooks t t
local t hook-adds region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (after 3 3 2))
 undo nil
 hooks t t
local t hook-adds region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo nil
 hooks t t
local t hook-adds region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-adds region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo nil
 hooks t t
local t hook-removes insert: ok "0123xy456789" 7 nil
 log ((late 5 5) (before 5 5 "") (after 5 7 0))
 undo nil
 hooks t t
local t hook-removes insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-removes insert-multi: ok "0123é日456789" 7 nil
 log ((late 5 5) (before 5 5 "") (after 5 7 0))
 undo nil
 hooks t t
local t hook-removes insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((late 5 5) (before 5 5 "") (after 5 7 0))
 undo nil
 hooks t t
local t hook-removes inherit: ok "0123xy456789" 7 nil
 log ((late 5 5) (before 5 5 "") (after 5 7 0))
 undo nil
 hooks t t
local t hook-removes delete: ok "012356789" 5 nil
 log ((late 5 6) (before 5 6 "4") (after 5 5 1))
 undo nil
 hooks t t
local t hook-removes delete-back: ok "012456789" 4 nil
 log ((late 4 5) (before 4 5 "3") (after 4 4 1))
 undo nil
 hooks t t
local t hook-removes delete-3: ok "0123789" 5 nil
 log ((late 5 8) (before 5 8 "456") (after 5 5 3))
 undo nil
 hooks t t
local t hook-removes delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-removes delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-removes region: ok "01236789" 5 nil
 log ((late 5 7) (before 5 7 "45") (after 5 5 2))
 undo nil
 hooks t t
local t hook-removes region-back: ok "01456789" 3 nil
 log ((late 3 5) (before 3 5 "23") (after 3 3 2))
 undo nil
 hooks t t
local t hook-removes region-away: ok "03456789" 3 nil
 log ((late 2 4) (before 2 4 "12") (after 2 2 2))
 undo nil
 hooks t t
local t hook-removes region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-removes region-marker: ok "03456789" 3 nil
 log ((late 2 4) (before 2 4 "12") (after 2 2 2))
 undo nil
 hooks t t
local t hook-symbol insert: ok "0123xy456789" 7 nil
 log ((late 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-symbol insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-symbol insert-multi: ok "0123é日456789" 7 nil
 log ((late 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-symbol insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((late 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-symbol inherit: ok "0123xy456789" 7 nil
 log ((late 5 5) (after 5 7 0))
 undo nil
 hooks t t
local t hook-symbol delete: ok "012356789" 5 nil
 log ((late 5 6) (after 5 5 1))
 undo nil
 hooks t t
local t hook-symbol delete-back: ok "012456789" 4 nil
 log ((late 4 5) (after 4 4 1))
 undo nil
 hooks t t
local t hook-symbol delete-3: ok "0123789" 5 nil
 log ((late 5 8) (after 5 5 3))
 undo nil
 hooks t t
local t hook-symbol delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-symbol delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-symbol region: ok "01236789" 5 nil
 log ((late 5 7) (after 5 5 2))
 undo nil
 hooks t t
local t hook-symbol region-back: ok "01456789" 3 nil
 log ((late 3 5) (after 3 3 2))
 undo nil
 hooks t t
local t hook-symbol region-away: ok "03456789" 3 nil
 log ((late 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t hook-symbol region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t hook-symbol region-marker: ok "03456789" 3 nil
 log ((late 2 4) (after 2 2 2))
 undo nil
 hooks t t
local t inhibit-hooks insert: ok "0123xy456789" 7 nil
 log nil
 undo nil
 hooks t t
local t inhibit-hooks insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t inhibit-hooks insert-multi: ok "0123é日456789" 7 nil
 log nil
 undo nil
 hooks t t
local t inhibit-hooks insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log nil
 undo nil
 hooks t t
local t inhibit-hooks inherit: ok "0123xy456789" 7 nil
 log nil
 undo nil
 hooks t t
local t inhibit-hooks delete: ok "012356789" 5 nil
 log nil
 undo nil
 hooks t t
local t inhibit-hooks delete-back: ok "012456789" 4 nil
 log nil
 undo nil
 hooks t t
local t inhibit-hooks delete-3: ok "0123789" 5 nil
 log nil
 undo nil
 hooks t t
local t inhibit-hooks delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t inhibit-hooks delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t inhibit-hooks region: ok "01236789" 5 nil
 log nil
 undo nil
 hooks t t
local t inhibit-hooks region-back: ok "01456789" 3 nil
 log nil
 undo nil
 hooks t t
local t inhibit-hooks region-away: ok "03456789" 3 nil
 log nil
 undo nil
 hooks t t
local t inhibit-hooks region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local t inhibit-hooks region-marker: ok "03456789" 3 nil
 log nil
 undo nil
 hooks t t
local nil bare insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil bare insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil bare insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil bare insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil bare inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil bare delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil bare delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (after 4 4 1))
 undo (("3" -4))
 hooks t t
local nil bare delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (after 5 5 3))
 undo (("456" 5))
 hooks t t
local nil bare delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil bare delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil bare region: ok "01236789" 5 nil
 log ((before 5 7 "45") (after 5 5 2))
 undo (("45" 5))
 hooks t t
local nil bare region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (after 3 3 2))
 undo (("23" -3))
 hooks t t
local nil bare region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil bare region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil bare region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil read-only insert: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil read-only insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil read-only insert-multi: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil read-only insert-prop: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil read-only inherit: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil read-only delete: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil read-only delete-back: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil read-only delete-3: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil read-only delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil read-only delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil read-only region: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil read-only region-back: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil read-only region-away: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil read-only region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil read-only region-marker: buffer-read-only "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil inhibit-read-only insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil inhibit-read-only insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil inhibit-read-only insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil inhibit-read-only insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil inhibit-read-only inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil inhibit-read-only delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil inhibit-read-only delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (after 4 4 1))
 undo (("3" -4))
 hooks t t
local nil inhibit-read-only delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (after 5 5 3))
 undo (("456" 5))
 hooks t t
local nil inhibit-read-only delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil inhibit-read-only delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil inhibit-read-only region: ok "01236789" 5 nil
 log ((before 5 7 "45") (after 5 5 2))
 undo (("45" 5))
 hooks t t
local nil inhibit-read-only region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (after 3 3 2))
 undo (("23" -3))
 hooks t t
local nil inhibit-read-only region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil inhibit-read-only region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil inhibit-read-only region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil combine insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil combine insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil combine insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil combine insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil combine inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil combine delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil combine delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (after 4 4 1))
 undo (("3" -4))
 hooks t t
local nil combine delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (after 5 5 3))
 undo (("456" 5))
 hooks t t
local nil combine delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil combine delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil combine region: ok "01236789" 5 nil
 log ((before 5 7 "45") (after 5 5 2))
 undo (("45" 5))
 hooks t t
local nil combine region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (after 3 3 2))
 undo (("23" -3))
 hooks t t
local nil combine region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil combine region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil combine region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil overlay insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (ov nil 5 5 nil) (after 5 7 0) (ov t 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil overlay insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil overlay insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (ov nil 5 5 nil) (after 5 7 0) (ov t 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil overlay insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (ov nil 5 5 nil) (after 5 7 0) (ov t 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil overlay inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (ov nil 5 5 nil) (after 5 7 0) (ov t 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil overlay delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (ov nil 5 6 nil) (after 5 5 1) (ov t 5 5 1))
 undo (("4" 5))
 hooks t t
local nil overlay delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (ov nil 4 5 nil) (after 4 4 1) (ov t 4 4 1))
 undo (("3" -4))
 hooks t t
local nil overlay delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (ov nil 5 8 nil) (after 5 5 3) (ov t 5 5 3))
 undo (("456" 5))
 hooks t t
local nil overlay delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil overlay delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil overlay region: ok "01236789" 5 nil
 log ((before 5 7 "45") (ov nil 5 7 nil) (after 5 5 2) (ov t 5 5 2))
 undo (("45" 5))
 hooks t t
local nil overlay region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (ov nil 3 5 nil) (after 3 3 2) (ov t 3 3 2))
 undo (("23" -3))
 hooks t t
local nil overlay region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (ov nil 2 4 nil) (after 2 2 2) (ov t 2 2 2))
 undo (("12" 2))
 hooks t t
local nil overlay region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil overlay region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (ov nil 2 4 nil) (after 2 2 2) (ov t 2 2 2))
 undo (("12" 2))
 hooks t t
local nil unmodified insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7) first-change)
 hooks t t
local nil unmodified insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil unmodified insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7) first-change)
 hooks t t
local nil unmodified insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7) first-change)
 hooks t t
local nil unmodified inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7) first-change)
 hooks t t
local nil unmodified delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (after 5 5 1))
 undo (("4" 5) first-change)
 hooks t t
local nil unmodified delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (after 4 4 1))
 undo (("3" -4) first-change)
 hooks t t
local nil unmodified delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (after 5 5 3))
 undo (("456" 5) first-change)
 hooks t t
local nil unmodified delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil unmodified delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil unmodified region: ok "01236789" 5 nil
 log ((before 5 7 "45") (after 5 5 2))
 undo (("45" 5) first-change)
 hooks t t
local nil unmodified region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (after 3 3 2))
 undo (("23" -3) first-change)
 hooks t t
local nil unmodified region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2) first-change)
 hooks t t
local nil unmodified region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil unmodified region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2) first-change)
 hooks t t
local nil first-change insert: ok "0123xy456789" 7 nil
 log ((first) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7) first-change)
 hooks t t
local nil first-change insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil first-change insert-multi: ok "0123é日456789" 7 nil
 log ((first) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7) first-change)
 hooks t t
local nil first-change insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((first) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7) first-change)
 hooks t t
local nil first-change inherit: ok "0123xy456789" 7 nil
 log ((first) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7) first-change)
 hooks t t
local nil first-change delete: ok "012356789" 5 nil
 log ((first) (before 5 6 "4") (after 5 5 1))
 undo (("4" 5) first-change)
 hooks t t
local nil first-change delete-back: ok "012456789" 4 nil
 log ((first) (before 4 5 "3") (after 4 4 1))
 undo (("3" -4) first-change)
 hooks t t
local nil first-change delete-3: ok "0123789" 5 nil
 log ((first) (before 5 8 "456") (after 5 5 3))
 undo (("456" 5) first-change)
 hooks t t
local nil first-change delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil first-change delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil first-change region: ok "01236789" 5 nil
 log ((first) (before 5 7 "45") (after 5 5 2))
 undo (("45" 5) first-change)
 hooks t t
local nil first-change region-back: ok "01456789" 3 nil
 log ((first) (before 3 5 "23") (after 3 3 2))
 undo (("23" -3) first-change)
 hooks t t
local nil first-change region-away: ok "03456789" 3 nil
 log ((first) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2) first-change)
 hooks t t
local nil first-change region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil first-change region-marker: ok "03456789" 3 nil
 log ((first) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2) first-change)
 hooks t t
local nil text-read-only insert: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil text-read-only insert-empty: ok "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil text-read-only insert-multi: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil text-read-only insert-prop: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil text-read-only inherit: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil text-read-only delete: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil text-read-only delete-back: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil text-read-only delete-3: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil text-read-only delete-0: ok "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil text-read-only delete-far: end-of-buffer "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil text-read-only region: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil text-read-only region-back: text-read-only "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil text-read-only region-away: ok "03456789" 3 ((2 5 (read-only t)))
 log ((before 4 7 "345") (after 4 7 3) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil text-read-only region-empty: ok "0123456789" 5 ((4 7 (read-only t)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil text-read-only region-marker: ok "03456789" 3 ((2 5 (read-only t)))
 log ((before 4 7 "345") (after 4 7 3) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil text-hooks insert: ok "0123xy456789" 7 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))) (7 9 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (after 4 7 3) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil text-hooks insert-empty: ok "0123456789" 5 ((4 7 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil text-hooks insert-multi: ok "0123é日456789" 7 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))) (7 9 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (after 4 7 3) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil text-hooks insert-prop: ok "0123pq456789" 7 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))) (5 7 (zz 1)) (7 9 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (after 4 7 3) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil text-hooks inherit: ok "0123xy456789" 7 ((4 9 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (after 4 7 3) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil text-hooks delete: ok "012356789" 5 ((4 6 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (after 4 7 3) (mod 5 6) (before 5 6 "4") (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil text-hooks delete-back: ok "012456789" 4 ((4 6 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (after 4 7 3) (mod 4 5) (before 4 5 "3") (after 4 4 1))
 undo (("3" -4))
 hooks t t
local nil text-hooks delete-3: ok "0123789" 5 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (after 4 7 3) (mod 5 8) (before 5 8 "456") (after 5 5 3))
 undo (("456" 5))
 hooks t t
local nil text-hooks delete-0: ok "0123456789" 5 ((4 7 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil text-hooks delete-far: end-of-buffer "0123456789" 5 ((4 7 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil text-hooks region: ok "01236789" 5 ((4 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (after 4 7 3) (mod 5 7) (before 5 7 "45") (after 5 5 2))
 undo (("45" 5))
 hooks t t
local nil text-hooks region-back: ok "01456789" 3 ((3 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (after 4 7 3) (mod 3 5) (before 3 5 "23") (after 3 3 2))
 undo (("23" -3))
 hooks t t
local nil text-hooks region-away: ok "03456789" 3 ((2 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (after 4 7 3) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil text-hooks region-empty: ok "0123456789" 5 ((4 7 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil text-hooks region-marker: ok "03456789" 3 ((2 5 (modification-hooks (#[(b e) ((se-note 'mod b e)) (t)]))))
 log ((before 4 7 "345") (after 4 7 3) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil behind insert: ok "0123xy456789" 7 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (after 3 5 2) (before 5 5 "") (after 5 7 0) (behind 5 7))
 undo ((5 . 7))
 hooks t t
local nil behind insert-empty: ok "0123456789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (after 3 5 2))
 undo nil
 hooks t t
local nil behind insert-multi: ok "0123é日456789" 7 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (after 3 5 2) (before 5 5 "") (after 5 7 0) (behind 5 7))
 undo ((5 . 7))
 hooks t t
local nil behind insert-prop: ok "0123pq456789" 7 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))) (5 7 (zz 1)))
 log ((before 3 5 "23") (after 3 5 2) (before 5 5 "") (after 5 7 0) (behind 5 7))
 undo ((5 . 7))
 hooks t t
local nil behind inherit: ok "0123xy456789" 7 ((3 7 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (after 3 5 2) (before 5 5 "") (after 5 7 0) (behind 5 7))
 undo ((5 . 7))
 hooks t t
local nil behind delete: ok "012356789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (after 3 5 2) (before 5 6 "4") (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil behind delete-back: ok "012456789" 4 ((3 4 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (after 3 5 2) (before 4 5 "3") (after 4 4 1))
 undo (("3" -4))
 hooks t t
local nil behind delete-3: ok "0123789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (after 3 5 2) (before 5 8 "456") (after 5 5 3))
 undo (("456" 5))
 hooks t t
local nil behind delete-0: ok "0123456789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (after 3 5 2))
 undo nil
 hooks t t
local nil behind delete-far: end-of-buffer "0123456789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (after 3 5 2))
 undo nil
 hooks t t
local nil behind region: ok "01236789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (after 3 5 2) (before 5 7 "45") (after 5 5 2))
 undo (("45" 5))
 hooks t t
local nil behind region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (after 3 5 2) (before 3 5 "23") (after 3 3 2))
 undo (("23" -3))
 hooks t t
local nil behind region-away: ok "03456789" 3 ((2 3 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (after 3 5 2) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil behind region-empty: ok "0123456789" 5 ((3 5 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (after 3 5 2))
 undo nil
 hooks t t
local nil behind region-marker: ok "03456789" 3 ((2 3 (insert-behind-hooks (#[(b e) ((se-note 'behind b e)) (t)]))))
 log ((before 3 5 "23") (after 3 5 2) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil in-front insert: ok "0123xy456789" 7 ((7 9 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (after 5 7 2) (before 5 5 "") (after 5 7 0) (in-front 5 7))
 undo ((5 . 7))
 hooks t t
local nil in-front insert-empty: ok "0123456789" 5 ((5 7 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (after 5 7 2))
 undo nil
 hooks t t
local nil in-front insert-multi: ok "0123é日456789" 7 ((7 9 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (after 5 7 2) (before 5 5 "") (after 5 7 0) (in-front 5 7))
 undo ((5 . 7))
 hooks t t
local nil in-front insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)) (7 9 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (after 5 7 2) (before 5 5 "") (after 5 7 0) (in-front 5 7))
 undo ((5 . 7))
 hooks t t
local nil in-front inherit: ok "0123xy456789" 7 ((7 9 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (after 5 7 2) (before 5 5 "") (after 5 7 0) (in-front 5 7))
 undo ((5 . 7))
 hooks t t
local nil in-front delete: ok "012356789" 5 ((5 6 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (after 5 7 2) (before 5 6 "4") (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil in-front delete-back: ok "012456789" 4 ((4 6 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (after 5 7 2) (before 4 5 "3") (after 4 4 1))
 undo (("3" -4))
 hooks t t
local nil in-front delete-3: ok "0123789" 5 nil
 log ((before 5 7 "45") (after 5 7 2) (before 5 8 "456") (after 5 5 3))
 undo (("456" 5))
 hooks t t
local nil in-front delete-0: ok "0123456789" 5 ((5 7 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (after 5 7 2))
 undo nil
 hooks t t
local nil in-front delete-far: end-of-buffer "0123456789" 5 ((5 7 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (after 5 7 2))
 undo nil
 hooks t t
local nil in-front region: ok "01236789" 5 nil
 log ((before 5 7 "45") (after 5 7 2) (before 5 7 "45") (after 5 5 2))
 undo (("45" 5))
 hooks t t
local nil in-front region-back: ok "01456789" 3 ((3 5 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (after 5 7 2) (before 3 5 "23") (after 3 3 2))
 undo (("23" -3))
 hooks t t
local nil in-front region-away: ok "03456789" 3 ((3 5 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (after 5 7 2) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil in-front region-empty: ok "0123456789" 5 ((5 7 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (after 5 7 2))
 undo nil
 hooks t t
local nil in-front region-marker: ok "03456789" 3 ((3 5 (insert-in-front-hooks (#[(b e) ((se-note 'in-front b e)) (t)]))))
 log ((before 5 7 "45") (after 5 7 2) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil category insert: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil category insert-empty: ok "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil category insert-multi: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil category insert-prop: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil category inherit: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil category delete: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil category delete-back: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil category delete-3: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil category delete-0: ok "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil category delete-far: end-of-buffer "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil category region: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil category region-back: text-read-only "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil category region-away: ok "03456789" 3 ((2 5 (category se-cat)))
 log ((before 4 7 "345") (after 4 7 3) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil category region-empty: ok "0123456789" 5 ((4 7 (category se-cat)))
 log ((before 4 7 "345") (after 4 7 3))
 undo nil
 hooks t t
local nil category region-marker: ok "03456789" 3 ((2 5 (category se-cat)))
 log ((before 4 7 "345") (after 4 7 3) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil default-props insert: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (after 9 10 1))
 undo nil
 hooks t t
local nil default-props insert-empty: ok "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (after 9 10 1))
 undo nil
 hooks t t
local nil default-props insert-multi: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (after 9 10 1))
 undo nil
 hooks t t
local nil default-props insert-prop: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (after 9 10 1))
 undo nil
 hooks t t
local nil default-props inherit: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (after 9 10 1))
 undo nil
 hooks t t
local nil default-props delete: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (after 9 10 1))
 undo nil
 hooks t t
local nil default-props delete-back: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (after 9 10 1))
 undo nil
 hooks t t
local nil default-props delete-3: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (after 9 10 1))
 undo nil
 hooks t t
local nil default-props delete-0: ok "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (after 9 10 1))
 undo nil
 hooks t t
local nil default-props delete-far: end-of-buffer "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (after 9 10 1))
 undo nil
 hooks t t
local nil default-props region: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (after 9 10 1))
 undo nil
 hooks t t
local nil default-props region-back: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (after 9 10 1))
 undo nil
 hooks t t
local nil default-props region-away: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (after 9 10 1))
 undo nil
 hooks t t
local nil default-props region-empty: ok "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (after 9 10 1))
 undo nil
 hooks t t
local nil default-props region-marker: text-read-only "0123456789" 5 ((9 10 (zz 1)))
 log ((before 9 10 "8") (after 9 10 1))
 undo nil
 hooks t t
local nil face-around insert: ok "0123xy456789" 7 ((2 5 (face bold)) (7 11 (face bold)))
 log ((before 2 9 "1234567") (after 2 9 7) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil face-around insert-empty: ok "0123456789" 5 ((2 9 (face bold)))
 log ((before 2 9 "1234567") (after 2 9 7))
 undo nil
 hooks t t
local nil face-around insert-multi: ok "0123é日456789" 7 ((2 5 (face bold)) (7 11 (face bold)))
 log ((before 2 9 "1234567") (after 2 9 7) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil face-around insert-prop: ok "0123pq456789" 7 ((2 5 (face bold)) (5 7 (zz 1)) (7 11 (face bold)))
 log ((before 2 9 "1234567") (after 2 9 7) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil face-around inherit: ok "0123xy456789" 7 ((2 11 (face bold)))
 log ((before 2 9 "1234567") (after 2 9 7) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil face-around delete: ok "012356789" 5 ((2 8 (face bold)))
 log ((before 2 9 "1234567") (after 2 9 7) (before 5 6 "4") (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil face-around delete-back: ok "012456789" 4 ((2 8 (face bold)))
 log ((before 2 9 "1234567") (after 2 9 7) (before 4 5 "3") (after 4 4 1))
 undo (("3" -4))
 hooks t t
local nil face-around delete-3: ok "0123789" 5 ((2 6 (face bold)))
 log ((before 2 9 "1234567") (after 2 9 7) (before 5 8 "456") (after 5 5 3))
 undo (("456" 5))
 hooks t t
local nil face-around delete-0: ok "0123456789" 5 ((2 9 (face bold)))
 log ((before 2 9 "1234567") (after 2 9 7))
 undo nil
 hooks t t
local nil face-around delete-far: end-of-buffer "0123456789" 5 ((2 9 (face bold)))
 log ((before 2 9 "1234567") (after 2 9 7))
 undo nil
 hooks t t
local nil face-around region: ok "01236789" 5 ((2 7 (face bold)))
 log ((before 2 9 "1234567") (after 2 9 7) (before 5 7 "45") (after 5 5 2))
 undo (("45" 5))
 hooks t t
local nil face-around region-back: ok "01456789" 3 ((2 7 (face bold)))
 log ((before 2 9 "1234567") (after 2 9 7) (before 3 5 "23") (after 3 3 2))
 undo (("23" -3))
 hooks t t
local nil face-around region-away: ok "03456789" 3 ((2 7 (face bold)))
 log ((before 2 9 "1234567") (after 2 9 7) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil face-around region-empty: ok "0123456789" 5 ((2 9 (face bold)))
 log ((before 2 9 "1234567") (after 2 9 7))
 undo nil
 hooks t t
local nil face-around region-marker: ok "03456789" 3 ((2 7 (face bold)))
 log ((before 2 9 "1234567") (after 2 9 7) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil face-ends insert: ok "0123xy456789" 7 ((3 5 (face bold)) (7 10 (zz 2)))
 log ((before 3 5 "23") (after 3 5 2) (before 5 8 "456") (after 5 8 3) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil face-ends insert-empty: ok "0123456789" 5 ((3 5 (face bold)) (5 8 (zz 2)))
 log ((before 3 5 "23") (after 3 5 2) (before 5 8 "456") (after 5 8 3))
 undo nil
 hooks t t
local nil face-ends insert-multi: ok "0123é日456789" 7 ((3 5 (face bold)) (7 10 (zz 2)))
 log ((before 3 5 "23") (after 3 5 2) (before 5 8 "456") (after 5 8 3) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil face-ends insert-prop: ok "0123pq456789" 7 ((3 5 (face bold)) (5 7 (zz 1)) (7 10 (zz 2)))
 log ((before 3 5 "23") (after 3 5 2) (before 5 8 "456") (after 5 8 3) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil face-ends inherit: ok "0123xy456789" 7 ((3 7 (face bold)) (7 10 (zz 2)))
 log ((before 3 5 "23") (after 3 5 2) (before 5 8 "456") (after 5 8 3) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil face-ends delete: ok "012356789" 5 ((3 5 (face bold)) (5 7 (zz 2)))
 log ((before 3 5 "23") (after 3 5 2) (before 5 8 "456") (after 5 8 3) (before 5 6 "4") (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil face-ends delete-back: ok "012456789" 4 ((3 4 (face bold)) (4 7 (zz 2)))
 log ((before 3 5 "23") (after 3 5 2) (before 5 8 "456") (after 5 8 3) (before 4 5 "3") (after 4 4 1))
 undo (("3" -4))
 hooks t t
local nil face-ends delete-3: ok "0123789" 5 ((3 5 (face bold)))
 log ((before 3 5 "23") (after 3 5 2) (before 5 8 "456") (after 5 8 3) (before 5 8 "456") (after 5 5 3))
 undo (("456" 5))
 hooks t t
local nil face-ends delete-0: ok "0123456789" 5 ((3 5 (face bold)) (5 8 (zz 2)))
 log ((before 3 5 "23") (after 3 5 2) (before 5 8 "456") (after 5 8 3))
 undo nil
 hooks t t
local nil face-ends delete-far: end-of-buffer "0123456789" 5 ((3 5 (face bold)) (5 8 (zz 2)))
 log ((before 3 5 "23") (after 3 5 2) (before 5 8 "456") (after 5 8 3))
 undo nil
 hooks t t
local nil face-ends region: ok "01236789" 5 ((3 5 (face bold)) (5 6 (zz 2)))
 log ((before 3 5 "23") (after 3 5 2) (before 5 8 "456") (after 5 8 3) (before 5 7 "45") (after 5 5 2))
 undo (("45" 5))
 hooks t t
local nil face-ends region-back: ok "01456789" 3 ((3 6 (zz 2)))
 log ((before 3 5 "23") (after 3 5 2) (before 5 8 "456") (after 5 8 3) (before 3 5 "23") (after 3 3 2))
 undo (("23" -3))
 hooks t t
local nil face-ends region-away: ok "03456789" 3 ((2 3 (face bold)) (3 6 (zz 2)))
 log ((before 3 5 "23") (after 3 5 2) (before 5 8 "456") (after 5 8 3) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil face-ends region-empty: ok "0123456789" 5 ((3 5 (face bold)) (5 8 (zz 2)))
 log ((before 3 5 "23") (after 3 5 2) (before 5 8 "456") (after 5 8 3))
 undo nil
 hooks t t
local nil face-ends region-marker: ok "03456789" 3 ((2 3 (face bold)) (3 6 (zz 2)))
 log ((before 3 5 "23") (after 3 5 2) (before 5 8 "456") (after 5 8 3) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil face-one insert: ok "0123xy456789" 7 ((7 8 (face bold)))
 log ((before 5 6 "4") (after 5 6 1) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil face-one insert-empty: ok "0123456789" 5 ((5 6 (face bold)))
 log ((before 5 6 "4") (after 5 6 1))
 undo nil
 hooks t t
local nil face-one insert-multi: ok "0123é日456789" 7 ((7 8 (face bold)))
 log ((before 5 6 "4") (after 5 6 1) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil face-one insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)) (7 8 (face bold)))
 log ((before 5 6 "4") (after 5 6 1) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil face-one inherit: ok "0123xy456789" 7 ((7 8 (face bold)))
 log ((before 5 6 "4") (after 5 6 1) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil face-one delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (after 5 6 1) (before 5 6 "4") (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil face-one delete-back: ok "012456789" 4 ((4 5 (face bold)))
 log ((before 5 6 "4") (after 5 6 1) (before 4 5 "3") (after 4 4 1))
 undo (("3" -4))
 hooks t t
local nil face-one delete-3: ok "0123789" 5 nil
 log ((before 5 6 "4") (after 5 6 1) (before 5 8 "456") (after 5 5 3))
 undo (("456" 5))
 hooks t t
local nil face-one delete-0: ok "0123456789" 5 ((5 6 (face bold)))
 log ((before 5 6 "4") (after 5 6 1))
 undo nil
 hooks t t
local nil face-one delete-far: end-of-buffer "0123456789" 5 ((5 6 (face bold)))
 log ((before 5 6 "4") (after 5 6 1))
 undo nil
 hooks t t
local nil face-one region: ok "01236789" 5 nil
 log ((before 5 6 "4") (after 5 6 1) (before 5 7 "45") (after 5 5 2))
 undo (("45" 5))
 hooks t t
local nil face-one region-back: ok "01456789" 3 ((3 4 (face bold)))
 log ((before 5 6 "4") (after 5 6 1) (before 3 5 "23") (after 3 3 2))
 undo (("23" -3))
 hooks t t
local nil face-one region-away: ok "03456789" 3 ((3 4 (face bold)))
 log ((before 5 6 "4") (after 5 6 1) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil face-one region-empty: ok "0123456789" 5 ((5 6 (face bold)))
 log ((before 5 6 "4") (after 5 6 1))
 undo nil
 hooks t t
local nil face-one region-marker: ok "03456789" 3 ((3 4 (face bold)))
 log ((before 5 6 "4") (after 5 6 1) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil markers insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil markers insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil markers insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil markers insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil markers inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil markers delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil markers delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (after 4 4 1))
 undo (("3" -4))
 hooks t t
local nil markers delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (after 5 5 3))
 undo (("456" 5) (marker 2) (marker -2))
 hooks t t
local nil markers delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil markers delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil markers region: ok "01236789" 5 nil
 log ((before 5 7 "45") (after 5 5 2))
 undo (("45" 5) (marker 1) (marker -2))
 hooks t t
local nil markers region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (after 3 3 2))
 undo (("23" -3) (marker -1))
 hooks t t
local nil markers region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2) (marker -2))
 hooks t t
local nil markers region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil markers region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2) (marker -2))
 hooks t t
local nil narrow insert: ok "23xy456" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil narrow insert-empty: ok "23456" 5 nil
 log nil
 undo nil
 hooks t t
local nil narrow insert-multi: ok "23é日456" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil narrow insert-prop: ok "23pq456" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil narrow inherit: ok "23xy456" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil narrow delete: ok "2356" 5 nil
 log ((before 5 6 "4") (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil narrow delete-back: ok "2456" 4 nil
 log ((before 4 5 "3") (after 4 4 1))
 undo (("3" -4))
 hooks t t
local nil narrow delete-3: ok "23" 5 nil
 log ((before 5 8 "456") (after 5 5 3))
 undo (("456" 5))
 hooks t t
local nil narrow delete-0: ok "23456" 5 nil
 log nil
 undo nil
 hooks t t
local nil narrow delete-far: end-of-buffer "23456" 5 nil
 log nil
 undo nil
 hooks t t
local nil narrow region: ok "236" 5 nil
 log ((before 5 7 "45") (after 5 5 2))
 undo (("45" 5))
 hooks t t
local nil narrow region-back: ok "456" 3 nil
 log ((before 3 5 "23") (after 3 3 2))
 undo (("23" -3))
 hooks t t
local nil narrow region-away: args-out-of-range "23456" 5 nil
 log nil
 undo nil
 hooks t t
local nil narrow region-empty: ok "23456" 5 nil
 log nil
 undo nil
 hooks t t
local nil narrow region-marker: args-out-of-range "23456" 5 nil
 log nil
 undo nil
 hooks t t
local nil no-undo-head insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7) (2 . 3))
 hooks t t
local nil no-undo-head insert-empty: ok "0123456789" 5 nil
 log nil
 undo ((2 . 3))
 hooks t t
local nil no-undo-head insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7) (2 . 3))
 hooks t t
local nil no-undo-head insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7) (2 . 3))
 hooks t t
local nil no-undo-head inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7) (2 . 3))
 hooks t t
local nil no-undo-head delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (after 5 5 1))
 undo (("4" 5) (2 . 3))
 hooks t t
local nil no-undo-head delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (after 4 4 1))
 undo (("3" -4) (2 . 3))
 hooks t t
local nil no-undo-head delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (after 5 5 3))
 undo (("456" 5) (2 . 3))
 hooks t t
local nil no-undo-head delete-0: ok "0123456789" 5 nil
 log nil
 undo ((2 . 3))
 hooks t t
local nil no-undo-head delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo ((2 . 3))
 hooks t t
local nil no-undo-head region: ok "01236789" 5 nil
 log ((before 5 7 "45") (after 5 5 2))
 undo (("45" 5) (2 . 3))
 hooks t t
local nil no-undo-head region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (after 3 3 2))
 undo (("23" -3) (2 . 3))
 hooks t t
local nil no-undo-head region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2) (2 . 3))
 hooks t t
local nil no-undo-head region-empty: ok "0123456789" 5 nil
 log nil
 undo ((2 . 3))
 hooks t t
local nil no-undo-head region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2) (2 . 3))
 hooks t t
local nil boundary-head insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7) nil (2 . 3))
 hooks t t
local nil boundary-head insert-empty: ok "0123456789" 5 nil
 log nil
 undo (nil (2 . 3))
 hooks t t
local nil boundary-head insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7) nil (2 . 3))
 hooks t t
local nil boundary-head insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7) nil (2 . 3))
 hooks t t
local nil boundary-head inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7) nil (2 . 3))
 hooks t t
local nil boundary-head delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (after 5 5 1))
 undo (("4" 5) nil (2 . 3))
 hooks t t
local nil boundary-head delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (after 4 4 1))
 undo (("3" -4) nil (2 . 3))
 hooks t t
local nil boundary-head delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (after 5 5 3))
 undo (("456" 5) nil (2 . 3))
 hooks t t
local nil boundary-head delete-0: ok "0123456789" 5 nil
 log nil
 undo (nil (2 . 3))
 hooks t t
local nil boundary-head delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo (nil (2 . 3))
 hooks t t
local nil boundary-head region: ok "01236789" 5 nil
 log ((before 5 7 "45") (after 5 5 2))
 undo (("45" 5) nil (2 . 3))
 hooks t t
local nil boundary-head region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (after 3 3 2))
 undo (("23" -3) nil (2 . 3))
 hooks t t
local nil boundary-head region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2) nil (2 . 3))
 hooks t t
local nil boundary-head region-empty: ok "0123456789" 5 nil
 log nil
 undo (nil (2 . 3))
 hooks t t
local nil boundary-head region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2) nil (2 . 3))
 hooks t t
local nil hook-moves insert: ok "01234567xy89" 11 nil
 log ((before 5 5 "") (after 5 11 0))
 undo ((9 . 11))
 hooks t t
local nil hook-moves insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-moves insert-multi: ok "01234567é日89" 11 nil
 log ((before 5 5 "") (after 5 11 0))
 undo ((9 . 11))
 hooks t t
local nil hook-moves insert-prop: ok "01234567pq89" 11 ((9 11 (zz 1)))
 log ((before 5 5 "") (after 5 11 0))
 undo ((9 . 11))
 hooks t t
local nil hook-moves inherit: ok "01234567xy89" 11 nil
 log ((before 5 5 "") (after 5 11 0))
 undo ((9 . 11))
 hooks t t
local nil hook-moves delete: ok "012356789" 8 nil
 log ((before 5 6 "4") (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil hook-moves delete-back: ok "012456789" 8 nil
 log ((before 4 5 "3") (after 4 4 1))
 undo (("3" 4))
 hooks t t
local nil hook-moves delete-3: ok "0123789" 6 nil
 log ((before 5 8 "456") (after 5 5 3))
 undo (("456" 5))
 hooks t t
local nil hook-moves delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-moves delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-moves region: ok "01236789" 7 nil
 log ((before 5 7 "45") (after 5 5 2))
 undo (("45" 5))
 hooks t t
local nil hook-moves region-back: ok "01456789" 7 nil
 log ((before 3 5 "23") (after 3 3 2))
 undo (("23" 3))
 hooks t t
local nil hook-moves region-away: ok "03456789" 7 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil hook-moves region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-moves region-marker: ok "03456789" 7 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil hook-edits insert: ok "0123xy456789!" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7) (11 . 12))
 hooks t t
local nil hook-edits insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-edits insert-multi: ok "0123é日456789!" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7) (11 . 12))
 hooks t t
local nil hook-edits insert-prop: ok "0123pq456789!" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7) (11 . 12))
 hooks t t
local nil hook-edits inherit: ok "0123xy456789!" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7) (11 . 12))
 hooks t t
local nil hook-edits delete: ok "012356789!" 5 nil
 log ((before 5 6 "4") (after 5 5 1))
 undo (("4" 5) (11 . 12))
 hooks t t
local nil hook-edits delete-back: ok "012456789!" 4 nil
 log ((before 4 5 "3") (after 4 4 1))
 undo (("3" -4) (11 . 12))
 hooks t t
local nil hook-edits delete-3: ok "0123789!" 5 nil
 log ((before 5 8 "456") (after 5 5 3))
 undo (("456" 5) (11 . 12))
 hooks t t
local nil hook-edits delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-edits delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-edits region: ok "01236789!" 5 nil
 log ((before 5 7 "45") (after 5 5 2))
 undo (("45" 5) (11 . 12))
 hooks t t
local nil hook-edits region-back: ok "01456789!" 3 nil
 log ((before 3 5 "23") (after 3 3 2))
 undo (("23" -3) (11 . 12))
 hooks t t
local nil hook-edits region-away: ok "03456789!" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2) (11 . 12))
 hooks t t
local nil hook-edits region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-edits region-marker: ok "03456789!" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2) (11 . 12))
 hooks t t
local nil hook-read-only insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-read-only insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-read-only insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-read-only insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-read-only inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-read-only delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil hook-read-only delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (after 4 4 1))
 undo (("3" -4))
 hooks t t
local nil hook-read-only delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (after 5 5 3))
 undo (("456" 5))
 hooks t t
local nil hook-read-only delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-read-only delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-read-only region: ok "01236789" 5 nil
 log ((before 5 7 "45") (after 5 5 2))
 undo (("45" 5))
 hooks t t
local nil hook-read-only region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (after 3 3 2))
 undo (("23" -3))
 hooks t t
local nil hook-read-only region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil hook-read-only region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-read-only region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil hook-overlay insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-overlay insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-overlay insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-overlay insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-overlay inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-overlay delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil hook-overlay delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (after 4 4 1))
 undo (("3" -4))
 hooks t t
local nil hook-overlay delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (after 5 5 3))
 undo (("456" 5))
 hooks t t
local nil hook-overlay delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-overlay delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-overlay region: ok "01236789" 5 nil
 log ((before 5 7 "45") (after 5 5 2))
 undo (("45" 5))
 hooks t t
local nil hook-overlay region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (after 3 3 2))
 undo (("23" -3))
 hooks t t
local nil hook-overlay region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil hook-overlay region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-overlay region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil hook-combine insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-combine insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-combine insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-combine insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-combine inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-combine delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil hook-combine delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (after 4 4 1))
 undo (("3" -4))
 hooks t t
local nil hook-combine delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (after 5 5 3))
 undo (("456" 5))
 hooks t t
local nil hook-combine delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-combine delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-combine region: ok "01236789" 5 nil
 log ((before 5 7 "45") (after 5 5 2))
 undo (("45" 5))
 hooks t t
local nil hook-combine region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (after 3 3 2))
 undo (("23" -3))
 hooks t t
local nil hook-combine region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil hook-combine region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-combine region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil hook-property insert: ok "0123xy456789" 7 ((1 2 (zz 3)))
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-property insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-property insert-multi: ok "0123é日456789" 7 ((1 2 (zz 3)))
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-property insert-prop: ok "0123pq456789" 7 ((1 2 (zz 3)) (5 7 (zz 1)))
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-property inherit: ok "0123xy456789" 7 ((1 2 (zz 3)))
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-property delete: ok "012356789" 5 ((1 2 (zz 3)))
 log ((before 5 6 "4") (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil hook-property delete-back: ok "012456789" 4 ((1 2 (zz 3)))
 log ((before 4 5 "3") (after 4 4 1))
 undo (("3" -4))
 hooks t t
local nil hook-property delete-3: ok "0123789" 5 ((1 2 (zz 3)))
 log ((before 5 8 "456") (after 5 5 3))
 undo (("456" 5))
 hooks t t
local nil hook-property delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-property delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-property region: ok "01236789" 5 ((1 2 (zz 3)))
 log ((before 5 7 "45") (after 5 5 2))
 undo (("45" 5))
 hooks t t
local nil hook-property region-back: ok "01456789" 3 ((1 2 (zz 3)))
 log ((before 3 5 "23") (after 3 3 2))
 undo (("23" -3))
 hooks t t
local nil hook-property region-away: ok "03456789" 3 ((1 2 (zz 3)))
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil hook-property region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-property region-marker: ok "03456789" 3 ((1 2 (zz 3)))
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil hook-other insert: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-other insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-other insert-multi: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-other insert-prop: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-other inherit: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-other delete: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-other delete-back: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-other delete-3: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-other delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-other delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-other region: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-other region-back: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-other region-away: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-other region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-other region-marker: args-out-of-range "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-signals insert: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local nil hook-signals insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-signals insert-multi: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local nil hook-signals insert-prop: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local nil hook-signals inherit: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local nil hook-signals delete: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local nil hook-signals delete-back: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local nil hook-signals delete-3: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local nil hook-signals delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-signals delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-signals region: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local nil hook-signals region-back: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local nil hook-signals region-away: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local nil hook-signals region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-signals region-marker: error "0123456789" 5 nil
 log nil
 undo nil
 hooks nil t
local nil after-signals insert: error "0123xy456789" 7 nil
 log ((before 5 5 ""))
 undo ((5 . 7))
 hooks t nil
local nil after-signals insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil after-signals insert-multi: error "0123é日456789" 7 nil
 log ((before 5 5 ""))
 undo ((5 . 7))
 hooks t nil
local nil after-signals insert-prop: error "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 ""))
 undo ((5 . 7))
 hooks t nil
local nil after-signals inherit: error "0123xy456789" 7 nil
 log ((before 5 5 ""))
 undo ((5 . 7))
 hooks t nil
local nil after-signals delete: error "012356789" 5 nil
 log ((before 5 6 "4"))
 undo (("4" 5))
 hooks t nil
local nil after-signals delete-back: error "012456789" 4 nil
 log ((before 4 5 "3"))
 undo (("3" -4))
 hooks t nil
local nil after-signals delete-3: error "0123789" 5 nil
 log ((before 5 8 "456"))
 undo (("456" 5))
 hooks t nil
local nil after-signals delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil after-signals delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil after-signals region: error "01236789" 5 nil
 log ((before 5 7 "45"))
 undo (("45" 5))
 hooks t nil
local nil after-signals region-back: error "01456789" 3 nil
 log ((before 3 5 "23"))
 undo (("23" -3))
 hooks t nil
local nil after-signals region-away: error "03456789" 3 nil
 log ((before 2 4 "12"))
 undo (("12" 2))
 hooks t nil
local nil after-signals region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil after-signals region-marker: error "03456789" 3 nil
 log ((before 2 4 "12"))
 undo (("12" 2))
 hooks t nil
local nil hook-adds insert: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-adds insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-adds insert-multi: ok "0123é日456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-adds insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-adds inherit: ok "0123xy456789" 7 nil
 log ((before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-adds delete: ok "012356789" 5 nil
 log ((before 5 6 "4") (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil hook-adds delete-back: ok "012456789" 4 nil
 log ((before 4 5 "3") (after 4 4 1))
 undo (("3" -4))
 hooks t t
local nil hook-adds delete-3: ok "0123789" 5 nil
 log ((before 5 8 "456") (after 5 5 3))
 undo (("456" 5))
 hooks t t
local nil hook-adds delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-adds delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-adds region: ok "01236789" 5 nil
 log ((before 5 7 "45") (after 5 5 2))
 undo (("45" 5))
 hooks t t
local nil hook-adds region-back: ok "01456789" 3 nil
 log ((before 3 5 "23") (after 3 3 2))
 undo (("23" -3))
 hooks t t
local nil hook-adds region-away: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil hook-adds region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-adds region-marker: ok "03456789" 3 nil
 log ((before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil hook-removes insert: ok "0123xy456789" 7 nil
 log ((late 5 5) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-removes insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-removes insert-multi: ok "0123é日456789" 7 nil
 log ((late 5 5) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-removes insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((late 5 5) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-removes inherit: ok "0123xy456789" 7 nil
 log ((late 5 5) (before 5 5 "") (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-removes delete: ok "012356789" 5 nil
 log ((late 5 6) (before 5 6 "4") (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil hook-removes delete-back: ok "012456789" 4 nil
 log ((late 4 5) (before 4 5 "3") (after 4 4 1))
 undo (("3" -4))
 hooks t t
local nil hook-removes delete-3: ok "0123789" 5 nil
 log ((late 5 8) (before 5 8 "456") (after 5 5 3))
 undo (("456" 5))
 hooks t t
local nil hook-removes delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-removes delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-removes region: ok "01236789" 5 nil
 log ((late 5 7) (before 5 7 "45") (after 5 5 2))
 undo (("45" 5))
 hooks t t
local nil hook-removes region-back: ok "01456789" 3 nil
 log ((late 3 5) (before 3 5 "23") (after 3 3 2))
 undo (("23" -3))
 hooks t t
local nil hook-removes region-away: ok "03456789" 3 nil
 log ((late 2 4) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil hook-removes region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-removes region-marker: ok "03456789" 3 nil
 log ((late 2 4) (before 2 4 "12") (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil hook-symbol insert: ok "0123xy456789" 7 nil
 log ((late 5 5) (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-symbol insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-symbol insert-multi: ok "0123é日456789" 7 nil
 log ((late 5 5) (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-symbol insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log ((late 5 5) (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-symbol inherit: ok "0123xy456789" 7 nil
 log ((late 5 5) (after 5 7 0))
 undo ((5 . 7))
 hooks t t
local nil hook-symbol delete: ok "012356789" 5 nil
 log ((late 5 6) (after 5 5 1))
 undo (("4" 5))
 hooks t t
local nil hook-symbol delete-back: ok "012456789" 4 nil
 log ((late 4 5) (after 4 4 1))
 undo (("3" -4))
 hooks t t
local nil hook-symbol delete-3: ok "0123789" 5 nil
 log ((late 5 8) (after 5 5 3))
 undo (("456" 5))
 hooks t t
local nil hook-symbol delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-symbol delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-symbol region: ok "01236789" 5 nil
 log ((late 5 7) (after 5 5 2))
 undo (("45" 5))
 hooks t t
local nil hook-symbol region-back: ok "01456789" 3 nil
 log ((late 3 5) (after 3 3 2))
 undo (("23" -3))
 hooks t t
local nil hook-symbol region-away: ok "03456789" 3 nil
 log ((late 2 4) (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil hook-symbol region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil hook-symbol region-marker: ok "03456789" 3 nil
 log ((late 2 4) (after 2 2 2))
 undo (("12" 2))
 hooks t t
local nil inhibit-hooks insert: ok "0123xy456789" 7 nil
 log nil
 undo ((5 . 7))
 hooks t t
local nil inhibit-hooks insert-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil inhibit-hooks insert-multi: ok "0123é日456789" 7 nil
 log nil
 undo ((5 . 7))
 hooks t t
local nil inhibit-hooks insert-prop: ok "0123pq456789" 7 ((5 7 (zz 1)))
 log nil
 undo ((5 . 7))
 hooks t t
local nil inhibit-hooks inherit: ok "0123xy456789" 7 nil
 log nil
 undo ((5 . 7))
 hooks t t
local nil inhibit-hooks delete: ok "012356789" 5 nil
 log nil
 undo (("4" 5))
 hooks t t
local nil inhibit-hooks delete-back: ok "012456789" 4 nil
 log nil
 undo (("3" -4))
 hooks t t
local nil inhibit-hooks delete-3: ok "0123789" 5 nil
 log nil
 undo (("456" 5))
 hooks t t
local nil inhibit-hooks delete-0: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil inhibit-hooks delete-far: end-of-buffer "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil inhibit-hooks region: ok "01236789" 5 nil
 log nil
 undo (("45" 5))
 hooks t t
local nil inhibit-hooks region-back: ok "01456789" 3 nil
 log nil
 undo (("23" -3))
 hooks t t
local nil inhibit-hooks region-away: ok "03456789" 3 nil
 log nil
 undo (("12" 2))
 hooks t t
local nil inhibit-hooks region-empty: ok "0123456789" 5 nil
 log nil
 undo nil
 hooks t t
local nil inhibit-hooks region-marker: ok "03456789" 3 nil
 log nil
 undo (("12" 2))
 hooks t t
((read-only my-ro)) t ins text-read-only nil "0123456789"
((read-only my-ro)) t del text-read-only nil "0123456789"
((read-only my-ro)) t reg text-read-only nil "0123456789"
((read-only my-ro)) t bs text-read-only nil "0123456789"
((read-only my-ro)) t self text-read-only nil "0123456789"
((read-only my-ro)) nil ins text-read-only nil "0123456789"
((read-only my-ro)) nil del text-read-only nil "0123456789"
((read-only my-ro)) nil reg text-read-only nil "0123456789"
((read-only my-ro)) nil bs text-read-only nil "0123456789"
((read-only my-ro)) nil self text-read-only nil "0123456789"
((modification-hooks my-ro)) t ins ok nil "01234x56789"
((modification-hooks my-ro)) t del ok (2) "012346789"
((modification-hooks my-ro)) t reg ok (2) "01236789"
((modification-hooks my-ro)) t bs ok (2) "012356789"
((modification-hooks my-ro)) t self ok nil "01234z56789"
((modification-hooks my-ro)) nil ins ok nil "01234x56789"
((modification-hooks my-ro)) nil del ok (2) "012346789"
((modification-hooks my-ro)) nil reg ok (2) "01236789"
((modification-hooks my-ro)) nil bs ok (2) "012356789"
((modification-hooks my-ro)) nil self ok nil "01234z56789"
((insert-in-front-hooks my-ro)) t ins ok (2) "012x3456789"
((insert-in-front-hooks my-ro)) t del ok nil "012456789"
((insert-in-front-hooks my-ro)) t reg ok nil "01236789"
((insert-in-front-hooks my-ro)) t bs ok nil "013456789"
((insert-in-front-hooks my-ro)) t self ok (2) "012z3456789"
((insert-in-front-hooks my-ro)) nil ins ok (2) "012x3456789"
((insert-in-front-hooks my-ro)) nil del ok nil "012456789"
((insert-in-front-hooks my-ro)) nil reg ok nil "01236789"
((insert-in-front-hooks my-ro)) nil bs ok nil "013456789"
((insert-in-front-hooks my-ro)) nil self ok (2) "012z3456789"
((insert-behind-hooks my-ro)) t ins ok (2) "01234x56789"
((insert-behind-hooks my-ro)) t del ok nil "012346789"
((insert-behind-hooks my-ro)) t reg ok nil "01236789"
((insert-behind-hooks my-ro)) t bs ok nil "012356789"
((insert-behind-hooks my-ro)) t self ok (2) "01234z56789"
((insert-behind-hooks my-ro)) nil ins ok (2) "01234x56789"
((insert-behind-hooks my-ro)) nil del ok nil "012346789"
((insert-behind-hooks my-ro)) nil reg ok nil "01236789"
((insert-behind-hooks my-ro)) nil bs ok nil "012356789"
((insert-behind-hooks my-ro)) nil self ok (2) "01234z56789"
((face my-ro)) t ins ok nil "01234x56789"
((face my-ro)) t del ok nil "012346789"
((face my-ro)) t reg ok nil "01236789"
((face my-ro)) t bs ok nil "012356789"
((face my-ro)) t self ok nil "01234z56789"
((face my-ro)) nil ins ok nil "01234x56789"
((face my-ro)) nil del ok nil "012346789"
((face my-ro)) nil reg ok nil "01236789"
((face my-ro)) nil bs ok nil "012356789"
((face my-ro)) nil self ok nil "01234z56789"
nil t ins ok nil "01234x56789"
nil t del ok nil "012346789"
nil t reg ok nil "01236789"
nil t bs ok nil "012356789"
nil t self ok nil "01234z56789"
nil nil ins ok nil "01234x56789"
nil nil del ok nil "012346789"
nil nil reg ok nil "01236789"
nil nil bs ok nil "012356789"
nil nil self ok nil "01234z56789"
inh=nil mark=nil prop=nil undo-off=t del hooks 11 nil
inh=nil mark=nil prop=nil undo-off=t bs hooks 11 nil
inh=nil mark=nil prop=nil undo-off=t reg hooks 11 nil
inh=nil mark=nil prop=nil undo-off=t ins hooks 11 nil
inh=nil mark=nil prop=nil undo-off=nil del hooks 11 nil
inh=nil mark=nil prop=nil undo-off=nil bs hooks 11 nil
inh=nil mark=nil prop=nil undo-off=nil reg hooks 11 nil
inh=nil mark=nil prop=nil undo-off=nil ins hooks 11 nil
inh=nil mark=nil prop=t undo-off=t del hooks 11 nil
inh=nil mark=nil prop=t undo-off=t bs hooks 11 nil
inh=nil mark=nil prop=t undo-off=t reg hooks 11 nil
inh=nil mark=nil prop=t undo-off=t ins hooks 11 nil
inh=nil mark=nil prop=t undo-off=nil del hooks 11 nil
inh=nil mark=nil prop=t undo-off=nil bs hooks 11 nil
inh=nil mark=nil prop=t undo-off=nil reg hooks 11 nil
inh=nil mark=nil prop=t undo-off=nil ins hooks 11 nil
inh=nil mark=t prop=nil undo-off=t del hooks 11 7
inh=nil mark=t prop=nil undo-off=t bs hooks 11 7
inh=nil mark=t prop=nil undo-off=t reg hooks 11 6
inh=nil mark=t prop=nil undo-off=t ins hooks 11 9
inh=nil mark=t prop=nil undo-off=nil del hooks 11 7
inh=nil mark=t prop=nil undo-off=nil bs hooks 11 7
inh=nil mark=t prop=nil undo-off=nil reg hooks 11 6
inh=nil mark=t prop=nil undo-off=nil ins hooks 11 9
inh=nil mark=t prop=t undo-off=t del hooks 11 7
inh=nil mark=t prop=t undo-off=t bs hooks 11 7
inh=nil mark=t prop=t undo-off=t reg hooks 11 6
inh=nil mark=t prop=t undo-off=t ins hooks 11 9
inh=nil mark=t prop=t undo-off=nil del hooks 11 7
inh=nil mark=t prop=t undo-off=nil bs hooks 11 7
inh=nil mark=t prop=t undo-off=nil reg hooks 11 6
inh=nil mark=t prop=t undo-off=nil ins hooks 11 9
inh=t mark=nil prop=nil undo-off=t del hooks 0 nil
inh=t mark=nil prop=nil undo-off=t bs hooks 0 nil
inh=t mark=nil prop=nil undo-off=t reg hooks 0 nil
inh=t mark=nil prop=nil undo-off=t ins hooks 0 nil
inh=t mark=nil prop=nil undo-off=nil del hooks 0 nil
inh=t mark=nil prop=nil undo-off=nil bs hooks 0 nil
inh=t mark=nil prop=nil undo-off=nil reg hooks 0 nil
inh=t mark=nil prop=nil undo-off=nil ins hooks 0 nil
inh=t mark=nil prop=t undo-off=t del hooks 0 nil
inh=t mark=nil prop=t undo-off=t bs hooks 0 nil
inh=t mark=nil prop=t undo-off=t reg hooks 0 nil
inh=t mark=nil prop=t undo-off=t ins hooks 0 nil
inh=t mark=nil prop=t undo-off=nil del hooks 0 nil
inh=t mark=nil prop=t undo-off=nil bs hooks 0 nil
inh=t mark=nil prop=t undo-off=nil reg hooks 0 nil
inh=t mark=nil prop=t undo-off=nil ins hooks 0 nil
inh=t mark=t prop=nil undo-off=t del hooks 0 7
inh=t mark=t prop=nil undo-off=t bs hooks 0 7
inh=t mark=t prop=nil undo-off=t reg hooks 0 6
inh=t mark=t prop=nil undo-off=t ins hooks 0 9
inh=t mark=t prop=nil undo-off=nil del hooks 0 7
inh=t mark=t prop=nil undo-off=nil bs hooks 0 7
inh=t mark=t prop=nil undo-off=nil reg hooks 0 6
inh=t mark=t prop=nil undo-off=nil ins hooks 0 9
inh=t mark=t prop=t undo-off=t del hooks 0 7
inh=t mark=t prop=t undo-off=t bs hooks 0 7
inh=t mark=t prop=t undo-off=t reg hooks 0 6
inh=t mark=t prop=t undo-off=t ins hooks 0 9
inh=t mark=t prop=t undo-off=nil del hooks 0 7
inh=t mark=t prop=t undo-off=nil bs hooks 0 7
inh=t mark=t prop=t undo-off=nil reg hooks 0 6
inh=t mark=t prop=t undo-off=nil ins hooks 0 9
pending t insert: ok ((after 9 12 2) (after 5 7 0))
pending t insert-empty: ok nil
pending t insert-multi: ok ((after 9 12 2) (after 5 7 0))
pending t insert-prop: ok ((after 9 12 2) (after 5 7 0))
pending t inherit: ok ((after 9 12 2) (after 5 7 0))
pending t delete: ok ((after 9 9 -1) (after 5 5 1))
pending t delete-back: ok ((after 9 9 -1) (after 4 4 1))
pending t delete-3: ok ((after 9 7 -3) (after 5 5 3))
pending t delete-0: ok nil
pending t delete-far: end-of-buffer nil
pending t region: ok ((after 9 8 -2) (after 5 5 2))
pending t region-back: ok ((after 9 8 -2) (after 3 3 2))
pending t region-away: ok ((after 9 8 -2) (after 2 2 2))
pending t region-empty: ok nil
pending t region-marker: ok ((after 9 8 -2) (after 2 2 2))
pending nil insert: ok ((after 9 12 2) (after 5 7 0))
pending nil insert-empty: ok nil
pending nil insert-multi: ok ((after 9 12 2) (after 5 7 0))
pending nil insert-prop: ok ((after 9 12 2) (after 5 7 0))
pending nil inherit: ok ((after 9 12 2) (after 5 7 0))
pending nil delete: ok ((after 9 9 -1) (after 5 5 1))
pending nil delete-back: ok ((after 9 9 -1) (after 4 4 1))
pending nil delete-3: ok ((after 9 7 -3) (after 5 5 3))
pending nil delete-0: ok nil
pending nil delete-far: end-of-buffer nil
pending nil region: ok ((after 9 8 -2) (after 5 5 2))
pending nil region-back: ok ((after 9 8 -2) (after 3 3 2))
pending nil region-away: ok ((after 9 8 -2) (after 2 2 2))
pending nil region-empty: ok nil
pending nil region-marker: ok ((after 9 8 -2) (after 2 2 2))
combine-after insert: ok nil
combine-after insert-empty: ok nil
combine-after insert-multi: ok nil
combine-after insert-prop: ok nil
combine-after inherit: ok nil
combine-after delete: ok nil
combine-after delete-back: ok nil
combine-after delete-3: ok nil
combine-after delete-0: ok nil
combine-after delete-far: end-of-buffer nil
combine-after region: ok nil
combine-after region-back: ok nil
combine-after region-away: ok nil
combine-after region-empty: ok nil
combine-after region-marker: ok nil
twin t insert: ok "0123456789" ("0123xy456789" 7)
twin t insert-empty: ok "0123456789" ("0123456789" 5)
twin t insert-multi: ok "0123456789" ("0123é日456789" 7)
twin t insert-prop: ok "0123456789" ("0123pq456789" 7)
twin t inherit: ok "0123456789" ("0123xy456789" 7)
twin t delete: ok "0123456789" ("012356789" 5)
twin t delete-back: ok "0123456789" ("012456789" 4)
twin t delete-3: ok "0123456789" ("0123789" 5)
twin t delete-0: ok "0123456789" ("0123456789" 5)
twin t delete-far: end-of-buffer "0123456789" ("0123456789" 5)
twin t region: ok "0123456789" ("01236789" 5)
twin t region-back: ok "0123456789" ("01456789" 3)
twin t region-away: ok "0123456789" ("03456789" 3)
twin t region-empty: ok "0123456789" ("0123456789" 5)
twin t region-marker: ok "0123456789" ("03456789" 3)
twin nil insert: ok "0123456789" ("0123xy456789" 7)
twin nil insert-empty: ok "0123456789" ("0123456789" 5)
twin nil insert-multi: ok "0123456789" ("0123é日456789" 7)
twin nil insert-prop: ok "0123456789" ("0123pq456789" 7)
twin nil inherit: ok "0123456789" ("0123xy456789" 7)
twin nil delete: ok "0123456789" ("012356789" 5)
twin nil delete-back: ok "0123456789" ("012456789" 4)
twin nil delete-3: ok "0123456789" ("0123789" 5)
twin nil delete-0: ok "0123456789" ("0123456789" 5)
twin nil delete-far: end-of-buffer "0123456789" ("0123456789" 5)
twin nil region: ok "0123456789" ("01236789" 5)
twin nil region-back: ok "0123456789" ("01456789" 3)
twin nil region-away: ok "0123456789" ("03456789" 3)
twin nil region-empty: ok "0123456789" ("0123456789" 5)
twin nil region-marker: ok "0123456789" ("03456789" 3)
sticky insert: ok ((3 5 (face bold)) (7 10 (front-sticky (zz) zz 2))) ((nil face bold 5 . 7) (nil zz 2 5 . 7) (nil front-sticky (zz) 5 . 7) (5 . 7))
sticky insert-empty: ok ((3 5 (face bold)) (5 8 (front-sticky (zz) zz 2))) nil
sticky insert-multi: ok ((3 5 (face bold)) (7 10 (front-sticky (zz) zz 2))) ((nil face bold 5 . 7) (nil zz 2 5 . 7) (nil front-sticky (zz) 5 . 7) (5 . 7))
sticky insert-prop: ok ((3 5 (face bold)) (5 7 (zz 1)) (7 10 (front-sticky (zz) zz 2))) ((5 . 7))
sticky inherit: ok ((3 5 (face bold)) (5 7 (front-sticky (zz) zz 2 face bold)) (7 10 (front-sticky (zz) zz 2))) ((5 . 7))
sticky delete: ok ((3 5 (face bold)) (5 7 (front-sticky (zz) zz 2))) (("4" 5))
sticky delete-back: ok ((3 4 (face bold)) (4 7 (front-sticky (zz) zz 2))) (("3" -4))
sticky delete-3: ok ((3 5 (face bold))) (("456" 5))
sticky delete-0: ok ((3 5 (face bold)) (5 8 (front-sticky (zz) zz 2))) nil
sticky delete-far: end-of-buffer ((3 5 (face bold)) (5 8 (front-sticky (zz) zz 2))) nil
sticky region: ok ((3 5 (face bold)) (5 6 (front-sticky (zz) zz 2))) (("45" 5))
sticky region-back: ok ((3 6 (front-sticky (zz) zz 2))) (("23" -3))
sticky region-away: ok ((2 3 (face bold)) (3 6 (front-sticky (zz) zz 2))) (("12" 2))
sticky region-empty: ok ((3 5 (face bold)) (5 8 (front-sticky (zz) zz 2))) nil
sticky region-marker: ok ((2 3 (face bold)) (3 6 (front-sticky (zz) zz 2))) (("12" 2))
indirect t insert: ok "0123xy456789" "0123xy456789" ((after 5 7 0))
indirect t insert-empty: ok "0123456789" "0123456789" nil
indirect t insert-multi: ok "0123é日456789" "0123é日456789" ((after 5 7 0))
indirect t insert-prop: ok "0123pq456789" "0123pq456789" ((after 5 7 0))
indirect t inherit: ok "0123xy456789" "0123xy456789" ((after 5 7 0))
indirect t delete: ok "012356789" "012356789" ((after 5 5 1))
indirect t delete-back: ok "012456789" "012456789" ((after 4 4 1))
indirect t delete-3: ok "0123789" "0123789" ((after 5 5 3))
indirect t delete-0: ok "0123456789" "0123456789" nil
indirect t delete-far: end-of-buffer "0123456789" "0123456789" nil
indirect t region: ok "01236789" "01236789" ((after 5 5 2))
indirect t region-back: ok "01456789" "01456789" ((after 3 3 2))
indirect t region-away: ok "03456789" "03456789" ((after 2 2 2))
indirect t region-empty: ok "0123456789" "0123456789" nil
indirect t region-marker: ok "03456789" "03456789" ((after 2 2 2))
indirect nil insert: ok "0123xy456789" "0123xy456789" ((after 5 7 0))
indirect nil insert-empty: ok "0123456789" "0123456789" nil
indirect nil insert-multi: ok "0123é日456789" "0123é日456789" ((after 5 7 0))
indirect nil insert-prop: ok "0123pq456789" "0123pq456789" ((after 5 7 0))
indirect nil inherit: ok "0123xy456789" "0123xy456789" ((after 5 7 0))
indirect nil delete: ok "012356789" "012356789" ((after 5 5 1))
indirect nil delete-back: ok "012456789" "012456789" ((after 4 4 1))
indirect nil delete-3: ok "0123789" "0123789" ((after 5 5 3))
indirect nil delete-0: ok "0123456789" "0123456789" nil
indirect nil delete-far: end-of-buffer "0123456789" "0123456789" nil
indirect nil region: ok "01236789" "01236789" ((after 5 5 2))
indirect nil region-back: ok "01456789" "01456789" ((after 3 3 2))
indirect nil region-away: ok "03456789" "03456789" ((after 2 2 2))
indirect nil region-empty: ok "0123456789" "0123456789" nil
indirect nil region-marker: ok "03456789" "03456789" ((after 2 2 2))
