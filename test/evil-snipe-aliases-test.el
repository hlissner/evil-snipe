;;; evil-snipe-aliases-test.el

(ert-deftest evil-snipe-aliases-test ()
  (with! "They're:coming{;to:take(;me:away[:he he;ho ho"
    (let ((evil-snipe-symbol-groups '((?\; "[;:]"))))
      (should (from! (point-min) (evil-snipe-f 1 [?\;])
                     (looking-at-p ":")))
      (should (from! (point-min) (evil-snipe-f 2 [?\;])
                     (looking-at-p ";")))

      (should (from! (point-min) (evil-snipe-s 1 [?\; ?h])
                     (looking-at-p ":h")))
      (should (from! (point-min) (evil-snipe-s 2 [?\; ?h])
                     (looking-at-p ";h"))))))

(ert-deftest evil-snipe-zero-width-alias-test ()
  "An alias that can match the empty string must not hang the highlighter."
  (with! "x tab cab abc drab about ab"
    (let ((evil-snipe-aliases '((?\; "\\<") (?, "\\>")))
          (evil-snipe-scope 'buffer))
      ;; ;ab = "ab" at the start of a word
      (should (from! (point-min) (evil-snipe-s 1 [?\; ?a ?b])
                     (looking-at-p "abc")))
      (should (from! (point-min) (evil-snipe-s 2 [?\; ?a ?b])
                     (looking-at-p "about")))
      ;; ab, = "ab" at the end of a word
      (should (from! (point-min) (evil-snipe-s 3 [?a ?b ?,])
                     (looking-at-p "ab about")))
      ;; nothing but a zero-width match
      (should (from! (point-min) (evil-snipe-f 1 [?\;])
                     (looking-at-p "tab")))
      (should (from! (point-min) (evil-snipe-f 1 [?,])
                     (looking-at-p " tab"))))))
