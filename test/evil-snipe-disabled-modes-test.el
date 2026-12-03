;;; evil-snipe-disabled-modes-test.el

(define-derived-mode evil-snipe-test-disabled-mode fundamental-mode "Test")

(defmacro with-global-modes! (&rest body)
  (declare (indent 0))
  `(let ((evil-snipe-disabled-modes '(evil-snipe-test-disabled-mode)))
     (unwind-protect
         (progn
           ;; Discard any transient repeat keymap left over from other tests
           (evil-snipe--disable-transient-map)
           (evil-snipe-mode +1)
           (evil-snipe-override-mode +1)
           ,@body)
       (evil-snipe-mode -1)
       (evil-snipe-override-mode -1))))

;; The global modes must not carry keymaps of their own, otherwise evil-snipe's
;; keys leak into buffers where the local modes are off.
(ert-deftest evil-snipe-global-modes-have-no-keymap-test ()
  (with-global-modes!
    (should-not (assq 'evil-snipe-mode minor-mode-map-alist))
    (should-not (assq 'evil-snipe-override-mode minor-mode-map-alist))))

(ert-deftest evil-snipe-disabled-modes-test ()
  (with-global-modes!
    (with-temp-buffer
      (pop-to-buffer (current-buffer))
      (evil-snipe-test-disabled-mode)
      (evil-local-mode +1)
      (evil-normal-state)
      (should-not evil-snipe-local-mode)
      (should-not evil-snipe-override-local-mode)
      (should (eq (key-binding "s") #'evil-substitute))
      (should (eq (key-binding "f") #'evil-find-char)))
    (with-temp-buffer
      (pop-to-buffer (current-buffer))
      (text-mode)
      (evil-local-mode +1)
      (evil-normal-state)
      (should evil-snipe-local-mode)
      (should evil-snipe-override-local-mode)
      (should (eq (key-binding "s") #'evil-snipe-s))
      (should (eq (key-binding "f") #'evil-snipe-f)))))
