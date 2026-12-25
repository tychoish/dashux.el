;;; test-dashux.el --- Dashboard protocol tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Isolated fixtures exercise the shared protocol without domain packages.

;;; Code:

(require 'ert)
(add-to-list 'load-path (file-name-directory
                        (directory-file-name
                         (file-name-directory (or load-file-name buffer-file-name)))))
(require 'dashux)

(defvar-local dashux-test--items nil)
(defvar-local dashux-test--cache nil)
(defvar-local dashux-test--visible nil)
(defvar-local dashux-test--layout nil)

(define-derived-mode dashux-test-mode special-mode "Dashux-Test")
(define-derived-mode dashux-test-child-mode dashux-test-mode "Dashux-Child")

(defun dashux-test--backend ()
  "Return a deterministic mock backend with multi and single attributes."
  (dashux-backend-create
   :id 'test :mode 'dashux-test-mode
   :format-buffer-name (lambda (tag) (format "*dashux-test%s*" (if tag (concat ": " tag) "")))
   :items-fn (lambda () dashux-test--items)
   :attributes
   (list (dashux-attribute-create
          :name 'tag :label "tags" :cardinality 'multi
          :values-fn (lambda (_) '(("a") ("b") ("c")))
          :match-fn (lambda (item value) (member value (plist-get item :tags))))
         (dashux-attribute-create
          :name 'status :label "status" :cardinality 'single
          :values-fn (lambda (_) '((open) (closed)))
          :match-fn (lambda (item value) (eq value (plist-get item :status))))
         (dashux-attribute-create
          :name 'text :label "text" :cardinality 'multi
          :prompt-fn (lambda (_) "never")
          :match-fn (lambda (item value)
                      (string-match-p value (plist-get item :name)))))
   :default-state-fn (lambda () (dashux-state-create :scope '(:type global)))
   :apply-fn (lambda (state)
               (setq dashux-test--visible
                     (dashux-filter-items (dashux-backend-for-mode) state dashux-test--items)))
   :capture-extra-fn (lambda () (list :layout dashux-test--layout))
   :restore-extra-fn (lambda (extra) (setq dashux-test--layout (plist-get extra :layout)))
   :scope-format-fn (lambda (scope) (plist-get scope :label))
   :open-buffer-fn (lambda (_state)
                     (let ((buffer (generate-new-buffer "*dashux-new*")))
                       (with-current-buffer buffer (dashux-test-mode))
                       buffer))
   :clone-fn (lambda (source target _state)
               (with-current-buffer target
                 (setq dashux-test--items
                       (copy-tree (buffer-local-value 'dashux-test--items source)))
                 (setq dashux-test--cache
                       (copy-hash-table (buffer-local-value 'dashux-test--cache source)))))))

(defmacro dashux-test--with-view (&rest body)
  "Run BODY in an isolated mock dashboard."
  (declare (indent 0) (debug t))
  `(let ((dashux--backends (make-hash-table :test #'eq))
         (dashux-saved-views nil))
     (dashux-register-backend (dashux-test--backend))
     (with-temp-buffer
       (dashux-test-mode)
       (setq dashux-test--items
             '((:name "one" :tags ("a" "b") :status open)
               (:name "two" :tags ("a") :status closed)
               (:name "three" :tags ("b") :status open)))
       (setq dashux-test--cache (make-hash-table :test #'equal))
       (dashux-mode 1)
       ,@body)))

(ert-deftest dashux-register-and-copy ()
  (dashux-test--with-view
    (should (eq 'test (dashux-backend-id (dashux-backend-for-mode))))
    (should (eq 'test (dashux-backend-id (dashux-backend-for-mode 'dashux-test-child-mode))))
    (should-error (dashux-backend-for-mode 'undefined-mode) :type 'user-error)
    (let ((snapshot (dashux-copy-state dashux--current)))
      (setf (plist-get (dashux-state-scope snapshot) :type) 'other)
      (should (eq 'global (plist-get (dashux-state-scope dashux--current) :type))))))

(ert-deftest dashux-cardinality-and-signs ()
  (dashux-test--with-view
    (let ((backend (dashux-backend-for-mode)))
      (should (= 1 (length (dashux-filter-items
                            backend (dashux-state-create :clauses '((tag + "a") (tag + "b")))
                            dashux-test--items))))
      (should (= 3 (length (dashux-filter-items
                            backend (dashux-state-create :clauses '((status + open) (status + closed)))
                            dashux-test--items))))
      (should (= 1 (length (dashux-filter-items
                            backend (dashux-state-create :clauses '((tag + "a") (status - open)))
                            dashux-test--items)))))))

(ert-deftest dashux-merge-replaces-only-opposite ()
  (let* ((original (dashux-state-create :clauses '((tag + "a") (status + open))))
         (next (dashux-merge-clause original (dashux-clause-create :attr 'tag :sign '- :value "a"))))
    (should (equal '((status + open) (tag - "a")) (dashux-state-clauses next)))
    (should (equal '((tag + "a") (status + open)) (dashux-state-clauses original)))
    (should (equal '((status + open))
                   (dashux-state-clauses (dashux-remove-clause next '(tag - "a")))))))

(ert-deftest dashux-candidates-and-guard ()
  (dashux-test--with-view
    (dashux-add-clause '(tag + "a"))
    (let ((table (dashux--candidate-table (dashux-backend-for-mode)
                                          dashux--current dashux-test--items)))
      (should-not (assoc "+tag:c" table))
      (should-not (assoc "+tag:a" table))
      (should (equal "→ 1 / 3" (cadr (assoc "+tag:b" table))))
      (should (equal "remove → 3 / 3" (cadr (assoc "remove +tag:a" table)))))
    (let ((before (dashux-copy-state dashux--current))
          (name (buffer-name)))
      (should-error (dashux-add-clause '(text + "never")) :type 'user-error)
      (should (equal before dashux--current))
      (should (equal name (buffer-name))))
    (setq dashux--current (dashux-state-create :clauses '((tag + "c"))))
    (dashux-reset-to-base)
    (should (= 3 (length dashux-test--visible)))))

(ert-deftest dashux-save-reset-and-round-trip ()
  (dashux-test--with-view
    (setq dashux-test--layout '(name status))
    (dashux-add-clause '(tag + "a"))
    (dashux-save "active")
    (should (equal '(:layout (name status)) (dashux-state-extra dashux--base)))
    (dashux-add-clause '(tag + "b"))
    (should (string-match-p "active.*tag:b" (buffer-name)))
    (dashux-reset-to-base)
    (should (equal '((tag + "a")) (dashux-state-clauses dashux--current)))
    (dashux-reset-to-base t)
    (should-not (dashux-state-clauses dashux--current))
    (should (equal '(:type global) (dashux-state-scope dashux--current)))
    (let ((record (car (read (prin1-to-string dashux-saved-views)))))
      (dashux-jump record)
      (should (equal "active" (dashux-state-name dashux--base))))
    (dashux-rename (car dashux-saved-views) "renamed")
    (should (equal "renamed" (dashux-record-name (car dashux-saved-views))))
    (dashux-delete (car dashux-saved-views))
    (should-not dashux-saved-views)))

(ert-deftest dashux-name-collisions-stay-stable ()
  (dashux-test--with-view
    (let ((other (generate-new-buffer "*dashux-test-collision*")))
      (unwind-protect
          (progn
            (with-current-buffer other
              (dashux-test-mode)
              (dashux-mode 1)
              (let ((name (buffer-name)))
                (dotimes (_index 4) (dashux--sync-buffer-name))
                (should (equal name (buffer-name))))))
        (kill-buffer other)))))

(ert-deftest dashux-clone-is-independent ()
  (dashux-test--with-view
    (setf (map-elt dashux-test--cache "one") 1)
    (dashux-add-clause '(tag + "a"))
    (let ((source (current-buffer))
          (clone (save-window-excursion (dashux-clone))))
      (unwind-protect
          (with-current-buffer clone
            (should (equal dashux--base dashux--current))
            (should-not (eq dashux--base dashux--current))
            (should-not (eq dashux-test--cache
                            (buffer-local-value 'dashux-test--cache source)))
            (setf (map-elt dashux-test--cache "one") 2)
            (dashux-add-clause '(tag + "b"))
            (dashux-reset-to-base)
            (should (= 2 (length dashux-test--visible)))
            (should (= 1 (map-elt (buffer-local-value 'dashux-test--cache source) "one"))))
        (kill-buffer clone)))))

(ert-deftest dashux-persistence-rejects-runtime-objects ()
  (dashux-test--with-view
    (setq dashux-test--layout (current-buffer))
    (should-error (dashux-save "bad") :type 'user-error)
    (should-not dashux-saved-views)
    (dashux-setup-savehist)
    (should (memq 'dashux-saved-views savehist-additional-variables))))

(ert-deftest dashux-copy-isolates-strings ()
  (let* ((original (dashux-state-create :name (copy-sequence "base")
                                       :scope (list :label (copy-sequence "scope"))
                                       :clauses (list (list 'tag '+ (copy-sequence "abc")))))
         (snapshot (dashux-copy-state original)))
    (aset (dashux-state-name snapshot) 0 ?x)
    (aset (plist-get (dashux-state-scope snapshot) :label) 0 ?x)
    (aset (nth 2 (car (dashux-state-clauses snapshot))) 0 ?x)
    (should (equal "base" (dashux-state-name original)))
    (should (equal "scope" (plist-get (dashux-state-scope original) :label)))
    (should (equal '((tag + "abc")) (dashux-state-clauses original)))))

(ert-deftest dashux-prompted-exclusion-and-defensive-guard ()
  (dashux-test--with-view
    (let ((original (symbol-function 'annotated-completing-read)))
      (unwind-protect
          (progn
            (fset 'annotated-completing-read
                  (lambda (table &rest _)
                    (should (assoc "-text:…" table))
                    (cddr (assoc "-text:…" table))))
            (dashux-filter)
            (should (equal '((text - "never")) (dashux-state-clauses dashux--current)))
            (setf (dashux-attribute-prompt-fn
                   (dashux--attribute (dashux-backend-for-mode) 'text))
                  (lambda (_) "."))
            (should-error (dashux-filter) :type 'user-error))
        (fset 'annotated-completing-read original)))))

(ert-deftest dashux-rollback-restores-render-and-layout ()
  (dashux-test--with-view
    (setq dashux-test--layout 'old)
    (let* ((backend (dashux-backend-for-mode))
           (apply (dashux-backend-apply-fn backend))
           (state (dashux--snapshot)))
      (setf (dashux-backend-apply-fn backend)
            (lambda (next)
              (setq dashux-test--visible 'broken)
              (if (eq 'new dashux-test--layout)
                  (error "Failed render")
                (funcall apply next))))
      (setf (dashux-state-extra state) '(:layout new))
      (should-error (dashux--commit-state state t))
      (should (eq 'old dashux-test--layout))
      (should (equal dashux-test--items dashux-test--visible)))))

(ert-deftest dashux-open-remove-scope-and-switch ()
  (dashux-test--with-view
    (dashux-add-clause '(tag + "a"))
    (let ((original (symbol-function 'annotated-completing-read)))
      (unwind-protect
          (progn
            (fset 'annotated-completing-read (lambda (table &rest _) (cddar table)))
            (dashux-remove-filter)
            (should-not (dashux-state-clauses dashux--current))
            (dashux-save "saved")
            (let ((target (save-window-excursion (dashux-open (car dashux-saved-views)))))
              (unwind-protect
                  (with-current-buffer target
                    (should (equal "saved" (dashux-state-name dashux--base))))
                (kill-buffer target)))
            (setf (dashux-backend-scope-prompt-fn (dashux-backend-for-mode))
                  (lambda () '(:type project :label "project")))
            (dashux-scope)
            (should (string-match-p "project" (buffer-name)))
            (save-window-excursion (dashux-switch-buffer)))
        (fset 'annotated-completing-read original)))))

(ert-deftest dashux-cache-copy-includes-nested-records-and-strings ()
  (let* ((cache (make-hash-table :test #'equal))
         (record (dashux-state-create :name (copy-sequence "original")
                                       :scope (list :directory (copy-sequence "/tmp/")))))
    (setf (map-elt cache "record") record)
    (let ((snapshot (dashux-copy-cache cache)))
      (aset (dashux-state-name (map-elt snapshot "record")) 0 ?x)
      (setf (plist-get (dashux-state-scope (map-elt snapshot "record")) :directory) "/else/")
      (should (equal "original" (dashux-state-name record)))
      (should (equal "/tmp/" (plist-get (dashux-state-scope record) :directory))))))

(ert-deftest dashux-clear-all-discards-mirrored-default-clauses ()
  (dashux-test--with-view
    (dashux-add-clause '(tag + "a"))
    (setf (dashux-state-scope dashux--current) '(:type project))
    (setf (dashux-backend-default-state-fn (dashux-backend-for-mode))
          (lambda () (dashux-copy-state dashux--current)))
    (dashux-clear-all)
    (should-not (dashux-state-clauses dashux--current))
    (should (equal '(:type project) (dashux-state-scope dashux--current)))
    (should (= 3 (length dashux-test--visible)))))

(ert-deftest dashux-item-values-avoids-full-materialization-and-preserves-counts ()
  (let ((dashux--backends (make-hash-table :test #'eq))
        (dashux-saved-views nil)
        (tag-calls 0))
    (dashux-register-backend
     (dashux-backend-create
      :id 'fast :mode 'dashux-test-mode
      :format-buffer-name (lambda (_) "*fast*")
      :items-fn (lambda () dashux-test--items)
      :attributes
      (list (dashux-attribute-create
             :name 'tag :label "tags" :cardinality 'multi
             :item-values-fn (lambda (item)
                              (setq tag-calls (1+ tag-calls))
                              (plist-get item :tags))
             :match-fn (lambda (item value) (member value (plist-get item :tags))))
            (dashux-attribute-create
             :name 'status :label "status" :cardinality 'single
             :item-values-fn (lambda (item) (list (plist-get item :status)))
             :match-fn (lambda (item value) (eq value (plist-get item :status)))))
      :default-state-fn (lambda () (dashux-state-create))
      :apply-fn #'ignore
      :open-buffer-fn (lambda (_) (current-buffer))))
    (with-temp-buffer
      (dashux-test-mode)
      (setq dashux-test--items
            '((:name "one" :tags ("a" "b") :status open)
              (:name "two" :tags ("c") :status closed)
              (:name "three" :tags ("b") :status open)))
      (dashux-mode 1)
      (dashux-add-clause '(status + open))
      (setq tag-calls 0)
      (let ((table (dashux--candidate-table (dashux-backend-for-mode)
                                            dashux--current dashux-test--items)))
        (should (= 2 tag-calls))
        (should-not (assoc "+tag:c" table))
        (should (equal "→ 1 / 3" (cadr (assoc "+tag:a" table))))
        (should (equal "→ 1 / 3" (cadr (assoc "-tag:a" table))))
        (should (equal "→ 3 / 3" (cadr (assoc "+status:closed" table)))))
      (dashux-add-clause '(tag - "a"))
      (let ((table (dashux--candidate-table (dashux-backend-for-mode)
                                            dashux--current dashux-test--items)))
        (should (equal "→ 1 / 3" (cadr (assoc "+tag:a" table))))))))

(ert-deftest dashux-remove-filter-skips-attribute-enumeration ()
  (dashux-test--with-view
    (let ((values-calls 0)
          (items-calls 0)
          (backend (dashux-backend-for-mode))
          (original-acr (symbol-function 'annotated-completing-read)))
      (setf (dashux-backend-items-fn backend)
            (lambda ()
              (setq items-calls (1+ items-calls))
              dashux-test--items))
      (seq-do (lambda (attr)
                (when (dashux-attribute-values-fn attr)
                  (let ((orig (dashux-attribute-values-fn attr)))
                    (setf (dashux-attribute-values-fn attr)
                          (lambda (items)
                            (setq values-calls (1+ values-calls))
                            (funcall orig items))))))
              (dashux-backend-attributes backend))
      (unwind-protect
          (progn
            (dashux-remove-filter)
            (should (= 0 items-calls))
            (should (= 0 values-calls))
            (dashux-add-clause '(tag + "a"))
            (setq values-calls 0)
            (fset 'annotated-completing-read
                  (lambda (table &rest _) (cddar table)))
            (dashux-remove-filter)
            (should (= 0 values-calls))
            (should-not (dashux-state-clauses dashux--current)))
        (fset 'annotated-completing-read original-acr)))))

(ert-deftest dashux-hierarchy-folding ()
  "Verify hierarchy filtering, depth, indicators, toggle-fold, and fold-all."
  (let ((dashux--backends (make-hash-table :test #'eq))
        (dashux-saved-views nil)
        (backend (dashux-test--backend)))
    (setf (dashux-backend-item-key-fn backend) (lambda (it) (plist-get it :id))
          (dashux-backend-parent-key-fn backend) (lambda (it) (plist-get it :parent))
          (dashux-backend-item-at-point-fn backend) (lambda () "r1"))
    (dashux-register-backend backend)
    (with-temp-buffer
      (dashux-test-mode)
      (setq dashux-test--items
            '((:id "r1" :name "root1" :parent nil)
              (:id "c1" :name "child1" :parent "r1")
              (:id "g1" :name "grand1" :parent "c1")
              (:id "r2" :name "root2" :parent nil)))
      (dashux-mode 1)
      (let* ((cmap (dashux-fold-children-map backend dashux-test--items)))
        (should (dashux-fold-has-children-p "r1" cmap))
        (should-not (dashux-fold-has-children-p "r2" cmap))
        (should (= 2 (dashux-fold-depth backend (nth 2 dashux-test--items) dashux-test--items)))
        (should (equal "▾" (substring-no-properties (dashux-fold-indicator "r1" t))))
        (should (eq 'dashux-fold-indicator (get-text-property 0 'face (dashux-fold-indicator "r1" t))))
        (should (equal " " (dashux-fold-indicator "r2" nil)))
        (dashux-toggle-fold)
        (should (dashux-fold-collapsed-p "r1"))
        (should (equal "▸" (substring-no-properties (dashux-fold-indicator "r1" t))))
        (should (equal '("r1" "r2")
                       (seq-map (lambda (it) (plist-get it :id))
                                (dashux-fold-filter-items backend dashux-test--items))))
        (dashux-toggle-fold-all)
        (should (dashux-fold-collapsed-p "c1"))
        (dashux-toggle-fold-all)
        (should-not dashux--collapsed)
        (should (= 4 (length (dashux-fold-filter-items backend dashux-test--items))))))))

(ert-deftest dashux-hierarchy-cycle-safe ()
  "Cyclic parent chains do not loop infinitely in depth or filtering."
  (let ((backend (dashux-backend-create
                  :id 'cyc :mode 'dashux-test-mode
                  :item-key-fn (lambda (it) (plist-get it :id))
                  :parent-key-fn (lambda (it) (plist-get it :parent))))
        (items '((:id "a" :parent "b") (:id "b" :parent "a"))))
    (should (integerp (dashux-fold-depth backend (car items) items)))
    (should (null (dashux-fold-filter-items backend items '("a"))))))

(ert-deftest dashux-hierarchy-fold-state-is-buffer-local ()
  (let ((backend (dashux-backend-create
                  :id 'test-fold-local :mode 'dashux-test-mode
                  :item-key-fn (lambda (item) (plist-get item :id))
                  :parent-key-fn (lambda (item) (plist-get item :parent))))
        (items '((:id "root") (:id "child" :parent "root")))
        (first (generate-new-buffer " *dashux-fold-first*")))
    (unwind-protect
        (progn
          (with-current-buffer first
            (setq-local dashux--collapsed '("root"))
            (should (equal (dashux-fold-filter-items backend items) (list (car items))))
            (should-not (dashux-fold-filter-items backend (cdr items)))
            (should-not (dashux-fold-filter-items backend nil)))
          (with-temp-buffer
            (should (equal (dashux-fold-filter-items backend items) items)))
          (with-current-buffer first
            (should (dashux-fold-collapsed-p "root"))))
      (kill-buffer first))))

(ert-deftest dashux-fold-keys-only-bind-for-hierarchy-backends ()
  "Fold keys fall through when a backend defines no hierarchy."
  (let ((dashux--backends (make-hash-table :test #'eq))
        (dashux-saved-views nil)
        (backend (dashux-test--backend))
        (mode-map (make-sparse-keymap)))
    (define-key mode-map (kbd "TAB") 'dashux-test-tab-command)
    (define-key mode-map (kbd "<backtab>") 'dashux-test-backtab-command)
    (dashux-register-backend backend)
    (with-temp-buffer
      (dashux-test-mode)
      (use-local-map mode-map)
      (dashux-mode 1)
      (should-not (key-binding (kbd "<tab>")))
      (let ((unread-command-events (list 'tab)))
        (should (eq 'dashux-test-tab-command
                    (key-binding (read-key-sequence-vector nil)))))
      (should (eq 'dashux-test-backtab-command (key-binding (kbd "<backtab>"))))
      (should-error (dashux-toggle-fold) :type 'user-error)
      (should-error (dashux-toggle-fold-all) :type 'user-error)
      (setf (dashux-backend-parent-key-fn backend)
            (lambda (item) (plist-get item :parent)))
      (should (eq #'dashux-toggle-fold (key-binding (kbd "<tab>"))))
      (should (eq #'dashux-toggle-fold-all (key-binding (kbd "<backtab>")))))))

(provide 'test-dashux)
;;; test-dashux.el ends here
