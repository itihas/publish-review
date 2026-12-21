;; PRELUDE
(require 'use-package)
(setq use-package-verbose t)
(setq build-directory
      (file-name-as-directory
       (or (getenv "TMPDIR") "/tmp/publish-review-build/")))
(setq user-emacs-directory build-directory)
(setq publish-url (or (getenv "PUBLISH_URL") "somewhere"))
;; full: the whole site, straight from the notebook. index: one context file per
;; note, saying what its export reads from the rest of the notebook. page: one note,
;; from the note and its context file alone, with no roam db.
(setq review-mode (intern (or (getenv "REVIEW_MODE") "full")))
(use-package
 org
 :demand t
 :init
 (require 'ox-publish)
 (require 'url-parse)
 (setq org-publish-use-timestamps-flag nil)
 (setq org-publish-timestamp-directory build-directory)
 (setq org-export-timestamp-file nil)
 (setq org-directory
       (or (file-name-as-directory (getenv "ORGDIR"))
           build-directory))
  (setq org-todo-keywords
       (quote ((sequence "todo(t)" "working(w!)" "|" "done(d@!)")
               (sequence
                "|" "wait(W@/!)" "paused(p@/!)" "cancelled(c@/!)")
               (sequence "try(y!)" "|" "yeah(Y@/!)" "nah(N!)")
               (sequence
                "shortlist(s)"
                "reading(R)"
                "rereading(r)"
                "|"
                "perused(P)"
                "finishingjabbu(f)"
                "unreleased(u)"))))
  (setq org-bibtex-file
       (file-name-concat org-directory "bib" "bibliography.bib"))
 (setq org-cite-global-bibliography (list org-bibtex-file)))

(use-package ox-rss :ensure t)

(use-package
 org-id
 :demand t
 :init
 ;; (setq org-id-locations-file (file-name-concat org-directory ".org-id-locations"))
 ;; (setq org-id-locations-file-relative t)
 (setq org-id-link-to-org-use-id 'create-if-interactive)
 (setq org-link-link-consider-parent-id t)
 (setq org-id-link-use-context t))

(use-package
 org-roam
 :ensure t
 :demand t
 :after org-id
 :init
 (setq org-roam-directory org-directory)
 (setq org-roam-mode-sections
       (list
        #'org-roam-backlinks-section
        #'org-roam-reflinks-section
        #'org-roam-unlinked-references-section))
 (setq org-roam-verbose t)
 :config
 (require 'org-roam-export))

;; ROAM DB
;; Syncing the db from scratch parses every note, so start from the notebook's own
;; org-roam.db: copy it, move its paths to where the notebook is now, and let the
;; sync reparse only the files whose hashes changed. A db recorded elsewhere, stale
;; or missing still syncs to the same result, just slower. One with nodes in files
;; that are gone can't be trusted: if the ID was also in a file that's still there,
;; that file's hash hasn't changed, so the sync would drop the node with the dead
;; file and never put it back. That db gets rebuilt from scratch.
(defun review-roam-db-prefix (db)
  "Directory DB's paths were recorded under: each path less its longest tail that
exists under `org-directory', the most common one."
  (let ((counts (make-hash-table :test #'equal)))
    (dolist (row (sqlite-select db "select file from files"))
      (let* ((parts (split-string (read (car row)) "/"))
             (i 1))
        (while (and (< i (length parts))
                    (not (file-exists-p
                          (expand-file-name (string-join (nthcdr i parts) "/") org-directory))))
          (setq i (1+ i)))
        (when (< i (length parts))
          (cl-incf (gethash (string-join (seq-take parts i) "/") counts 0)))))
    (car (seq-reduce (lambda (best kv) (if (> (cdr kv) (cdr best)) kv best))
                     (mapcar (lambda (k) (cons k (gethash k counts)))
                             (hash-table-keys counts))
                     '(nil . 0)))))

(defun review-load-roam-db ()
  (let ((committed (or (getenv "REVIEW_ROAM_DB")
                       (file-name-concat org-directory "org-roam.db"))))
    (setq org-roam-db-location (file-name-concat build-directory "org-roam.db"))
    (when (and (file-exists-p committed)
               (not (file-equal-p committed org-roam-db-location)))
      (copy-file committed org-roam-db-location t)
      (let* ((db (sqlite-open org-roam-db-location))
             (old (review-roam-db-prefix db))
             (new (directory-file-name (expand-file-name org-directory))))
        (when (and old (not (string= old new)))
          (sqlite-execute db "pragma foreign_keys = off")
          ;; paths are stored as printed lisp strings, quotes included
          (dolist (table '("files" "nodes"))
            (sqlite-execute
             db (format "update %s set file = ? || substr(file, ?) where substr(file, 1, ?) = ?" table)
             (list (concat "\"" new "/") (+ 3 (length old)) (+ 2 (length old))
                   (concat "\"" old "/")))))
        (let ((dead (seq-remove (lambda (row) (file-exists-p (read (car row))))
                                (sqlite-select db "select distinct file from nodes"))))
          (sqlite-close db)
          (when dead
            (message "org-roam.db has nodes in %d missing files, e.g. %s; rebuilding it"
                     (length dead) (read (caar dead)))
            (delete-file org-roam-db-location))))))
  (org-roam-db-sync)
  ;; every ID export resolves is a roam node's, so the db has them all
  (setq org-id-locations (make-hash-table :test #'equal))
  (pcase-dolist (`(,id ,file) (org-roam-db-query [:select [id file] :from nodes]))
    (puthash id file org-id-locations)))

(unless (eq review-mode 'page)
  (review-load-roam-db))

(use-package org-roam-bibtex :ensure t)

(use-package htmlize :ensure t)

(use-package
 citar
 :ensure t
 :demand t
 :config (setq citar-bibliography (list org-bibtex-file)))

(use-package
 citar-org-roam
 :ensure t
 :config
 (citar-org-roam-mode t)
 (setq citar-org-roam-subdir nil)
 (require 'citar-org))

;; LOOKUPS
;; Everything a note's export reads from the rest of the notebook goes through
;; these. Page mode answers from the note's context file, which index mode writes
;; with `review-note-context' from the same functions, so a page needs rebuilding
;; only when its note or its context changes.
(defvar review-context nil
  "In page mode, the alist read from the note's context file.")

(defun review-backlinks (node-id)
  "(ID TITLE) of each node with an ID link to NODE-ID, by title."
  (if (eq review-mode 'page)
      (alist-get 'backlinks review-context)
    (sort (delete-dups
           (org-roam-db-query
            [:select [nodes:id nodes:title] :from links
             :join nodes :on (= links:source nodes:id)
             :where (= dest $s1) :and (= type "id")]
            node-id))
          (lambda (a b) (if (string= (cadr a) (cadr b))
                            (string< (car a) (car b))
                          (string< (cadr a) (cadr b)))))))

(defun review-refs (node-id)
  "(TYPE REF) of each of NODE-ID's ROAM_REFS."
  (if (eq review-mode 'page)
      (alist-get 'refs review-context)
    (org-roam-db-query [:select [type ref] :from refs :where (= node-id $s1)]
                       node-id)))

(defun review-cite-note (key)
  "ID of the note whose ROAM_REFS include citekey KEY, or nil."
  (if (eq review-mode 'page)
      (alist-get key (alist-get 'cite-notes review-context) nil nil #'equal)
    (caar (org-roam-db-query [:select [node-id] :from refs
                              :where (and (= type "cite") (= ref $s1))]
                             key))))

(defun review-id-file (id)
  "File ID is in, or nil."
  (if (eq review-mode 'page)
      (when-let ((entry (assoc id (alist-get 'ids review-context))))
        (expand-file-name (nth 1 entry) org-directory))
    (org-id-find-id-file id)))

(defun review-id-title (id)
  (if (eq review-mode 'page)
      (nth 3 (assoc id (alist-get 'ids review-context)))
    (when-let ((node (org-roam-node-from-id id)))
      (org-roam-node-title node))))

(defun review-id-anchor (id file)
  "Anchor of the headline with ID in FILE, or nil when ID is the file's own."
  (if (eq review-mode 'page)
      (nth 2 (assoc id (alist-get 'ids review-context)))
    (note-anchor id file)))

;; BACKLINKS
(defun create-backlinks-list (node-id)
  (let ((backlinks
         (mapcar
          (lambda (n)
            (org-element-create
             'item '(:bullet "- " :pre-blank 0)
             (org-element-create
              'link
              `(:type
                "id"
                :type-explicit-p t
                :path
                ,(car n)
                :format "bracket")
              (cadr n))))
          (review-backlinks node-id))))
    (org-element-create
     'headline
     '(:title "Backlinks" :level 2 :raw-value "Backlinks")
     (org-element-create 'plain-list '(:type unordered) backlinks))))

(defun parse-tree-add-backlinks (tree _backend info)
  (if (plist-get info :with-backlinks)
      (org-element-adopt
       tree (create-backlinks-list (org-element-property :ID tree))))
  tree)

;; ANCHOR IDS
;; Headlines get slugs of their titles as ids, so in-page anchors read as words. `org-html--reference' prefers CUSTOM_ID for headlines, so setting it here is enough; a CUSTOM_ID written in the note wins. Links into another note need the same slug, so slugs come from `headline-slugs', which both this filter and `note-anchor' run over a note's exported headlines.
(defun sluggify (str)
  "First six words of STR, lowercased, as an ASCII slug; \"section\" if nothing's left."
  (let ((words (split-string (downcase (org-link-display-format str)) "[^a-z0-9]+" t)))
    (if words (string-join (seq-take words 6) "-") "section")))

(defun headline-slugs (headlines)
  "Alist of (HEADLINE . ANCHOR) for HEADLINES in document order, repeats suffixed -2, -3..."
  (let ((seen (make-hash-table :test #'equal)))
    (mapcar
     (lambda (h)
       (let* ((anchor (or (org-element-property :CUSTOM_ID h)
                          (sluggify (org-element-property :raw-value h))))
              (n (gethash anchor seen 0)))
         (puthash anchor (1+ n) seen)
         (cons h (if (> n 0) (format "%s-%d" anchor (1+ n)) anchor))))
     headlines)))

(defun parse-tree-custom-ids (tree _backend info)
  (pcase-dolist (`(,h . ,anchor)
                 (headline-slugs (org-element-map tree '(headline inlinetask) #'identity info)))
    (org-element-put-property h :CUSTOM_ID anchor))
  tree)

;; PROPERTY DRAWER PARSING
;; Current approach to this is to change how the drawer itself is parsed, and use a drawer parsing funciton to parse the property drawer by creating a derived backend. I think I'm better off instead creating another parse tree filter to look at the properties and create the HTML elements I want more directly -- in some cases as snippets, but notably I want to turn citekeys that appear in `ROAM_REFS` into references, for which citar is probably best.
(defun parse-tree-property-drawers (tree _backend info)
  (org-element-map tree org-element-all-elements)
  (lambda (n)
    (if (org-element-type-p n '(property-drawer))
        (org-element-create 'table '()))))


;; ROAM REFS
;; Create a refs list, similarly to how we create a backlinks list, and put it just below the title (after page meta) so a ref note reads as one before its body starts.
(defvar review-ref-template
  "${author editor:%etal} (${year issued date}) ${title}, \
${journal journaltitle publisher container-title collection-title}, \
${url doi pmid pmcid}."
  "Citar template for a full reference, in the refs list and in citation footnotes.")

(defun create-refs-list (node-id)
  (let* ((template review-ref-template)
         (refs-list
          (mapcar
           (lambda (n)
             (org-element-create
              'item '(:bullet "- " :pre-blank 0)
              (pcase (car n)
                ("https" (org-element-create
                  'link
                  `(:type
                    "https"
                    :type-explicit-p t
                    :path ,(cadr n)
                    :format "bracket")))
                ("http" (org-element-create
                  'link
                  `(:type
                    "http"
                    :type-explicit-p t
                    :path ,(cadr n)
                    :format "bracket")))
                ("cite" (org-element-parse-secondary-string
                  (citar-format--entry template (cadr n)) '(link))))))
           (review-refs node-id))))
    (if refs-list
        (org-element-create
         'special-block '(:type "page-refs")
         (org-element-create
          'paragraph nil
          (org-element-create
           'export-snippet '(:back-end "html" :value "<span class=\"page-refs-label\">refs:</span>")))
         (org-element-create
          'plain-list '(:type unordered) refs-list)))))

(defun parse-tree-add-refs (tree _backend info)
  (when-let ((refs (create-refs-list (org-element-property :ID tree))))
    (if-let ((first (car (org-element-contents tree))))
        (org-element-insert-before refs first)
      (org-element-adopt tree refs)))
  tree)


;; PARSE TREE FILTERS
(setq org-export-filter-parse-tree-functions
;; refs before page-meta: each inserts at the top, so meta ends up above refs
      '(parse-tree-add-refs
        parse-tree-add-page-meta
        parse-tree-add-backlinks parse-tree-custom-ids))


;; TAGS AND MTIMES
;; File-level filetags and MTIME timestamps, shown as a meta line just below the title. Headline tags are already exported by ox-html.
(defun mtime-timestamps (mtime)
  "All timestamps in the MTIME property string, in order, as (DATETIME . TEXT)."
  (let ((pos 0)
        stamps)
    (while (and mtime
                (string-match "\\[\\(\\([0-9]\\{4\\}-[0-9]\\{2\\}-[0-9]\\{2\\}\\)[^]0-9]*\\([0-9]\\{2\\}:[0-9]\\{2\\}\\)?[^]]*\\)\\]" mtime pos))
      (push (cons (concat (match-string 2 mtime)
                          (when (match-string 3 mtime)
                            (concat "T" (match-string 3 mtime))))
                  (match-string 1 mtime))
            stamps)
      (setq pos (match-end 0)))
    (nreverse stamps)))

;; Garden stage from REVIEW_SCORE, which decays: tiny nonzero scores were tended once and have gone fallow.
(defun review-score-stage (score)
  "(EMOJI NAME SHOWN) for the REVIEW_SCORE property string; nil or zero is a seed.
SHOWN is the score rounded down, or \"<1\" when fallow."
  (let ((n (if score (string-to-number score) 0)))
    (cond ((<= n 0) '("🌰" "seed" "0"))
          ((< n 1) '("🍂" "fallow" "<1"))
          (t (append
              (cond ((< n 4) '("🌱" "seedling"))
                    ((< n 16) '("🌿" "budding"))
                    (t '("🌳" "evergreen")))
              (list (number-to-string (floor n))))))))

(defun crosspost-site (url)
  "Site name for URL: the domain label before the TLD, e.g. substack for x.substack.com."
  (let* ((host (or (url-host (url-generic-parse-url url)) url))
         (labels (split-string host "\\." t)))
    (if (cdr labels) (car (last labels 2)) host)))

(defun create-page-meta (tree info)
  (let ((tags (seq-remove #'string-empty-p (plist-get info :filetags)))
        (stamps (mtime-timestamps (org-element-property :MTIME tree)))
        ;; only notes (with an ID) get a stage, so generated pages like the sitemap don't
        (stage (and (org-element-property :ID tree)
                    (review-score-stage (org-element-property :REVIEW_SCORE tree))))
        (crossposts (split-string (or (org-element-property :CROSSPOSTS tree) "") nil t)))
    (when (or tags stamps stage crossposts)
      (org-element-create
       'export-block
       `(:type
         "HTML"
         :value
         ,(concat
           "<div class=\"page-meta\">\n"
           (when stage
             (pcase-let ((`(,emoji ,name ,shown) stage))
               (format "<span class=\"page-stage score-%s\" title=\"review score: %s\" role=\"img\" aria-label=\"%s\">%s</span>\n"
                       name (org-html-encode-plain-text shown) name emoji)))
           (when tags
             (format "<span class=\"page-tags\">tags: %s</span>\n"
                     (mapconcat
                      (lambda (tag)
                        (let ((href (tag-page-name tag))
                              (tag (org-html-encode-plain-text tag)))
                          (format "<a class=\"tag\" href=\"%s\"><span class=\"%s\">%s</span></a>"
                                  href tag tag)))
                      tags " ")))
           (when stamps
             (format "<span class=\"page-mtimes\">updated: %s</span>\n"
                     (mapconcat
                      (lambda (s)
                        (format "<time datetime=\"%s\">%s</time>" (car s) (cdr s)))
                      stamps ", ")))
           (when crossposts
             (format "<span class=\"page-crossposts\">crossposted: %s</span>\n"
                     (mapconcat
                      (lambda (url)
                        (format "<a href=\"%s\">%s</a>"
                                (org-html-encode-plain-text url)
                                (org-html-encode-plain-text (crosspost-site url))))
                      crossposts ", ")))
           "</div>\n"))))))

(defun parse-tree-add-page-meta (tree _backend info)
  (when (plist-get info :with-page-meta)
    (when-let ((meta (create-page-meta tree info)))
      (if-let ((first (car (org-element-contents tree))))
          (org-element-insert-before meta first)
        (org-element-adopt tree meta))))
  tree)


;; CITATION PARSING
;; Each citation becomes a footnote holding the full reference, plus a link to my note on it if I have one. Textual citations ([cite/t:...]) keep the author in the running text. Citations already inside a footnote can't nest another one, so they render the full reference inline: in parentheses, or for a textual one as the author followed by the rest of the reference in parentheses, so the sentence still reads.
(defun review-citation-note-link (key info)
  "Link to the roam note whose ROAM_REFS include citekey KEY, or nil.
Export collects resolvable ID links before citations are processed, so register
this one in INFO's `:id-alist' or it exports as broken."
  (when-let* ((node-id (review-cite-note key))
              (file (car (org-id-find node-id))))
    (unless (assoc node-id (plist-get info :id-alist))
      (plist-put info :id-alist
                 (cons (cons node-id (file-relative-name file))
                       (plist-get info :id-alist))))
    (org-element-create
     'link
     `(:type "id" :type-explicit-p t :path ,node-id :format "bracket")
     "my note")))

(defun review-citation-full-entry (key info)
  "Full reference for citekey KEY, followed by a link to my note if one exists."
  (let ((entry (org-element-parse-secondary-string
                ;; drop the template's final period; the caller punctuates
                (string-remove-suffix
                 "." (citar-format--entry review-ref-template key))
                '(link)))
        (note (review-citation-note-link key info)))
    (if note
        (append entry (list " (" note ")"))
      entry)))

(defun review-citation-author (key)
  (citar-format--entry "${author editor:%etal}" key))

(defun review-citation-textual-entry (key info)
  "Author, then the rest of KEY's reference in parentheses, for a textual citation
that is already inside a footnote and so has to read as a noun phrase."
  (let* ((field (lambda (f) (string-trim (citar-format--entry f key))))
         (pieces
          (seq-remove
           (lambda (p) (or (null p) (equal p "")))
           (list (funcall field "${year issued date}")
                 (let ((title (funcall field "${title}")))
                   (unless (string-empty-p title)
                     (org-element-create 'italic nil title)))
                 (funcall field "${journal journaltitle publisher container-title collection-title}")
                 (let ((url (funcall field "${url doi pmid pmcid}")))
                   (unless (string-empty-p url)
                     (org-element-parse-secondary-string url '(link))))
                 (review-citation-note-link key info)))))
    (org-cite-concat
     (review-citation-author key) " ("
     (org-cite-mapconcat #'identity pieces ", ")
     ")")))

(defun review-citation-export-citation (citation style _backend info)
  "Export CITATION object.
STYLE is the expected citation style, as a pair of strings or nil.  INFO is the
export communication channel, as a property list."
  (let* ((keys (org-cite-get-references citation t))
         (textual (member (car style) '("text" "t")))
         (full (org-cite-mapconcat (lambda (key) (review-citation-full-entry key info)) keys "; ")))
    (if (org-cite-inside-footnote-p citation)
        (if textual
            (org-cite-mapconcat (lambda (key) (review-citation-textual-entry key info)) keys "; ")
          (org-cite-concat "(" full ")"))
      (let* ((previous (org-export-get-previous-element citation info))
             ;; wrapping eats the blank before the citation; a textual one needs it back
             (blank (if (stringp previous)
                        (string-match-p "[ \t\n]\\'" previous)
                      (> (or (org-element-post-blank previous) 0) 0)))
             (footnote (org-cite-wrap-citation citation info)))
        (when textual
          (org-element-insert-before
           (concat (and blank " ")
                   (mapconcat #'review-citation-author keys ", "))
           footnote)))
      (org-cite-concat full "."))))

(org-cite-register-processor
 'review-citation-processor
 :export-citation #'review-citation-export-citation)

(setq org-cite-export-processors '((t review-citation-processor)))

;; /x/ is plain italic (<i>); _x_ is stressed emphasis (<em>, semibold italic in org.css)
(setq org-html-text-markup-alist
      '((bold . "<b>%s</b>")
        (code . "<code>%s</code>")
        (italic . "<i>%s</i>")
        (strike-through . "<del>%s</del>")
        (underline . "<em>%s</em>")
        (verbatim . "<code>%s</code>")))

;; TAG PAGES
;; One page per filetag listing the public notes that carry it, plus a tags.html overview; the tags in page meta link to them. Generated as org into the build directory and published flat next to the notes, so links between them are bare filenames. Only notes directly in public/ count, so private notes never show up.
(defun tag-page-name (tag)
  "Base filename of TAG's index page, safe as both a filename and an href."
  (concat "tag-" (replace-regexp-in-string "%" "-" (url-hexify-string tag))))

(defun public-notes-by-tag ()
  "Alist of (TAG . ((TITLE . FILE) ...)) for file-level tags on notes in public/, notes sorted by title."
  (let ((public (file-name-as-directory (file-name-concat org-directory "public")))
        by-tag)
    (pcase-dolist (`(,file ,title ,tag)
                   (org-roam-db-query
                    [:select [nodes:file nodes:title tags:tag]
                     :from tags :join nodes :on (= tags:node-id nodes:id)
                     :where (= nodes:level 0)]))
      ;; a stray colon in filetags, as in ::a:b::, makes empty tags
      (when (and (string= (file-name-directory file) public)
                 (not (string-empty-p tag)))
        (if-let ((entry (assoc tag by-tag)))
            (cl-pushnew (cons title file) (cdr entry) :test #'equal)
          (push (list tag (cons title file)) by-tag))))
    (sort (mapcar (lambda (entry)
                    (cons (car entry)
                          (sort (cdr entry) (lambda (a b) (string< (downcase (car a)) (downcase (car b)))))))
                  by-tag)
          (lambda (a b) (string< (car a) (car b))))))

(defvar tag-pages-directory (file-name-concat build-directory "tag-pages"))

(defun write-tag-pages (_project)
  (when (file-directory-p tag-pages-directory)
    (delete-directory tag-pages-directory t))
  (make-directory tag-pages-directory t)
  (let ((by-tag (public-notes-by-tag)))
    (pcase-dolist (`(,tag . ,notes) by-tag)
      (with-temp-file (file-name-concat tag-pages-directory (concat (tag-page-name tag) ".org"))
        (insert (format "#+title: Tagged: %s\n\n" tag))
        (dolist (note notes)
          (insert "- " (org-link-make-string
                        (concat "file:" (file-name-nondirectory (cdr note)))
                        (car note))
                  "\n"))
        (insert "\n" (org-link-make-string "file:tags.org" "All tags") "\n")))
    (with-temp-file (file-name-concat tag-pages-directory "tags.org")
      (insert "#+title: Tags\n\n")
      (pcase-dolist (`(,tag . ,notes) by-tag)
        (insert "- " (org-link-make-string
                      (concat "file:" (tag-page-name tag) ".org") tag)
                (format " (%d)\n" (length notes)))))))


;; LINKS
;; Links between notes are bare page names, with a fragment only when they point
;; into a note; GitHub Pages serves foo.html at /foo. ox-html would add a #ID-<uuid>
;; fragment to every ID link, so ID links to other notes are rebuilt here. The rest
;; go to ox-html, where the project's empty :html-extension makes .org links lose
;; the extension (`review-html-publish' still writes .html files). Links to notes
;; that aren't published become their text.
(defun public-note-p (file)
  (string= (file-name-directory (expand-file-name file))
           (file-name-as-directory (file-name-concat org-directory "public"))))

(defun exported-headlines (file)
  "Headlines of FILE that export keeps, in order: not commented, not under a noexport tag."
  (with-temp-buffer
    (insert-file-contents file)
    (let ((org-inhibit-startup t)) (delay-mode-hooks (org-mode)))
    (org-element-map (org-element-parse-buffer 'headline) 'headline
      (lambda (h)
        (unless (seq-some (lambda (a)
                            (or (org-element-property :commentedp a)
                                (member "noexport" (org-element-property :tags a))))
                          (org-element-lineage h nil t))
          h)))))

(defvar note-anchors (make-hash-table :test #'equal)
  "FILE -> alist of (ID . ANCHOR) for its headlines, built on first use.")

(defun note-anchor (id file)
  "Anchor of the headline with ID in FILE, or nil when ID is the file's own."
  (cdr (assoc id (with-memoization (gethash file note-anchors)
                   (delq nil
                         (mapcar (pcase-lambda (`(,h . ,anchor))
                                   (when-let ((hid (org-element-property :ID h)))
                                     (cons hid anchor)))
                                 (headline-slugs (exported-headlines file))))))))

(defun review-html-link (link desc info)
  (let ((id (org-element-property :path link)))
    (if (and (string= (org-element-property :type link) "id")
             (stringp (org-export-resolve-id-link link info)))
        ;; an ID in another note (or this note's own file-level ID)
        (let* ((file (car (org-id-find id)))
               (desc (or desc
                         (when-let ((title (review-id-title id)))
                           (org-html-encode-plain-text title))
                         id)))
          (if (not (and file (public-note-p file)))
              desc
            (let ((anchor (review-id-anchor id file)))
              (format "<a href=\"%s%s\">%s</a>"
                      (org-html-encode-plain-text (file-name-base file))
                      (if anchor (concat "#" anchor) "")
                      desc))))
      (org-html-link link desc info))))

(org-export-define-derived-backend 'review-html 'html
  :translate-alist '((link . review-html-link)))

(defun review-html-publish (plist filename pub-dir)
  (org-publish-org-to 'review-html filename ".html" plist pub-dir))


;; PUBLISH PROJECT ALIST
(setq
 itihas-review-publish-project-alist
 `(("html-export"
    :base-directory ,(file-name-concat org-directory "public")
    :publishing-directory ,(file-name-concat org-directory "out")
    :base-extension "org"
    :publishing-function review-html-publish
    :html-extension ""
    :with-author nil
    :with-toc nil
    :section-numbers nil
    :with-broken-links t
    :with-backlinks t
    :with-page-meta t
    :with-latex t
    :html-html5-fancy t
    :prefer-user-labels t
    :auto-sitemap t
    :sitemap-filename "archive.org"
    :sitemap-style list
    :sitemap-title "Archive"
    :html-head-extra "<link rel=\"stylesheet\" type=\"text/css\" href=\"static/styles/org.css\"/>
<link rel=\"icon\" type=\"image/x-icon\" href=\"/static/images/favicon.svg\">"
    :html-preamble
    "<div id=\"org-div-home-and-up\">
<a accesskey=\"a\" href=\"./\"> Home </a> | <a accesskey=\"a\" href=\"archive\"> Archive </a>
</div>"
    :html-postamble
    "<script data-goatcounter=\"https://itihas.goatcounter.com/count\"
        async src=\"//gc.zgo.at/count.js\"></script>
"
;; comments disabled while the isso server is down pending security review
;;     "<script data-isso=\"https://comments.itihas.review/\"
;;         data-isso-css-url=\"static/styles/isso.css\"
;;         src=\"https://comments.itihas.review/js/embed.min.js\"></script>
;; <section id=\"isso-thread\">
;; <noscript>Javascript needs to be activated to view comments.</noscript>
;; </section>
;; "
    )
   ("static"
    :base-directory ,(file-name-concat org-directory "public/static")
    :publishing-directory ,(file-name-concat org-directory "out/static")
    :base-extension any
    :recursive t
    :publishing-function org-publish-attachment)
   ("rss-reviewed"
    :base-directory ,(file-name-concat org-directory "public")
    :base-extension "org"
    :rss-image-url
    ,(file-name-concat (file-name-as-directory publish-url)
                       "images"
                       "home.jpg")
    :html-link-home ,publish-url
    :html-link-use-abs-url t
    :rss-extension "xml"
    :publishing-directory ,(file-name-concat org-directory "out")
    :publishing-function (org-rss-publish-to-rss)
    :section-numbers nil
    :exclude ".*" ;; To exclude all files...
    :include ("reviewed-feed.org" "featured.org") ;; ... except the feeds.
    :table-of-contents nil)))

;; tag pages publish like notes; keys up front shadow html-export's, since plist-get takes the first
(setq itihas-review-publish-project-alist
      (append itihas-review-publish-project-alist
              `(("tag-pages"
                 :base-directory ,tag-pages-directory
                 :preparation-function write-tag-pages
                 :with-backlinks nil
                 :auto-sitemap nil
                 ,@(cdr (assoc "html-export" itihas-review-publish-project-alist))))))

(defun publish-itihas-review ()
  (interactive)
  (org-publish-projects itihas-review-publish-project-alist))
;; INCREMENTAL BUILD
;; The flake builds each note as its own derivation from the note and a context
;; file, so Nix reuses every page whose inputs didn't change; one index derivation
;; over the whole notebook writes the contexts and everything that isn't a note.
(defvar review-bib-entries nil
  "Citekey -> raw bibtex entry, read on first use.")

(defun review-bib-entry (key)
  (gethash key (with-memoization review-bib-entries
                 (let ((table (make-hash-table :test #'equal)))
                   (when (file-exists-p org-bibtex-file)
                     ;; by hand: bibtex-mode skips entry types its dialect doesn't know
                     (with-temp-buffer
                       (insert-file-contents org-bibtex-file)
                       (let ((entry "^[ \t]*@\\([[:alpha:]]+\\)[ \t]*[{(][ \t]*\\([^, \t\n]+\\)[ \t]*,")
                             starts)
                         (while (re-search-forward entry nil t)
                           (push (list (match-beginning 0) (match-string-no-properties 2)) starts))
                         (let ((end (point-max)))
                           (pcase-dolist (`(,beg ,key) starts)
                             (puthash key (buffer-substring-no-properties beg end) table)
                             (setq end beg))))))
                   table))))

(defun review-note-context (file)
  "Alist of what exporting FILE reads through the lookups above, plus the bibtex
entries it cites."
  (let* ((tree (with-temp-buffer
                 (insert-file-contents file)
                 (let ((org-inhibit-startup t)) (delay-mode-hooks (org-mode)))
                 (org-element-parse-buffer)))
         (node-id (org-element-property :ID tree))
         (refs (review-refs node-id))
         (keys (delete-dups
                (append (org-element-map tree 'citation-reference
                          (lambda (r) (substring-no-properties (org-element-property :key r))))
                        (mapcar #'cadr (seq-filter (lambda (r) (equal (car r) "cite")) refs)))))
         (cite-notes (delq nil (mapcar (lambda (key)
                                         (when-let ((id (review-cite-note key)))
                                           (cons key id)))
                                       keys)))
         (ids (delete-dups
               (append (org-element-map tree 'link
                         (lambda (l) (when (string= (org-element-property :type l) "id")
                                       (substring-no-properties (org-element-property :path l)))))
                       (mapcar #'cdr cite-notes)
                       (mapcar #'car (review-backlinks node-id))))))
    `((backlinks . ,(review-backlinks node-id))
      (refs . ,refs)
      (cite-notes . ,cite-notes)
      (ids . ,(delq nil (mapcar (lambda (id)
                                  (when-let ((file (review-id-file id)))
                                    (list id (file-relative-name file org-directory)
                                          (and (public-note-p file) (review-id-anchor id file))
                                          (review-id-title id))))
                                ids)))
      (bib . ,(mapconcat (lambda (key) (or (review-bib-entry key) "")) keys "\n")))))

(defun write-note-contexts (dir)
  "Write DIR/NOTE.el, the context of each note the html-export project publishes."
  (make-directory dir t)
  (let ((print-length nil) (print-level nil) (print-escape-newlines t))
    (dolist (file (org-publish-get-base-files
                   (assoc "html-export" itihas-review-publish-project-alist)))
      (with-temp-file (file-name-concat dir (concat (file-name-base file) ".el"))
        (prin1 (review-note-context file) (current-buffer))))))

(when (eq review-mode 'page)
  (setq review-context (with-temp-buffer
                         (insert-file-contents (getenv "REVIEW_CONTEXT"))
                         (read (current-buffer))))
  ;; a lookup that slipped past the context would see an empty db and say nothing
  (advice-add 'org-roam-db :override
              (lambda (&rest _) (error "Page mode has no roam db; add the lookup to the context")))
  ;; ox resolves ID links in other files with `org-id-find', which opens them
  (advice-add 'org-id-find :override
              (lambda (id &optional _markerp)
                (when-let ((file (review-id-file id))) (cons file 1))))
  ;; where the notebook keeps it, since notes may name it in #+bibliography
  (make-directory (file-name-directory org-bibtex-file) t)
  (with-temp-file org-bibtex-file (insert (alist-get 'bib review-context))))

(defun publish-review-page (file)
  (org-publish-file (expand-file-name file)
                    (assoc "html-export" itihas-review-publish-project-alist)))

(defun publish-review-furniture ()
  "Everything but the notes: the archive, tag pages, feeds and static files."
  (let ((project (assoc "html-export" itihas-review-publish-project-alist)))
    (org-publish-sitemap project (org-publish-property :sitemap-filename project))
    (org-publish-file (file-name-concat org-directory "public"
                                        (org-publish-property :sitemap-filename project))
                      project))
  (org-publish-projects
   (mapcar (lambda (name) (assoc name itihas-review-publish-project-alist))
           '("tag-pages" "rss-reviewed" "static"))))

;; SUBSTACK
;; A second export of a single note, as markdown that python-substack turns into a Substack draft: footnotes as [^n], math as $...$, links to other public notes as absolute itihas.review URLs (and to private ones as plain text), images copied next to the markdown so the uploader can find them. Page meta, refs and backlinks are site furniture and stay behind.
(require 'ox-md)

(defvar substack-out-dir nil
  "Directory the substack export writes post.md and its images into.")

(defun substack-public-url (file &optional anchor)
  "itihas.review URL of FILE's page, or nil if FILE isn't published."
  (when (file-in-directory-p file (file-name-concat org-directory "public"))
    (concat (file-name-as-directory publish-url)
            (file-name-base file) ".html"
            (and anchor (concat "#" anchor)))))

(defun substack-md-link (link desc info)
  (let ((type (org-element-property :type link))
        (path (org-element-property :path link)))
    (cond
     ((string= type "id")
      (let* ((node (org-roam-node-from-id path))
             (file (or (and node (org-roam-node-file node))
                       (car (org-id-find path))))
             (desc (or desc (and node (org-roam-node-title node)) path))
             (url (and file
                       (substack-public-url
                        file
                        (and node (> (org-roam-node-level node) 0)
                             (concat "ID-" path))))))
        (if url (format "[%s](%s)" desc url) desc)))
     ((org-export-inline-image-p link org-html-inline-image-rules)
      (let* ((src (expand-file-name path))
             (name (file-name-nondirectory src))
             (caption (org-export-data
                       (org-export-get-caption (org-export-get-parent-element link))
                       info)))
        (make-directory (file-name-concat substack-out-dir "images") t)
        (copy-file src (file-name-concat substack-out-dir "images" name) t)
        (format "![%s](images/%s%s)" (or desc "") name
                (if (org-string-nw-p caption)
                    (format " \"%s\"" (replace-regexp-in-string "\"" "'" caption))
                  ""))))
     (t (org-md-link link desc info)))))

(defun substack-md-latex-fragment (fragment _contents _info)
  (let ((value (org-element-property :value fragment)))
    (cond
     ((string-match "\\`\\\\(\\(\\(?:.\\|\n\\)*\\)\\\\)\\'" value)
      (format "$%s$" (string-trim (match-string 1 value))))
     ((string-match "\\`\\\\\\[\\(\\(?:.\\|\n\\)*\\)\\\\]\\'" value)
      (format "$$%s$$" (string-trim (match-string 1 value))))
     (t value))))

(defun substack-md-latex-environment (env _contents _info)
  (format "$$\n%s\n$$" (string-trim (org-element-property :value env))))

(defun substack-md-src-block (block _contents info)
  (format "```%s\n%s```"
          (or (org-element-property :language block) "")
          (org-export-format-code-default block info)))

(defun substack-md-verse-block (_block contents _info)
  "Verse as a blockquote with one paragraph per line.
ox-md would hand verse to ox-html as raw HTML, which python-substack drops without a word, and it flattens markdown hard breaks into one line. Stanza breaks and indentation don't survive: a Substack blockquote has no way to show them."
  (concat
   (mapconcat (lambda (line) (concat "> " (string-trim line)))
              (seq-remove #'string-blank-p (split-string contents "\n"))
              "\n>\n")
   "\n"))

(defun substack-md-footnote-section (info)
  (mapconcat
   (pcase-lambda (`(,n ,_label ,def))
     (format "[^%d]: %s" n
             (replace-regexp-in-string
              "\n\\(.\\)" "\n    \\1"
              (org-trim (org-export-data def info)))))
   (org-export-collect-footnote-definitions info)
   "\n\n"))

(defun substack-md-inner-template (contents info)
  (let ((url (substack-public-url (plist-get info :input-file)))
        (footnotes (substack-md-footnote-section info)))
    (concat
     (and url (format "Crossposted from [%s](%s)\n\n" url url))
     contents
     (and (org-string-nw-p footnotes) (concat "\n\n" footnotes "\n")))))

(org-export-define-derived-backend 'substack-md 'md
  :translate-alist
  `((link . substack-md-link)
    (latex-fragment . substack-md-latex-fragment)
    (latex-environment . substack-md-latex-environment)
    (src-block . substack-md-src-block)
    (verse-block . substack-md-verse-block)
    (entity . ,(lambda (entity _contents _info) (org-element-property :utf-8 entity)))
    (footnote-reference
     . ,(lambda (ref _contents info)
          (format "[^%d]" (org-export-get-footnote-number ref info))))
    (inner-template . substack-md-inner-template)
    (template . ,(lambda (contents _info) contents))
    (italic . ,(lambda (_obj contents _info) (format "*%s*" contents)))
    (underline . ,(lambda (_obj contents _info) (format "*%s*" contents)))
    (strike-through . ,(lambda (_obj contents _info) (format "~~%s~~" contents)))
    (special-block . ,(lambda (_obj contents _info) contents))
    (export-block
     . ,(lambda (block _contents _info)
          (when (member (org-element-property :type block) '("MD" "MARKDOWN"))
            (org-element-property :value block))))
    (export-snippet
     . ,(lambda (snippet _contents _info)
          (when (member (org-export-snippet-backend snippet) '(md substack))
            (org-element-property :value snippet))))))

(defun substack-slug (title)
  "Substack-style post slug for TITLE: lowercase, apostrophes dropped, other runs of non-alphanumerics as hyphens."
  (string-trim
   (replace-regexp-in-string
    "[^a-z0-9]+" "-"
    (replace-regexp-in-string "['’]" "" (downcase title)))
   "-+" "-+"))

(defun export-substack-markdown (file out-dir)
  "Export FILE into OUT-DIR as post.md and its images, with title and subtitle beside it."
  (let ((substack-out-dir (file-name-as-directory (expand-file-name out-dir)))
        (org-export-filter-parse-tree-functions nil))
    (make-directory substack-out-dir t)
    (with-current-buffer (find-file-noselect (expand-file-name file))
      (let* ((keywords (org-collect-keywords '("TITLE" "SUBTITLE")))
             (title (or (cadr (assoc "TITLE" keywords)) (file-name-base file))))
        (with-temp-file (file-name-concat substack-out-dir "title")
          (insert title))
        (with-temp-file (file-name-concat substack-out-dir "slug")
          (insert (substack-slug title)))
        (with-temp-file (file-name-concat substack-out-dir "subtitle")
          (insert (or (cadr (assoc "SUBTITLE" keywords)) ""))))
      (let ((md (org-export-as 'substack-md nil nil nil
                               '(:md-toplevel-hlevel 2
                                 :md-headline-style atx
                                 :with-toc nil
                                 :with-title nil
                                 :with-author nil
                                 :section-numbers nil
                                 :with-broken-links t
                                 :with-latex t))))
        (with-temp-file (file-name-concat substack-out-dir "post.md")
          (insert md))))))
