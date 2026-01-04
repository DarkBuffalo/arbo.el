;;; arbo.el --- Project tree generator -*- lexical-binding: t; -*-

;; Author: DarkBuffalo <(rot13 "qnexohssnyb@tah.er")>
;; Version: 0.1
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, files
;; URL: https://github.com/...

;;; Commentary:
;; Arbo — Générateur graphique d’arborescences de projets
;; basé sur des fichiers indentés par tabulations.

;;; Code:


(require 'widget)
(require 'wid-edit)
(require 'seq)
(require 'subr-x)

(defgroup arbo nil
  "Générateur simple d’arborescence de projets."
  :group 'tools)

(defcustom arbo-structures-directory
  (expand-file-name "structures" user-emacs-directory)
  "Répertoire contenant les fichiers d’arborescence (indentés par tabulations)."
  :type 'directory
  :group 'arbo)

;; État
(defvar arbo--base-path "")
(defvar arbo--initials "")
(defvar arbo--subject "")
(defvar arbo--structure-file nil)

;; Widgets
(defvar arbo--base-path-widget nil)
(defvar arbo--use-initials t)
(defvar arbo--use-initials-widget nil)
(defvar arbo--initials-widget nil)
(defvar arbo--subject-widget nil)
(defvar arbo--structure-choice-widget nil)
(defvar arbo--structure-description-widget nil)

;;; Utilitaires

(defun arbo--list-structure-files ()
  "Retourne la liste des fichiers d’arborescence disponibles."
  (when (file-directory-p arbo-structures-directory)
    (directory-files arbo-structures-directory t "\\.txt$")))

(defun arbo--read-structure-metadata (file)
  "Retourne un alist des métadonnées du fichier FILE."
  (with-temp-buffer
    (insert-file-contents file)
    (let (meta)
      (goto-char (point-min))
      (while (looking-at "^#\\s-*\\([^:]+\\):\\s-*\\(.*\\)$")
        (push (cons (match-string 1)
                    (match-string 2))
              meta)
        (forward-line 1))
      (nreverse meta))))


;;; Parsing du fichier à tabulations

(defun arbo--parse-tab-tree (file)
  "Parse FILE indenté par tabulations.
Ignore les lignes de métadonnées (# …).
Retourne une liste de (LEVEL NAME)."
  (with-temp-buffer
    (insert-file-contents file)
    (let (result)
      (dolist (line (split-string (buffer-string) "\n" t))
        (cond
         ;; Ignorer lignes vides
         ((string-blank-p line) nil)

         ;; Ignorer métadonnées
         ((string-prefix-p "#" line) nil)

         ;; Refuser les indentations par espaces
         ((string-match-p "^ +[^[:space:]]" line)
          (user-error
           "Indentation invalide (utilisez TAB) : %s" line))

         (t
          (let* ((level (length (car (split-string line "[^\t]"))))
                 (name  (string-trim-left line "\t+")))
            (push (list level name) result)))))
      (nreverse result))))


;;; Génération de l’arborescence

(defun arbo--generate-tree (entries base-dir)
  "Génère une arborescence à partir de ENTRIES dans BASE-DIR."
  (let ((stack '()))
    (dolist (entry entries)
      (pcase-let ((`(,level ,name) entry))
        (setq stack (seq-take stack level))
        (let* ((parent (or (car (last stack)) base-dir))
               (dir (expand-file-name name parent)))
          (make-directory dir t)
          (setq stack (append stack (list dir))))))))

;;; Action principale

(defun arbo-generate ()
  "Valide les champs et génère l’arborescence."
  (interactive)

  ;; Synchronisation depuis les widgets
  (setq arbo--base-path (string-trim (widget-value arbo--base-path-widget)))
  (setq arbo--initials (string-trim (widget-value arbo--initials-widget)))
  (setq arbo--subject (string-trim (widget-value arbo--subject-widget)))
  (setq arbo--structure-file (widget-value arbo--structure-choice-widget))

(unless (and
         (file-directory-p arbo--base-path)
         (file-exists-p arbo--structure-file)
         (not (string-empty-p arbo--subject))
         (or (not arbo--use-initials)
             (not (string-empty-p arbo--initials))))
  (user-error "Tous les champs requis doivent être remplis"))


  (let* ((base-name
        (if arbo--use-initials
            (format "%s_%s" arbo--initials arbo--subject)
          arbo--subject))
         (root-dir  (expand-file-name base-name arbo--base-path)))
    (make-directory root-dir t)
    (arbo--generate-tree
     (arbo--parse-tab-tree arbo--structure-file)
     root-dir)
    (message "Arborescence générée avec succès.")))

;;; Interface Widget
;;;###autoload
(defun arbo-ui ()
  "Interface graphique du générateur Arbo."
  (interactive)
  (let ((buf (get-buffer-create "*Arbo*")))
    (pop-to-buffer buf)
    (with-current-buffer buf
      (kill-all-local-variables)
      (let ((inhibit-read-only t))
        (erase-buffer))
      (remove-overlays)

      (widget-insert "Arbo — Générateur d’arborescence

")

      ;; Dossier de base
      (widget-insert "Dossier de base :
")
      (setq arbo--base-path-widget
            (widget-create 'editable-field
                           :size 50
                           :format "%v
"
                           arbo--base-path))
      (widget-create
       'push-button
       :notify
       (lambda (&rest _)
         (let ((dir (read-directory-name "Dossier de base : ")))
           (setq arbo--base-path dir)
           (widget-value-set arbo--base-path-widget dir)))
       "Parcourir")
      (widget-insert "

")

      ;; Initiales
      (widget-insert "Initiales : ")

      (setq arbo--use-initials-widget
            (widget-create 'checkbox
                           :value arbo--use-initials
                           :notify (lambda (w &rest _)
                                     (setq arbo--use-initials
                                           (widget-value w)))))

      (widget-insert " Utiliser\n")

      (setq arbo--initials-widget
            (widget-create 'editable-field
                           :size 20
                           :format "%v\n"
                           arbo--initials))


      ;; Sujet
      (widget-insert "Sujet :
")
      (setq arbo--subject-widget
            (widget-create 'editable-field
                           :size 30
                           :format "%v
"
                           arbo--subject))
      (widget-insert "
")

      ;; Structure (liste déroulante)
      (widget-insert "Structure :
")
      (let ((files (arbo--list-structure-files)))
        (if files
            (setq arbo--structure-choice-widget
                  (widget-create
                   'menu-choice
                   :value (or arbo--structure-file (car files))
                   :notify (lambda (w &rest _)
                             (setq arbo--structure-file (widget-value w))
                             (let* ((meta (arbo--read-structure-metadata arbo--structure-file))
                                    (desc (or (cdr (assoc "Description" meta))
                                              "No description available.")))
                               (widget-value-set arbo--structure-description-widget desc)))
                   :args
                   (mapcar
                    (lambda (file)
                      (list 'item
                            :tag (file-name-nondirectory file)
                            :value file))
                    files)))
          (widget-insert "(Aucune structure trouvée)
"))
      (widget-insert "
")

      (setq arbo--structure-description-widget
            (widget-create 'text
                           :value ""))

      ;; Génération
      (widget-create
       'push-button
       :notify (lambda (&rest _) (arbo-generate))
       "Générer l’arborescence")

      ;; Navigation widgets
      (use-local-map widget-keymap)
      (define-key widget-keymap (kbd "TAB") #'widget-forward)
      (define-key widget-keymap (kbd "<backtab>") #'widget-backward)
      (define-key widget-keymap (kbd "RET") #'widget-button-press)

      ;; Compatibilité Meow
      (when (bound-and-true-p meow-mode)
        (meow-motion-mode 1))

      (widget-setup)
      (goto-char (point-min))))))

(provide 'arbo)
;;; arbo.el ends here
