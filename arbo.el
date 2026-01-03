;;; arbo.el --- Project tree generator -*- lexical-binding: t; -*-

;; Author: DarkBuffalo
;; Version: 0.1
;; Package-Requires: ((emacs "28.1"))
;; Keywords: tools, files
;; URL: https://github.com/...

;;; Commentary:
;; Arbo — Générateur graphique d’arborescences de projets
;; basé sur des fichiers indentés par tabulations.

;;; Code:

;;; arbo.el --- Générateur d’arborescence avec interface widget -*- lexical-binding: t; -*-

(require 'widget)
(require 'wid-edit)
(require 'seq)
(require 'subr-x)

(defgroup arbo nil
  "Générateur simple d’arborescence de projets."
  :group 'tools)

(defcustom arbo-structures-directory
  (expand-file-name "structures" user-emacs-directory)
  "Répertoire contenant les fichiers de structure indentés par tabulations."
  :type 'directory)

(defvar arbo--base-path "")
(defvar arbo--initials "")
(defvar arbo--subject "")
(defvar arbo--structure-file "")

;;; Parsing du fichier à tabulations

(defun arbo--parse-tab-tree (file)
  "Parse FILE indenté par tabulations.
Retourne une liste (LEVEL NAME)."
  (with-temp-buffer
    (insert-file-contents file)
    (let (result)
      (dolist (line (split-string (buffer-string) "\n" t))
        (unless (string-blank-p line)
          (let* ((level (length (car (split-string line "[^\t]"))))
                 (name  (string-trim-left line "\t+")))
            (push (list level name) result))))
      (nreverse result))))

;;; Génération de l’arborescence

(defun arbo--generate-tree (entries base-dir)
  "Génère une arborescence à partir de ENTRIES dans BASE-DIR."
  (let ((stack '()))
    (dolist (e entries)
      (pcase-let ((`(,level ,name) e))
        (setq stack (seq-take stack level))
        (let* ((parent (or (car (last stack)) base-dir))
               (dir (expand-file-name name parent)))
          (make-directory dir t)
          (setq stack (append stack (list dir))))))))

(defun arbo-generate ()
  "Valide les champs et génère l’arborescence."
  (interactive)
  (unless (and (file-directory-p arbo--base-path)
               (file-exists-p arbo--structure-file)
               (not (string-empty-p arbo--initials))
               (not (string-empty-p arbo--subject)))
    (user-error "Tous les champs doivent être remplis"))

  (let* ((root-name (format "%s_%s" arbo--initials arbo--subject))
         (root-dir  (expand-file-name root-name arbo--base-path)))
    (make-directory root-dir t)
    (arbo--generate-tree
     (arbo--parse-tab-tree arbo--structure-file)
     root-dir)
    (message "Arborescence générée avec succès.")))

;;;; Interface Widget
;;;###autoload
(defun arbo-ui ()
  "Interface graphique du générateur ArboBE."
  (interactive)
  (let ((buf (get-buffer-create "*ArboBE*")))
    (with-current-buffer buf
      (kill-all-local-variables)
      (let ((inhibit-read-only t))
        (erase-buffer))

      (remove-overlays)
      (widget-insert "ArboBE — Générateur d’arborescence\n\n")

      ;; Dossier de base
      (widget-insert "Dossier de base :\n")
      (widget-create 'editable-field
                     :size 50
                     :format "%v\n"
                     arbo--base-path
                     :notify (lambda (w &rest _)
                               (setq arbo--base-path (widget-value w))))
      (widget-create 'push-button
                     :notify (lambda (&rest _)
                               (setq arbo--base-path
                                     (read-directory-name "Dossier de base : "))
                               (arbo-ui))
                     "Parcourir")
      (widget-insert "\n\n")

      ;; Initiales
      (widget-insert "Initiales :\n")
      (widget-create 'editable-field
                     :size 20
                     :format "%v\n"
                     arbo--initials
                     :notify (lambda (w &rest _)
                               (setq arbo--initials (widget-value w))))
      (widget-insert "\n")

      ;; Sujet
      (widget-insert "Sujet :\n")
      (widget-create 'editable-field
                     :size 30
                     :format "%v\n"
                     arbo--subject
                     :notify (lambda (w &rest _)
                               (setq arbo--subject (widget-value w))))
      (widget-insert "\n")

      ;; Fichier de structure
      (widget-insert "Fichier de structure :\n")
      (widget-create 'editable-field
                     :size 50
                     :format "%v\n"
                     arbo--structure-file
                     :notify (lambda (w &rest _)
                               (setq arbo--structure-file (widget-value w))))
      (widget-create 'push-button
                     :notify (lambda (&rest _)
                               (setq arbo--structure-file
                                     (read-file-name
                                      "Structure : "
                                      arbo-structures-directory nil t))
                               (arbo-ui))
                     "Choisir")
      (widget-insert "\n\n")

      ;; Génération
      (widget-create 'push-button
                     :notify (lambda (&rest _) (arbo-generate))
                     "Générer l’arborescence")

      (use-local-map widget-keymap)
      (widget-setup)
      (goto-char (point-min))
      (special-mode))
    (pop-to-buffer buf)
    (when (bound-and-true-p meow-mode)
  (meow-insert))))

(provide 'arbo)
;;; arbo.el ends here
