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

;; État
(defvar arbo--base-path "")
(defvar arbo--initials "")
(defvar arbo--subject "")
(defvar arbo--structure-file "")

;; Widgets
(defvar arbo--base-path-widget nil)
(defvar arbo--initials-widget nil)
(defvar arbo--subject-widget nil)
(defvar arbo--structure-widget nil)

;;; Parsing du fichier à tabulations

(defun arbo--parse-tab-tree (file)
  "Parse FILE indenté par tabulations.
Retourne une liste de (LEVEL NAME)."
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
    (dolist (entry entries)
      (pcase-let ((`(,level ,name) entry))
        (setq stack (seq-take stack level))
        (let* ((parent (or (car (last stack)) base-dir))
               (dir (expand-file-name name parent)))
          (make-directory dir t)
          (setq stack (append stack (list dir))))))))

;;; Action principale

(defun arbo-generate ()
  "Valide les champs et génère l’arborescence.
Les valeurs sont relues directement depuis les widgets."
  (interactive)

  ;; Synchronisation depuis les widgets
  (when arbo--base-path-widget
    (setq arbo--base-path (string-trim (widget-value arbo--base-path-widget))))
  (when arbo--initials-widget
    (setq arbo--initials (string-trim (widget-value arbo--initials-widget))))
  (when arbo--subject-widget
    (setq arbo--subject (string-trim (widget-value arbo--subject-widget))))
  (when arbo--structure-widget
    (setq arbo--structure-file (string-trim (widget-value arbo--structure-widget))))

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

;;; Interface Widget (corrigée)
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

      (widget-insert "Arbo — Générateur d’arborescence\n\n")

      ;; Dossier de base
      (widget-insert "Dossier de base :\n")
      (setq arbo--base-path-widget
            (widget-create 'editable-field
                           :size 50
                           :format "%v\n"
                           arbo--base-path))
      (widget-create 'push-button
                     :notify
                     (lambda (&rest _)
                       (setq arbo--base-path
                             (read-directory-name "Dossier de base : "))
                       (widget-value-set arbo--base-path-widget arbo--base-path))
                     "Parcourir")
      (widget-insert "\n\n")

      ;; Initiales
      (widget-insert "Initiales :\n")
      (setq arbo--initials-widget
            (widget-create 'editable-field
                           :size 20
                           :format "%v\n"
                           arbo--initials))
      (widget-insert "\n")

      ;; Sujet
      (widget-insert "Sujet :\n")
      (setq arbo--subject-widget
            (widget-create 'editable-field
                           :size 30
                           :format "%v\n"
                           arbo--subject))
      (widget-insert "\n")

      ;; Fichier de structure
      (widget-insert "Fichier de structure :\n")
      (setq arbo--structure-widget
            (widget-create 'editable-field
                           :size 50
                           :format "%v\n"
                           arbo--structure-file))
      (widget-create 'push-button
                     :notify
                     (lambda (&rest _)
                       (setq arbo--structure-file
                             (read-file-name "Structure : "
                                             arbo-structures-directory nil t))
                       (widget-value-set arbo--structure-widget
                                         arbo--structure-file))
                     "Choisir")
      (widget-insert "\n\n")

      ;; Génération
      (widget-create 'push-button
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
      (goto-char (point-min)))))

(provide 'arbo)
;;; arbo.el ends here
