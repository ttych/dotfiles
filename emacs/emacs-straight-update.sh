#!/bin/sh
# Script de mise à jour des paquets Emacs

# Chemin vers l'exécutable Emacs et votre fichier d'initialisation
EMACS_BIN="/usr/bin/emacs"
INIT_FILE="/home/thomas/.emacs.d/init.el"

# Lancement d'Emacs en mode batch pour exécuter les commandes
$EMACS_BIN --batch -l "$INIT_FILE" \
  --eval '(progn
            (require (quote straight))
            (straight-pull-recipe-repositories)
            (straight-pull-all)
            (straight-check-all)
            (when (fboundp (quote epkg-update))
              (epkg-update))
            (straight-freeze-versions))' \
  2>&1 | tee -a ~/.emacs.d/straight-update.log
