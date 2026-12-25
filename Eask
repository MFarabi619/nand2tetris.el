;; -*- mode: eask; lexical-binding: t -*-

(package "nand2tetris"
         "2.0.0"
         "Nand2Tetris HDL editing, checking and grading")

(website-url "https://github.com/MFarabi619/nand2tetris.el")
(keywords "languages" "tools")

(package-file "nand2tetris.el")
(files "nand2tetris.el" "nand2tetris-chips.el" "nand2tetris.mjs")

(source 'gnu)
(source 'melpa)

(depends-on "emacs" "30.1")

(script "check" "eask lint checkdoc && eask lint declare && eask compile && eask clean elc && eask test activate && eask test buttercup")

(development
 (depends-on "buttercup")
 (depends-on "relint")
 (depends-on "undercover"))
