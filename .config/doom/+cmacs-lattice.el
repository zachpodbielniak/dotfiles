;;; +cmacs-lattice.el --- Matrix, in cmacs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Zach Podbielniak
;;
;; This program is free software: you can redistribute it and/or modify it
;; under the terms of the GNU Affero General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or (at
;; your option) any later version.
;;
;; This program is distributed in the hope that it will be useful, but
;; WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
;; Affero General Public License for more details.
;;
;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Keys for `M-x cmacs-lattice', cmacs's own Matrix client, under `SPC M'.
;; The accounts and the encryption are in the lattice daemon, which it
;; starts when none runs (lattice 0.53.0 or newer), so there is nothing to
;; configure here.
;;
;; The autoloads are load-bearing: Doom keeps only the ones it scanned
;; itself and drops everything the cmacs pdump knew.  A cmacs that is too
;; old to have the client gets no keys rather than keys that fail.

;;; Code:

(when (locate-library "cmacs-lattice")
  (autoload 'cmacs-lattice "cmacs-lattice" "Show the Matrix rooms." t)
  (autoload 'cmacs-lattice-find-room "cmacs-lattice" "Open a Matrix room." t)
  (autoload 'cmacs-lattice-disconnect "cmacs-lattice"
    "Leave the lattice daemon." t)
  (autoload 'cmacs-lattice-share "cmacs-lattice-chat"
    "Put what is here into a Matrix message." t)

  (map! :leader
        :desc "Matrix rooms"      "M M" #'cmacs-lattice
        :desc "Matrix find room"  "M r" #'cmacs-lattice-find-room
        :desc "Matrix share here" "M s" #'cmacs-lattice-share
        :desc "Matrix disconnect" "M d" #'cmacs-lattice-disconnect))

(provide '+cmacs-lattice)
;;; +cmacs-lattice.el ends here
