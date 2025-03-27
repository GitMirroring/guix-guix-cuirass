;;; forges.scm -- tests for (cuirass forges) module
;;; Copyright © 2025 Romain GARBAGE <romain.garbage@inria.fr>
;;;
;;; This file is part of Cuirass.
;;;
;;; Cuirass is free software: you can redistribute it and/or modify
;;; it under the terms of the GNU General Public License as published by
;;; the Free Software Foundation, either version 3 of the License, or
;;; (at your option) any later version.
;;;
;;; Cuirass is distributed in the hope that it will be useful,
;;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;;; GNU General Public License for more details.
;;;
;;; You should have received a copy of the GNU General Public License
;;; along with Cuirass.  If not, see <http://www.gnu.org/

(use-modules (cuirass forges))

(parameterize ((%forge-token-directory (mkdtemp "/tmp/cuirass-tokens-XXXXXX")))
  (call-with-output-file (pk 'file (string-append (pk 'tmp (%forge-token-directory))
                                         "/host-name"))
    (lambda (port)
      (display "namespace 0000-token-0000" port)))

  (test-equal "forge-get-token: return existing token"
    "0000-token-0000"
    (forge-get-token "host-name" "namespace"))

  (test-equal "forge-get-token: undefined namespace"
    #f
    (forge-get-token "host-name" "non-existing"))

  (test-equal "forge-get-token: non-existing server file"
    #f
    (forge-get-token "non-existing" "namespace")))
