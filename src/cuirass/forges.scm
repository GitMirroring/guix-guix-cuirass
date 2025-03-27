;;; forges.scm -- Common forges utilities
;;; Copyright © 2024-2025 Romain Garbage <romain.garbage@inria.fr>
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
;;; along with Cuirass.  If not, see <http://www.gnu.org/licenses/>.

(define-module (cuirass forges)
  #:use-module ((guix utils) #:select (%current-system))
  #:use-module (cuirass config)
  #:use-module (cuirass specification)
  #:use-module (cuirass logging)
  #:use-module (json)
  #:use-module (ice-9 match)
  #:use-module (ice-9 rdelim)
  #:export (%default-jobset-options-period
            %default-jobset-options-priority
            %default-jobset-options-systems

            make-jobset-options
            jobset-options?
            json->jobset-options
            jobset-options-name-prefix
            jobset-options-build
            jobset-options-period
            jobset-options-priority
            jobset-options-systems

            forge-get-token
            %forge-token-directory))

;;; Commentary:
;;;
;;; This module implements objects and default values used in the various
;;; forges modules.
;;;
;;; Code:

;; Default polling period for jobsets created using a forge module.
(define %default-jobset-options-period 3600)

;; Default priority for jobsets created using a forge module.
(define %default-jobset-options-priority 5)

;; Default target systems for jobsets created using a forge module.
(define %default-jobset-options-systems
  (list (%current-system)))

;; Path to the base directory containing the tokens. Each file inside that
;; directory should be named after the host-name of the forge and should
;; contain one token definition per line. A token definition consists of a
;; namespace (e.g org/project) and a token.
(define %forge-token-directory
  (make-parameter (in-vicinity %sysconfdir "cuirass/forge-tokens")))

(define (forge-get-token host-name namespace)
  "Return a token as a string for the requested couple HOST-NAME and NAMESPACE,
both strings. As an exemple, a token for a Git repository located at
\"https://codeberg.org/owner/repo\" could be retrieved by setting HOST-NAME to
\"codeberg.org\" and NAMESPACE to \"owner/repo\"."
  (log-debug "token lookup for server '~a' (namespace '~a')"
             host-name namespace)

  (define file-name (string-append (%forge-token-directory)
                                   "/"
                                   host-name))

  (catch  'system-error
    (lambda ()
      (let ((token (call-with-input-file file-name
                     (lambda (port)
                       (let loop ()
                         (match (read-line port)
                           ((? eof-object?) #f)
                           (str
                            (let ((str (string-trim-both str)))
                              (if (or (string-null? str)
                                      (string-prefix? "#" str))
                                  (loop)
                                  (match (string-tokenize str)
                                    (`(,ns ,token)
                                     (if (string=? ns namespace)
                                         token
                                         (loop)))
                                    (_
                                     (log-warning "Malformed line ~a in file ~a.~%"
                                                  (port-line port)
                                                  file-name)
                                     (loop)))))))))
                     #:encoding "utf-8")))
        (unless token
          (log-error "no token found for ~a/~a"
                     host-name namespace))
        token))
    (lambda args
      (log-error "failed to open token file '~a': ~a"
                 file-name (strerror (system-error-errno args)))
      #f)))

;; This mapping defines a specific JSON dictionary used for tweaking Cuirass
;; options. It is not included in the JSON data sent by default by Gitlab and
;; must be used through the custom template mechanism (see documentation).
(define-json-mapping <jobset-options>
  make-jobset-options
  jobset-options?
  json->jobset-options
  (name-prefix jobset-options-name-prefix "name_prefix"
               (lambda (v)
                 (if (unspecified? v)
                     #f
                     (string->symbol v))))
  (build jobset-options-build "build"
         (match-lambda
           ((? unspecified?)
            #f)
           (((key . val) _ ...)
            (cons (string->symbol key) (vector->list val)))
           (str
            (string->symbol str))))
  (period jobset-options-period "period"
          (lambda (v)
            (if (unspecified? v)
                #f
                v)))
  (priority jobset-options-priority "priority"
            (lambda (v)
              (if (unspecified? v)
                  #f
                  v)))
  (systems jobset-options-systems "systems"
           (lambda (v)
             (if (unspecified? v)
                 #f
                 (vector->list v)))))
