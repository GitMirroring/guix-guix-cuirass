;;; forges-notification.scm -- tests for (cuirass forges notification) module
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

(use-modules (cuirass forges notification)
             (cuirass specification)
             (cuirass tests http)
             (fibers)
             (fibers channels)
             (guix channels)
             (ice-9 match))

(test-equal "spawn-forge-notification-service: undefined forge-type property"
  #f
  (let ((spec (specification
               (name 'specification-name)
               (build '(channels . (project-name)))
               (channels
                (cons* (channel
                        (name 'project-name)
                        (url "https://instance.local/path/to/channel")
                        (branch "test-branch"))
                       %default-channels)))))
    (run-fibers (lambda ()
                  (spawn-forge-notification-service spec)))))

(test-equal "spawn-forge-notification-service: unsupported forge-type property"
  #f
  (let ((spec (specification
               (name 'specification-name)
               (build '(channels . (project-name)))
               (channels
                (cons* (channel
                        (name 'project-name)
                        (url "https://instance.local/path/to/channel")
                        (branch "test-branch"))
                       %default-channels))
               (properties '((forge-type . unsupported-forge))))))
    (run-fibers (lambda ()
                  (spawn-forge-notification-service spec)))))

;; This block defines a FORGE-TYPE with its associated notification handler
;; procedure. It is used to check code paths in the forge-notification-service
;; procedure.
(let* ((forge-type 'mock-type)
       (spec (specification
              (name 'specification-name)
              (build '(channels . (project-name)))
              (channels
               (cons* (channel
                       (name 'project-name)
                       (url "https://instance.local/path/to/channel")
                       (branch "test-branch"))
                      %default-channels))
              (properties `((forge-type . ,forge-type)))))
       (channel (make-channel))
       (%handler-values '())
       ;; This defines a forge handler that returns the value associated with
       ;; a specific key.
       (forge-handler (lambda* (spec
                                #:key
                                jobset-created
                                evaluation-started
                                evaluation-succeeded
                                evaluation-failed
                                build-results)
                        (format #t "forge-handler started for ~a~%" (specification-name spec))
                        (let ((return-value (match (list jobset-created
                                                         evaluation-started
                                                         evaluation-succeeded
                                                         evaluation-failed
                                                         build-results)
                                              ((#f #f #f #f #f)
                                               'no-provided-value-error)
                                              ((jobset-created #f #f #f #f)
                                               jobset-created)
                                              ((#f evaluation-started #f #f #f)
                                               evaluation-started)
                                              ((#f #f evaluation-succeeded #f #f)
                                               evaluation-succeeded)
                                              ((#f #f #f evaluation-failed #f)
                                               evaluation-failed)
                                              ((#f #f #f #f build-results)
                                               build-results)
                                              (_
                                               'more-than-one-key-error))))
                          (set! %handler-values
                                (cons return-value %handler-values)))
                        (format #t "%return-values: ~s"
                                %handler-values)))
       (notification-handlers `((,forge-type . ,forge-handler))))

  (test-equal "forge-notification-service: message handling without database"
    (list 1 #t)
    (run-fibers
     (lambda ()
       (spawn-fiber (forge-notification-service channel spec notification-handlers))
       (put-message channel `(jobset-created 0 ,spec))
       (put-message channel `(evaluation-started 0 1 ,spec))
       ;; XXX: These need to communicate with the database.
       ;; (put-message channel `(evaluation-completed 0 2 ,spec))
       ;; (put-message channel `(evaluation-failed 0 3 ,spec))
       ;; (put-message channel `(build-status-changed 0 ,spec))
       (sleep 1)                     ; wait for the fiber to proceed messages.
       %handler-values))))
