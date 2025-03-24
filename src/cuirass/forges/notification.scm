;;; notification.scm -- Notification mechanism for forges.
;;; Copyright © 2025 Romain Garbage <romain.garbage@inria.fr>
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

(define-module (cuirass forges notification)
  #:use-module (cuirass database)
  #:use-module (cuirass forges forgejo)
  #:use-module (cuirass logging)
  #:use-module (cuirass specification)
  #:use-module (fibers)
  #:use-module (fibers channels)
  #:use-module (ice-9 match)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-19)
  #:use-module (srfi srfi-34)
  #:use-module (srfi srfi-71)
  #:export (forge-notification-service
            spawn-forge-notification-service))

;;; Commentary:
;;;
;;; This module implements procedures and variables used by the
;;; forge-notification-service.
;;;
;;; Code:

;;;
;;; Forge communication.
;;;

;; A-list of supported forges for the notification service associated with
;; their handler. Handlers are procedures expected to have the following
;; signature:
;;
;; (handler spec
;;          #:key (jobset-created #f)
;;                (evaluation-started #f)
;;                (evaluation-succeeded #f)
;;                (evaluation-failed #f)
;;                (build-results #f))
;;
;; with:
;; - SPEC, a specification record
;; - JOBSET-CREATED, a boolean
;; - EVALUATION-STARTED, a number (evaluation-id)
;; - EVALUATION-SUCCEEDED, a number (evaluation-id)
;; - EVALUATION-FAILED, a number (evaluation-id)
;; - BUILD-RESULTS, a list of BUILD records
(define %forge-notification-handlers
  `((forgejo . ,forgejo-handle-notification)))

;; The jobset monitor spawns a forge-notification-service instance and subscribes it
;; to the event-log-service that forwards a copy of every newly created event
;; to its subscribers, in particular:
;; - jobset creation
;; - jobset evaluation started
;; - jobset evaluation completed
;; - build results
(define* (forge-notification-service channel spec
                                     #:optional
                                     (forge-notification-handlers %forge-notification-handlers))
  "Spawn a forge notification agent that listens to events on CHANNEL and
communicates with the forge defined in SPEC properties.  The agent handles
generic events and relies on forge-specific handlers to communicate with the
forge.  These specific are expected to raise an error if there is any issue
when communcating with the forge."
  (lambda ()
    (define start-time (time-second (current-time time-utc)))
    (define forge-type (assoc-ref (specification-properties spec)
                                  'forge-type))
    ;; Can't be FALSE because it is checked by
    ;; SPAWN-FORGE-NOTIFICATION-SERVICE below.
    (define handler
      (let ((handler (assoc-ref forge-notification-handlers forge-type)))
        (lambda args
          (guard (c (#t
                     (log-error "exception thrown by notification handler \
of type '~a': ~s"
                                forge-type c)))
            (apply handler args)))))

    (let loop ((spec spec)
               ;; Keeps track of the evaluations related to our
               ;; specification.
               (evaluation-ids '())
               ;; Keeps track of the build results related to our
               ;; specification.
               (build-results '()))
      (let* ((name (specification-name spec))
             (jobset-matches? (lambda (jobset)
                                (eq? (specification-name jobset)
                                     name)))
             (build-matches? (lambda (build)
                               (find (lambda (evaluation-id)
                                       (= (build-evaluation-id build)
                                          evaluation-id))
                                     evaluation-ids)))
             (updated-build-results (lambda (build)
                                      (filter (lambda (existing-build)
                                                ;; Remove builds that have
                                                ;; the same nix-name and a
                                                ;; lower evaluation-id.
                                                ;; Keep the rest.
                                                (not (and (string=? (build-nix-name existing-build)
                                                                    (build-nix-name build))
                                                          (< (build-evaluation-id existing-build)
                                                             (build-evaluation-id build)))))
                                              (cons build build-results)))))

        (match (get-message channel)
          (`(jobset-created ,timestamp ,jobset)
           (when (jobset-matches? jobset)
             (handler spec #:jobset-created #t))
           (loop spec evaluation-ids build-results))

          (`(jobset-updated ,timestamp ,updated-spec)
           (if (jobset-matches? updated-spec)
               (loop updated-spec evaluation-ids build-results)
               (loop spec evaluation-ids build-results)))

          (`(evaluation-started ,timestamp ,evaluation-id ,evaluated-spec)
           (when (jobset-matches? evaluated-spec)
             (handler spec #:evaluation-started evaluation-id))
           (loop spec evaluation-ids build-results))

          (`(evaluation-completed ,timestamp ,evaluation-id ,evaluated-spec ,status)
           (when (jobset-matches? evaluated-spec)
             (cond
              ((= status
                  (evaluation-status succeeded))
               (handler spec #:evaluation-succeeded evaluation-id)
               (loop spec (cons evaluation-id evaluation-ids) build-results))
              ((= status
                  (evaluation-status failed))
               (handler spec #:evaluation-failed evaluation-id)
               (loop spec evaluation-ids build-results))
              (#t
               (log-debug "unexpected status ~a for evaluation ~a"
                          status evaluation-id)
               (loop spec evaluation-ids build-results))))
           (loop spec evaluation-ids build-results))

          (`(build-status-changed ,timestamp ,build)
           (let* ((evaluation-id (build-evaluation-id build))
                  (build-results (if (build-matches? build)
                                     (updated-build-results build)
                                     build-results))
                  (summaries (map db-get-evaluation-summary
                                  evaluation-ids))
                  (pending-builds (reduce + 0 (map evaluation-summary-scheduled
                                                   summaries))))
             (when (and (build-matches? build) ; Only send results for the
                                               ; last build of the evaluation.
                        (= 0 pending-builds))
               (handler spec #:build-results build-results))
             (loop spec evaluation-ids build-results)))
          ((tag (? time?) _ ...)
           ;; Since potentially many instances of this service ignore
           ;; messages with this tag (e.g., 'jobset-registered'), do not
           ;; flood logs.
           (log-debug "ignoring incoming notification of type '~a'" tag)
           (loop spec evaluation-ids build-results))
          (message
           (log-warning "ignoring malformed notification: ~s" message)
           (loop spec evaluation-ids build-results)))))))

(define (spawn-forge-notification-service spec)
  "Spawn a forge notification actor that communicates Cuirass events to external
forges."
  (let* ((channel (make-channel))
         (properties (specification-properties spec))
         (forge-type (assoc-ref properties 'forge-type)))
    (if (assoc-ref %forge-notification-handlers forge-type)
        (begin
          (log-info "spawning forge notif for ~a" (specification-name spec))
          (spawn-fiber (forge-notification-service channel spec))
          channel)
        (begin
          ;; Don't start the fiber when the forge type is not supported.
          (log-info "forge type ~a not implemented in forge-notification-service (spec ~a), not starting the forge-notification-service"
                    forge-type (specification-name spec))
          #f))))
