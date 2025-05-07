;;; forgejo.scm -- Forgejo JSON mappings
;;; Copyright © 2024, 2025 Romain Garbage <romain.garbage@inria.fr>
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

(define-module (cuirass forges forgejo)
  #:use-module (cuirass database)
  #:use-module (cuirass forges)
  #:use-module (cuirass logging)
  #:use-module (cuirass parameters)
  #:use-module (cuirass specification)
  #:use-module (json)
  #:use-module (web client)
  #:use-module (web http)
  #:use-module (web response)
  #:use-module (web uri)
  #:use-module (guix base64)
  #:use-module (guix channels)
  #:use-module (ice-9 iconv)
  #:use-module (ice-9 match)
  #:use-module (rnrs bytevectors)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-8)
  #:use-module (srfi srfi-34)
  #:use-module (srfi srfi-35)
  #:use-module (srfi srfi-71)
  #:export (forgejo-pull-request-event-pull-request
            forgejo-pull-request-event-action
            json->forgejo-pull-request-event

            forgejo-repository-name
            forgejo-repository-url

            json->forgejo-pull-request

            forgejo-pull-request->specification

            update-forgejo-pull-request
            update-forgejo-pull-request-from-spec

            forgejo-handle-notification

            ;; Used in tests.
            forgejo-request
            %forgejo-port
            %forgejo-scheme
            api-build-endpoint
            forgejo-api-pull-request-get
            forgejo-api-pull-request-update))

;;; Commentary:
;;;
;;; This module implements a subset of the Forgejo Webhook API described at
;;; <https://forgejo.org/docs/latest/user/webhooks/> and a subset of the REST
;;; API described at <https://codeberg.org/api/swagger>.
;;;
;;; Code:

;; This declares a specific header for internal consumption, specifically when
;; generating requests during tests.
(declare-opaque-header! "X-Forgejo-Event")

(define-json-mapping <forgejo-owner>
  make-forgejo-owner
  forgejo-owner?
  json->forgejo-owner
  (login forgejo-owner-login))

(define-json-mapping <forgejo-repository>
  make-forgejo-repository
  forgejo-repository?
  json->forgejo-repository
  (name      forgejo-repository-name "name"
             string->symbol)
  (namespace forgejo-repository-namespace "full_name")
  (url       forgejo-repository-url "clone_url")
  (home-page forgejo-repository-home-page "html_url")
  (owner     forgejo-repository-owner "owner"
             json->forgejo-owner))

;; This maps to the top level JSON object.
(define-json-mapping <forgejo-pull-request-event>
  make-forgejo-pull-request-event
  forgejo-pull-request-event?
  json->forgejo-pull-request-event
  (action       forgejo-pull-request-event-action "action"
                string->symbol)
  (pull-request forgejo-pull-request-event-pull-request "pull_request"
                json->forgejo-pull-request))

(define-json-mapping <forgejo-pull-request>
  make-forgejo-pull-request
  forgejo-pull-request?
  json->forgejo-pull-request
  (number  forgejo-pull-request-number "number")
  (url     forgejo-pull-request-url)
  (base    forgejo-pull-request-base "base"
           json->forgejo-repository-reference)
  (head    forgejo-pull-request-head "head"
           json->forgejo-repository-reference)
  (draft?  forgejo-pull-request-draft? "draft")
  (body    forgejo-pull-request-body))

;; This mapping is used to define various JSON objects such as "base" or
;; "head".
(define-json-mapping <forgejo-repository-reference>
  make-forgejo-repository-reference
  forgejo-repository-reference?
  json->forgejo-repository-reference
  (label      forgejo-repository-reference-label "label")
  (ref        forgejo-repository-reference-ref "ref")
  (sha        forgejo-repository-reference-sha "sha")
  (repository forgejo-repository-reference-repository "repo"
              json->forgejo-repository))

(define* (forgejo-pull-request->specification pull-request #:optional (cuirass-options #f))
  "Returns a SPECIFICATION built out of a FORGEJO-PULL-REQUEST."
  (let* ((source-repo-reference (forgejo-pull-request-head pull-request))
         (project-name (forgejo-repository-name
                        (forgejo-repository-reference-repository
                         (forgejo-pull-request-base pull-request))))
         (source-branch (forgejo-repository-reference-ref source-repo-reference))
         (source-url (forgejo-repository-url
                      (forgejo-repository-reference-repository source-repo-reference)))
         (id (forgejo-pull-request-number pull-request))
         (name-prefix (if (and cuirass-options
                               (jobset-options-name-prefix cuirass-options))
                          (jobset-options-name-prefix cuirass-options)
                          'forgejo-pull-requests))
         (spec-name (string->symbol
                     (format #f "~a-~a-~a-~a" name-prefix
                             project-name
                             source-branch
                             id)))
         (build (if (and cuirass-options
                         (jobset-options-build cuirass-options))
                    (jobset-options-build cuirass-options)
                    `(channels ,project-name)))
         (period (if (and cuirass-options
                          (jobset-options-period cuirass-options))
                     (jobset-options-period cuirass-options)
                     %default-jobset-options-period))
         (priority (if (and cuirass-options
                            (jobset-options-priority cuirass-options))
                       (jobset-options-priority cuirass-options)
                       %default-jobset-options-priority))
         (systems (if (and cuirass-options
                           (jobset-options-systems cuirass-options))
                      (jobset-options-systems cuirass-options)
                      %default-jobset-options-systems)))
    (specification
     (name spec-name)
     (build build)
     (channels
      (cons* (channel
              (name project-name)
              (url source-url)
              (branch source-branch))
             %default-channels))
     (priority priority)
     (period period)
     (systems systems)
     (is-active? (not (forgejo-pull-request-draft? pull-request)))
     (properties
      (let ((repository (forgejo-repository-reference-repository
                         (forgejo-pull-request-base pull-request))))
        `((forge-type . forgejo)
          (pull-request-url . ,(forgejo-pull-request-url pull-request))
          (pull-request-number . ,(forgejo-pull-request-number pull-request))
          (pull-request-target-repository-name
           . ,(forgejo-repository-name repository))
          (pull-request-target-repository-owner
           . ,(forgejo-owner-login
               (forgejo-repository-owner repository)))
          (pull-request-target-namespace
           . ,(forgejo-repository-namespace repository))
          (pull-request-target-repository-home-page
           . ,(forgejo-repository-home-page repository))))))))

;;; Error types for the Forgejo API.
(define-condition-type &forgejo-client-error &error
  forgejo-error?)

(define-condition-type &forgejo-invalid-response-error &forgejo-client-error
  forgejo-invalid-reponse-error?
  (headers  forgejo-invalid-response-headers))

(define-condition-type &forgejo-api-error &forgejo-client-error
  forgejo-api-error?
  (message forgejo-api-message))

;;; Parameterize port and scheme for tests.
(define %forgejo-port
  (make-parameter #f))

(define %forgejo-scheme
  (make-parameter 'https))

;;; Helper function for API requests.
(define* (forgejo-request server endpoint
                          #:key token
                          method
                          (body #f)     ; default value in http-request.
                          (headers '()))
  "Sends an TOKEN authenticated JSON request to SERVER at ENDPOINT using
METHOD. Returns the body of the response as a Guile object."
  (let* ((uri (build-uri (%forgejo-scheme)
                         #:host server
                         #:port (%forgejo-port)
                         #:path endpoint))
         (headers (append
                   headers
                   `((content-type . (application/json))
                     ;; The Auth Basic scheme needs a base64-encoded
                     ;; colon-separated user and token values. Forgejo doesn't
                     ;; seem to care for the user part but the colon seems to
                     ;; be necessary for the token value to get extracted.
                     (authorization . (basic . ,(base64-encode
                                                 (string->utf8
                                                  (string-append ":" token))))))))
         (response response-body (http-request uri
                                               #:method method
                                               #:headers headers
                                               #:body (scm->json-string body)))
         (charset (match (assoc-ref (response-headers response) 'content-type)
                    (('application/json ('charset . charset))
                     charset)
                    (content-type
                     (raise
                      (condition
                       (&forgejo-invalid-response-error
                        (headers (response-headers response))))))))
         (return-value (json-string->scm
                        (bytevector->string response-body charset))))
    (log-info "Forgejo request: ~a ~a -> ~a"
              method (uri->string uri) (response-code response))
    (unless (= 200 (response-code response))
      (log-error "Forgejo request failed: ~a ~a -> ~a"
                 method (uri->string uri) (response-code response))
      (log-debug "Forgejo request: response body '~s'" return-value))
    return-value))

;;;
;;; REST API
;;;
(define %forgejo-api-base-path "/api/v1")

;; Possible values of the State field of a Review object according to
;; modules/migration/review.go in Forgejo source code.
(define %forgejo-review-state '(PENDING APPROVED REQUEST_CHANGES COMMENT))

(define (forgejo-valid-review-state? state)
  "Returns TRUE if STATE is a valid ReviewState value according to Forgejo API,
FALSE otherwise."
  (->bool (member state %forgejo-review-state)))

;; PATHs are defined e.g. here: <https://codeberg.org/api/swagger>.
(define (api-build-endpoint path)
  "Returns an API endpoint built from PATH as defined in the documentation."
  (when (not (string-prefix? "/" path))
    (raise
     (condition
      (&forgejo-api-error
       (message "Provided path should start with /.")))))
  (string-append %forgejo-api-base-path path))

(define* (forgejo-api-pull-request-get server token #:key owner
                                                          repository
                                                          pull-request-index)
  "Returns the content of a pull request as a FORGEJO-PULL-REQUEST record."
  (json->forgejo-pull-request
   (forgejo-request server
                    (api-build-endpoint
                     (format #f "/repos/~a/~a/pulls/~a"
                             owner repository pull-request-index))
                    #:token token
                    #:method 'GET)))

(define* (forgejo-api-pull-request-update server token #:key owner
                                                             repository
                                                             pull-request-index
                                                             changes)
  "Updates the pull request with CHANGES, Guile code that can be converted to
JSON. Returns the content of the updated pull-request."
  (json->forgejo-pull-request
   (forgejo-request server
                    (api-build-endpoint
                     (format #f "/repos/~a/~a/pulls/~a"
                             owner repository pull-request-index))
                    #:token token
                    #:method 'PATCH
                    #:body changes)))

(define* (forgejo-api-pull-request-create-review server token
                                                 #:key owner
                                                       repository
                                                       pull-request-index
                                                       review-message
                                                       (review-state 'COMMENT))
  "Creates a pull request review for the pull request identified by
PULL-REQUEST-INDEX containing the message REVIEW-MESSAGE, a string, and the
status REVIEW-STATUS, a symbol that can be either 'COMMENT, 'APPROVED or
'REQUEST-CHANGES. Returns the review ID, a number."
  (unless (forgejo-valid-review-state? review-state)
    (raise
     (condition
      (&forgejo-api-error
       (message (format #f
                        "forgejo-api-pull-request-create-review: ~a is not a valid review state"
                        review-state))))))
  (let* ((body (scm->json-string `((body . ,review-message)
                                   (comments . ())
                                   (commit_id . "")
                                   (event . ,review-state))))
         (response (forgejo-request server
                                    (api-build-endpoint
                                     (format #f "/repos/~a/~a/pulls/~a/reviews"
                                             owner repository pull-request-index))
                                    #:token token
                                    #:method 'POST
                                    #:body body)))
    (assoc-ref response "id")))

;;; Extra helper procedures using the API.
(define* (update-forgejo-pull-request server token #:key owner
                                      repository
                                      pull-request-index
                                      content)
  "Update the content of the pull request PULL-REQUEST-INDEX with CONTENT, a
string. Returns the content of the updated pull-request body."
  (let* ((previous-body (forgejo-pull-request-body
                         (forgejo-api-pull-request-get server token
                                                       #:owner owner
                                                       #:repository repository
                                                       #:pull-request-index pull-request-index)))
         (new-body (string-append previous-body "\n" content))
         (updated-body (forgejo-pull-request-body
                        (forgejo-api-pull-request-update server token
                                                         #:owner owner
                                                         #:repository repository
                                                         #:pull-request-index pull-request-index
                                                         #:changes `((body . ,new-body))))))
    ;; Ensure new content is the same as expected content.
    (unless (string=? updated-body new-body)
      (raise
       (condition
        (&forgejo-api-error
         (message (format #f
                          "Content not modified as expected.~%Expected content:~%~a~%Actual content:~%~a~%"
                          new-body
                          updated-body))))))))

(define (update-forgejo-pull-request-from-spec spec content)
  "Given SPEC, a specification that was built using
FORGEJO-PULL-REQUEST->SPECIFICATION, update the pull-request body with
CONTENT, a string. Returns the content of the updated pull-request body."
  (let* ((properties (specification-properties spec))
         (url (string->uri
               (assoc-ref properties
                          'pull-request-url)))
         (server (uri-host url))
         (token (forge-get-token server
                                 (assoc-ref properties
                                            'pull-request-target-namespace)))
         (owner (assoc-ref properties
                           'pull-request-target-repository-owner))
         (repository (assoc-ref properties
                                'pull-request-target-repository-name))
         (pull-request-index (assoc-ref properties
                                        'pull-request-number)))
    (log-info "updating Forgejo pull request ~a of '~a/~a'"
              pull-request-index owner repository)
    (update-forgejo-pull-request server token
                                 #:owner owner
                                 #:repository repository
                                 #:pull-request-index pull-request-index
                                 #:content content)))

;;;
;;; Forgejo specific handler of the forge-notification-service agent.
;;;

(define* (forgejo-notification-in-pull-request-body spec
                                                    #:key
                                                    (jobset-created #f)
                                                    (evaluation-started #f)
                                                    (evaluation-succeeded #f)
                                                    (evaluation-failed #f)
                                                    (build-results #f))
  "Notify a Forgejo instance of a status change by editing the pull request main
message. SPEC is a specification record, JOBSET-CREATED is a boolean,
EVALUATION-STARTED, EVALUATION-SUCCEEDED and EVALUATION-FAILED are numbers and
BUILD-RESULTS is a list of build records."
  (log-info "preparing Forgejo notification for spec '~a'"
            (specification-name spec))

  (let* ((name (specification-name spec))
         (cuirass-url (%cuirass-url))
         (message (cond
                   (jobset-created
                    (format #f
                            "> Created Cuirass jobset [~a](~a/jobset/~a)."
                            name cuirass-url name))
                   (evaluation-started
                    (format #f
                            "> Started evaluation [~a](~a/eval/~a) of Cuirass jobset [~a](~a/jobset/~a)."
                            evaluation-started cuirass-url evaluation-started
                            name cuirass-url name))
                   (evaluation-succeeded
                    (format #f
                            "> Finished evaluation [~a](~a/eval/~a) of Cuirass jobset [~a](~a/jobset/~a)."
                            evaluation-succeeded cuirass-url evaluation-succeeded
                            name cuirass-url name))
                   (evaluation-failed
                    (format #f
                            "> Evaluation [~a](~a/eval/~a) of Cuirass jobset [~a](~a/jobset/~a) failed."
                            evaluation-failed cuirass-url evaluation-failed
                            name cuirass-url name))
                   (build-results
                    (let* ((evaluation-id (apply max
                                                 (filter-map build-evaluation-id
                                                             build-results)))
                           (header
                            (format #f "> Results for evaluation [~a](~a/eval/~a) of Cuirass jobset [~a](~a/jobset/~a):~%"
                                    evaluation-id cuirass-url evaluation-id
                                    name cuirass-url name))
                           (succeeded-builds (filter-map (lambda (build)
                                                           (and (= (build-status succeeded)
                                                                   (build-current-status build))
                                                                (build-nix-name build)))
                                                         build-results))
                           (failed-builds (filter-map (lambda (build)
                                                        (and (build-failure?
                                                              (build-current-status build))
                                                             (build-nix-name build)))
                                                      build-results))
                           (successes (if (null? succeeded-builds)
                                          ""
                                          (format #f "> Successfully build ~a package(s): ~a~%"
                                                  (length succeeded-builds)
                                                  (string-join succeeded-builds ", "))))
                           (failures (if (null? failed-builds)
                                         ""
                                         (format #f "> Failed build ~a package(s): ~a~%"
                                                 (length failed-builds)
                                                 (string-join failed-builds ", ")))))
                      (string-append header successes failures)))
                   (#t #f))))
    (log-debug "prepared Forgejo notification for spec '~a': ~a"
               (specification-name spec) message)
    ;; XXX: Raise an error when no message has been generated?
    (when message
      (update-forgejo-pull-request-from-spec spec message))))

(define* (forgejo-notification-create-review spec
                                             #:key
                                             (jobset-created #f)
                                             (evaluation-started #f)
                                             (evaluation-succeeded #f)
                                             (evaluation-failed #f)
                                             (build-results #f))
  "Notify a Forgejo instance of a status change by creating a new review message.
SPEC is a specification record, JOBSET-CREATED is a boolean,
EVALUATION-STARTED, EVALUATION-SUCCEEDED and EVALUATION-FAILED are numbers and
BUILD-RESULTS is a list of build records."
  (log-info "preparing Forgejo notification for spec '~a'"
            (specification-name spec))

  (define (succeeded-builds build-results)
    (filter-map (lambda (build)
                  (and (= (build-status succeeded)
                          (build-current-status build))
                       (build-nix-name build)))
                build-results))
  (define (failed-builds build-results)
    (filter-map (lambda (build)
                  (and (build-failure?
                        (build-current-status build))
                       (build-nix-name build)))
                build-results))

  (let* ((name (specification-name spec))
         (cuirass-url (%cuirass-url))
         (message (cond
                   (jobset-created
                    (log-debug "forgejo-notification-create-review: ignoring jobset-created event")
                    #f)
                   (evaluation-started
                    (log-debug "forgejo-notification-create-review: ignoring evaluation-started event")
                    #f)
                   (evaluation-succeeded
                    (log-debug "forgejo-notification-create-review: ignoring evaluation-succeeded event")
                    #f)
                   (evaluation-failed
                    (format #f
                            "> Evaluation [~a](~a/eval/~a) of Cuirass jobset [~a](~a/jobset/~a) failed."
                            evaluation-failed cuirass-url evaluation-failed
                            name cuirass-url name))
                   (build-results
                    (let* ((evaluation-id (apply max
                                                 (filter-map build-evaluation-id
                                                             build-results)))
                           (header
                            (format #f "> Results for evaluation [~a](~a/eval/~a) of Cuirass jobset [~a](~a/jobset/~a):~%"
                                    evaluation-id cuirass-url evaluation-id
                                    name cuirass-url name))
                           (succeeded-builds (succeeded-builds build-results))
                           (successes (if (null? succeeded-builds)
                                          ""
                                          (format #f "> Successfully build ~a package(s): ~a~%"
                                                  (length succeeded-builds)
                                                  (string-join succeeded-builds ", "))))
                           (failed-builds (failed-builds build-results))
                           (failures (if (null? failed-builds)
                                         ""
                                         (format #f "> Failed build ~a package(s): ~a~%"
                                                 (length failed-builds)
                                                 (string-join failed-builds ", ")))))
                      (string-append header successes failures)))
                   (#t #f)))
         (review-state (if (or evaluation-failed
                               (and=> build-results
                                      (compose not null? failed-builds)))
                           'REQUEST_CHANGES
                           'APPROVED)))
    ;; XXX: Raise an error when no message has been generated?
    (when message
      (log-debug "prepared Forgejo notification for spec '~a': ~a (review state ~a)"
                 (specification-name spec) message review-state)
      (let* ((properties (specification-properties spec))
             (url (string->uri
                   (assoc-ref properties
                              'pull-request-url)))
             (server (uri-host url))
             (token (forge-get-token server
                                     (assoc-ref properties
                                                'pull-request-target-namespace)))
             (owner (assoc-ref properties
                               'pull-request-target-repository-owner))
             (repository (assoc-ref properties
                                    'pull-request-target-repository-name))
             (pull-request-index (assoc-ref properties
                                            'pull-request-number)))
        (forgejo-api-pull-request-create-review server token
                                                #:owner owner
                                                #:repository repository
                                                #:pull-request-index pull-request-index
                                                #:review-message message
                                                #:review-state review-state)))))

(define* (forgejo-handle-notification spec
                                      #:key
                                      (jobset-created #f)
                                      (evaluation-started #f)
                                      (evaluation-succeeded #f)
                                      (evaluation-failed #f)
                                      (build-results #f))
  "Send notifications to a Forgejo instance. SPEC is a specification record,
JOBSET-CREATED is a boolean, EVALUATION-STARTED, EVALUATION-SUCCEEDED and
EVALUATION-FAILED are numbers and BUILD-RESULTS is a list of build records."
  (match (%forgejo-notification-type)
    ('update-pull-request-body
     (forgejo-notification-in-pull-request-body spec
                                                #:jobset-created jobset-created
                                                #:evaluation-started evaluation-started
                                                #:evaluation-succeeded evaluation-succeeded
                                                #:evaluation-failed evaluation-failed
                                                #:build-results build-results))
    ('create-review
     (forgejo-notification-create-review spec
                                         #:jobset-created jobset-created
                                         #:evaluation-started evaluation-started
                                         #:evaluation-succeeded evaluation-succeeded
                                         #:evaluation-failed evaluation-failed
                                         #:build-results build-results))
    (type
     (log-error "forgejo-handle-notification: unsupported notification type ~a"
                type))))
