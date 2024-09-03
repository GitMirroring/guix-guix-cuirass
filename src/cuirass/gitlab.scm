;;;; gitlab.scm -- Gitlab JSON mappings
;;; Copyright © 2024 Romain Garbage <guix-devel@rgarbage.fr>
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

(define-module (cuirass gitlab)
  #:use-module (cuirass specification)
  #:use-module (json)
  #:use-module (guix channels)
  #:use-module (ice-9 match)
  #:export (gitlab-event
            gitlab-event-type
            gitlab-event-project
            gitlab-event-value
            json->gitlab-event

            gitlab-project
            gitlab-project-name
            json->gitlab-project

            gitlab-merge-request
            gitlab-merge-request-action
            gitlab-merge-request-project-name
            gitlab-merge-request-cuirass-options
            json->gitlab-merge-request
            gitlab-merge-request->specification))

;;; Commentary:
;;;
;;; This module implements a subset of the GitLab Webhook API described at
;;; <https://docs.gitlab.com/ee/user/project/integrations/webhook_events.html>.
;;;
;;; Code:

(define-json-mapping <gitlab-source>
  make-gitlab-source
  gitlab-source?
  json->gitlab-source
  (repo-url gitlab-source-repo-url "git_http_url")
  (name     gitlab-source-name "name"
            string->symbol))

(define-json-mapping <gitlab-project>
  make-gitlab-project
  gitlab-project?
  json->gitlab-project
  (name    gitlab-project-name "name"
           string->symbol))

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

(define-json-mapping <gitlab-merge-request>
  make-gitlab-merge-request
  gitlab-merge-request?
  json->gitlab-merge-request
  (action          gitlab-merge-request-action "action")
  (source-branch   gitlab-merge-request-source-branch "source_branch")
  (source          gitlab-merge-request-source "source"
                   json->gitlab-source)
  (id              gitlab-merge-request-id "iid")
  (cuirass-options gitlab-merge-request-cuirass-options "cuirass"
                   (lambda (v)
                     (if (unspecified? v)
                         #f
                         (json->jobset-options v)))))

(define-json-mapping <gitlab-event>
  make-gitlab-event
  gitlab-event?
  json->gitlab-event
  (type  gitlab-event-type "event_type"
         (lambda (v)
           (string->symbol
             (string-map (lambda (c)
                           (if (char=? c #\_)
                               #\-
                               c))
                         v))))
  (project  gitlab-event-project "project"
            json->gitlab-project)
  (value gitlab-event-value "object_attributes"
         (lambda (v)
           ;; FIXME: properly handle cases using field TYPE defined above.
           ;; This would need to use something like Guix's define-record-type*.
           (cond
            ((assoc-ref v "merge_status")
             (json->gitlab-merge-request v))
            (#t #f)))))

(define (gitlab-merge-request->specification merge-request project)
  "Returns a SPECIFICATION built out of a GITLAB-MERGE-REQUEST."
  (let* ((project-name (gitlab-project-name project))
         (source-branch (gitlab-merge-request-source-branch merge-request))
         (source-url (gitlab-source-repo-url
                      (gitlab-merge-request-source merge-request)))
         (id (gitlab-merge-request-id merge-request))
         (cuirass-options (gitlab-merge-request-cuirass-options merge-request))
         (name-prefix (if (and cuirass-options
                               (jobset-options-name-prefix cuirass-options))
                          (jobset-options-name-prefix cuirass-options)
                          'gitlab-merge-requests))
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
                     3600))
         (priority (if (and cuirass-options
                            (jobset-options-priority cuirass-options))
                       (jobset-options-priority cuirass-options)
                       1))
         (systems (if (and cuirass-options
                           (jobset-options-systems cuirass-options))
                      (jobset-options-systems cuirass-options)
                      (list "x86_64-linux"))))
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
     (systems systems))))
