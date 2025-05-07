;;; forgejo.scm -- tests for (cuirass forges forgejo) module
;;; Copyright © 2024-2025 Romain GARBAGE <romain.garbage@inria.fr>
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

(use-modules (cuirass forges)
             (cuirass forges forgejo)
             (cuirass specification)
             (cuirass tests http)
             (cuirass utils)
             (cuirass tests common)
             (guix channels)
             (json)
             (fibers)
             (squee)
             (web uri)
             (web client)
             (web response)
             (rnrs bytevectors)
             (srfi srfi-1)
             (srfi srfi-34)
             (srfi srfi-64)
             (ice-9 threads)
             (ice-9 match))

(define default-pull-request-event-json
  "{
    \"action\": \"opened\",
    \"pull_request\": {
      \"number\": 1,
      \"state\": \"open\",
      \"draft\": false,
      \"url\": \"https://forgejo.instance.test/base-repo/pulls/1\",
      \"body\": \"Some content.\",
      \"base\": {
        \"label\": \"base-label\",
        \"ref\": \"base-branch\",
        \"sha\": \"666af40e8a059fa05c7048a7ac4f2eccbbd0183b\",
        \"repo\": {
          \"owner\": {
            \"login\": \"project-owner\"
          },
          \"name\": \"project-name\",
          \"full_name\": \"base-repo/project-name\",
          \"clone_url\": \"https://forgejo.instance.test/base-repo/project-name.git\",
          \"html_url\": \"https://forgejo.instance.test/base-repo/project-name\"
        }
      },
      \"head\": {
        \"label\": \"test-label\",
        \"ref\": \"test-branch\",
        \"sha\": \"582af40e8a059fa05c7048a7ac4f2eccbbd0183b\",
        \"repo\": {
          \"owner\": {
            \"login\": \"fork-owner\"
          },
          \"name\": \"fork-name\",
          \"full_name\": \"fork-owner/fork-name\",
          \"clone_url\": \"https://forgejo.instance.test/source-repo/fork-name.git\",
          \"html_url\": \"https://forgejo.instance.test/source-repo/fork-name\"
        }
      }
    }
  }")

(test-assert "forgejo-pull-request->specification: default-json"
  (specifications=?
   (let ((event (json->forgejo-pull-request-event default-pull-request-event-json)))
     (forgejo-pull-request->specification
      (forgejo-pull-request-event-pull-request event)))
   (specification
    (name 'forgejo-pull-requests-project-name-test-branch-1)
    (build '(channels . (project-name)))
    (channels
     (cons* (channel
             (name 'project-name)
             (url "https://forgejo.instance.test/source-repo/fork-name.git")
             (branch "test-branch"))
            %default-channels))
    (priority %default-jobset-options-priority)
    (period %default-jobset-options-period)
    (systems %default-jobset-options-systems)
    (properties '((forge-type . forgejo)
                  (pull-request-url . "https://forgejo.instance.test/base-repo/pulls/1")
                  (pull-request-number . 1)
                  (pull-request-target-repository-name . project-name)
                  (pull-request-target-repository-owner . "project-owner")
                  (pull-request-target-namespace . "base-repo/project-name")
                  (pull-request-target-repository-home-page . "https://forgejo.instance.test/base-repo/project-name"))))))

(define default-pull-request-json
  "{
    \"number\": 1,
    \"state\": \"open\",
    \"url\": \"https://forgejo.instance.test/base-repo/pulls/1\",
    \"body\": \"Some content.\",
    \"draft\": false,
    \"base\": {
      \"label\": \"base-label\",
      \"ref\": \"base-branch\",
      \"sha\": \"666af40e8a059fa05c7048a7ac4f2eccbbd0183b\",
      \"repo\": {
        \"owner\": {
          \"login\": \"project-owner\"
        },
        \"name\": \"project-name\",
        \"full_name\": \"base-repo/project-name\",
        \"clone_url\": \"https://forgejo.instance.test/base-repo/project-name.git\",
        \"html_url\": \"https://forgejo.instance.test/base-repo/project-name\"
      }
    },
    \"head\": {
      \"label\": \"test-label\",
      \"ref\": \"test-branch\",
      \"sha\": \"582af40e8a059fa05c7048a7ac4f2eccbbd0183b\",
      \"repo\": {
        \"owner\": {
          \"login\": \"fork-owner\"
        },
        \"name\": \"fork-name\",
        \"full_name\": \"fork-owner/fork-name\",
        \"clone_url\": \"https://forgejo.instance.test/source-repo/fork-name.git\",
        \"html_url\": \"https://forgejo.instance.test/source-repo/fork-name\"
      }
    }
  }")

;; This test actually checks that whatever JSON value returned by the server
;; will be parsed and returned as a Scheme representation by forgejo-request.
(test-equal "forgejo-request: return value"
  (json-string->scm default-pull-request-json)
  (with-http-server `((,(build-response
                        #:code 200
                        #:reason-phrase "OK"
                        #:headers '((content-type . (application/json  (charset . "utf-8"))))) ,default-pull-request-json))
    (let* ((url (string->uri (%local-url)))
           (hostname (uri-host url))
           (scheme (uri-scheme url))
           (port (uri-port url)))
      (parameterize ((%forge-token-directory "/tmp")
                     (%forgejo-port port)
                     (%forgejo-scheme scheme))
        (forgejo-request hostname "/"
                         #:token "token"
                         #:method 'GET)))))

(test-equal "api-build-endpoint: valid path"
  "/api/v1/pulls/1"
  (api-build-endpoint "/pulls/1"))

(test-assert "api-build-endpoint: invalid path"
  (guard (c (#t
             c))
    (api-build-endpoint "pulls/1")
    ;; Assert false since it should return an error.
    #f))

(define updated-body-pull-request-json
  "{
    \"number\": 1,
    \"state\": \"open\",
    \"url\": \"https://forgejo.instance.test/base-repo/pulls/1\",
    \"draft\": false,
    \"body\": \"Some content.\\nNew content.\",
    \"base\": {
      \"label\": \"base-label\",
      \"ref\": \"base-branch\",
      \"sha\": \"666af40e8a059fa05c7048a7ac4f2eccbbd0183b\",
      \"repo\": {
        \"owner\": {
          \"login\": \"project-owner\"
        },
        \"name\": \"project-name\",
        \"full_name\": \"base-repo/project-name\",
        \"clone_url\": \"https://forgejo.instance.test/base-repo/project-name.git\",
        \"html_url\": \"https://forgejo.instance.test/base-repo/project-name\"
      }
    },
    \"head\": {
      \"label\": \"test-label\",
      \"ref\": \"test-branch\",
      \"sha\": \"582af40e8a059fa05c7048a7ac4f2eccbbd0183b\",
      \"repo\": {
        \"owner\": {
          \"login\": \"pr-owner\"
        },
        \"name\": \"fork-name\",
        \"full_name\": \"source-repo/fork-name\",
        \"clone_url\": \"https://forgejo.instance.test/source-repo/fork-name.git\",
        \"html_url\": \"https://forgejo.instance.test/source-repo/fork-name\"
      }
    }
  }")

(test-assert "update-forgejo-pull-request: content not updated by server"
  (let ((default-response
          (build-response
           #:code 200
           #:reason-phrase "OK"
           #:headers '((content-type . (application/json  (charset . "utf-8")))))))
    (with-http-server `((,default-response ,default-pull-request-json)
                        (,default-response ,default-pull-request-json))
                      (let* ((url (string->uri (%local-url)))
                             (hostname (uri-host url))
                             (scheme (uri-scheme url))
                             (port (uri-port url)))
                        (parameterize ((%forge-token-directory "/tmp")
                                       (%forgejo-port port)
                                       (%forgejo-scheme scheme))
                          (guard (c (#t
                                     c))
                            (update-forgejo-pull-request hostname "token"
                                                         #:owner "owner"
                                                         #:repository "repository"
                                                         #:pull-request-index 1
                                                         #:content "New content.")
                            #f))))))

(test-assert "update-forgejo-pull-request: content properly updated by server"
  (let ((default-response
          (build-response
           #:code 200
           #:reason-phrase "OK"
           #:headers '((content-type . (application/json  (charset . "utf-8")))))))
    (with-http-server `((,default-response ,default-pull-request-json)
                        (,default-response ,updated-body-pull-request-json))
                      (let* ((url (string->uri (%local-url)))
                             (hostname (uri-host url))
                             (scheme (uri-scheme url))
                             (port (uri-port url)))
                        (parameterize ((%forge-token-directory "/tmp")
                                       (%forgejo-port port)
                                       (%forgejo-scheme scheme))
                          (update-forgejo-pull-request hostname "token"
                                                       #:owner "owner"
                                                       #:repository "repository"
                                                       #:pull-request-index 1
                                                       #:content "New content."))))))

(test-equal "forgejo-handle-notification"
  #f
  (let ((default-response
          (build-response
           #:code 200
           #:reason-phrase "OK"
           #:headers '((content-type . (application/json  (charset . "utf-8")))))))
    (with-http-server `((,default-response ,default-pull-request-json)
                        (,default-response ,updated-body-pull-request-json))
                      (let* ((url (string->uri (%local-url)))
                             (hostname (uri-host url))
                             (scheme (uri-scheme url))
                             (port (uri-port url)))
                        (parameterize ((%forge-token-directory "/tmp")
                                       (%forgejo-port port)
                                       (%forgejo-scheme scheme))
                          (forgejo-handle-notification ))))))
