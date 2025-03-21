;;; shepherd.scm -- Shepherd configuration to run Cuirass.
;;; Copyright © 2025 Ludovic Courtès <ludo@gnu.org>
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

(use-modules (ice-9 popen)
             (ice-9 textual-ports))

(define %state-directory
  ;; State directory as set up in './pre-inst-env'.
  "/tmp/cuirass-tests/var/run")

(define %socket-directory
  (in-vicinity %state-directory "cuirass"))

(define (cuirass-endpoint name)
  (endpoint (make-socket-address AF_UNIX
                                 (in-vicinity %socket-directory name))
            #:name name
            #:socket-directory-permissions #o700))

(define %top-directory
  (let ((this (assoc-ref (current-source-location) 'filename)))
    (in-vicinity (dirname this) "..")))

(define %postgresql-directory
  (mkdtemp "/tmp/cuirass-pgsql-XXXXXX"))

(default-environment-variables
  (append '("CUIRASS_LOGGING_LEVEL=debug"
            "COLUMNS=200")
          (default-environment-variables)))

(register-services
 (list (service '(postgresql)
                #:start (lambda ()
                          (let* ((port (open-pipe*
                                        OPEN_READ
                                        "pg_tmp" "-w" "0"
                                        "-d" %postgresql-directory))
                                 (str (get-string-all port)))
                            (unless (zero? (close-pipe port))
                              (error "failed to start ephemeral database server"))
                            (format #t "postgresql directory: ~a~%"
                                    %postgresql-directory)
                            str))
                #:stop (lambda (_)
                         (system* "pg_tmp" "stop" "-d" %postgresql-directory)
                         #f))
       (service '(cuirass)
                #:requirement '(postgresql)
                #:start (lambda* (#:optional (spec "examples/random.scm"))
                          (define database
                            (service-running-value
                             (lookup-service 'postgresql)))

                          ((make-systemd-constructor
                            `("./pre-inst-env" "cuirass" "register"
                              "-S" ,spec
                              ,(string-append "--database=" database)
                              "--build-remote")
                            (list (cuirass-endpoint "bridge")
                                  (cuirass-endpoint "remote-builds"))
                            #:log-file "/tmp/cuirass.log"
                            #:directory %top-directory)))
                #:stop (make-systemd-destructor)
                #:respawn? #t)
       (service '(cuirass-web)
                #:requirement '(cuirass postgresql)
                #:start (lambda ()
                          (define database
                            (service-running-value
                             (lookup-service 'postgresql)))

                          ((make-forkexec-constructor
                            `("./pre-inst-env" "cuirass" "web"
                              ,(string-append "--database=" database))
                            #:directory %top-directory)))
                #:stop (make-kill-destructor)
                #:respawn? #t)
       (service '(cuirass-remote-server)
                #:requirement '(cuirass postgresql)
                #:start (lambda ()
                          (define database
                            (service-running-value
                             (lookup-service 'postgresql)))

                          ((make-forkexec-constructor
                            `("./pre-inst-env" "cuirass" "remote-server"
                              ,(string-append "--database=" database)
                              "--public-key=tests/signing-key.pub"
                              "--private-key=tests/signing-key.sec")
                            #:directory %top-directory)))
                #:stop (make-kill-destructor)
                #:respawn? #t)
       (service '(cuirass-remote-worker)
                #:requirement '(cuirass-remote-server postgresql)
                #:start (make-forkexec-constructor
                         '("./pre-inst-env" "cuirass" "remote-worker"
                           "-w" "2"
                           "--public-key=tests/signing-key.pub"
                           "--private-key=tests/signing-key.sec")
                         #:directory %top-directory)
                #:stop (make-kill-destructor)
                #:respawn? #t)
       (service '(cuirass-full)
                #:requirement '(cuirass-remote-server
                                cuirass-remote-worker
                                cuirass-web
                                cuirass)
                #:start (const #t)
                #:stop (const #f))))

(perform-service-action root-service 'daemonize)
