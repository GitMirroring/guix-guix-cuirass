;;; base.scm -- Cuirass base module
;;; Copyright © 2016-2019, 2022-2025 Ludovic Courtès <ludo@gnu.org>
;;; Copyright © 2016, 2017 Mathieu Lirzin <mthl@gnu.org>
;;; Copyright © 2017, 2020, 2021 Mathieu Othacehe <othacehe@gnu.org>
;;; Copyright © 2017 Ricardo Wurmus <rekado@elephly.net>
;;; Copyright © 2018 Clément Lassieur <clement@lassieur.org>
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

(define-module (cuirass base)
  #:use-module (fibers)
  #:use-module (fibers channels)
  #:use-module (cuirass logging)
  #:use-module (cuirass database)
  #:use-module (cuirass forges notification)
  #:autoload   (cuirass metrics) (db-remove-specification-metrics)
  #:use-module (cuirass remote)
  #:use-module (cuirass specification)
  #:use-module (cuirass store)
  #:use-module (cuirass utils)
  #:use-module ((cuirass config) #:select (%localstatedir))
  #:use-module (gnu packages)
  #:use-module (guix build utils)
  #:use-module (guix channels)
  #:use-module (guix derivations)
  #:use-module ((guix store) #:hide (build))
  #:use-module (guix ui)
  #:use-module (guix git)
  #:autoload   (guix build syscalls) (set-thread-name)
  #:use-module (zlib)
  #:use-module (git)
  #:use-module (ice-9 atomic)
  #:use-module (ice-9 binary-ports)
  #:use-module (ice-9 control)
  #:use-module (ice-9 format)
  #:use-module (ice-9 match)
  #:use-module (ice-9 popen)
  #:use-module (ice-9 ports internal)
  #:use-module (ice-9 regex)
  #:use-module (ice-9 ftw)
  #:autoload   (ice-9 threads) (current-processor-count)
  #:use-module (ice-9 vlist)
  #:use-module (srfi srfi-1)
  #:use-module (srfi srfi-19)
  #:use-module (srfi srfi-26)
  #:use-module (srfi srfi-34)
  #:use-module (srfi srfi-35)
  #:use-module (srfi srfi-71)
  #:use-module (rnrs bytevectors)
  #:export (;; Procedures.
            call-with-time-display
            read-parameters
            evaluate
            set-build-successful!
            clear-build-queue
            cancel-old-builds
            restart-builds
            prepare-git

            spawn-local-builder
            spawn-remote-builder
            spawn-channel-update-service
            spawn-jobset-evaluator
            spawn-event-log-service
            spawn-jobset-registry
            spawn-gc-root-cleaner
            spawn-build-maintainer
            spawn-build-queue-cleaner
            spawn-database-cleaner

            lookup-jobset
            register-jobset
            update-jobset
            remove-jobset

            evaluation-log-file
            latest-checkouts

            ;; Parameters.
            %bridge-socket-file-name
            open-bridge-connection
            %remote-server-socket-file-name
            %package-cachedir
            %fallback?))

;;; Commentary:
;;;
;;; This file splits continuous integration activity among several "actors",
;;; currently all running inside the 'cuirass register' process.  Actors are
;;; implemented as fibers that serve requests received as messages on their
;;; channel.  The main actors are the following:
;;;
;;;  - The "channel updater" is responsible for updating Git checkouts for
;;;    channels.  There's a single instance of this actor; it limits
;;;    concurrent Git updates.
;;;
;;;  - The "evaluator" spawns evaluations of jobsets for the given channel
;;;    instances, again limiting the number of concurrent evaluations.
;;;
;;;  - The "builder" spawns derivation builds.  There are currently two
;;;    implementations: the local builder sends build requests to the local
;;;    'guix-daemon' process, while the remote build delegates builds to
;;;    'cuirass remote-server'.
;;;
;;;  - The "event-log" agent receives events from the different agents. It
;;;    also dispatches these events to the agents which subscribed to event
;;;    notification.
;;;
;;;  - Each jobset has an associated "monitor"; it requests channel updates,
;;;    evaluations, and builds to the actors above.  It also receives requests
;;;    such as evaluation triggers that can come, for example, from the
;;;    /jobset/NAME/hook/evaluate HTTP endpoint.
;;;
;;;  - Each jobset might also be associated with a "forge notifier", started by
;;;    the "monitor": when applicable, it is responsible for communicating with
;;;    external forges using the correspondent API.
;;;
;;;  - The "jobset" registry is a directory that maps jobset names to their
;;;    monitor.
;;;
;;; Code:

(define %fallback?
  ;; Define whether to fall back to building when the substituter fails.
  (make-parameter #f))

(define %package-cachedir
  ;; Define to location of cache directory of this package.
  (make-parameter (or (getenv "CUIRASS_CACHEDIR")
                      (string-append (or (getenv "HOME") ".")
                                     "/.cache/cuirass"))
    (lambda (val)
      (if (string? val)
          val
          (scm-error 'wrong-type-arg
                     "%package-cachedir" "Not a string: ~S" (list #f) #f)))))

(define (report-git-error error)
  "Report the given Guile-Git error."
  (format (current-error-port)
          "Git error: ~a~%" (git-error-message error)))

(define-syntax-rule (with-git-error-handling body ...)
  (catch 'git-error
    (lambda ()
      body ...)
    (lambda (key err)
      (report-git-error err))))

(define-condition-type &evaluation-error &error
  evaluation-error?
  (name evaluation-error-spec-name)
  (id   evaluation-error-id))

(define %cuirass-state-directory
  ;; Directory where state files are stored, usually "/var".
  (make-parameter (or (getenv "CUIRASS_STATE_DIRECTORY")
                      %localstatedir)))

(define %cuirass-run-state-directory
  ;; Directory where state files with the same lifetime as the process are
  ;; stored, usually "/var/run".
  (make-parameter (or (getenv "CUIRASS_RUN_STATE_DIRECTORY")
                      (string-append (%cuirass-state-directory) "/run"))))

(define %bridge-socket-file-name
  ;; Socket 'cuirass register' listens to, allowing 'cuirass web' to connect
  ;; to it.
  (make-parameter (string-append (%cuirass-run-state-directory)
                                 "/cuirass/bridge")))

(define* (open-bridge-connection #:optional (file (%bridge-socket-file-name)))
  "Open a client connection to the \"bridge\" with 'cuirass register'; return the
socket."
  (let ((sock (socket AF_UNIX
                      (logior SOCK_STREAM SOCK_NONBLOCK SOCK_CLOEXEC)
                      0)))
    (connect sock AF_UNIX file)
    sock))

(define %remote-server-socket-file-name
  ;; Socket 'cuirass register' listens to, allowing 'cuirass remote-server' to
  ;; connect to it.
  (make-parameter (string-append (%cuirass-run-state-directory)
                                 "/cuirass/remote-builds")))


;;;
;;; Read parameters.
;;;

(define (read-parameters file)
  (let ((modules (make-user-module '((cuirass parameters)))))
    (load* file modules)))


;;;
;;; Building packages.
;;;

(define (shuffle-derivations drv)
  "Shuffle DRV, a list of derivation file names."
  ;; Our shuffling algorithm is simple: we sort by .drv file name.  :-)
  (sort drv string<?))

(define* (set-build-successful! drv)
  "Update the build status of DRV as successful and register any eventual
build products."
  (let* ((build (db-get-build drv))
         (spec  (and build
                     (db-get-specification
                      (build-specification-name build)))))
    (when (and spec build)
      (create-build-outputs build
                            (specification-build-outputs spec))))
  (db-update-build-status! drv (build-status succeeded)))

(define (update-build-statuses! store lst)
  "Update the build status of the derivations listed in LST, which have just
been passed to 'build-derivations' (meaning that we can assume that, if their
outputs are invalid, that they failed to build.)"
  (define (update! drv)
    (match (false-if-exception
            (derivation-path->output-paths drv))
      (((_ . outputs) ...)
       (if (any (cut valid-path? store <>) outputs)
           (set-build-successful! drv)
           (db-update-build-status! drv
                                    (if (log-file store drv)
                                        (build-status failed)
                                        (build-status failed-dependency)))))
      (else
       (db-update-build-status! drv (build-status failed)))))

  (for-each update! lst))

(define (exception-reporter . results)
  "Return an exception handler that reports the exception on the error port
and returns the values RESULTS."
  (lambda (key . args)
    (false-if-exception
     (let* ((stack (make-stack #t))
            (depth (stack-length stack))
            (frame (or (and (> depth 1) (stack-ref stack 1))
                       (and (> depth 0) (stack-ref stack 0)))))
       (print-exception (current-error-port) frame key args)
       (apply values results)))))

(define* (spawn-builds store drv event-log
                       #:key
                       (max-batch-size 200))
  "Build the derivations listed in DRV, updating the database as builds
complete.  Derivations are submitted in batches of at most MAX-BATCH-SIZE
items."
  ;; XXX: We want to pass 'build-derivations' as many derivations at once so
  ;; we benefit from as much parallelism as possible (we must be using
  ;; #:keep-going? #t).
  ;;
  ;; However, 'guix-daemon' currently doesn't scale well when doing a
  ;; 'build-derivations' RPC with a lot of derivations: first it parses each
  ;; .drv from disk (in LocalStore::buildPaths), then it locks each derivation
  ;; and tries to run it (in Worker::run), and *only then* does it start
  ;; listening the stdout/stderr of those builds.  As a consequence, we can
  ;; end up starting, say, 30 builds, and only start listening to their
  ;; stdout/stderr *minutes* later.  In the meantime, the build processes are
  ;; mostly likely stuck in write(1, …) or similar and we can reach build
  ;; timeouts of all sorts.
  ;;
  ;; This code works around it by submitting derivations in batches of at most
  ;; MAX-BATCH-SIZE.

  (define total (length drv))

  (set-build-options store
                     #:keep-going? #t
                     #:print-build-trace #t)
  (log-info "building ~a derivations in batches of ~a"
            total max-batch-size)

  ;; Shuffle DRV so that we don't build sequentially i686/x86_64/aarch64,
  ;; master/core-updates, etc., which would be suboptimal.
  (let loop ((drv   (shuffle-derivations drv))
             (count total))
    (if (zero? count)
        (log-info "done with ~a derivations" total)
        (let ((batch rest (if (> count max-batch-size)
                              (split-at drv max-batch-size)
                              (values drv '()))))
          (guard (c ((store-protocol-error? c)
                     (log-error "batch of builds (partially) failed: \
~a (status: ~a)"
                                (store-protocol-error-message c)
                                (store-protocol-error-status c))))
            (log-info "building batch of ~a derivations (~a/~a)"
                      max-batch-size (- total count) total)
            (let ((port finish (build-derivations& store batch)))
              (process-build-log port
                                 (lambda (event state)
                                   ;; Catch any errors so we can keep reading
                                   ;; from PORT and eventually close it.
                                   (catch #t
                                     (lambda ()
                                       (handle-build-event store event event-log))
                                     (exception-reporter state)))
                                 #t)
              (close-port port)
              (finish)))

          ;; Most of the time 'handle-build-event' will update the build
          ;; status of derivations.  However, it could be that some
          ;; derivations were built "behind our back", in which case
          ;; 'build-derivations' doesn't actually do anything and
          ;; 'handle-build-event' doesn't see any event.  Because of that,
          ;; adjust the database here.
          (update-build-statuses! store batch)

          (loop rest (max (- count max-batch-size) 0))))))

(define* (handle-build-event store event event-log)
  "Handle EVENT, a build event sexp as produced by 'build-event-output-port',
updating the database accordingly."
  (define (valid? file)
    ;; When builder output is turned off (build-verbosity = 1), we normally
    ;; only see valid derivation file names in EVENT.  To be on the safe side,
    ;; double-check that this is the case.
    (and (store-path? file)
         (string-suffix? ".drv" file)))

  (match event
    (('build-started drv _ ...)
     (if (valid? drv)
         (begin
           (log-info "build started: '~a'" drv)
           (db-update-build-status! drv (build-status started)
                                    #:log-file (log-file store drv)))
         (log-error "bogus build-started event for '~a'" drv)))
    (('build-remote drv host _ ...)
     (log-info "'~a' offloaded to '~a'" drv host)
     (db-update-build-worker! drv host))
    (('build-succeeded drv _ ...)
     (if (valid? drv)
         (begin
           (log-info "build succeeded: '~a'" drv)
           (set-build-successful! drv)
           (put-message event-log
                        `(new-event (derivation-built ,drv ,(build-status succeeded))))
           (register-gc-roots drv))
         (log-warning "bogus build-succeeded event for '~a'" drv)))
    (('build-failed drv _ ...)
     (if (valid? drv)
         (let ((ret (db-update-build-status! drv (build-status failed))))
           (log-info "build failed: '~a'" drv)
           (put-message event-log
                        `(new-event (derivation-built ,drv ,(build-status failed))))
           ret)
         (log-warning "bogus build-failed event for '~a'" drv)))
    (('substituter-started item _ ...)
     (log-debug "substituter started: '~a'" item))
    (('substituter-succeeded item _ ...)
     (log-debug "substituter succeeded: '~a'" item))
    (_
     (log-debug "build event: ~s" event))))

(define (clear-build-queue)
  "Reset the status of builds in the database that are marked as \"started\".
This procedure is meant to be called at startup."
  (log-info "marking stale builds as \"scheduled\"...")
  (db-clear-build-queue))

(define (restart-builds builder)
  "Restart builds whose status in the database is \"pending\" (scheduled or
started) by sending them to BUILDER."
  (with-store store
    (log-info "retrieving list of pending builds...")
    (let ((valid stale (partition (cut valid-path? store <>)
                                  (db-get-pending-derivations))))
      ;; We cannot restart builds listed in STALE, so mark them as canceled.
      (log-info "canceling ~a stale builds" (length stale))
      (for-each (lambda (drv)
                  (db-update-build-status! drv (build-status canceled)))
                stale)

      ;; Those in VALID can be restarted.  If some of them were built in the
      ;; meantime behind our back, that's fine: 'spawn-builds' will DTRT.
      (log-info "restarting ~a pending builds" (length valid))
      (put-message builder `(build ,valid)))))

(define (create-build-outputs build outputs)
  "Given BUILDS, a list of <build> records, save the build products described by
OUTPUTS, a list of <build-output> records."
  (define (build-has-products? job-regex)
    (let ((job-name (build-job-name build)))
      (string-match job-regex job-name)))

  (define* (find-product build build-output)
    (let* ((outputs (build-outputs build))
           (output (build-output-output build-output))
           (path (build-output-path build-output))
           (root (and=> (find (lambda (o)
                                (string=? (output-name o) output))
                              outputs)
                        output-item)))
      (and root
           (if (string=? path "")
               root
               (string-append root "/" path)))))

  (define (file-size file)
    (stat:size (stat file)))

  (for-each (lambda (build-output)
              (let ((file (and (build-has-products?
                                (build-output-job build-output))
                               (find-product build build-output))))
                (when (and file (file-exists? file))
                  (log-info "adding product '~a' of build ~a"
                            file (build-id build))
                  (catch 'system-error
                    (lambda ()
                      (register-gc-root file))
                    (lambda args
                      ;; This might be ENOENT, for instance because
                      ;; /var/guix/gcroots/profiles is missing, as is the case
                      ;; in build environments.
                      (log-warning
                       "failed to create GC root for '~a' (build '~a'): ~a"
                       file (build-nix-name build)
                       (strerror (system-error-errno args)))))
                  (db-add-build-product
                   (build-product
                    (build-id (build-id build))
                    (type (build-output-type build-output))
                    (file file)
                    (file-size (file-size file))
                    (checksum ""))))))            ;TODO: Implement it.
            outputs))

(define (local-builder channel event-log)
  (lambda ()
    (log-info "builds will be made via the local build daemon")
    (let loop ()
      (match (get-message channel)
        (`(build ,derivations)
         (spawn-fiber
          (lambda ()
            (with-store/non-blocking store
              (spawn-builds store derivations event-log)

              (let* ((results (filter-map (cut db-get-build <>) derivations))
                     (status (map build-current-status results))
                     (success (count (lambda (status)
                                       (= status (build-status succeeded)))
                                     status))
                     (outputs (append-map build-outputs results))
                     (outs (map output-item outputs))
                     (fail (- (length derivations) success)))

                (log-info "outputs:\n~a" (string-join outs "\n"))
                results))))))
      (loop))))

(define (spawn-local-builder event-log)
  "Spawn a build actor that executes the derivation build requests it receives
by handing them to the local build daemon. The build actor sends the build
status to the event log service through EVENT-LOG, a Fibers channel."
  (let ((channel (make-channel)))
    (spawn-fiber (local-builder channel event-log))
    channel))

(define (remote-builder-listener socket channel)
  "Spawn a server that accepts connections on SOCKET and forwards messages it
reads to CHANNEL."
  (define (serve-client client)
    (let loop ()
      (match (read client)
        ((? eof-object?)
         (log-info "terminating remote server client connection on EOF"))
        (message
         (put-message channel message)
         (loop)))))

  (lambda ()
    (let loop ()
      (match (accept socket (logior SOCK_NONBLOCK SOCK_CLOEXEC))
        ((connection . peer)
         (spawn-fiber (lambda ()
                        (log-info "remote builder accepted connection: ~s"
                                  connection)
                        (serve-client connection)))
         (loop))))))

(define (remote-builder channel socket event-log)
  "Spawn a remote builder that accepts messages on CHANNEL and receives
notifications from 'cuirass remote-server' over SOCKET. It also sends the log
events to the event log service using EVENT-LOG, a Fibers channel."
  (lambda ()
    (log-info "builds will be delegated to 'cuirass remote-server'")
    (spawn-fiber (remote-builder-listener socket channel))

    (let loop ()
      (match (get-message channel)
        (`(build ,derivations)
         ;; Currently there's nothing to do here: 'cuirass remote-server'
         ;; periodically calls 'db-get-pending-build'.
         ;; TODO: Push notifications to 'remote-server' instead.
         (log-info "~a pending derivation builds" (length derivations)))
        (`(build-status-change ,derivation ,status)
         ;; TODO: Handle database operations, notifications, etc. from here.
         (log-info "status of '~a' changed to ~a" derivation status)
         (put-message event-log
                      `(new-event (derivation-built ,derivation ,status)))))
      (loop))))

(define (spawn-remote-builder socket event-log)
  "Spawn a build actor that performs builds using \"remote workers\".  Return
once ready to listen for incoming connections from 'cuirass remote-server' on
SOCKET."
  (log-info "listening for 'cuirass remote-server' notifications on '~a'"
            (%remote-server-socket-file-name))
  (let ((channel (make-channel)))
    (spawn-fiber (remote-builder channel socket event-log))
    channel))


;;;
;;; Updating Git checkouts.
;;;

(define (prepare-git)
  "Prepare Guile-Git's TLS support and all."
  ;; Catch and report git errors.
  (with-git-error-handling
   ;; Try the 'GIT_SSL_CAINFO' or 'SSL_CERT_FILE' file first, then search the
   ;; 'SSL_CERT_DIR' directory.
   (let ((directory (getenv "SSL_CERT_DIR"))
         (file      (or (getenv "GIT_SSL_CAINFO")
                        (getenv "SSL_CERT_FILE"))))
     (when (or directory file)
       (set-tls-certificate-locations! directory file)))))

(define (latest-channel-instances* . args)
  (parameterize ((current-output-port (%make-void-port "w"))
                 (current-error-port (%make-void-port "w"))
                 (guix-warning-port (%make-void-port "w")))
    (apply latest-channel-instances args)))

(define (latest-checkouts spec eval-id)
  "Return the complete list of checkouts used for the EVAL-ID evaluation of
SPEC (as opposed to 'db-get-checkouts', which only returns checkouts that
different from the previous evaluation of SPEC)."
  (let ((name (specification-name spec))
        (channels (specification-channels spec)))
    (map (lambda (channel)
           (let ((channel (channel-name channel)))
             (db-get-latest-checkout name channel eval-id)))
         channels)))

(define exception-with-kind-and-args?
  (exception-predicate &exception-with-kind-and-args))

(define (channel-update-service channel)
  "Return a thunk (an actor) that reads messages on CHANNEL and is responsible
to update Git checkouts, effectively serializing all Git operations."
  ;; Note: All Git operations are serialized when in fact it would be enough
  ;; to serialize operations with the same URL (because they are cached in the
  ;; same directory).
  (define (fetch store channels authenticate?)
    (let/ec return
      (with-exception-handler
          (lambda (exception)
            (if (exception-with-kind-and-args? exception)
                (match (exception-kind exception)
                  ('git-error
                   (log-error "Git error while fetching channels from~{ ~a~}: ~a"
                              (map channel-url channels)
                              (git-error-message
                               (first (exception-args exception)))))
                  ('system-error
                   (log-error "while fetching channels from~{ ~a~}': ~s"
                              (map channel-url channels)
                              (strerror
                               (system-error-errno
                                (cons 'system-error
                                      (exception-args exception))))))
                  (kind
                   (log-error "uncaught '~a' exception: ~s"
                              kind (exception-args exception))))
                (log-error "uncaught exception: ~s" exception))
            (return #f))
        (lambda ()
          (non-blocking
           (set-thread-name "git-checkout")
           (latest-channel-instances* store channels
                                      #:authenticate? authenticate?))))))

  (lambda ()
    (with-store store
      (let loop ()
        (match (get-message channel)
          (`(fetch ,channels ,authenticate? ,reply)
           (log-info "fetching channels:~{ '~a'~}"
                     (map channel-name channels))
           (let ((result (fetch store channels authenticate?)))
             (if result
                 (log-info "pulled commits~{ ~a~}"
                           (zip (map (compose channel-name
                                              channel-instance-channel)
                                     result)
                                (map channel-instance-commit result)))
                 (log-info "failed to fetch channels~{ '~a'~}"
                           (map channel-name channels)))
             (put-message reply result))
           (loop)))))))

(define (spawn-channel-update-service)
  "Spawn an actor responsible for fetching the latest revisions of a set of Guix
channels, and return its communication channel."
  (let ((channel (make-channel)))
    (spawn-fiber (channel-update-service channel))
    channel))


;;;
;;; Evaluating jobsets.
;;;

(define (evaluation-log-file eval-id)
  "Return the name of the file containing the output of evaluation EVAL-ID."
  (string-append (%cuirass-state-directory)
                 "/log/cuirass/evaluations/"
                 (number->string eval-id) ".gz"))

(define (evaluate spec eval-id event-log)
  "Evaluate and build package derivations defined in SPEC, using CHECKOUTS.
Return a list of jobs that are associated to EVAL-ID."
  (define log-file
    (evaluation-log-file eval-id))

  (define log-pipe
    (pipe))

  (mkdir-p (dirname log-file))

  ;; Spawn a fiber that reads standard error from 'evaluate' and writes it to
  ;; LOG-FILE.
  (spawn-fiber
   (lambda ()
     (define input
       (non-blocking-port (car log-pipe)))

     (define output
       ;; Note: Don't use 'call-with-gzip-output-port' as it doesn't play well
       ;; with fibers (namely, its dynamic-wind handler would close the output
       ;; port as soon as a context switch occurs.)
       (make-gzip-output-port (open-output-file log-file)
                              #:level 8 #:buffer-size 16384))

     (dump-port input output)
     (close-port input)
     (close-port output)))

  (let* ((port (non-blocking-port
                (with-error-to-port (cdr log-pipe)
                  (lambda ()
                    (open-pipe* OPEN_READ "cuirass"
                                "evaluate"
                                (%package-database)
                                (object->string eval-id))))))
         (result (match (read port)
                   ;; If an error occured during evaluation report it,
                   ;; otherwise, suppose that data read from port are
                   ;; correct and keep things going.
                   ((? eof-object?)
                    (db-set-evaluation-status/fail-safe eval-id spec
                                                        (evaluation-status failed))
                    #f)
                   (_ #t))))
    (close-port (cdr log-pipe))
    (let* ((spec-name (specification-name spec))
           (status (close-pipe port))
           (eval-status (if (and (zero? status) result)
                            (evaluation-status succeeded)
                            (evaluation-status failed))))
      (db-set-evaluation-status/fail-safe eval-id spec eval-status)
      (put-message event-log
                   `(new-event (evaluation-completed ,eval-id
                                                     ,spec
                                                     ,eval-status)))
      (if (= (evaluation-status succeeded)
             eval-status)
          (log-info "evaluation ~a for '~a' completed" eval-id spec-name)
          (begin
            (log-info "evaluation ~a for '~a' failed" eval-id spec-name)
            (raise (condition
                    (&evaluation-error
                     (name (specification-name spec))
                     (id eval-id)))))))))

(define (start-evaluation spec instances timestamp event-log)
  "Start an evaluation of SPEC using the given channel INSTANCES.  Return #f if
nothing has changed (and thus no new evaluation was created), otherwise return
the ID of the new evaluation. EVENT-LOG is a Fibers channel used to return the
evaluation ID before the evaluation is started."
  (let* ((channels (map channel-instance-channel instances))
         (new-spec (specification
                    (inherit spec)
                    ;; Include possible channel dependencies
                    (channels channels)))
         (checkouttime (time-second (current-time time-utc)))
         (eval-id (db-add-evaluation/fail-safe (specification-name spec)
                                               instances
                                               #:timestamp timestamp
                                               #:checkouttime checkouttime)))

    (and eval-id
         (guard (c ((evaluation-error? c)
                    (log-error "failed to evaluate spec '~a'; see ~a"
                               (evaluation-error-spec-name c)
                               (evaluation-log-file
                                (evaluation-error-id c)))
                    #f))
           (log-info "evaluating spec '~a'" (specification-name spec))

           ;; The LATEST-CHANNEL-INSTANCES procedure may return channel
           ;; dependencies that are not declared in the initial specification
           ;; channels.  Update the given SPEC to take them into account.
           (db-add-or-update-specification new-spec)
           ;; Since evaluate blocks until the end of evaluation, an
           ;; evaluation-started event is sent just before starting the
           ;; evaluation.
           (put-message event-log
                        `(new-event (evaluation-started ,eval-id ,spec)))
           (evaluate spec eval-id event-log)
           (db-set-evaluation-time eval-id)

           eval-id))))

(define* (jobset-evaluator channel
                           #:key
                           builder
                           event-log
                           (max-parallel-evaluations
                            (current-processor-count)))
  (define pool
    (make-resource-pool (iota max-parallel-evaluations) 'evaluations))

  (lambda ()
    (log-info "will perform up to ~a evaluations concurrently"
              max-parallel-evaluations)
    (let loop ()
      (match (get-message channel)
        (`(evaluate ,spec ,instances ,timestamp)
         ;; Take a token a perform the given evaluation.
         (spawn-fiber
          (lambda ()
            (define eval-id
              (with-resource-from-pool pool token
                (log-info "evaluating '~a' with token #~a"
                          (specification-name spec) token)
                (start-evaluation spec instances timestamp event-log)))

            (when eval-id
              (let* ((builds (db-get-builds `((evaluation . ,eval-id))))
                     (derivations (map build-derivation builds)))
                (log-info "evaluation ~a of jobset '~a' registered ~a builds"
                          eval-id (specification-name spec) (length builds))

                ;; Register a GC root for each derivation so that they are not
                ;; garbage collected before getting built.
                (for-each (cut register-gc-roots <> #:mode 'derivation)
                          derivations)

                ;; Let BUILDER build those derivations.
                (put-message builder `(build ,derivations))))))
         (loop))))))


(define* (spawn-jobset-evaluator #:key
                                 builder
                                 event-log
                                 (max-parallel-evaluations
                                  (current-processor-count)))
  "Spawn the actor responsible for evaluating jobsets for a given spec and set
of channel instances.  The actor performs at most MAX-PARALLEL-EVALUATIONS
concurrently; it sends derivation build requests to BUILDER."
  (let ((channel (make-channel)))
    (spawn-fiber (jobset-evaluator channel
                                   #:builder builder
                                   #:event-log event-log
                                   #:max-parallel-evaluations
                                   max-parallel-evaluations))
    channel))

;;;
;;; Logging events
;;;

(define event-log-buffer-size
  (make-parameter 1000))

(define (event-log-service channel)
  "Keep events received on CHANNEL in a circular buffer, keeping track of
notification subscriptions."
  (lambda ()
    (define events (ring-buffer (event-log-buffer-size)))

    (let loop ((events events)
               (subscribers '()))
      (match (get-message channel)
        (`(subscribe ,channel)
         (loop events (cons channel subscribers)))
        (`(unsubscribe ,channel)
         (loop events (delq channel subscribers)))
        (`(new-event ,event)
         ;; Events are stored as a list in the format
         ;; (event-type timestamp rest-of-data)
         (let* ((data (match event
                        ((event-type . rest)
                         (append `(,event-type ,(current-time time-utc))
                                 rest))))
                (events (ring-buffer-insert data events)))
           (match event
             ;; This is what is received from the builders. This code aims to
             ;; rebuild the original build object related to the derivation
             ;; (when it exists), so it can be used by other agents.
             (`(derivation-built ,derivation ,status)
              (spawn-fiber
               (lambda ()
                 (let ((build (db-get-build derivation)))
                   (when build
                     (put-message channel
                                  `(new-event (build-status-changed ,build))))))))
             (_
              ;; For now, every new event is sent to all subscribers.  Since
              ;; processing of the event by subscribers might take time, do it
              ;; concurrently to avoid blocking sources of events.
              (spawn-fiber
               (lambda ()
                 (for-each (lambda (subscriber)
                             (put-message subscriber data))
                           subscribers)))))

           (loop events subscribers)))
        (`(recent-events ,reply)
         (put-message reply (ring-buffer->list events))
         (loop events subscribers))
        ;; Catchall for malformed messages.
        (message
         (log-error "malformed message sent to the event-log-service: ~s"
                    message)
         (loop events subscribers))))))

(define (spawn-event-log-service)
  "Spawn an actor responsible for centralizing events."
  (let ((channel (make-channel)))
    (spawn-fiber (event-log-service channel))
    channel))

;;;
;;; Monitoring jobsets
;;;

(define %jobset-trigger-rate-window
  ;; Window (seconds) over which the jobset trigger rate is computed.
  (* 5 60))                                       ;5 minutes

(define %jobset-trigger-maximum-rate
  ;; Maximum rate (triggers per seconds) at which jobsets may be triggered.
  (/ 3 (* 2 60.)))                                ;3 times in 2 minutes

(define* (jobset-monitor channel spec
                         #:key (polling-period 60)
                         update-service evaluator event-log)
  (define name (specification-name spec))

  (define forge-notifier (and (assoc-ref (specification-properties spec)
                                         'forge-type)
                              (spawn-forge-notification-service spec)))

  (when forge-notifier
    (put-message event-log
                 `(subscribe ,forge-notifier)))

  (lambda ()
    (log-info "starting monitor for spec '~a'" name)
    (let loop ((spec spec)
               (last-updates '()))
      (define period
        (if (> (specification-period spec) 0)
            (specification-period spec)
            polling-period))

      (define channels
        (specification-channels spec))

      (define authenticate?
        (match (assq 'authenticate-channels?
                     (specification-properties spec))
          (#f #t) ; Authenticate by default.
          ((_ . authenticate?)
           ;; Ensure the return value is a boolean.
           (->bool authenticate?))))

      (define (perform-update)
        (let* ((timestamp (time-second (current-time time-utc)))
               (recent? (lambda (time)
                          (>= time (- timestamp %jobset-trigger-rate-window)))))
          (define (rate lst)
            ;; Return the (approximate) trigger rate (triggers per second).
            (/ (count recent? lst) %jobset-trigger-rate-window 1.))

          ;; Mitigate the risk of a DoS attack by rejecting frequent requests.
          (if (> (rate last-updates) %jobset-trigger-maximum-rate)
              (begin
                (log-warning "trigger rate for jobset '~a' exceeded; skipping"
                             name)
                (loop spec last-updates))
              (begin
                ;; Fetch concurrently so the monitor can keep responding.
                (spawn-fiber
                 (lambda ()
                   (match (let ((reply (make-channel)))
                            (log-info "fetching channels for spec '~a'" name)
                            (put-message update-service
                                         `(fetch ,channels ,authenticate? ,reply))
                            (get-message reply))
                     (#f
                      ;; TODO: Send the error to CHANNEL so the web interface
                      ;; can query it and display it.
                      (log-warning "failed to fetch channels for '~a'" name))
                     (instances
                      (log-info "fetched channels for '~a':~{ ~a~}"
                                name (map channel-name channels))
                      (put-message evaluator
                                   `(evaluate ,spec ,instances ,timestamp))))))

                (loop spec
                      (cons timestamp (take-while recent? last-updates)))))))

      (if (specification-is-active? spec)
          (if (null? last-updates)                ;first time?
              (perform-update)
              (match (get-message* channel polling-period 'timeout)
                ('timeout
                 (log-info "polling jobset '~a' after ~as timeout expiry"
                           name polling-period)
                 (perform-update))
                ('trigger
                 (log-info "triggered update of jobset '~a'" name)
                 (perform-update))
                (`(update-spec ,spec)
                 (log-info "updating spec of jobset '~a'" name)
                 (db-add-or-update-specification spec)
                 (loop spec last-updates))
                (`(active? ,reply)
                 (put-message reply #t)
                 (loop spec last-updates))
                ('activate
                 (loop spec last-updates))
                (`(last-update-times ,reply)
                 (put-message reply last-updates)
                 (loop spec last-updates))
                ('terminate
                 (log-info "terminating monitor of jobset '~a'" name)
                 (when forge-notifier
                   (put-message event-log
                                `(unsubscribe ,forge-notifier)))
                 #t)
                (message
                 (log-warning "jobset '~a' got bogus message: ~s"
                              name message)
                 (loop spec last-updates))))
          (match (get-message channel)            ;currently inactive
            (`(update-spec ,spec)
             (log-info "updating spec of inactive jobset '~a'" name)
             (db-add-or-update-specification spec)
             (loop spec last-updates))
            (`(active? ,reply)
             (put-message reply #f)
             (loop spec last-updates))
            ('activate
             (log-info "activating jobset '~a'" name)
             (db-activate-specification name)
             (loop (db-get-specification name)
                   last-updates))
            (`(last-update-times ,reply)
             (put-message reply last-updates)
             (loop spec last-updates))
            ('terminate
             (log-info "terminating monitor of inactive jobset '~a'" name)
             (when forge-notifier
               (put-message event-log
                            `(unsubscribe ,forge-notifier)))
             #t)
            (message
             (log-warning "inactive jobset '~a' got unexpected message: ~s"
                          name message)
             (loop spec last-updates)))))))

(define* (spawn-jobset-monitor spec
                               #:key (polling-period 60)
                               update-service evaluator
                               event-log)
  "Spawn an actor responsible for monitoring the jobset corresponding to SPEC,
a <specification> record, and return it.  The actor will send messages to
UPDATE-SERVICE anytime it needs Guix channels to be updated, at most every
POLLING-PERIOD seconds."
  (let ((channel (make-channel)))
    (spawn-fiber (jobset-monitor channel spec
                                 #:update-service update-service
                                 #:evaluator evaluator
                                 #:polling-period polling-period
                                 #:event-log event-log))
    channel))


;;;
;;; Jobset registry.
;;;

(define* (jobset-registry channel
                          #:key (polling-period 60)
                          update-service evaluator
                          event-log)
  (lambda ()
    (spawn-fiber
     (lambda ()
       (let ((specs (db-get-specifications #:filter-inactive? #f)))
         (log-info "registering ~a jobsets" (length specs))
         (for-each (lambda (spec)
                     (register-jobset channel spec))
                   specs))))

    (let loop ((registry vlist-null))
      (match (get-message channel)
        (`(lookup ,jobset ,reply)
         (put-message reply
                      (match (vhash-assq jobset registry)
                        (#f #f)
                        ((_ . actor) actor)))
         (loop registry))
        (`(update ,spec)
         (let ((name (specification-name spec)))
           (match (vhash-assq name registry)
             (#f
              (log-error "cannot update non-existent spec '~s'" name))
             ((_ . monitor)
              (db-add-or-update-specification spec)
              (put-message monitor `(update-spec ,spec))
              (put-message event-log
                           `(new-event (jobset-updated ,spec))))))
         (loop registry))
        (`(unregister ,name ,reply)
         (match (vhash-assq name registry)
           (#f
            (log-debug "attempt to unregister non-existent spec '~s'" name)
            (put-message reply #f)
            (loop registry))
           ((_ . monitor)
            (log-info "unregistering spec '~a'" name)
            (let ((removed (db-remove-specification name)))
              (unless (zero? removed)
                ;; Remove metrics associated with NAME so that they do not
                ;; accumulate on the /metrics page, in particular with
                ;; transient specs for merge requests.
                (db-remove-specification-metrics name)))
            (put-message reply monitor)
            (put-message event-log
                         `(new-event (jobset-removed ,name)))
            (loop (vhash-delq name registry)))))
        (`(register ,spec)
         (match (vhash-assq (specification-name spec) registry)
           (#f
            (let* ((period (match (specification-period spec)
                             (0 polling-period)
                             (period period)))
                   (monitor (spawn-jobset-monitor spec
                                                  #:update-service
                                                  update-service
                                                  #:evaluator evaluator
                                                  #:polling-period period
                                                  #:event-log event-log))
                   (name (specification-name spec)))
              (log-info "registering new jobset '~a'" name)
              (db-add-or-update-specification spec)
              (put-message event-log
                           `(new-event (jobset-registered ,spec)))
              (loop (vhash-consq name monitor
                                 registry))))
           ((_ . monitor)
            (log-info "jobset '~a' was already registered"
                      (specification-name spec))
            (loop registry))))))))

(define* (spawn-jobset-registry #:key (polling-period 60)
                                 update-service evaluator
                                 event-log)
  "Spawn a jobset registry.  In turn, the registry creates a new jobset
monitoring actor for each 'register' message it receives."
  (let ((channel (make-channel)))
    (spawn-fiber (jobset-registry channel
                                  #:update-service update-service
                                  #:evaluator evaluator
                                  #:event-log event-log
                                  #:polling-period polling-period))
    channel))

(define* (lookup-jobset registry jobset)
  "Return the monitor of JOBSET, a specification name (symbol)."
  (let ((reply (make-channel)))
    (put-message registry `(lookup ,jobset ,reply))
    (get-message reply)))

(define (register-jobset registry spec)
  "Register a new jobset of SPEC.  REGISTRY is the channel returned by
'spawn-jobset-registry'."
  (put-message registry `(register ,spec)))

(define (unregister-jobset registry name)
  "Unregister NAME from REGISTRY.  Return the monitor of the jobset that was
just removed, or #f if no such jobset was found (it is up to the caller to
send a 'terminate message to that jobset monitor)."
  (let ((reply (make-channel)))
    (put-message registry `(unregister ,name ,reply))
    (get-message reply)))

(define* (update-jobset registry spec)
  "Update SPEC, so far known under FORMER-NAME, in REGISTRY."
  (put-message registry `(update ,spec)))

(define (remove-jobset registry spec)
  "Atomically terminate the jobset monitor of SPEC, a symbol, and remove it from
the database and from REGISTRY.  Return #f if SPEC could not be found."
  (match (unregister-jobset registry spec)
    (#f
     (log-warning "attempt to remove non-existent jobset '~a'" spec)
     #f)
    (jobset
     (log-info "terminating jobset '~a'" spec)
     (put-message jobset 'terminate)
     #t)))


;;;
;;; GC root cleanup.
;;;

(define (derivation-queued? drv)
  "Return true if DRV corresponds to a build that is still queued."
  (match (db-get-build drv)
    (#f #f)
    (build
     (or (memv (build-current-status build)
               (list (build-status submitted)
                     (build-status scheduled)
                     (build-status started)))

         ;; A build marked as 'failed-dependency' can potentially be
         ;; rescheduled once a dependent has been rebuilt.  Thus, consider it
         ;; as queued unless all the builds in its evaluation have completed.
         (and (= (build-current-status build)
                 (build-status failed-dependency))
              (let ((eval (db-get-evaluation-summary
                           (build-evaluation-id build))))
                (> (evaluation-summary-scheduled eval) 0)))))))

(define* (delete-old-gc-roots directory max-age
                              #:key
                              (derivation-max-age max-age)
                              (check-database? #t))
  "Delete from DIRECTORY garbage-collector roots older than MAX-AGE seconds,
DERIVATION-MAX-AGE for \".drv\" files."
  (define now
    (time-second (current-time time-utc)))

  (define (old-root? file)
    (let* ((file (in-vicinity directory file))
           (derivation? (string-suffix? ".drv" file))
           (stat (false-if-exception (lstat file))))
      (and stat
           (eq? 'symlink (stat:type stat))
           (>= (- now (stat:mtime stat))
               (if derivation?
                   derivation-max-age
                   max-age))

           ;; If the GC root corresponds to the derivation of a build
           ;; that's still queued, do not remove it.
           (or (not check-database?)
               (not derivation?)
               (not (derivation-queued? (readlink file)))))))

  (log-info "deleting old GC roots from '~a'..." directory)
  (match (scandir directory old-root?)
    (#f
     (log-warning "GC root directory '~a' could not be scanned"
                  directory))
    (files
     (log-info "selected ~a GC roots to remove" (length files))
     (for-each (lambda (file)
                 (delete-file (in-vicinity directory file)))
               files))))

(define* (spawn-gc-root-cleaner max-age #:optional (period (* 3600 24))
                                #:key
                                (check-database? #t)
                                (derivation-max-age max-age))
  "Spawn an agent that, every PERIOD seconds, deletes GC roots that are older
than MAX-AGE seconds (DERIVATION-MAX-AGE for roots to \".drv\" items) and that
are known to be no longer needed.

When CHECK-DATABASE? is true, connect to the database server to get
information about derivations that are still needed by queued builds."
  (spawn-fiber
   (lambda ()
     (log-info "unused GC roots older than ~as (~as for derivations) \
will be deleted every ~as"
               max-age derivation-max-age period)
     (let loop ()
       (delete-old-gc-roots (%gc-root-directory) max-age
                            #:derivation-max-age derivation-max-age
                            #:check-database? check-database?)
       (sleep period)
       (loop))))
  #t)


;;;
;;; Database maintenance.
;;;

(define* (build-maintainer channel #:key (period (* 10 60)))
  (lambda ()
    (define max-queue-length
      ;; Maximum number of queued maintenance requests.  This is necessary to
      ;; avoid queuing too many maintenance fibers, which could be expensive.
      3)

    (define pool
      (make-resource-pool '(x) 'build-maintainer))

    (define queued
      (make-atomic-box 0))

    (log-info "build maintainer will run every ~as" period)
    (let loop ((type 'all))
      (if (> (atomic-box-fetch-and-increment! queued) max-queue-length)
          (atomic-box-fetch-and-decrement! queued)
          (spawn-fiber
           (lambda ()
             ;; Since these are expensive queries, run at most one at a given
             ;; point in time and do not block anyone writing to CHANNEL.
             (with-resource-from-pool pool token
               (log-info "running build maintenance (~a)" type)
               (when (memq type '(all stale))
                 (db-reschedule-stale-builds))
               (when (memq type '(all resume))
                 (db-reschedule-builds-without-failed-dependencies))
               (when (memq type '(all failed-dependency))
                 (db-mark-failed-dependency-builds)))

             (atomic-box-fetch-and-decrement! queued))))
      (loop (get-message* channel period 'all)))))

(define* (spawn-build-maintainer #:key (period (* 10 60)))
  "Start a fiber periodically running expensive database queries.  Those
operations can be triggered by sending a message on the returned channel with
one of the following symbols denoting the specific maintenance task requested:
'stale, 'resume, 'failed-dependency, or 'all."
  (let ((channel (make-channel)))
    (spawn-fiber (build-maintainer channel #:period period))
    channel))

(define (build-queue-cleaner period expiry)
  (lambda ()
    (log-info "pending builds older than ~as will be canceled every ~as"
              expiry period)
    (let loop ()
      (db-cancel-old-pending-builds expiry)
      (sleep period)
      (loop))))

(define* (spawn-build-queue-cleaner expiry #:optional (period (* 24 3600)))
  "Spawn an agent that periodically cancels pending builds that are more than
EXPIRY second old.

In an ideal world, it won't find anything to cancel; in practice, that can
prove to be useful for underpowered targets, where freshness matters more than
completeness."
  (spawn-fiber (build-queue-cleaner period expiry))
  #t)

(define* (spawn-database-cleaner evaluation-max-age
                                 #:optional (period (* 3600 24 7)))
  "Spawn an agent that, every PERIOD seconds, removes evaluations older than
EVALUATION-MAX-AGE seconds along with their builds."
  (spawn-fiber
   (lambda ()
     (log-info "evaluations older than ~as will be deleted every ~as"
               evaluation-max-age period)
     (sleep (random period))
     (let loop ()
       (db-remove-old-evaluations evaluation-max-age)
       (sleep period)
       (loop)))))
