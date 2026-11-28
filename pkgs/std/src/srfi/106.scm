;;; SRFI 106: Basic socket interface.
;;;
;;; Built on (capy net). A stream socket is a `conn' or a `listener', and a datagram
;;; socket is a `packet-conn'. The socket record keeps which of these it is.
;;; The flag values are lists of symbols, and the flag syntaxes expand to them.
;;; Flags are combined with `socket-merge-flags' and `socket-purge-flags'.
;;;
;;; Deviations from the specification:
;;; - `make-server-socket' binds to all IPv4 addresses ("0.0.0.0"), or "::" when
;;;   the family is inet6. `make-server-socket/host' takes the address to bind to.
;;; - Non-standard: `socket-local-port' returns the port a server or datagram
;;;   socket is bound to, so that port 0 can be used.
;;; - Datagram sockets: a client datagram socket is connected to the peer. A server
;;;   datagram socket can receive with `socket-recv' (from any peer) but cannot
;;;   send, and `socket-accept' and the stream-only operations are errors.
;;; - Message flags: `peek' and `oob' are errors. `wait-all' makes socket-recv
;;;   read until it has the full count or the peer closes.
;;; - The message-type syntax passes its name to `%message-type-value', which must
;;;   be exported for the expansions to work.
;;; - Address-info flags are accepted and recorded, but `numerichost' is not checked.
(define-library (srfi 106)
  (export make-client-socket make-server-socket make-server-socket/host
          socket? socket-accept socket-send socket-recv
          socket-shutdown socket-close socket-local-port
          socket-input-port socket-output-port
          call-with-socket
          address-family address-info socket-domain ip-protocol
          message-type shutdown-method
          %message-type-value
          socket-merge-flags socket-purge-flags)
  (import (scheme base)
          (only (rnrs syntax-case) syntax-case syntax syntax->datum syntax-violation)
          (only (capy net) tcp-listen tcp-connect listener-accept listener-close
                listener-address listener? conn? conn-read! conn-write-all
                conn-close conn-shutdown conn-closed? conn->binary-input-port
                conn->binary-output-port net-address-port
                udp-bind udp-connect udp-send udp-recv packet-conn?
                packet-conn-close packet-conn-local-address))
  (begin
    ;; Flag syntaxes. Each expands to a list of symbols.

    (define-syntax address-family
      (syntax-rules (inet inet6 unspec)
        ((address-family inet) '(af-inet))
        ((address-family inet6) '(af-inet6))
        ((address-family unspec) '(af-unspec))))

    (define-syntax address-info
      (syntax-rules (canonname numerichost v4mapped all addrconfig)
        ((address-info) '())
        ((address-info canonname rest ...)
         (socket-merge-flags '(ai-canonname) (address-info rest ...)))
        ((address-info numerichost rest ...)
         (socket-merge-flags '(ai-numerichost) (address-info rest ...)))
        ((address-info v4mapped rest ...)
         (socket-merge-flags '(ai-v4mapped) (address-info rest ...)))
        ((address-info all rest ...)
         (socket-merge-flags '(ai-all) (address-info rest ...)))
        ((address-info addrconfig rest ...)
         (socket-merge-flags '(ai-addrconfig) (address-info rest ...)))))

    (define-syntax socket-domain
      (syntax-rules (stream dgram)
        ((socket-domain stream) '(sock-stream))
        ((socket-domain dgram) '(sock-dgram))))

    (define-syntax ip-protocol
      (syntax-rules (ip tcp udp)
        ((ip-protocol ip) '(ipproto-ip))
        ((ip-protocol tcp) '(ipproto-tcp))
        ((ip-protocol udp) '(ipproto-udp))))

    ;; The name is passed as a quoted symbol, so no hyphenated literal is needed in a pattern.
    (define-syntax message-type
      (syntax-rules ()
        ((message-type name) (%message-type-value 'name))))

    (define (%message-type-value name)
      (cond ((eq? name 'none) '())
            ((eq? name 'peek) '(msg-peek))
            ((eq? name 'oob) '(msg-oob))
            ((eq? name 'wait-all) '(msg-waitall))
            (else (error "message-type: unknown name" name))))

    ;; `read` and `write` are compared as symbols: as `syntax-rules` literals they would only
    ;; match where the caller binds them as this library does, and a program that imports
    ;; (rnrs) or (scheme write) binds `write` differently.
    (define-syntax shutdown-method
      (lambda (x)
        (syntax-case x ()
          ((_ name ...)
           (let ((names (syntax->datum (syntax (name ...)))))
             (cond ((equal? names '(read)) (syntax '(shut-rd)))
                   ((equal? names '(write)) (syntax '(shut-wr)))
                   ((or (equal? names '(read write)) (equal? names '(write read)))
                    (syntax '(shut-rdwr)))
                   (else (syntax-violation 'shutdown-method
                           "expected read, write or both" x))))))))

    ;; Flag lists.

    ;; Each flag list is a list of symbols; the result has each symbol once, in order.
    (define (%flag-union . flags)
      (let loop ((names (apply append flags)) (acc '()))
        (cond ((null? names) (reverse acc))
              ((memq (car names) acc) (loop (cdr names) acc))
              (else (loop (cdr names) (cons (car names) acc))))))

    (define (socket-merge-flags . flags)
      (apply %flag-union flags))

    (define (socket-purge-flags base . flags)
      (let ((drop (apply %flag-union flags)))
        (let loop ((fs base) (acc '()))
          (cond ((null? fs) (reverse acc))
                ((memq (car fs) drop) (loop (cdr fs) acc))
                (else (loop (cdr fs) (cons (car fs) acc)))))))

    ;; Sockets.

    ;; KIND is 'client (a conn), 'server (a listener), 'packet (a packet-conn).
    (define-record-type <socket>
      (%make-socket kind handle)
      socket?
      (kind %socket-kind)
      (handle %socket-handle))

    (define (service->port service)
      (cond ((integer? service) service)
            ((and (string? service) (string->number service)) => (lambda (n) n))
            ((assoc service '(("http" . 80) ("https" . 443) ("ssh" . 22) ("ftp" . 21)))
             => cdr)
            (else (error "socket: unknown service" service))))

    (define (%family-of opts)
      (if (pair? opts) (car opts) '(af-inet)))

    (define (%socktype-of opts)
      (if (and (pair? opts) (pair? (cdr opts))) (cadr opts) '(sock-stream)))

    (define (%check-socket-args who node service)
      (unless (or (string? service) (integer? service))
        (error who "service must be a string or integer" service)))

    (define (make-client-socket node service . opts)
      (unless (string? node) (error "make-client-socket: node must be a string" node))
      (%check-socket-args 'make-client-socket node service)
      (let ((socktype (%socktype-of opts))
            (port (service->port service)))
        (cond ((equal? socktype '(sock-stream))
               (%make-socket 'client (tcp-connect node port)))
              ((equal? socktype '(sock-dgram))
               (%make-socket 'packet (udp-connect node port)))
              (else (error "make-client-socket: unknown socket type" socktype)))))

    (define (%make-server host service opts)
      (let ((socktype (%socktype-of opts))
            (port (service->port service)))
        (cond ((equal? socktype '(sock-stream))
               (%make-socket 'server (tcp-listen host port)))
              ((equal? socktype '(sock-dgram))
               (%make-socket 'packet (udp-bind host port)))
              (else (error "make-server-socket: unknown socket type" socktype)))))

    (define (make-server-socket service . opts)
      (%check-socket-args 'make-server-socket #f service)
      (%make-server (if (equal? (%family-of opts) '(af-inet6)) "::" "0.0.0.0")
                    service opts))

    (define (make-server-socket/host host service . opts)
      (unless (string? host) (error "make-server-socket/host: host must be a string" host))
      (%check-socket-args 'make-server-socket/host host service)
      (%make-server host service opts))

    (define (%stream who s)
      (unless (socket? s) (error who "not a socket" s))
      (unless (eq? (%socket-kind s) 'client)
        (error who "not a connected stream socket" s))
      (%socket-handle s))

    (define (socket-accept s)
      (unless (socket? s) (error "socket-accept: not a socket" s))
      (unless (eq? (%socket-kind s) 'server)
        (error "socket-accept: not a stream server socket" s))
      (%make-socket 'client (listener-accept (%socket-handle s))))

    (define (%packet who s)
      (unless (socket? s) (error who "not a socket" s))
      (unless (eq? (%socket-kind s) 'packet)
        (error who "not a datagram socket" s))
      (%socket-handle s))

    (define (%check-flags who flags)
      (when (memq 'msg-peek flags) (error who "msg-peek is not supported"))
      (when (memq 'msg-oob flags) (error who "msg-oob is not supported")))

    (define (socket-send s bv . maybe-flags)
      (unless (bytevector? bv) (error "socket-send: not a bytevector" bv))
      (let ([flags (if (pair? maybe-flags) (car maybe-flags) '())])
        (%check-flags 'socket-send flags)
        (cond ((and (socket? s) (eq? (%socket-kind s) 'packet))
               (udp-send (%packet 'socket-send s) bv)
               (bytevector-length bv))
              (else
               (conn-write-all (%stream 'socket-send s) bv)
               (bytevector-length bv)))))

    ;; Reads up to SIZE bytes. Returns an empty bytevector at end of stream.
    (define (socket-recv s size . maybe-flags)
      (unless (and (integer? size) (not (negative? size)))
        (error "socket-recv: size must be a non-negative integer" size))
      (let ([flags (if (pair? maybe-flags) (car maybe-flags) '())])
        (%check-flags 'socket-recv flags)
        (cond
          ((and (socket? s) (eq? (%socket-kind s) 'packet))
           (let* ([pc (%packet 'socket-recv s)]
                  [buf (make-bytevector (max size 1))]
                  [n (udp-recv pc buf)])
             (let ([out (make-bytevector (min n size))])
               (bytevector-copy! out 0 buf 0 (min n size))
               out)))
          (else
           (let ([c (%stream 'socket-recv s)])
             (if (zero? size)
                 (make-bytevector 0)
                 (let ([buf (make-bytevector size)])
                   (let loop ([got 0])
                     (let ([n (conn-read! c buf got size)])
                       (cond
                         ((or (zero? n) (= (+ got n) size) (not (memq 'msg-waitall flags)))
                          (let ([out (make-bytevector (+ got n))])
                            (bytevector-copy! out 0 buf 0 (+ got n))
                            out))
                         (else (loop (+ got n)))))))))))))

    (define (socket-shutdown s how)
      (let ([c (%stream 'socket-shutdown s)])
        (cond ((equal? how '(shut-rd)) (conn-shutdown c 'read))
              ((equal? how '(shut-wr)) (conn-shutdown c 'write))
              ((equal? how '(shut-rdwr)) (conn-shutdown c 'both))
              (else (error "socket-shutdown: unknown method" how)))))

    (define (socket-close s)
      (unless (socket? s) (error "socket-close: not a socket" s))
      (case (%socket-kind s)
        ((server) (listener-close (%socket-handle s)))
        ((packet) (packet-conn-close (%socket-handle s)))
        (else (conn-close (%socket-handle s)))))

    ;; The local port of a server or datagram socket.
    (define (socket-local-port s)
      (unless (socket? s) (error "socket-local-port: not a socket" s))
      (case (%socket-kind s)
        ((server) (net-address-port (listener-address (%socket-handle s))))
        ((packet) (net-address-port (packet-conn-local-address (%socket-handle s))))
        (else (error "socket-local-port: not a server or datagram socket" s))))

    (define (socket-input-port s)
      (conn->binary-input-port (%stream 'socket-input-port s)))

    (define (socket-output-port s)
      (conn->binary-output-port (%stream 'socket-output-port s)))

    (define (call-with-socket s proc)
      (unless (socket? s) (error "call-with-socket: not a socket" s))
      (let ((r (proc s)))
        (socket-close s)
        r))))
