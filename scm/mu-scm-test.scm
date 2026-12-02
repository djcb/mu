;; unit tests

(use-modules (mu) (srfi srfi-64) (ice-9 regex)
             (srfi srfi-19)
	     (ice-9 textual-ports))

(define (test-store)
  (test-begin "test-store")

  (test-equal "mcount" 19 (mcount))
  (test-equal "cfind" 29 (length (cfind "")))
  (test-equal "mfind" 19 (length (mfind "")))

  (test-assert (personal? "user@example.com"))
  (test-assert (not (personal? "user@anotherexample.com")))

  (test-equal (root-maildir) (string-append (getenv "MU_TESTDATADIR") "/testdir"))
  (test-equal (personal-addresses) '("user@example.com"))

  (let ((info (store->alist)))
    (test-equal 50000 (assoc-ref info 'batch-size))
    (test-equal 100000000 (assoc-ref info 'max-message-size)))

  ;; argument checking
  (test-error 'wrong-type-arg (cfind 123))
  (test-error 'misc-error (cfind "("))                  ;; invalid regexp
  (test-error 'misc-error (mfind "" #:sort-field 'body)) ;; not sortable
  (test-equal 19 (length (mfind "" #:sort-field 'subject)))
  ;; time_t beyond 2038 should be accepted
  (test-equal 0 (length (cfind "" #:after 3000000000)))

  (test-end "test-store"))

(define (test-basic-mfind)

  (test-begin "test-basic-mfind")

  (let ((msg (car (mfind "from:Frodo"))))
    ;; size
    (test-equal 490 (size msg))
    ;; message-id
    (test-equal "abcd$efgh@example.com" (message-id msg))
    ;; subject
    (test-equal "Greetings from Lothlórien" (subject msg))

    (test-equal "/" (maildir msg))

    ;; from
    (test-equal 1 (length (from msg)))
    (let ((sender (car (from msg))))
      (test-equal "Frodo Baggins" (assoc-ref sender 'name))
      (test-equal "frodo@example.com" (assoc-ref sender 'email)))
    ;; to
    (test-equal 1 (length (to msg)))
    (let ((recip (car (to msg))))
      (test-equal "Bilbo Baggins" (assoc-ref recip 'name))
      (test-equal "bilbo@anotherexample.com" (assoc-ref recip 'email)))

    ;; cc, bc
    (test-equal '() (cc msg))
    (test-equal '() (bcc msg))

    ;; no date
    (test-assert (not (date msg)))
    ;; flags
    (test-equal '(unread) (flags msg))
    (test-assert (unread? msg))
    (test-assert (not (seen? msg)))
    (test-assert (not (new? msg))))

  (test-end "test-basic-mfind"))

(define (test-mfind)
  (test-begin "test-mfind")
  (let* ((msg (car (mfind "to:a@example.com" #:sort-field 'date #:reverse? #t)))
         (dateobj (date-object msg)))
    (test-equal "test with multi to and cc" (subject msg))
    (test-equal "2016-05-15 16:57:25"
      (time->string (date msg) #:format "%F %T" #:utc? #t))
    (test-equal "/" (maildir msg))
    (test-equal -7200 (utc-offset msg))
    (test-equal 2016 (date-year dateobj))
    (test-equal 5 (date-month dateobj))
    (test-equal 15 (date-day dateobj))
    (test-equal 14 (date-hour dateobj))
    (test-equal 57 (date-minute dateobj))
    (test-equal 25 (date-second dateobj))
    (test-equal 0 (date-nanosecond dateobj)))
  (test-end "test-mfind"))

(define (test-message-full)
  (test-begin "test-message-full")

  (let ((msg (car (mfind "from:testmu@testmu.xx"))))
    (test-equal "Motörhead" (header msg "Subject"))
    (test-equal "Mü <testmu@testmu.xx>" (header msg "From"))
    (test-equal #f (header msg "Bla"))
    (test-equal (string-append "\nTest for issue #38, where apparently searching for "
			       "accented words in subject,\nto etc. fails.\n\n"
			       "What about here? Queensrÿche. Mötley Crüe.\n\n\n")
      (body msg))
    (test-equal #f (body msg #:html? #t))
    (test-end "test-message-full")))

(define (test-message-more)
  (test-begin "test-message-more")
  (let ((msg (car (mfind "to:dfgh@floppydisk.nl"))))
    (test-equal "Re: xyz" (subject msg))
    (test-equal "Mozilla Thunderbird 1.0.7 (X11/20051010)" (header msg "User-Agent"))
    (test-equal '("439C1136.90504@euler.org" "4399DD94.5070309@euler.org"
		  "20051209233303.GA13812@gauss.org" "439B41ED.2080402@euler.org"
		  "439A1E03.3090604@euler.org" "20051211184308.GB13513@gauss.org")
      (references msg))
      (test-equal "439C1136.90504@euler.org" (thread-id msg)))

  (let* ((msg (car (mfind "subject:\"gcc include search order\"")))
	 (alist (message->alist msg)))
    (test-equal "gcc include search order" (subject msg))
    (test-equal "klub" (header msg "precedence"))
    (test-equal "gcc-help.gcc.gnu.org" (mailing-list msg))
    (test-equal '() (references msg))
    (test-equal "3BE9E6535E3029448670913581E7A1A20D852173@emss35m06.us.lmco.com" (message-id msg))
    (test-equal "3BE9E6535E3029448670913581E7A1A20D852173@emss35m06.us.lmco.com" (thread-id msg))

    ;; alist
    (test-equal "gcc include search order" (assoc-ref alist 'subject))
    (test-equal 'normal (assoc-ref alist 'priority))
    (test-equal '((email . "anon@example.com") (name . "Mickey Mouse"))
      (car  (assoc-ref alist 'from)))
    ;; language
    (test-equal (language msg)
      (if (assoc-ref (configuration) 'language-enabled?) 'en #f))

    (when (assoc-ref (configuration) 'language-enabled?)
      (test-assert (language? msg 'en))
      (test-assert (language? msg '(fi nl en)))
      (test-assert (not(language? msg '(fr uk)))))

    ;; cc, bc, labels
    (test-equal '() (cc msg))
    (test-equal '() (bcc msg))
    (test-equal '() (labels msg)))

  (test-end "test-message-more"))

(define (test-message-recips)
  (test-begin "test-recips")
  (let* ((msg (car (mfind "message-id:f7ccd24b0808061357t453f5962w8b61f9a453b684d0@mail.gmail.com"))))
    (test-assert (mailing-list? msg))
    (test-equal "help-gnu-emacs.gnu.org" (mailing-list msg))
    (test-equal "Re: basic question: going back to dired" (subject msg))
    (test-equal '(((email . "help-gnu-emacs@gnu.org"))) (cc msg))
    (test-equal '(((email . "juanma_bellon@yahoo.es") (name . "Juanma"))) (to msg))
    (test-equal '(((email . "juanma_bellon@yahoo.es") (name . "Juanma"))
                  ((email . "help-gnu-emacs@gnu.org"))) (recipients msg))
    (test-equal '(((email . "anon@example.com"))
                  ((email . "juanma_bellon@yahoo.es") (name . "Juanma"))
                  ((email . "help-gnu-emacs@gnu.org"))) (contacts msg)))
  (test-end "test-recips"))

(define (test-match-contact)
  (test-begin "match-contact")
  (let ((contacts '(((email . "foo@example.com") (name . "Foo Bar"))
                 ((email . "fnorb@example.com") (name . "Fnorb")))))
    (test-assert (match-contact? contacts "Foo"))
    (test-assert (match-contact? contacts "fnorb"))
    (test-assert (match-contact? (cadr contacts) "Fnorb"))
    (test-assert (not (match-contact? contacts "cuux")))
    (test-assert (not (match-contact? contacts "Example")))

    (test-assert (not (match-contact? contacts "foo bar")))
    (test-assert (match-contact? contacts (make-regexp "foo bar" regexp/icase)))
    (test-assert (imatch-contact? contacts "foo bar"))

    (test-assert (match-contact? contacts (make-regexp "F.o.b" ))))
  (test-end "match-contact"))

(define (test-message-parts)
  (test-begin "test-message-parts")
  (let* ((msg (car (mfind "flag:attach")))
	 (parts (mime-parts msg)))
    (test-equal 3 (length parts))
    (test-equal
	'(((index . 0) (content-type . "text/plain") (size . 1174))
	  ((index . 1) (content-type . "text/x-vcard") (attachment? . #t) (size . 306)
	   (filename . "mihailim.vcf"))
	  ((index . 2) (content-type . "text/plain") (size . 153)))
      (map (lambda (part) (mime-part->alist part)) parts))

    (let ((port (make-port (car parts))))
      (test-assert (port? port))
      (test-assert (input-port? port))
      (test-assert (not (port-closed? port)))
      (test-equal "Marco Bambini wrote:" (get-string-n port 20)))

    (test-end "test-message-parts")))

(define (test-message-labels)
  (test-begin "test-message-labels")
  (let* ((perfmsgs (mfind "label:performance"))
	 (msg (car perfmsgs)))
    (test-equal 4 (length perfmsgs))
    (for-each (lambda (msg)
		(test-equal 1 (length (labels msg)))
		(test-equal "performance" (car (labels msg))))
	      perfmsgs)
    (test-assert (match-label? msg "performance"))
    (test-assert (not (match-label? msg "Performance")))
    (test-assert (match-label? msg (make-regexp "Performance" regexp/icase)))
    (test-assert (match-label? msg "performance\|antlers"))
    (test-assert (not (match-label? msg "mars\|twix"))))
  (test-end "test-message-labels"))

(define (test-message-new)
  (test-begin "test-message-new")
  (let ((msg (make-message (format #f "~a/testdir2/Foo/cur/mail5" (getenv "MU_TESTDATADIR"))))
	(tmpdir (getenv "MU_TESTTEMPDIR")))
    (test-equal "pics for you" (subject msg))
    (test-equal
	'(((index . 0) (content-type . "text/plain") (size . 27))
	  ((index . 1) (content-type . "image/jpeg") (size . 23881) (filename . "sittingbull.jpg"))
	  ((index . 2) (content-type . "image/jpeg") (size . 21566) (filename . "custer.jpg")))
      (map (lambda (part) (mime-part->alist part)) (mime-parts msg)))

    (test-equal "mime-part-0" (filename (list-ref (mime-parts msg) 0)))
    (test-equal "sittingbull.jpg" (filename (list-ref (mime-parts msg) 1)))
    (test-equal "custer.jpg" (filename (list-ref (mime-parts msg) 2)))

    (let* ((part (list-ref (mime-parts msg) 1))
	   (alist (mime-part->alist part))
	   (fname (format #f "~a/~a" tmpdir (assoc-ref alist 'filename))))
      (write-to-file part #:path fname)
      (test-assert (access? fname R_OK))
      ;; note, the 23881 is the _encoded_ size.
      (test-equal 17674 (stat:size (stat fname))))

    ;;(write-to-file (list-ref (mime-parts msg) 1))
    (test-end "test-message-new")))

(define (test-message-rfc822-part)
  ;; message/rfc822 parts are not GMimeParts; check we handle them.
  (test-begin "test-message-rfc822-part")
  (let* ((msg (make-message (format #f "~a/testdir2/wom_bat/cur/rfc822.1"
				    (getenv "MU_TESTDATADIR"))))
	 (parts (mime-parts msg))
	 (part (list-ref parts 1)))
    (test-equal 2 (length parts))
    (test-equal "message/rfc822" (assoc-ref (mime-part->alist part) 'content-type))
    (test-equal "hopjesvla.eml" (filename part))
    (test-equal "Return-Path: <cuux@example.com>"
      (get-string-n (make-port part) 31))
    (test-equal "Return-Path: <cuux@example.com>"
      (get-string-n (make-port part #:decode? #f) 31)))
  (test-end "test-message-rfc822-part"))

;; scripts are eval'd in their own module, so this shouldn't break:
(define (path . _) "/non-existent")

(define (test-user-module)
  (test-begin "test-user-module")
  (test-equal "Motörhead" (header (car (mfind "from:testmu@testmu.xx")) "Subject"))
  (test-assert (label? (car (mfind "label:performance")) "performance"))
  (test-end "test-user-module"))

(define (test-options)
  (test-begin "test-options")
  (let ((opts %options))
    (test-assert (>= (length opts) 4))
    ;; use assq, so we fail for non-existent keys
    (test-equal '(quiet? . #f) (assq 'quiet? opts))
    (test-equal '(debug? . #f) (assq 'debug? opts))
    (test-equal '(verbose? . #f) (assq 'verbose? opts))
    (test-equal '(mu-home . #f) (assq 'mu-home opts)))
  (test-end "test-options"))

(define (test-helpers)
  (test-begin "test-helpers")
  (setenv "TZ" "Europe/Helsinki")
  (tzset)
  (test-equal 1750077792 (string->time "2025-06-16T15:43:12" #:utc? #f))
  (test-equal 1750077792 (string->time "2025-06-16 12:43:12" #:utc? #t))
  (test-equal 1750075200 (string->time "2025-06-16  12" #:utc? #t))

  (test-equal "2025-06-16 12:43:12" (time->string 1750077792 #:utc? #t))
  (test-equal "2025-06-16 15:43:12" (time->string 1750077792 #:utc? #f))
  (test-equal "12:43:12" (time->string 1750077792 #:utc? #t #:format "%T"))

  (let* ((subject (field 'subject)))
    (test-assert subject)
    (test-equal (assoc-ref subject 'name) "subject")
    (test-equal (assoc-ref subject 'shortcut) #\s)
    (test-equal (assoc-ref subject 'search-type) 'phrase)
    (test-assert (assoc-ref subject 'value?)))

  ;; (define old-prefs %preferences)
  ;; (define %preferences '((utc? . #t) (short-date  . "%T %F")))
  ;; (test-equal "12:43:12 2025-06-16" (time->string 1750077792))
  ;; (set! %preferences old-prefs)

  (test-equal #f (time->string #f))
  (test-end "test-helpers"))

(define* (main _ #:rest args)
  (let ((runner (test-runner-simple)))
    (test-with-runner runner
      (test-begin "mu-scm-tests")

      (test-store)
      (test-basic-mfind)
      (test-mfind)
      (test-message-full)
      (test-message-more)
      (test-message-recips)
      (test-message-parts)
      (test-message-labels)
      (test-match-contact)
      (test-message-new)
      (test-message-rfc822-part)
      (test-user-module)
      (test-options)
      (test-helpers)

      (test-end "mu-scm-tests")
      (exit (test-runner-fail-count runner)))))
