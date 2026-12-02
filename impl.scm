(define (rot13 str)
  (define (rotate-char c)
    (cond ((char<=? #\a c #\z)
           (integer->char (+ (modulo (+ (- (char->integer c) (char->integer #\a)) 13) 26)
                            (char->integer #\a))))
          ((char<=? #\A c #\Z)
           (integer->char (+ (modulo (+ (- (char->integer c) (char->integer #\A)) 13) 26)
                            (char->integer #\A))))
          (else c)))
  (list->string (map rotate-char (string->list str))))

(define generate (document.getElementById "generate"))
(define clear (document.getElementById "clear"))
(define nsfw (document.getElementById "nsfw"))
(define spotify (document.getElementById "spotify"))
(define output (document.getElementById "output"))
(define fta (document.getElementById "fta"))
(define fts (document.getElementById "fts"))
(define topic (document.getElementById "topic"))
(define word-contained (document.getElementById "word-contained"))
(define song-of-year (document.getElementById "song-of-year"))

(define words-in-title
  '("irgendein Land" "'Liebe / Love'" "'Hass / Hate'" "irgendeine Zahl"
    "irgendeine Jahreszeit" "'Junge / Boy'" "'Maedchen / Girl'" "irgendein Biom"
    "'Feuer / Fire'" "'Herz / Heart'" "'Regen / Rain'" "'Traum / Dream'" "irgendeine Stadt" "'Nacht / Night'" "'allein / alone'"
    "Vor- / Nachname" "5 oder mehr Woerter" "Punktuierung / Sonderzeichen (nicht teil eines Scriptes)" "'Ich / I'" "'Du / You'"
    "5 Buchstaben oder weniger" "irgendein Tier" "eine Wortwiederholung" "einen Rechtschreibfehler" "eine Richtung"
    "eine Farbe" "'Himmel / Sky'" "Begruessung"))

(define topics
  '("Gaming" "Kulturell bereichernde Musik"
    "70s (1970-1979)" "80s (1980-1989)" "90s (1990-1999)" "00s (2000-2009)" "scuffed songtitel"
    "Meme songs" "toter Kuenstler" "SAUFLIEDER!!!!"
    "Baustelle" "Jahreszeiten / Monate" "Lieder aus Medien" "Irgendwas mit Essen" "Irgendwas mit Trinken"
    "Lieder auf Deutsch"
    "Cover / Remix" "Unbekannte Songs von bekannten Kuenstler (1 Song >100m)" "Song mit Rechtschreibfehler" "Weihnachtslieder"
    "Rock / Metal" "Elektronische Musik" "Pop" "Rap / Hip Hop"))

(define words-in-title-r18-obf
  '("vetraqjrypur Qebtra" "vetraqjnf zvg Frk" "vetraqrva Nyubxby"))

(define topics-r18-obf
  '("Frk" "Qebtraresnuehat" "Rebgvfpur Zhfvx" "Fgevcpyho ivorf"))

(define words-in-title-r18 (map rot13 words-in-title-r18-obf))
(define topics-r18 (map rot13 topics-r18-obf))

(define title-words (list->vector words-in-title))
(define topic-words (list->vector topics))
(define title-words-r18 (list->vector words-in-title-r18))
(define topic-words-r18 (list->vector topics-r18))

(define capacities
  (vector 26 26 (vector-length topic-words) (vector-length title-words)
          50 300 30 100 (vector-length topic-words-r18)
          (vector-length title-words-r18)))

(define pools (make-vector 10))
(define remaining (make-vector 10))
(define available (make-vector 8))
(define available-count 0)

(define (clear-all-caches)
  (do ((i 0 (+ i 1)))
      ((= i 10))
    (let ((size (vector-ref capacities i)))
      (vector-set! pools i (make-vector size #f))
      (vector-set! remaining i size))))

(define (fast-rand-int max)
  (floor (* (Math.random) max)))

(define (pool-value pool idx)
  (let ((value (vector-ref pool idx)))
    (if (eq? value #f) idx value)))

(define (draw-index category idx)
  (let* ((pool (vector-ref pools category))
         (last (- (vector-ref remaining category) 1))
         (value (pool-value pool idx)))
    (vector-set! pool idx (pool-value pool last))
    (vector-set! remaining category last)
    value))

(define (draw-from-pool category adult-category adult-enabled)
  (let* ((base-count (vector-ref remaining category))
         (adult-count (if adult-enabled (vector-ref remaining adult-category) 0))
         (idx (fast-rand-int (+ base-count adult-count))))
    (if (< idx base-count)
        (draw-index category idx)
        (+ (vector-ref capacities category)
           (draw-index adult-category (- idx base-count))))))

(define (draw-simple category)
  (draw-index category (fast-rand-int (vector-ref remaining category))))

(define (add-category category count)
  (if (> count 0)
      (begin
        (vector-set! available available-count category)
        (set! available-count (+ available-count 1)))))

(define (format-words idx base adult)
  (let ((count (vector-length base)))
    (if (< idx count)
        (vector-ref base idx)
        (vector-ref adult (- idx count)))))

(define (format-category category adult-enabled)
  (case category
    ((0) (string-append "Song beginnt mit: "
                        (string (integer->char (+ (char->integer #\A) (draw-simple 0))))))
    ((1) (string-append "Artist beginnt mit: "
                        (string (integer->char (+ (char->integer #\A) (draw-simple 1))))))
    ((2) (string-append "Topic: "
                        (format-words (draw-from-pool 2 8 adult-enabled) topic-words topic-words-r18)))
    ((3) (string-append "Songtitel muss "
                        (format-words (draw-from-pool 3 9 adult-enabled) title-words title-words-r18)
                        " im titel haben."))
    ((4) (string-append "Daylist Nr. " (number->string (+ 1 (draw-simple 4))) "."))
    ((5) (let ((idx (draw-simple 5)))
           (string-append "Daily Mix " (number->string (+ 1 (quotient idx 50)))
                          " Song Nr. " (number->string (+ 1 (modulo idx 50))))))
    ((6) (string-append "Release Radar Nr. " (number->string (+ 1 (draw-simple 6))) "."))
    ((7) (string-append "Top Songs Nr. " (number->string (+ 1 (draw-simple 7))) "."))))

(define (generate-random-category)
  (let ((title-enabled fts.checked)
        (artist-enabled fta.checked)
        (topic-enabled topic.checked)
        (word-enabled word-contained.checked)
        (spotify-enabled spotify.checked)
        (year-enabled song-of-year.checked)
        (adult-enabled nsfw.checked))
    (set! available-count 0)
    (if title-enabled (add-category 0 (vector-ref remaining 0)))
    (if artist-enabled (add-category 1 (vector-ref remaining 1)))
    (if topic-enabled
        (add-category 2 (+ (vector-ref remaining 2)
                           (if adult-enabled (vector-ref remaining 8) 0))))
    (if word-enabled
        (add-category 3 (+ (vector-ref remaining 3)
                           (if adult-enabled (vector-ref remaining 9) 0))))
    (if spotify-enabled
        (begin
          (add-category 4 (vector-ref remaining 4))
          (add-category 5 (vector-ref remaining 5))
          (add-category 6 (vector-ref remaining 6))))
    (if year-enabled (add-category 7 (vector-ref remaining 7)))
    (cond ((> available-count 0)
           (format-category (vector-ref available (fast-rand-int available-count)) adult-enabled))
          ((or title-enabled artist-enabled topic-enabled word-enabled spotify-enabled year-enabled)
           "All selected categories have been exhausted. Please clear the topics.")
          (else "No categories selected."))))

(define has-output #f)
(define copy-btn #f)
(define current-content "")
(define copy-token 0)

(define (finish-copy token label)
  (if (= token copy-token)
      (begin
        (set! copy-btn.textContent label)
        (window.setTimeout (lambda ()
                             (if (= token copy-token)
                                 (begin
                                   (set! copy-btn.textContent "Copy")
                                   (set! copy-btn.disabled #f))))
                           1000))))

(define (copy-to-clipboard)
  (set! copy-token (+ copy-token 1))
  (let ((token copy-token))
    (set! copy-btn.disabled #t)
    (if navigator.clipboard
        (--> '>(navigator.clipboard.writeText current-content)
             (then (lambda () (finish-copy token "Copied!"))
                   (lambda (err) (finish-copy token "Copy failed!"))))
        (finish-copy token "Copy failed!"))))

(define (create-new-output content)
  (set! current-content content)
  (set! copy-token (+ copy-token 1))
  (if (not copy-btn)
      (begin
        (set! copy-btn (document.createElement "button"))
        (set! copy-btn.className "copy-btn")
        (set! copy-btn.type "button")
        (set! copy-btn.onclick (lambda (event)
                                 (event.stopPropagation)
                                 (copy-to-clipboard)))))
  (output.replaceChildren content)
  (output.appendChild copy-btn)
  (set! has-output #t)
  (set! copy-btn.textContent "Copy")
  (set! copy-btn.disabled #f))

(define (select-output)
  (if has-output
      (let* ((range (document.createRange))
             (selection (window.getSelection)))
        (range.selectNodeContents output.firstChild)
        (selection.removeAllRanges)
        (selection.addRange range))))

(set! output.onclick select-output)

(set! generate.onclick (lambda ()
                         (create-new-output (generate-random-category))))

(set! clear.onclick (lambda ()
                      (if (confirm "Are you sure? This will cause possible repeats.")
                          (begin
                            (clear-all-caches)
                            (create-new-output "Output will be here.")))))

(clear-all-caches)
