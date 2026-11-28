#!/usr/bin/guile -s
!#
(use-modules (ice-9 format))
(use-modules (srfi srfi-19))
(use-modules (rnrs io ports))   ; get-string-n
(use-modules (web uri))

;; CGI script must print the HTTP header followed by a blank line

(define (all-digits? s)
  (and (> (string-length s) 0)
       (string-every char-numeric? s)))

(define (parse-query-string qs)
  (if (equal? qs "")
    '()
    (map (lambda (pair)
         (let ((kv (string-split pair #\=)))
           ;(cons (car kv) (cadr kv))))
           (cons (car kv) (if (null? (cdr kv)) "" (cadr kv)))))
       (string-split qs #\&))))

;(define (query-string) "diehard=130")
(define (query-string)
  (getenv "QUERY_STRING"))

(define (read-post-body)
  (let ((len (string->number (or (getenv "CONTENT_LENGTH") "0"))))
    (if (and len (> len 0))
      (let loop ((n len) (acc '()))
        (if (= n 0)
          (list->string (reverse acc))
          (let ((c (read-char)))
            (if (eof-object? c)
              (list->string (reverse acc))
              (loop (- n 1) (cons c acc))))))
        "")))

(define (form-decode s)
  (uri-decode (string-map (lambda (c) (if (char=? c #\+) #\space c)) s)))

(define (parse-form body)
  (if (string-null? body)
    '()
    (map (lambda (pair)
           (let ((i (string-index pair #\=)))
             (if i
               (cons (form-decode (substring pair 0 i))
                     (form-decode (substring pair (+ i 1))))
               (cons (form-decode pair) ""))))
         (string-split body #\&))))

(define (respond status body)
  (display (string-append "Status: " status "\n"))
  (display "Content-Type: text/html; charset=utf-8\n\n")
  (display body))

(define (error-msg msg)
  (format #f msg))

(define (run-html ticks space)
  (let ((port (open-output-string)))
    (run ticks space port)
    (get-output-string port)))

(define (request-method)
  (getenv "REQUEST_METHOD"))

(define form
   (parse-form (read-post-body)))

(define (build-space lst)
  (map (lambda (x) (cons x 'alive)) lst))

(define tester (build-space '()))
(define blinker
  (build-space '((2 . 2)  (2 . 3)  (2 . 4))))
(define glider
  (build-space '((1 . 1) (2 . 1) (3 . 1) (3 . 2) (2 . 3))))
(define diehard
  (build-space '((1 . 2) (2 . 2) (2 . 3) (7 . 1) (6 . 3) (7 . 3) (8 . 3))))
(define toad
  (build-space '((1 . 2) (2 . 2) (2 . 3) (3 . 3) (3 . 2) (4 . 3))))
(define penta-decathlon
  (build-space '((1 . 2) (2 . 2) (3 . 1) (3 . 3) (4 . 2) (5 . 2) (6 . 2) (7 . 2) (8 . 1) (8 . 3) (9 . 2) (10 . 2))))
(define acorn
  (build-space '((1 . 3) (2 . 1) (2 . 3) (4 . 2) (5 . 3) (6 . 3) (7 . 3))))

(define patterns (list (cons "glider" glider)  (cons "toad" toad) (cons "blinker" blinker) (cons "diehard" diehard) (cons "penta-decathlon" penta-decathlon) (cons "acorn" acorn)))

(define (build-form-options patterns selected)
  (let* ((just (map (lambda (x) (car x)) patterns))
         (options (map (lambda (x) (string-append "<option value=\"" x "\"" (if (equal? x selected) " selected" "") ">" (string-upcase (substring x 0 1)) (substring x 1) "</option>" )) just)))
    options))

(define (build-form patterns selected)
  (string-append
    "<form class=\"controls\" action=\"./index.cgi\" method=\"post\"><div class=\"field\"><label for=\"pattern\">Pattern</label><select id=\"pattern\" name=\"pattern\">"
    (apply string-append (build-form-options patterns selected))
    "</select></div><div class=\"field\"> <label for=\"gens\">Generations</label> <input type=\"number\" id=\"gens\" name=\"gens\" value=\"25\" min=\"1\" max=\"500\"> </div> <button type=\"submit\">Run ?</button> </form>"))

(define (select-space s)
  (let* ((p (assoc-ref patterns s)))
    (if p p glider)))

(define (handle-get)
  (let* ((parms (parse-query-string (query-string))))
    ;(respond "200 OK" (format #f "~a" parms))))
    (cond
      ((equal? (length parms) 1)
       (let* ((parm (car parms)))
         (respond "200 OK" (format-html (run-html (string->number (cdr parm)) (select-space (car parm))) (car parm)))))
      ((equal? (length parms) 0) (respond "200 OK" (format-html " " "")))
      (else (respond "400 Bad Request" "")))))

(define (handle-post)
  (let*
    ((f form))
    (respond "200 OK" (format-html (run-html (string->number (assoc-ref f "gens")) (select-space (assoc-ref f "pattern"))) (assoc-ref f "pattern") ))))

(define (surrounding-peers x y)
  (list
    (cons (+ x 1) y)
    (cons (- x 1) y)
    (cons x (+ y 1))
    (cons x (- y 1))
    (cons (- x 1) (- y 1))
    (cons (+ x 1) (+ y 1))
    (cons (- x 1) (+ y 1))
    (cons (+ x 1) (- y 1))))

(define (first v) (car v))
(define (second v) (cdr v))
(define (range start end step)
  (let loop ((i start) (acc '()))
    (if (>= i end) (reverse acc)
        (loop (+ i step) (cons i acc)))))

(define (show space port)
  (if (equal? (length space) 0)
    (newline port)
    (let
      ((minx (apply min (map (lambda (x) (first (first x))) space)))
       (maxx (apply max (map (lambda (x) (first (first x))) space)))
       (miny (apply min (map (lambda (x) (second (first x))) space)))
       (maxy (apply max (map (lambda (x) (second (first x))) space)))
       (margin 0))
      (for-each
        (lambda (y)
          (for-each
            (lambda (x)
              (if
                (equal? (assoc (cons x y) space)
                        (cons (cons x y) 'alive))
                (display "X" port)
                (display "." port))
              (if (equal? x maxx) (newline port)))
            (range (- minx margin) (+ maxx margin 1) 1 )))
        (range (- miny margin) (+ maxy margin 1) 1))(newline port))))

(define (live-neighbours loc space)
  (let (
    (l (map (lambda (x) (if (equal? (assoc x space) (cons x 'alive)) 'alive 'dead))
         (surrounding-peers
           (first loc)
           (second loc)))))
    (length (filter (lambda (x) (equal? x 'alive)) l))))

(define (select-alive space)
  (filter
    (lambda (x) (equal? (second x) 'alive))
    space))

(define (evolve cell space)
  (let* (
        (live (live-neighbours (first cell) space))
        (to (if (equal? (second cell) 'alive)
              (cond
                ((or (equal? live 2) (equal? live 3))
                 (cons (first cell) 'alive))
                (else (cons (first cell) 'dead)))
              (cond
                ((equal? live 3)
                 (cons (first cell) 'alive))
                (else (cons (first cell) 'dead))))))
    to))

(define (pad space)
  (if (equal? (length space) 0)
    space
    (let (
           (minx (apply min (map (lambda (x) (first (first x))) space)))
           (maxx (apply max (map (lambda (x) (first (first x))) space)))
           (miny (apply min (map (lambda (x) (second (first x))) space)))
           (maxy (apply max (map (lambda (x) (second (first x))) space)))
           (margin 2))
      (apply
        append
        (map
          (lambda (y)
            (map
              (lambda (x)
                (if (equal? (assoc (cons x y) space) (cons (cons x y) 'alive))
                  (cons (cons x y) 'alive)
                  (cons (cons x y) 'dead)))
              (range (- minx margin) (+ maxx margin 1) 1 )))
          (range (- miny margin) (+ maxy margin 1) 1))))))

(define* (run tick space port)
  (display "<div class=\"generation\">" port)
  (display "<span style=\"font-size: 0.5em;color:orange\">" port)
  (if (> (length space) 0)
    (let
      ((x (apply min (map (lambda (x) (first (first x))) space)))
      (y (apply min (map (lambda (x) (second (first x))) space))))
      (display (string-append (number->string x) ","  (number->string y)) port))
    (display "_,_" port))
  (display "</span>" port)

  (newline port)
  (newline port)
  (show space port)
  (display "</div>" port)
  (newline port)
  (if (equal? tick 0)
    space
    (let*
      ((padded (pad space))
       (e (map (lambda (x) (evolve x padded)) padded))
       (alive (select-alive e)))
    (run (- tick 1) alive port))))

(define (test1)
  (and
    (equal? 1 (live-neighbours (cons 2 2) blinker))
    (equal? 2 (live-neighbours (cons 2 3) blinker))
    (equal? `(((6 . -4) . alive) ((7 . -4) . alive) ((8 . -4) . alive) ((8 . -3) . alive) ((7 . -2) . alive)) (run 20 glider #f))
    (equal? `() (run 130 diehard #f))))

(define (respond status body)
  (display (string-append "Status: " status "\n"))
  (display "Content-Type: text/html; charset=utf-8\n\n")
  (display body))

(define (error-msg msg)
  (format #f "
<!doctype html>
<html>
<head>
<title>Tom's Tilde Club</title>
<meta charset=\"UTF-8\" />
<meta http-equiv=\"X-UA-Compatible\" content=\"IE=edge\" />
<meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0\" />
<link rel=\"stylesheet\" href=\"style.css?t=2\">
<style>
.container {
  display: flex;
  flex-wrap: wrap;
  gap: 10px;
}
.generation {
  border: 1px solid red;
  font-family: monospace;
  white-space: pre;
}
a {
  color: orange;
}
</style>
</head>
<body>
~a
</body>
</html>
          " msg))

(define (format-html s selected)
  (format #f (string-append "
<!doctype html>
<html>
<head>
<title>Tom's Tilde Club</title>
<meta charset=\"UTF-8\" />
<meta http-equiv=\"X-UA-Compatible\" content=\"IE=edge\" />
<meta name=\"viewport\" content=\"width=device-width, initial-scale=1.0\" />
<link rel=\"stylesheet\" href=\"style.css?t=2\">
<style>
.container {
  display: flex;
  flex-wrap: wrap;
  gap: 10px;
}
.generation {
  border: 1px solid red;
  font-family: monospace;
  white-space: pre;
}
a {
  color: orange;
}
.controls {
  display: flex;
  flex-wrap: wrap;
  align-items: flex-end;
  gap: 16px;
  padding: 16px;
  margin: 16px 0;
  border: 1px solid orange;
  border-radius: 6px;
  font-family: monospace;
  max-width: 520px;
}
.field {
  display: flex;
  flex-direction: column;
  gap: 4px;
}
.field label {
  font-size: 0.8em;
  text-transform: uppercase;
  letter-spacing: 0.05em;
  color: orange;
}
.controls select,
.controls input {
  font: inherit;
  padding: 6px 8px;
  border: 1px solid #888;
  border-radius: 4px;
  background: transparent;
  color: inherit;
}
.controls input[type=\"number\"] {
  width: 6em;
}
.controls select:focus,
.controls input:focus {
  outline: 2px solid orange;
  outline-offset: 1px;
}
.controls button {
  font: inherit;
  padding: 7px 16px;
  border: none;
  border-radius: 4px;
  background: orange;
  color: #000;
  cursor: pointer;
}
.controls button:hover {
  filter: brightness(1.1);
}
</style>
</head>
  <body>
<h1>(Another) Conway's Game of Life</h1>
<p>Powered by Guile</p>"
(build-form patterns selected)
"
<br/>
<div class=\"container\">
~a
</div>
<br/>
<a href=\"https://tilde.club\">
  <img src=\"./images/tildeclub.gif\" >
</a>
  </body>
</html>
"
)
s
))


(cond
  ((equal? (request-method) "GET")
   (handle-get))
  ((equal? (request-method) "POST")
   (handle-post))
  (else (respond "400 Bad Request" (format-html "Unsupported Method" ""))))

