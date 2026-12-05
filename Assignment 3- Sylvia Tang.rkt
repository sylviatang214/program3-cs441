
#lang racket

;; ============================================================
;; 1. LEXER
;; ============================================================

(define (read-file path)
  (with-input-from-file path
    (λ () (port->string (current-input-port)))))

(define keywords
  (hash "program"   'PROGRAM
        "decl"      'DECL
        "as"        'AS
        "int"       'TYPE
        "real"      'TYPE
        "string"    'TYPE
        "bool"      'TYPE
        "routine"   'ROUTINE
        "returns"   'RETURNS
        "invoke"    'INVOKE
        "yield"     'YIELD
        "loop"      'LOOP
        "until"     'UNTIL
        "do"        'DO
        "choose"    'CHOOSE
        "match"     'MATCH
        "otherwise" 'OTHERWISE
        "and"       'AND
        "or"        'OR
        "not"       'NOT
        "yes"       'BOOL
        "no"        'BOOL
        "maybe"     'BOOL))

(define (tokenize input)
  (define len (string-length input))

  (define (skip-whitespace-and-comments i)
    (cond
      [(>= i len) i]
      [(char-whitespace? (string-ref input i))
       (skip-whitespace-and-comments (+ i 1))]
      ;; Line comment: -- ... \n
      [(and (< (+ i 1) len)
            (char=? (string-ref input i) #\-)
            (char=? (string-ref input (+ i 1)) #\-))
       (let loop ([j (+ i 2)])
         (if (or (>= j len) (char=? (string-ref input j) #\newline))
             (skip-whitespace-and-comments j)
             (loop (+ j 1))))]
      [else i]))

  (define (lex i acc)
    (define pos (skip-whitespace-and-comments i))
    (if (>= pos len)
        (reverse (cons (cons 'EOF 'EOF) acc))
        (let ([sub (substring input pos)])
          (cond
            ;; Backtick-delimited strings: `...`
            [(char=? (string-ref input pos) #\`)
             (let ([m (regexp-match #px"^`([^`]*)`" sub)])
               (if m
                   (lex (+ pos (string-length (car m)))
                        (cons (cons 'STR (cadr m)) acc))
                   (error "Lexer error: unterminated string literal near"
                          (substring sub 0 (min 20 (string-length sub))))))]

            ;; Multi-character operators
            [(regexp-match #px"^=>" sub) (lex (+ pos 2) (cons (cons 'ARROW "=>") acc))]
            [(regexp-match #px"^==" sub) (lex (+ pos 2) (cons (cons 'COMP "==") acc))]
            [(regexp-match #px"^!=" sub) (lex (+ pos 2) (cons (cons 'COMP "!=") acc))]
            [(regexp-match #px"^/=" sub) (lex (+ pos 2) (cons (cons 'COMP "/=") acc))]
            [(regexp-match #px"^>=" sub) (lex (+ pos 2) (cons (cons 'COMP ">=") acc))]
            [(regexp-match #px"^<=" sub) (lex (+ pos 2) (cons (cons 'COMP "<=") acc))]

            ;; Single-character operators & delimiters
            [(regexp-match #px"^>" sub)  (lex (+ pos 1) (cons (cons 'COMP ">") acc))]
            [(regexp-match #px"^<" sub)  (lex (+ pos 1) (cons (cons 'COMP "<") acc))]
            [(regexp-match #px"^\\+" sub) (lex (+ pos 1) (cons (cons 'PLUS "+") acc))]
            [(regexp-match #px"^-" sub)  (lex (+ pos 1) (cons (cons 'MINUS "-") acc))]
            [(regexp-match #px"^\\*" sub) (lex (+ pos 1) (cons (cons 'MUL "*") acc))]
            [(regexp-match #px"^/" sub)  (lex (+ pos 1) (cons (cons 'DIV "/") acc))]
            [(regexp-match #px"^~" sub)  (lex (+ pos 1) (cons (cons 'CONCAT "~") acc))]
            [(regexp-match #px"^\\(" sub) (lex (+ pos 1) (cons (cons 'LPAREN "(") acc))]
            [(regexp-match #px"^\\)" sub) (lex (+ pos 1) (cons (cons 'RPAREN ")") acc))]
            [(regexp-match #px"^\\[" sub) (lex (+ pos 1) (cons (cons 'LBRACK "[") acc))]
            [(regexp-match #px"^\\]" sub) (lex (+ pos 1) (cons (cons 'RBRACK "]") acc))]
            [(regexp-match #px"^\\{" sub) (lex (+ pos 1) (cons (cons 'LBRACE "{") acc))]
            [(regexp-match #px"^\\}" sub) (lex (+ pos 1) (cons (cons 'RBRACE "}") acc))]
            [(regexp-match #px"^;" sub)  (lex (+ pos 1) (cons (cons 'SEMI ";") acc))]
            [(regexp-match #px"^," sub)  (lex (+ pos 1) (cons (cons 'COMMA ",") acc))]
            [(regexp-match #px"^:" sub)  (lex (+ pos 1) (cons (cons 'COLON ":") acc))]

            ;; Numbers (int or real)
            [(regexp-match #px"^[0-9]+(\\.[0-9]+)?" sub)
             => (λ (m)
                  (let ([lexeme (car m)])
                    (lex (+ pos (string-length lexeme))
                         (cons (cons 'NUM (string->number lexeme)) acc))))]

            ;; Identifiers & Keywords
            [(regexp-match #px"^[A-Za-z_][A-Za-z0-9_]*" sub)
             => (λ (m)
                  (let* ([lexeme (car m)]
                         [kw (hash-ref keywords lexeme #f)])
                    (lex (+ pos (string-length lexeme))
                         (cons (cond
                                 [(eq? kw 'BOOL) (cons 'BOOL (string->symbol lexeme))]
                                 [kw             (cons kw lexeme)]
                                 [else           (cons 'ID lexeme)])
                               acc))))]

            [else
             (error "Lexer error: unrecognized token near"
                    (substring sub 0 (min 15 (string-length sub))))]))))

  (lex 0 '()))

;; ============================================================
;; 2. RECURSIVE-DESCENT PARSER
;; ============================================================

(define (parse-tokens tok-list)
  (define tokens tok-list)

  (define (peek) (if (null? tokens) (cons 'EOF 'EOF) (car tokens)))
  (define (peek-type) (car (peek)))
  (define (peek-val) (cdr (peek)))

  (define (consume!)
    (if (null? tokens)
        (error "Parse error: unexpected EOF")
        (let ([t (car tokens)])
          (set! tokens (cdr tokens))
          t)))

  (define (expect expected-type)
    (let ([t (peek)])
      (if (eq? (car t) expected-type)
          (consume!)
          (error (format "Parse error: expected ~a, got ~a (~a)"
                         expected-type (car t) (cdr t))))))

  (define (optional-semi!)
    (when (eq? (peek-type) 'SEMI)
      (consume!)))

  ;; Program: program <ID> { <stmt-list> }
  (define (parse-program)
    (expect 'PROGRAM)
    (define name (cdr (expect 'ID)))
    (expect 'LBRACE)
    (define stmts (parse-stmt-list))
    (expect 'RBRACE)
    (expect 'EOF)
    (list 'program name stmts))

  (define (parse-stmt-list)
    (let loop ([acc '()])
      (if (or (eq? (peek-type) 'RBRACE) (eq? (peek-type) 'EOF))
          (reverse acc)
          (loop (cons (parse-stmt) acc)))))

  (define (parse-stmt)
    (case (peek-type)
      [(DECL)    (parse-decl)]
      [(ROUTINE) (parse-routine)]
      [(LOOP)    (parse-loop)]
      [(CHOOSE)  (parse-choose)]
      [(YIELD)   (parse-yield)]
      [else
       ;; Either `<expr> => <id>;` or standalone `invoke <id>(...);`
       (let ([e (parse-expr)])
         (cond
           [(eq? (peek-type) 'ARROW)
            (consume!)
            (define target (cdr (expect 'ID)))
            (expect 'SEMI)
            (list 'assign e target)]
           [(and (pair? e) (eq? (car e) 'invoke))
            (expect 'SEMI)
            e]
           [else
            (error (format "Parse error: expected '=>' after expression, got ~a"
                           (peek-type)))]))]))

  ;; decl x, y as int;
  (define (parse-decl)
    (expect 'DECL)
    (define ids
      (let loop ([acc (list (cdr (expect 'ID)))])
        (if (eq? (peek-type) 'COMMA)
            (begin (consume!)
                   (loop (cons (cdr (expect 'ID)) acc)))
            (reverse acc))))
    (expect 'AS)
    (define typ (cdr (expect 'TYPE)))
    (optional-semi!)
    (list 'decl ids typ))

  ;; routine name(p1 : real, p2 : int) returns real { ... }
  (define (parse-routine)
    (expect 'ROUTINE)
    (define name (cdr (expect 'ID)))
    (expect 'LPAREN)
    (define params
      (if (eq? (peek-type) 'RPAREN)
          '()
          (let loop ([acc '()])
            (define p-name (cdr (expect 'ID)))
            (expect 'COLON)
            (define p-type (cdr (expect 'TYPE)))
            (define next-acc (cons p-name acc))
            (if (eq? (peek-type) 'COMMA)
                (begin (consume!) (loop next-acc))
                (reverse next-acc)))))
    (expect 'RPAREN)
    (define ret-type
      (if (eq? (peek-type) 'RETURNS)
          (begin (consume!) (cdr (expect 'TYPE)))
          'void))
    (expect 'LBRACE)
    (define body (parse-stmt-list))
    (expect 'RBRACE)
    (optional-semi!)
    (list 'routine name params ret-type body))

  ;; loop until [ <expr> ] do { <stmts> } [;]
  (define (parse-loop)
    (expect 'LOOP)
    (expect 'UNTIL)
    (expect 'LBRACK)
    (define guard (parse-expr))
    (expect 'RBRACK)
    (expect 'DO)
    (expect 'LBRACE)
    (define body (parse-stmt-list))
    (expect 'RBRACE)
    (optional-semi!)
    (list 'loop-until guard body))

;; choose [ <expr> ] match { <stmts> } [otherwise { <stmts> }] [;]
  (define (parse-choose)
    (expect 'CHOOSE)
    (expect 'LBRACK)
    (define guard (parse-expr))
    (expect 'RBRACK)
    (expect 'MATCH)
    (expect 'LBRACE)
    (define match-body (parse-stmt-list))
    (expect 'RBRACE)
    (define otherwise-body
      (if (eq? (peek-type) 'OTHERWISE)
          (let ()
            (consume!)
            (expect 'LBRACE)
            (define b (parse-stmt-list))
            (expect 'RBRACE)
            b)
          '()))
    (optional-semi!)
    (list 'choose guard match-body otherwise-body))

  ;; yield <expr>;
  (define (parse-yield)
    (expect 'YIELD)
    (define e (parse-expr))
    (expect 'SEMI)
    (list 'yield e))

  ;; ---- Expressions (by precedence) ----
  (define (parse-expr) (parse-or))

  (define (parse-or)
    (let loop ([left (parse-and)])
      (if (eq? (peek-type) 'OR)
          (begin (consume!)
                 (loop (list 'binary-op "or" left (parse-and))))
          left)))

  (define (parse-and)
    (let loop ([left (parse-not)])
      (if (eq? (peek-type) 'AND)
          (begin (consume!)
                 (loop (list 'binary-op "and" left (parse-not))))
          left)))

  (define (parse-not)
    (if (eq? (peek-type) 'NOT)
        (begin (consume!)
               (list 'not (parse-not)))
        (parse-comp)))

  (define (parse-comp)
    (define left (parse-add))
    (if (eq? (peek-type) 'COMP)
        (let ([op (cdr (consume!))])
          (list 'binary-op op left (parse-add)))
        left))

  (define (parse-add)
    (let loop ([left (parse-mul)])
      (if (memq (peek-type) '(PLUS MINUS CONCAT))
          (let ([op (cdr (consume!))])
            (loop (list 'binary-op op left (parse-mul))))
          left)))

  (define (parse-mul)
    (let loop ([left (parse-unary)])
      (if (memq (peek-type) '(MUL DIV))
          (let ([op (cdr (consume!))])
            (loop (list 'binary-op op left (parse-unary))))
          left)))

  (define (parse-unary)
    (case (peek-type)
      [(MINUS) (consume!) (list 'binary-op "-" (list 'lit 0) (parse-unary))]
      [(PLUS)  (consume!) (parse-unary)]
      [else    (parse-primary)]))

  (define (parse-primary)
    (case (peek-type)
      [(NUM)  (list 'lit (cdr (consume!)))]
      [(STR)  (list 'lit (cdr (consume!)))]
      [(BOOL) (list 'lit (cdr (consume!)))]
      [(ID)   (list 'var (cdr (consume!)))]
      [(INVOKE)
       (consume!)
       (define fn-name (cdr (expect 'ID)))
       (expect 'LPAREN)
       (define args
         (if (eq? (peek-type) 'RPAREN)
             '()
             (let loop ([acc (list (parse-expr))])
               (if (eq? (peek-type) 'COMMA)
                   (begin (consume!) (loop (cons (parse-expr) acc)))
                   (reverse acc)))))
       (expect 'RPAREN)
       (list 'invoke fn-name args)]
      [(LPAREN)
       (consume!)
       (define e (parse-expr))
       (expect 'RPAREN)
       e]
      [else
       (error (format "Parse error: unexpected token in expression: ~a (~a)"
                      (peek-type) (peek-val)))]))

  (parse-program))

;; ============================================================
;; 3. LEXICAL ENVIRONMENT (LIST OF IMMUTABLE HASH FRAMES)
;; ============================================================

(struct Closure (params body defining-env) #:transparent)

;; Normalize a single hash (from Program 1 tests) into a 1-frame env
(define (normalize-env env)
  (if (hash? env) (list env) env))

;; Lookup: left (local) to right (global); returns 'maybe if unbound
(define (lookup-env env name)
  (let ([frames (normalize-env env)])
    (cond
      [(null? frames) 'maybe]
      [(hash-has-key? (car frames) name) (hash-ref (car frames) name)]
      [else (lookup-env (cdr frames) name)])))

;; Bind in the innermost (current) frame only (used by decl & routine)
(define (bind-local env name val)
  (let ([frames (normalize-env env)])
    (cons (hash-set (car frames) name val) (cdr frames))))

;; Update: modify innermost frame where `name` exists; else bind locally
(define (update-env env name val)
  (let ([frames (normalize-env env)])
    (define (update-existing fs)
      (cond
        [(null? fs) #f]
        [(hash-has-key? (car fs) name)
         (cons (hash-set (car fs) name val) (cdr fs))]
        [else
         (let ([rest (update-existing (cdr fs))])
           (and rest (cons (car fs) rest)))]))
    (or (update-existing frames)
        (cons (hash-set (car frames) name val) (cdr frames)))))

;; ============================================================
;; 4. ENGINE 1: 3VL EXPRESSION EVALUATOR (eval-expr)
;; ============================================================

(define (bool-val? v)
  (memq v '(yes no maybe)))

(define (unwrap-val v)
  (if (and (pair? v) (eq? (car v) 'lit)) (cadr v) v))

(define (eval-not val)
  (match (unwrap-val val)
    ['yes   'no]
    ['no    'yes]
    ['maybe 'maybe]
    [_      'maybe]))

(define (apply-op op v1-raw v2-raw)
  (let ([v1 (unwrap-val v1-raw)]
        [v2 (unwrap-val v2-raw)])
    (cond
      [(or (eq? v1 'maybe) (eq? v2 'maybe)) 'maybe]
      [(equal? op "~")
       (if (and (string? v1) (string? v2)) (string-append v1 v2) 'maybe)]
      [(member op '("+" "-" "*" "/"))
       (if (and (number? v1) (number? v2))
           (match op
             ["+" (+ v1 v2)]
             ["-" (- v1 v2)]
             ["*" (* v1 v2)]
             ["/" (if (zero? v2) 'maybe (/ v1 v2))])
           'maybe)]
      [(member op '("<" "<=" ">" ">="))
       (if (and (number? v1) (number? v2))
           (match op
             ["<"  (if (< v1 v2) 'yes 'no)]
             ["<=" (if (<= v1 v2) 'yes 'no)]
             [">"  (if (> v1 v2) 'yes 'no)]
             [">=" (if (>= v1 v2) 'yes 'no)])
           'maybe)]
      [(member op '("==" "!=" "/="))
       (let ([same-type? (or (and (number? v1) (number? v2))
                             (and (string? v1) (string? v2))
                             (and (bool-val? v1) (bool-val? v2)))])
         (if same-type?
             (match op
               ["==" (if (equal? v1 v2) 'yes 'no)]
               [(or "!=" "/=") (if (not (equal? v1 v2)) 'yes 'no)])
             'maybe))]
      [else 'maybe])))

;; Evaluates an expression AST node; returns raw value (never mutates env)
(define (eval-expr-raw ast env)
  (match ast
    [(list 'lit v) v]
    [(list 'var name) (unwrap-val (lookup-env env name))]
    [(list 'not e) (eval-not (eval-expr-raw e env))]

    ;; Short-circuiting 3VL AND
    [(list 'binary-op "and" l r)
     (let ([v1 (eval-expr-raw l env)])
       (if (eq? v1 'no)
           'no
           (let ([v2 (eval-expr-raw r env)])
             (cond
               [(eq? v2 'no) 'no]
               [(and (eq? v1 'yes) (eq? v2 'yes)) 'yes]
               [else 'maybe]))))]

    ;; Short-circuiting 3VL OR
    [(list 'binary-op "or" l r)
     (let ([v1 (eval-expr-raw l env)])
       (if (eq? v1 'yes)
           'yes
           (let ([v2 (eval-expr-raw r env)])
             (cond
               [(eq? v2 'yes) 'yes]
               [(and (eq? v1 'no) (eq? v2 'no)) 'no]
               [else 'maybe]))))]

    [(list 'binary-op op l r)
     (apply-op op (eval-expr-raw l env) (eval-expr-raw r env))]

    ;; Function invocation inside an expression
    [(list 'invoke fn-name arg-exprs)
     (invoke-routine fn-name arg-exprs env)]

    [_ 'maybe]))

;; Public Engine 1: returns '(lit <val>)
(define (eval-expr ast env)
  (list 'lit (eval-expr-raw ast env)))

;; ============================================================
;; 5. ENGINE 2: STATEMENT RUNNER (interpret-stmt)
;; ============================================================

;; Helper: execute a routine with eager arg eval & lexical scoping
(define (invoke-routine fn-name arg-exprs caller-env)
  (let ([fn (lookup-env caller-env fn-name)])
    (if (not (Closure? fn))
        'maybe
        ;; 1. Argument Freeze (eager evaluation in caller's env)
        (let ([arg-vals (map (λ (e) (eval-expr-raw e caller-env)) arg-exprs)]
              [params   (Closure-params fn)])
          (if (not (= (length params) (length arg-vals)))
              'maybe
              ;; 2. Activation Setup & 3. Lexical Anchor
              (let* ([local-frame (for/hash ([p params] [v arg-vals])
                                    (values p v))]
                     [call-env (cons local-frame (Closure-defining-env fn))])
                (match (eval-stmt-list (Closure-body fn) call-env)
                  [(list 'yielded val _final-env) val]
                  [(list 'next _final-env) 'maybe])))))))

(define (eval-stmt-list stmts env)
  (if (null? stmts)
      (list 'next env)
      (match (interpret-stmt (car stmts) env)
        [(list 'next updated-env)
         (eval-stmt-list (cdr stmts) updated-env)]
        [(list 'yielded val updated-env)
         (list 'yielded val updated-env)])))

;; Public Engine 2: returns '(next updated-env) or '(yielded val updated-env)
(define (interpret-stmt stmt env)
  (match stmt
    ;; Program root
    [(list 'program _name stmts)
     (eval-stmt-list stmts env)]

    ;; Variable declaration: creates local bindings (shadows outer scope)
    [(list 'decl ids _type)
     (let ([new-env (foldl (λ (id acc-env) (bind-local acc-env id 'maybe))
                           env
                           ids)])
       (list 'next new-env))]

    ;; Routine definition: captures defining environment for lexical scoping
    [(list 'routine name params _ret-type body)
     (let ([closure (Closure params body env)])
       (list 'next (bind-local env name closure)))]

    ;; Assignment: <expr> => <id>;
    [(list 'assign expr-ast id)
     (let ([raw-val (cadr (eval-expr expr-ast env))])
       (list 'next (update-env env id raw-val)))]

    ;; Selection: choose [ <expr> ] match { ... } otherwise { ... }
    [(list 'choose guard-ast match-stmts otherwise-stmts)
     (match (cadr (eval-expr guard-ast env))
       ['yes (eval-stmt-list match-stmts env)]
       ['no  (eval-stmt-list otherwise-stmts env)]
       ;; 'maybe (or non-bool): bypass both branches
       [_    (list 'next env)])]

    ;; Iteration: loop until [ <expr> ] do { ... }
    [(list 'loop-until guard-ast body-stmts)
     (let loop ([curr-env env])
       (match (cadr (eval-expr guard-ast curr-env))
         ['yes (list 'next curr-env)] ; terminate normally
         ['no
          (match (eval-stmt-list body-stmts curr-env)
            [(list 'next next-env) (loop next-env)]
            [(list 'yielded val yield-env) (list 'yielded val yield-env)])]
         ;; 'maybe (or non-bool): halt immediately
         [_ (list 'next curr-env)]))]

    ;; Standalone invocation statement
    [(list 'invoke fn-name arg-exprs)
     (invoke-routine fn-name arg-exprs env)
     (list 'next env)]

    ;; Yield: halt routine and bubble value up
    [(list 'yield expr-ast)
     (let ([raw-val (cadr (eval-expr expr-ast env))])
       (list 'yielded raw-val env))]))

;; Top-level runner: source string -> final global environment frame
(define (run-source src)
  (define ast (parse-tokens (tokenize src)))
  (define init-env (list (hash)))
  (match (interpret-stmt ast init-env)
    [(list 'next final-env)        (car final-env)]
    [(list 'yielded _val final-env) (car final-env)]))

(define (run-file path)
  (run-source (read-file path)))

;; ============================================================
;; 6. TEST SUITE
;; ============================================================

(displayln "--- Test 1: Global Mutability ---")
(define t1
  (run-source "
program Mutability {
    decl x, y as int;
    5 => x;
    x + 2 => y;
}
"))
(displayln (format "x = ~a (expected 5), y = ~a (expected 7)"
                   (hash-ref t1 "x") (hash-ref t1 "y")))

(displayln "--- Test 2: 3VL Conditional & Loop Bypass ---")
(define t2
  (run-source "
program BypassTest {
    decl x as int;
    decl flag as string;
    `untouched` => flag;

    choose [unbound_var > 5] match {
        `match` => flag;
    } otherwise {
        `otherwise` => flag;
    };

    loop until [10 / 0 == 1] do {
        `looped` => flag;
    };
}
"))
(displayln (format "flag = ~a (expected untouched)" (hash-ref t2 "flag")))

(displayln "--- Test 3: Variable Isolation (Scope Leakage) ---")
(define t3
  (run-source "
program ScopeIsolation {
    decl x, result as int;
    100 => x;

    routine shadowTest(a : int) returns int {
        decl x as int;
        a + 1 => x;
        yield x;
    }

    invoke shadowTest(5) => result;
}
"))
(displayln (format "global x = ~a (expected 100), result = ~a (expected 6)"
                   (hash-ref t3 "x") (hash-ref t3 "result")))

(run-file "Testfile-1.txt")