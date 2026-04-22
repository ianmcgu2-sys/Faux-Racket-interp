#lang racket

;(require test-engine/racket-tests)

(struct bin (op fst snd) #:transparent) 
(struct fun (param body) #:transparent) 
(struct app (fn arg) #:transparent)
(struct closure (var body envt) #:transparent)
(struct result (val newstore) #:transparent)
;(struct seq (fst snd) #:transparent)
;(struct set (var newval) #:transparent)
(struct seq (exp1 exp2) #:transparent)
(struct newbox (exp) #:transparent)
(struct openbox (exp) #:transparent)
(struct setbox (bexp vexp) #:transparent)


;; parse: sexp -> AST

(define (parse sx)
  (match sx
    [`(with ((,nm ,nmd)) ,bdy) (app (fun nm (parse bdy)) (parse nmd))]
    [`(+ ,x ,y) (bin '+ (parse x) (parse y))]
    [`(* ,x ,y) (bin '* (parse x) (parse y))]
    [`(- ,x ,y) (bin '- (parse x) (parse y))]
    [`(/ ,x ,y) (bin '/ (parse x) (parse y))]
    [`(fun (,x) ,bdy) (fun x (parse bdy))]
    [`(seq ,x ,y) (seq (parse x) (parse y))]
    [`(box ,x) (newbox (parse x))]
    [`(unbox ,x) (openbox (parse x))]
    [`(setbox ,x ,y) (setbox (parse x) (parse y))]
    [`(,f ,x) (app (parse f) (parse x))]
    [x x]))

; op-trans: symbol -> (number number -> number)
(define (op-trans op)
  (match op
    ['+ +]
    ['* *]
    ['- -]
    ['/ /]))

;; lookup: Any lst -> value
;; looks up a substitution in an environment (topmost one)

(define (lookup var lst)
  (cond
    [(empty? lst) (error 'interp "unbound variable ~a" var)]
    [(equal? var (first (first lst))) (second (first lst))]
    [else (lookup var (rest lst))]))

;; interp: Ast Env Store -> result(val,store)

(define (interp ast env store)
  (match ast
    [(fun p b) (result (closure p b env) store)]
    [(bin op x y)
     (letrec
         ([interp1 (interp x env store)]
          [interp2 (interp y env (result-newstore interp1))])
       (result ((op-trans op) (result-val interp1) (result-val interp2))
               (result-newstore interp2)))]
    [(seq x y)
     (letrec
         ([s1 (result-newstore (interp x env store))]
          [interp1 (interp y env s1)])
       interp1)]
    [(newbox x)
     (letrec
         ([nl (length store)]
          ; [ne (cons (list (newbox x) nl) env)]
          [interp1 (interp x env store)]
          [ns (cons (list nl (result-val interp1)) store)])
       (result nl ns))]
    [(openbox x)
     (letrec
         ([interp1 (interp x env store)])
       (result (lookup (result-val interp1) (result-newstore interp1))
               (result-newstore interp1)))]
    [(setbox x y)
     (letrec
         ([interp1 (interp x env store)]
          [interp2 (interp y env (result-newstore interp1))]
          [ns (cons (list (result-val interp1) (result-val interp2))
                    (result-newstore interp2))])
       (result (void) ns))]
      
;    [(set x y)
;     (letrec
;         ([lx (lookup x env)]
;          [interp1 (interp y env store)]
;          [news (cons (list lx (result-val interp1)) (result-newstore interp1))])
;       (result (void) news))]
    [(app f x)
     (letrec
         ([func (interp f env store)]
          [var (interp x env (result-newstore func))]
          [nl (length (result-newstore var))]
          [ne (cons (list (closure-var (result-val func)) nl) (closure-envt (result-val func)))]
          [ns (cons (list nl (result-val var)) (result-newstore var))])
       (interp (closure-body (result-val func)) ne ns))]
    [x (result
        (if (number? x) x (lookup (lookup x env) store)) store)]))

;;tests


;(test)