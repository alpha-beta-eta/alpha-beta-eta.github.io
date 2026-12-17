#lang racket
(provide unified.html)
(require SMathML)
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto; border-collapse: collapse") . ,attr*)) html*))
(define (Center . html*)
  (keyword-apply Div '(#:attr*) '(((style "text-align: center"))) html*))
(define (Row . x*) (apply Tr (map Td x*)))
(define (Tab #:attr* [attr* '()] align . row*)
  (keyword-apply
   Mtable '(#:attr*) `(((columnalign ,align) . ,attr*))
   (map (lambda (row) (apply Mtr (map Mtd row))) row*)))
(define $quad (Mspace #:attr* '((width "1em"))))
;mini notation: pools, partitions, assignments
(define (bold s) (Mi s #:attr* '((mathvariant "bold"))))
(define (script s) (Mi s #:attr* '((mathvariant "script"))))
(define (bold-script s) (Mi s #:attr* '((mathvariant "bold-script"))))
(define $fork (Mo "&fork;"))
(define $forkle
  (Mo "&fork;" #:attr* '((style "text-decoration: underline"))))
(define $nle (Mo "&nle;"))
(define $theta:op (Mo "&theta;"))
(define tok-rx
  (pregexp
   (string-append
    "\\\\[A-Za-z]+|\\.\\.\\.|<=>|:=|<-|<=|>=|=>|%[A-Z]!?'?|[A-Z01]!'?|"
    "[A-Za-z]\\d*'?(?:_(?:\\{[^}]*\\}|[A-Za-z0-9]+))?(?:\\^(?:\\{[^}]*\\}|[A-Za-z0-9]+))?|"
    "\\d+|[-+.,|;=&@<>(){}]")))
(define (strip s)
  (if (regexp-match? #px"^\\{.*\\}$" s)
      (substring s 1 (- (string-length s) 1))
      s))
(define atom-rx
  #px"^([A-Za-z])(\\d*)('?)(?:_(\\{[^}]*\\}|[A-Za-z0-9]+))?(?:\\^(\\{[^}]*\\}|[A-Za-z0-9]+))?$")
(define (letter-atom l d p sub sup)
  (define base0 (if (string=? d "") (Mi l) (_ (Mi l) (Mn d))))
  (define base (if (string=? p "") base0 (&prime base0)))
  (cond ((and sub sup) (_^ base (M (strip sub)) (M (strip sup))))
        (sub (_ base (M (strip sub))))
        (sup (^ base (M (strip sup))))
        (else base)))
(define (styled-atom pct c b p)
  (define base
    (cond ((and (string=? pct "%") (string=? b "!")) (bold-script c))
          ((string=? pct "%") (script c))
          ((member c '("0" "1")) (Mn c #:attr* '((mathvariant "bold"))))
          (else (bold c))))
  (if (string=? p "") base (&prime base)))
(define (atom s)
  (cond ((regexp-match atom-rx s) => (lambda (m) (apply letter-atom (cdr m))))
        ((regexp-match #px"^(%?)([A-Z01])(!?)('?)$" s) => (lambda (m) (apply styled-atom (cdr m))))
        (else (Mn s))))
(define (command s)
  (case s
    (("\\in") $in)
    (("\\notin") $!in)
    (("\\cup") $cup)
    (("\\cap") $cap)
    (("\\sube") $sube)
    (("\\supe") $supe)
    (("\\sup") $sup)
    (("\\nle") $nle)
    (("\\ne") $!=)
    (("\\x") $c*)
    (("\\to") $->)
    (("\\fork") $fork)
    (("\\forkle") $forkle)
    (("\\forall") $forall)
    (("\\exists") $exists)
    (("\\theta") $theta:op)
    (("\\and") (Mtext "&nbsp;且&nbsp;"))
    (else (error 'command "unknown command ~s" s))))
(define (op s)
  (case s
    ((":=") $:=)
    (("<-") $<-)
    (("=") $=)
    (("<") $<)
    ((">") $>)
    (("<=") $<=)
    ((">=") $>=)
    (("=>") $=>)
    (("<=>") $<=>)
    (("&") $conj)
    (("+") (Mo "+"))
    (("-") (Mo "&minus;"))
    ((".") $d*)
    (("...") $..h)
    ((",") (Mo ","))
    (("|") $\|)
    ((";") (Mo ";"))
    (else #f)))
(define (parse tok*)
  (let iter ((tok* tok*) (result '()) (operand? #f))
    (if (null? tok*)
        (values (reverse result) '())
        (let ((t (car tok*)))
          (cond ((member t '(")" "}")) (values (reverse result) (cdr tok*)))
                ((member t '("(" "{"))
                 (let-values (((inner rest) (parse (cdr tok*))))
                   (define g ((if (equal? t "(") par0 cur0) (apply : inner)))
                   (iter rest
                         (if (and operand? (equal? t "("))
                             (list* g $af result)
                             (cons g result))
                         #t)))
                ((member t '("@" "\\empty")) (iter (cdr tok*) (cons $empty result) #t))
                ((equal? t "\\delta") (iter (cdr tok*) (cons $delta result) #t))
                ((regexp-match? #px"^\\\\" t) (iter (cdr tok*) (cons (command t) result) #f))
                ((op t) => (lambda (o) (iter (cdr tok*) (cons o result) #f)))
                (else (iter (cdr tok*) (cons (atom t) result) #t)))))))
(define (M s)
  (let-values (((item* rest) (parse (regexp-match* tok-rx s))))
    (apply : item*)))
(define (MB* . s*) (MB (apply : (map (lambda (s) (if (string? s) (M s) s)) s*))))
(define $Nb (M "N!"))
(define $Eb (M "E!"))
(define $Pb (M "P!"))
(define $Pb^ (M "P!'"))
(define $Ub (M "U!"))
(define $0b (M "0!"))
(define $1b (M "1!"))
(define (VN x n) (Munder x (par0 (Mn (number->string n)))))
;tables
(define (Circ s)
  (Span s #:attr* '((style "display: inline-block; border: 1px solid; border-radius: 50%; width: 1.4em; text-align: center"))))
(define (Ls . s*) (apply Span (add-between (map S s*) ", ")))
(define (Node s circ?) (if circ? (Circ s) s))
(define (Cell s) (if (string=? s "") "" (M s)))
(define (TraceTable . row*)
  (apply
   CTable #:attr* '((border "1") (cellpadding "4"))
   (Tr (Th "步骤") (Th "N") (Th (M "P_N<-P_N&P_i")) (Th (M "f(N,P_N)")) (Th "L"))
   (for/list ((row row*) (i (in-naturals 1)))
     (define-values (n circ? pool out l) (apply values row))
     (Tr (Td (number->string i)) (Td (Node n circ?)) (Td (Cell pool)) (Td (Cell out))
         (Td (apply Ls l))))))
(define (ExpTable title head1 head2 . row*)
  (apply
   Table #:attr* '((cellpadding "2") (style "margin: 0 1.5em"))
   (Tr (Th #:attr* '((colspan "2")) title))
   (Tr (Th (U head1)) (Th (U head2)))
   (map (lambda (row) (Tr (Td (M (car row))) (Td (M (cadr row))))) row*)))
;svg helpers
(define (num->str x) (if (number? x) (real->decimal-string x 1) x))
(define (A* . kv)
  (let loop ((kv kv))
    (cond ((null? kv) '())
          ((not (cadr kv)) (loop (cddr kv)))
          (else (cons (list (car kv) (num->str (cadr kv)))
                      (loop (cddr kv)))))))
(define (figure name w h . svg*)
  `(svg ,(A* 'viewBox (format "0 0 ~a ~a" w h) 'width w
             'font-family "serif" 'font-size 16
             'style "display: block; margin: 1em auto; max-width: 100%; height: auto;")
        (defs ()
              (marker ,(A* 'id (string-append name "-arrow") 'viewBox "0 0 10 10"
                           'refX 10 'refY 5 'markerWidth 8 'markerHeight 8
                           'markerUnits "userSpaceOnUse" 'orient "auto")
                      (path ((d "M 0 1 L 10 5 L 0 9 z") (fill "black")))))
        . ,svg*))
(define (:path name d #:arrow [arrow? #f])
  `(path ,(A* 'd d 'fill "none" 'stroke "black" 'stroke-width 1
              'marker-end (and arrow? (format "url(#~a-arrow)" name)))))
(define (:ellipse cx cy rx ry)
  `(ellipse ,(A* 'cx cx 'cy cy 'rx rx 'ry ry 'fill "white" 'stroke "black")))
(define (:math x y #:anchor [anchor "middle"] #:w [w 160] #:h [h 30] . x*)
  (define x0 (case anchor (("start") x) (("end") (- x w)) (else (- x (/ w 2)))))
  (define justify (case anchor (("start") "flex-start") (("end") "flex-end") (else "center")))
  `(foreignObject ,(A* 'x x0 'y (- y (/ h 2)) 'width w 'height h)
                  (div ((style ,(string-append
                                 "display: flex; align-items: center; height: 100%; "
                                 "white-space: nowrap; justify-content: "
                                 justify)))
                       . ,x*)))
(struct nd (x y rx ry) #:transparent)
(define (bpoint n tx ty)
  (define dx (- tx (nd-x n)))
  (define dy (- ty (nd-y n)))
  (define t (/ 1 (sqrt (+ (sqr (/ dx (nd-rx n))) (sqr (/ dy (nd-ry n)))))))
  (values (+ (nd-x n) (* t dx)) (+ (nd-y n) (* t dy))))
(define (edge name p q #:bend [bend 0])
  (define dx (- (nd-x q) (nd-x p)))
  (define dy (- (nd-y q) (nd-y p)))
  (define len (sqrt (+ (sqr dx) (sqr dy))))
  (define cx (+ (/ (+ (nd-x p) (nd-x q)) 2) (* bend (/ (- dy) len))))
  (define cy (+ (/ (+ (nd-y p) (nd-y q)) 2) (* bend (/ dx len))))
  (define-values (sx sy) (bpoint p cx cy))
  (define-values (ex ey) (bpoint q cx cy))
  (:path name (format "M ~a ~a Q ~a ~a ~a ~a"
                      (num->str sx) (num->str sy) (num->str cx) (num->str cy)
                      (num->str ex) (num->str ey))
         #:arrow #t))
(define (:node n label content #:at [at 'nw])
  (define lx (if (memq at '(nw sw)) (- (nd-x n) (* 0.75 (nd-rx n))) (+ (nd-x n) (* 0.75 (nd-rx n)))))
  (define ly (if (memq at '(nw ne)) (- (nd-y n) (nd-ry n) 2) (+ (nd-y n) (nd-ry n) 2)))
  `(g ()
      ,(:ellipse (nd-x n) (nd-y n) (nd-rx n) (nd-ry n))
      ,(:math (nd-x n) (nd-y n) #:w (* 2 (nd-rx n)) #:h (* 2 (nd-ry n)) content)
      ,(:math lx ly #:anchor (if (memq at '(nw sw)) "end" "start") #:w 24 #:h 20 (Mi label))))
(define (entry-label n)
  (:math (- (nd-x n) (nd-rx n) 14) (nd-y n) #:anchor "end" #:w 50 "入口:"))
;items: (list 'node label content) or (list 'pool mathml)
(define (chain name item* #:x [x 110] #:rx [rx 42] #:w [w 460]
               #:entry? [entry? #t] #:extra [extra (lambda (pos) '())])
  (define ry 15)
  (define pos (make-hash))
  (define-values (svg* y)
    (let iter ((item* item*) (y 10) (prev #f) (svg* '()))
      (if (null? item*)
          (values (reverse svg*) y)
          (case (car (car item*))
            ((pool)
             (define m (cadr (car item*)))
             (iter (cdr item*) (+ y 36) 'pool
                   (list* (:math (+ x 10) (+ y 18) #:anchor "start" #:w (- w x 20) m)
                          (:path name (format "M ~a ~a L ~a ~a" x y x (+ y 36)) #:arrow #t)
                          svg*)))
            ((node)
             (define label (cadr (car item*)))
             (define content (caddr (car item*)))
             (define y0 (if (eq? prev 'node) (+ y 22) y))
             (define arrow
               (if (eq? prev 'node)
                   (list (:path name (format "M ~a ~a L ~a ~a" x y x y0) #:arrow #t))
                   '()))
             (define n (nd x (+ y0 ry) rx ry))
             (hash-set! pos label n)
             (iter (cdr item*) (+ y0 (* 2 ry)) 'node
                   (append (list (:node n label content)) arrow svg*)))))))
  (define first-node
    (for/first ((item item*) #:when (eq? (car item) 'node)) (hash-ref pos (cadr item))))
  (apply figure name w (+ y 10)
         (append svg*
                 (if entry? (list (entry-label first-node)) '())
                 (extra pos))))
(define (Nd label content) (list 'node label (if (string? content) (M content) content)))
(define (Pl m) (list 'pool (if (string? m) (M m) m)))
;figures
(define figure1.svg
  (chain
   "f1" #:w 240
   (list (Nd "A" "a:=1") (Nd "B" "c:=0") (Nd "C" "b:=2")
         (Nd "D" "d:=a+b") (Nd "E" "e:=b+c") (Nd "F" "c:=4"))
   #:extra
   (lambda (pos)
     (define c (hash-ref pos "C"))
     (define f (hash-ref pos "F"))
     (define x0 (- (nd-x f) (nd-rx f)))
     (list (:path "f1" (format "M ~a ~a C ~a ~a, ~a ~a, ~a ~a"
                               x0 (nd-y f) (- x0 45) (nd-y f) (- x0 45) (nd-y c) x0 (nd-y c))
                  #:arrow #t)))))
(define figure2.svg
  (chain
   "f2" #:w 240
   (list (Nd "T" "r:=a+b") (Nd "U" "r+x") (Nd "V" "(a+b)+x") (Nd "W" ""))))
(define figure3.svg
  (chain
   "f3" #:w 470 #:entry? #f
   (list (Pl "P_B=@") (Nd "B" "u:=20")
         (Pl "P_D={u,20}") (Nd "D" "v:=30")
         (Pl "P_E={u,20|v,30}") (Nd "E" "u+v")
         (Pl "P_F={u,20|v,30|u+v,50}") (Nd "F" "x:=10")
         (Pl "P_G={u,20|v,30|u+v,50|x,10}") (Nd "G" "y:=40")
         (Pl "P_H={u,20|v,30|u+v,50|x,10|y,40}") (Nd "H" "x+y")
         (Pl "P_I={u,20|v,30|u+v,50,x+y|x,10|y,40}") (Nd "I" "y-x"))))
(define figure4.svg
  (chain
   "f4" #:w 400 #:entry? #f
   (list (Pl "P_A=@") (Nd "A" "r1:=b")
         (Pl "P_B={r1,b}") (Nd "B" "r2:=c")
         (Pl "P_C={r1,b|r2,c}") (Nd "C" "r1:=r1+r2")
         (Pl "P_D={r1|b|r2,c}") (Nd "D" "a:=r1")
         (Pl "P_E={a,r1|b|r2,c}") (Nd "E" "r1:=a")
         (Pl "P_F={a,r1|b|r2,c}") (Nd "F" "r2:=e")
         (Pl "P_G={a,r1|b|c|r2,e}") (Nd "G" "r1:=r1+r2")
         (Pl "P_H={a|r1|b|c|r2,e}") (Nd "H" "d:=r1"))))
(define figure5.svg
  (chain
   "f5" #:w 400 #:entry? #f
   (list (Pl "P_H=@") (Nd "H" "d:=r1")
         (Pl "P_G={r1}") (Nd "G" "r1:=r1+r2")
         (Pl "P_F={r1,r2,r1+r2}") (Nd "F" "r2:=e")
         (Pl "P_E={r1,e}") (Nd "E" "r1:=a")
         (Pl "P_D={a,e}") (Nd "D" "a:=r1")
         (Pl "P_C={e,r1}") (Nd "C" "r1:=r1+r2")
         (Pl "P_B={e,r1,r2,r1+r2}") (Nd "B" "r2:=c")
         (Pl "P_A={e,c,r1}") (Nd "A" "r1:=b"))))
(define figure6.svg
  (let ()
    (define A (nd 220 35 40 15))
    (define B (nd 220 95 34 15))
    (define C (nd 220 160 34 15))
    (define D (nd 175 240 36 15))
    (define E (nd 70 205 36 15))
    (define F (nd 95 115 34 15))
    (define G (nd 330 225 34 15))
    (figure
     "f6" 400 270
     (edge "f6" A B) (edge "f6" B C) (edge "f6" C D)
     (edge "f6" D E #:bend -25) (edge "f6" E F) (edge "f6" F C)
     (edge "f6" C G #:bend 20) (edge "f6" G C #:bend 20)
     (:node A "A" (M "x:=10")) (:node B "B" (M "x.y")) (:node C "C" (M "x") #:at 'sw)
     (:node D "D" (M "x:=5") #:at 'nw) (:node E "E" (M "u:=x"))
     (:node F "F" (M "u.y")) (:node G "G" (M "x.y") #:at 'ne)
     (entry-label A))))
(define figure7.svg
  (let ()
    (define G (nd 85 40 34 15))
    (define D (nd 255 40 36 15))
    (define E (nd 370 95 36 15))
    (define C (nd 170 115 34 15))
    (define F (nd 310 175 34 15))
    (define B (nd 170 185 34 15))
    (define A (nd 170 255 40 15))
    (figure
     "f7" 420 285
     (edge "f7" C B) (edge "f7" B A) (edge "f7" D C)
     (edge "f7" E D #:bend 20) (edge "f7" F E) (edge "f7" C F #:bend 20)
     (edge "f7" G C #:bend -15) (edge "f7" C G #:bend -15)
     (:node A "A" (M "x:=10")) (:node B "B" (M "x.y")) (:node C "C" (M "x") #:at 'ne)
     (:node D "D" (M "x:=5")) (:node E "E" (M "u:=x") #:at 'ne)
     (:node F "F" (M "u.y")) (:node G "G" (M "x.y"))
     (entry-label C))))
(define unified.html
  (TnTmPrelude
   #:title "全局程序优化的统一方法"
   #:css "styles.css"
   (H1. "全局程序优化的统一方法")
   (P "Gary A. Kildall (Computer Science Group, Naval Postgraduate School, Monterey, California). "
      "原文标题为" (Q "A Unified Approach to Global Program Optimization")
      ", 发表于Conference Record of the ACM Symposium on Principles of "
      "Programming Languages (POPL 1973), 第194&ndash;206页.")
   (P "这篇论文太过经典, 其将数据流分析建立在格论之上.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("global program optimization" "全局程序优化")
     ("optimizing function" "优化函数")
     ("(optimizing / entry / output) pool" "(优化 / 入口 / 输出)池")
     ("program graph / node / edge / path" "程序图 / 结点 / 边 / 路径")
     ("entry node / exit node" "入口结点 / 出口结点")
     ("immediate successor / predecessor" "直接后继 / 直接前驱")
     ("constant propagation / folding" "常量传播 / 折叠")
     ("common subexpression elimination" "公共子表达式消除")
     ("live / dead (variable, expression)" "活跃的 / 死亡的 (变量, 表达式)")
     ("straight-line (code)" "直线式(代码)")
     ("meet operation / meet-semilattice" "交运算 / 交半格")
     ("zero element / unit element" "零元 / 单位元")
     ("partition / equivalence class / refinement" "划分 / 等价类 / 加细")
     ("structuring / structured partition" "结构化 / 结构化划分")
     ("operand equivalent" "操作数等价")
     ("redundant register load" "冗余寄存器加载")
     ("store-load / store-fetch sequence" "存储-加载 / 存储-取数序列")
     ("peephole optimization" "窥孔优化")
     ("minimum distance analysis" "最小距离分析")
     ("tabular form" "表格形式")
     ("value number" "值编号")
     ("circuit" "回路")
     ("critical section" "临界区"))
    'align "center")
   (H2 "摘要")
   (P "本文提出一种对程序结构进行全局分析的技术, 以便对为表达式生成的目标代码进行编译时优化. "
      "这里提出的全局表达式优化包括常量传播, 公共子表达式消除, 冗余寄存器加载操作的消除, "
      "以及活跃表达式分析. 我们发展了一个通用的程序流分析算法, "
      "它依赖于一个" (Q "优化函数") "的存在. 该算法用程序流结构的一个有向图模型形式地定义, "
      "并被证明是正确的. 我们定义了若干优化函数, 它们与流分析算法结合使用时, "
      "提供了各种形式的代码优化. 流分析算法是足够一般的, 因此可以很容易地为其他形式的"
      "全局代码优化定义另外的函数.")
   (H2. "引言" #:id "introduction")
   (P "人们已经发展出许多在编译时分析程序结构的技术, 以便找出冗余的计算, 进行常量计算, "
      "并减少内存与高速寄存器之间的存储-加载序列的数目. "
      "其中一些技术只分析直线式的指令序列 [5,6,9,14,17,18,19,20,27,29,34,36,38,39,43,45,46], "
      "另一些则把程序的分支结构考虑在内 [2,3,4,10,11,12,13,15,23,30,32,33,35]. "
      "这里的目的是描述单一的一个程序流分析算法, 它把所有这些直线式优化技术推广到包含分支结构的情形. "
      "我们形式地给出这个算法, 并证明它是正确的. 我们还讨论了这个流分析算法在实际编译器中的实现.")
   (P "下一章说明这里所用方法的动机.")
   (H2. "常量传播" #:id "constant-propagation")
   (P "程序分析与优化的一个相当简单的情形, 是在编译时对常量计算求值. "
      "这一过程被称为" (Q "常量传播") "或" (Q "折叠") ". 考虑下面这个ALGOL 60程序的骨架:"
      (CodeB "begin integer i,a,b,c,d,e;
    a:=1; c:=0; . . .
    for i:=1 step 1 until 10 do
        begin b:=2; . . .
            d:=a+b; . . .
            e:=b+c; . . .
            c:=4; . . .
        end
end"))
   (P "这个程序由图1所示的有向图表示 (忽略控制for循环的计算). "
      "有向图的结点表示不含其他程序分支的指令序列, 而边表示执行时结点之间可能的程序控制流.")
   figure1.svg
   (Center "图1. 对应于一个含有一个循环的ALGOL 60程序的程序图.")
   (P "为了常量传播的目的, 把一个传播常量的" (Q "池") "与图中的每个结点联系起来是方便的. "
      "池是一个有序对的集合, 这些有序对指出在遇到该结点时哪些变量具有常量值. "
      "因此, 结点" $B "处的常量池, 记作" (M "P_B") ", 由唯一的元素" (M "(a,1)")
      "构成, 因为在程序执行中遇到结点" $B "之前, 结点" $A "处的赋值" (M "a:=1") "必定已经发生.")
   (P "基本的全局分析问题, 是为任意程序图中的每个结点确定传播常量池. "
      "观察图1的图可知, 每个结点处的常量池为"
      (MB (Tab #:attr* '((columnspacing "3em")) "left"
               (list (M "P_A=@") (M "P_D={(a,1),(b,2)}"))
               (list (M "P_B={(a,1)}") (M "P_E={(a,1),(b,2),(d,3)}"))
               (list (M "P_C={(a,1)}") (M "P_F={(a,1),(b,2),(d,3)}")))))
   (P "在一般情形下, 可以如下为图中的每个结点" $N "确定" (M "P_N") ". 考虑从入口结点" $A
      "到结点" $N "的每条路径" (M "(A,p_1,p_2,...,p_n,N)")
      ". 沿着这条路径进行常量传播, 得到仅就这条路径而言结点" $N "处的一个传播常量集合. "
      "于是, 对通向" $N "的每条路径所确定的传播常量的交, 就是为优化目的可以假定的常量集合, "
      "因为在执行时并不知道会走哪条路径.")
   (P "例如, 图1中结点" $D "处的传播常量池可以如下确定. 从入口结点" $A "到结点" $D
      "的一条路径是" (M "(A,B,C,D)") ". 只考虑这条路径, " (M "P_D") "的" (Q "第一近似") "为"
      (MB* "P_D^1={(a,1),(b,2),(c,0)}"))
   (P "从" $A "到" $D "的一条更长的路径是" (M "(A,B,C,D,E,F,C,D)") ", 它得到池"
      (MB* "P_D^2={(a,1),(b,2),(c,4),(d,3),(e,2)}")
      "对应于到" $D "的这条特定路径. 可以对从" $A "到" $D "的越来越长的路径求值, 得到"
      (M "P_D^3,P_D^4,...,P_D^n") ", 其中" $n "任意大. 无论控制流如何走都可以假定的传播常量池, "
      "就是所有" (M "P_D^i") "共有的常量的集合; 也就是说,"
      (MB (: (M "P_D=") (Cap (M "\\forall i") (M "P_D^i")))))
   (P "然而, 这一过程不是能行的, 因为在任意有向图的情形下, 这样的路径的数目可能没有有限的界. "
      "因此, 这一过程不一定会停机. 下一章中算法的目的, 就是在有限步内计算这个交.")
   (H2. "一个全局分析算法" #:id "global-analysis-algorithm")
   (P "对图1的程序图的分析提示了全局常量传播问题的一个解法. 考虑结点" $C ", "
      (M "P_C") "的第一近似是通过沿路径" (M "(A,B,C)") "传播常量得到的, 结果为"
      (MB* "P_C^1={(a,1),(c,0)}" "."))
   (P "基于这个近似池, 可以确定后续结点的第一近似:"
      (MB (Tab "left"
               (list (M "P_D^1={(a,1),(c,0),(b,2)},"))
               (list (M "P_E^1={(a,1),(c,0),(b,2),(d,3)},"))
               (list (M "P_F^1={(a,1),(c,0),(b,2),(d,3),(e,2)}.")))))
   (P "利用" (M "P_F^1") ", 从结点" $F "进入结点" $C "所得到的常量池为"
      (MB* "P={(a,1),(b,2),(d,3),(e,2),(c,4)}" "."))
   (P "然而注意, 由于"
      (MB (: (M "P_C=") (Cap (M "\\forall i") (M "P_C^i"))) ",")
      "可得" (M "P_C\\sube P_C^1\\cap P_C^2") ". 因此, 不是假定" (M "P_C^2=P")
      ", 而是把" (M "P_C") "的第二近似取为"
      (MB* "P_C^2=P_C^1\\cap P=P_C^1\\cap{(a,1),(b,2),(d,3),(e,2),(c,4)}={(a,1)}" "."))
   (P "利用" (M "P_C^2") ", 再一次跟踪经过" $C "的这条回路. 后续结点处的下一个近似可以基于"
      (M "P_C^2") "确定:"
      (MB (Tab "left"
               (list (M "P_D^2=P_D^1\\cap{(a,1),(b,2)}={(a,1),(b,2)},"))
               (list (M "P_E^2=P_E^1\\cap{(a,1),(b,2),(d,3)}={(a,1),(b,2),(d,3)},"))
               (list (M "P_F^2=P_F^1\\cap{(a,1),(b,2),(d,3)}={(a,1),(b,2),(d,3)}.")))))
   (P "再次绕着循环从结点" $F "继续到结点" $C ", 第三个近似池" (M "P_C^3") "确定为"
      (MB* "P_C^3=P_C^2\\cap{(a,1),(b,2),(d,3)}={(a,1)}" "."))
   (P "显然, 如果再次遍历这条回路, 后续的近似池不会发生变化, 因为" (M "P_C^3=P_C^2")
      ", 而" (M "P_C^2") "对回路中各个池的影响已经考察过了. 因此, 分析停止, "
      "每个结点处最后的近似池被取作最终的常量池. 注意, 这些最后的近似与先前通过观察确定的常量池一致.")
   (P "基于这些观察, 可以非形式地陈述一个全局分析算法.")
   (Ol #:attr* '((type "a"))
       (Li "从程序图中的一个入口结点开始, 并带有对应于这个入口结点的一个给定的入口池. "
           "通常只有一个入口结点, 且入口池为空.")
       (Li "处理这个入口结点, 产生优化信息 (在这里是一个传播常量的集合), "
           "并把它发送给入口结点的所有直接后继.")
       (Li "将传入的优化池与后继结点处已经建立的优化池求交 "
           "(如果这是第一次遇到该结点, 就把传入的池假定为第一近似, 并继续处理).")
       (Li "对每个后继结点, 如果优化信息的量因这次求交而减少了 (或者该结点是第一次遇到), "
           "那么就以与最初的入口结点相同的方式处理这个后继 (处理后继结点的次序无关紧要)."))
   (P "为了推广上述概念, 定义一个" (Q "优化函数") $f "是有用的, 它把一个" (Q "输入")
      "池连同一个特定的结点映射为一个新的" (Q "输出") "池. 例如, 给定一个特定的传播常量集合, "
      "就可以考察某个特定结点处的操作, 并确定在该结点执行之后可以假定的传播常量集合. "
      "在常量传播的情形下, 这个函数可以非形式地陈述如下. 令" $V "为变量的集合, " $C
      "为常量的集合, " $Nb "为被分析的图中结点的集合. "
      "{译注: 原文用下划线标记" $Nb ", " $Eb ", " $Pb "等集合以及零元" $0b "和单位元" $1b
      ", 译文改用粗体.} 集合" (M "U=V\\x C") "表示可能出现在任意常量池中的有序对. "
      "事实上, 所有的常量池都是" $U "的幂集 (即" $U "的所有子集的集合) 的元素, 幂集记作"
      (M "%P(U)") ". 因此,"
      (MB* "f:N!\\x%P(U)\\to%P(U)" ",")
      "其中" (M "(v,c)\\in f(N,P)<=>")
      (Ol #:attr* '((type "a"))
          (Li (M "(v,c)\\in P") ", 且结点" $N "处的操作没有给变量" $v "赋一个新值, 或者")
          (Li "结点" $N "处的操作把一个表达式赋给变量" $v ", 并且基于" $P
              "中的常量, 该表达式求值为常量" $c ".")))
   (P "例如, 考虑图1的图. 可以把优化函数应用于结点" $A "和一个空的常量池, 得到"
      (MB* "f(A,@)={(a,1)}" ".")
      "类似地, 可以把函数" $f "应用于结点" $B ", 以" (M "{(a,1)}") "为常量池, 得到"
      (MB* "f(B,{(a,1)})={(a,1),(c,0)}" "."))
   (P "注意, 给定一条从入口结点" $A "到任意结点" (M "N\\in N!")
      "的特定路径, 对这条路径可以假定的优化池, 是沿着路径复合函数" $f
      "直到路径的最后一个结点而确定的. 例如, 给定路径" (M "(A,B,C,D)") ","
      (MB* "f(C,f(B,f(A,@)))={(a,1),(c,0),(b,2)}")
      "是就这条路径而言" $D "处的常量池.")
   (P "在被分析的图中任意结点" $N "处可以假定的, 与执行时所走路径无关的优化信息池, "
      "现在可以形式地陈述为"
      (MB (: (M "P_N=") (Cap (M "x\\in F_N") $x)))
      "其中"
      (MB (: (M "F_N=")
             (setI (M "f(p_n,f(p_{n-1},...,f(p_1,P))...)")
                   (M "(p_1,p_2,...,p_n,N)") (Mtext "是从入口池为") $P (Mtext "的入口结点")
                   (M "p_1") (Mtext "到结点") $N (Mtext "的路径")) "."))
      "在形式地陈述全局分析算法之前, 有必要澄清一些基本概念.")
   (P "一个有限有向图" (M "G=") (ang0 (M "N!,E!")) "是一个任意的有限" (Q "结点") "集合" $Nb
      "和" (Q "边") "集合" (M "E!\\sube N!\\x N!") ". " $G "中从" $A "到" $B
      "的一条" (Q "路径") " (其中" (M "A,B\\in N!") ") 是一个结点序列" (M "(p_1,p_2,...,p_k)")
      ", 使得" (M "p_1=A") "且" (M "p_k=B") ", 其中对所有" (M "i,1<=i<k") "有"
      (M "(p_i,p_{i+1})\\in E!") ". 路径" (M "(p_1,p_2,...,p_k)") "的" (Q "长度") "是"
      (M "k-1") ".")
   (P "一个" (Q "程序图") "是一个有限有向图" $G ", 连同一个非空的" (Q "入口结点") "集合"
      (M "%E\\sube N!") ", 使得对于给定的" (M "N\\in N!") ", 存在一条路径" (M "(p_1,...,p_n)")
      "满足" (M "p_1\\in%E") "且" (M "p_n=N") " (即, 从某个入口结点出发, 有一条路径通往图中的每个结点).")
   (P "结点" $N "的" (Q "直接后继") "集合由下式给出"
      (MB (: (M "I(N)=") (setI (M "N'\\in N!") (M "\\exists(N,N')\\in E!"))) ".")
      "类似地, " $N "的" (Q "直接前驱") "集合由下式给出"
      (MB (: (M "I^{-1}(N)=") (setI (M "N'\\in N!") (M "\\exists(N',N)\\in E!"))) "."))
   (P "令有限集" $Pb "为对给定应用而言所有可能的优化池的集合 (例如, 在常量传播的情形下"
      (M "P!=%P(U)") ", 其中" (M "U=V\\x C") "), " $conj "为一个具有如下性质的" (Q "交") "运算:"
      (MB (Tab "left"
               (list (M "&:P!\\x P!\\to P!,") (Mtext ""))
               (list (M "x&y=y&x") (Mtext "(交换律),"))
               (list (M "x&(y&z)=(x&y)&z") (Mtext "(结合律),"))))
      "其中" (M "x,y,z\\in P!") ". 集合" $Pb "与" $conj "运算定义了一个有限交半格.")
   (P $conj "运算定义了" $Pb "上的一个偏序, 由下式给出"
      (MB* "x<=y<=>x&y=x" $quad "\\forall x,y\\in P!" ".")
      "类似地,"
      (MB* "x<y<=>x<=y\\and x\\ne y" "."))
   (P "给定" (M "X\\sube P!") ", 广义交运算" (Conj (M "x\\in X") $x) "简单地定义为" $conj
      "对" $X "中元素的两两应用. 假定" $Pb "包含一个" (Q "零元") $0b ", 使得"
      (M "0!<=x") "对所有" (M "x\\in P!") "成立. 一个扩充的集合" $Pb^ "是从" $Pb
      "通过添加一个" (Q "单位元") $1b "构造出来的, " $1b "具有性质" (M "1!\\notin P!")
      "以及" (M "1!&x=x") " (对所有" (M "x\\in P!") "); " (M "P!'=P!\\cup{1!}")
      ". 由此可得" (M "x<1!") "对所有" (M "x\\in P!") "成立.")
   (P "一个" (Q "优化函数") $f "定义为"
      (MB* "f:N!\\x P!\\to P!")
      "并且必须具有同态性质:"
      (MB* "f(N,x&y)=f(N,x)&f(N,y)," $quad "N\\in N!,x,y\\in P!" ".")
      "注意, " (M "f(N,x)<1!") "对所有" (M "N\\in N!") "和" (M "x\\in P!") "成立.")
   (P "现在陈述全局分析算法.")
   (P (B "算法A.") " 对每个特定程序图" $G "的分析依赖于一个" (Q "入口池集合")
      (M "%E!\\sube%E\\x P!") ", 其中" (M "(e,x)\\in%E!") ", 如果" (M "e\\in%E")
      "是一个入口结点, 其对应的入口优化池为" (M "x\\in P!") ".")
   (CTable
    #:attr* '((cellpadding "4"))
    (Row "A1[初始化]" (M "L<-%E!"))
    (Row "A2[终止?]" (Span "若" (M "L=@") ", 则停机."))
    (Row "A3[选择结点]" (Span "令" (M "L'\\in L") ", 对某个" (M "N\\in N!") "和" (M "P_i\\in P!")
                            "有" (M "L'=(N,P_i)") ", " (M "L<-L-{L'}")))
    (Row "A4[遍历?]" (Span "令" (M "P_N") "为与结点" $N "相联系的优化信息的当前近似池 (初始时"
                          (M "P_N=1!") "). 若" (M "P_N<=P_i") ", 则转到步骤A2."))
    (Row "A5[设置池]" (Span (M "P_N<-P_N&P_i") ", "
                           (: (M "L<-L\\cup") (setI (M "(N',f(N,P_N))") (M "N'\\in I(N)"))) "."))
    (Row "A6[循环]" "转到步骤A2."))
   (P "为了常量传播的目的, 与前面一样, " (M "P!=%P(U)") ", 其中" (M "U=V\\x C")
      ". 交运算是" $cap ", 小于等于关系是" $sube ". 注意, 在这种情形下零元是"
      (M "@\\in%P(U)") ". " (M "%P(U)") "中的单位元是" $U "本身. 然而, 算法需要一个不在"
      (M "%P(U)") "中的新单位元. 新的单位元构造如下: 令" $delta "为一个不在" $U
      "中的符号, 并令" (M "U!=U\\cup{\\delta}") ". 由此可得" (M "U!\\cap x=x")
      "对所有" (M "x\\in%P(U)") "成立, 且" (M "U!\\notin%P(U)") ". 因此, " (M "P!'=P!\\cup{U!}")
      "是从" $Pb "通过添加单位元" $Ub "得到的. 正如定理2的证明所展示的, 向" $U "添加符号" $delta
      "使得算法A至少考虑程序图中的每个结点一次.")
   (P "附录A给出了使用入口池集合" (M "%E!={(A,@)}") "对图1的程序图的分析.")
   ((theorem #:n "1") "算法A是有限的.")
   ((proof)
    "算法A在" (M "L=@") "时终止. 步骤A3的每次求值都从" $L "中移除一个元素, 而元素只在步骤A5中被加入"
    $L ". 因此, 如果步骤A5的求值次数有限, 那么A就是有限的. 非形式地说, 步骤A5的每次求值都减小某个结点"
    $N "处的池" (M "P_N") "的" (Q "大小") ". 由于大小不能小于" $0b ", 这个过程必定是有限的. "
    "形式地说, 步骤A5仅当" (M "P_N\\ne P_N&P_i") "时才执行. 但是"
    (M "(P_N&P_i)&P_N=P_N&P_i=>P_N&P_i<=P_N") ", 而且" (M "P_N&P_i\\ne P_N=>P_N&P_i<P_N")
    ". 因此, 结点" $N "处的近似池" (M "P_N") "至多能被减小到" $0b ", 因为" (M "P_N<-P_N&P_i")
    ". 此外, 由于" (M "P_N") "的第一近似是" $1b "且格是有限的, 可得步骤A5只能被执行有限次. "
    "因此A是有限的.")
   (P "算法A的步数的一个上界很容易确定. 令" $n "为" $Nb "的基数, " (M "h(P!')") "为" $Pb^
      "的一个函数 (而" $Pb^ "又可能是" $n "的函数), 它给出" $Pb^ "中" $1b "与" $0b
      "之间任意链的最大长度. 对任意给定的结点, 步骤A5至多执行" (M "h(P!')")
      "次. 由于程序图中有" $n "个结点, 步骤A5执行的次数不超过" (M "n.h(P!')") "次.")
   (P "例如, 在常量传播的情形下, 令" $u "为" $U "的基数. " $U "的大小与结点数" $n
      "成正比. 此外, 任意链" (M "u_1,u_2,...,u_k") " (其中" (M "u_1=U") "且" (M "u_k=@")
      ", " (M "u_1\\sup u_2\\sup u_3...\\sup u_k") ") 的最大长度是" $u ". 因此, "
      (M "h(%P(U))=u") "; 理论上的界是" (M "n.u") ". 由于" $u "与" $n
      "成正比, 可得算法A的阶不劣于" (^ $n $2) ".")
   (P "算法A的正确性由下面的定理保证.")
   ((theorem #:n "2")
    "令"
    (MB (: (M "F_N=")
           (setI (M "f(p_n,f(p_{n-1},...,f(p_1,P))...)")
                 (M "(p_1,...,p_n,N)") (Mtext "是从入口池为") $P (Mtext "的入口结点")
                 (M "p_1") (Mtext "到结点") $N (Mtext "的路径")) "."))
    "再令"
    (MB (: (M "X_N=") (Conj (M "x\\in F_N") $x)) ",")
    "这里的" $G ", " $Pb^ "和" $f "是满足算法A的条件的某个特定程序图, 集合和优化函数. 若" (M "P_N")
    "是算法A停机时与结点" $N "相联系的最终近似池, 则" (M "P_N=X_N") "对所有" (M "N\\in N!") "成立.")
   (P "因此, 定理2把算法的最终输出与先前发展出的直觉性结果联系了起来. 定理2的证明在附录B中给出.")
   (P "定理2的一个有趣的副作用是, 步骤A3中从" $L "选择元素的次序是任意的, 如下面的推论所述.")
   ((corollary #:n "1")
    "在算法A终止时, 与每个结点" (M "N\\in N!") "相联系的最终池" (M "P_N")
    "是唯一确定的, 与步骤A3中从" $L "选择" (M "L'") "的次序无关.")
   ((proof) "这个推论立即可得, 因为附录B中定理2的证明与" (M "L'") "的选择无关.")
   (P "由于步骤A3中从" $L "选择" (M "L'") "是任意的, 研究选择标准对算法的影响是有趣的. "
      "达到最终解所需的步数显然受这一选择的影响. 然而, 尚未建立能使这一收敛速度最大化的选择方法. "
      "人们也可能注意到, 通过在步骤A3和A5中把对" $L "的访问当作临界区, " $L
      "的元素可以被并行处理. 也就是说, 可以在步骤A3中启动独立的进程来分析" $L "的所有元素.")
   (P "在这里需要着重指出的是, 算法A使人可以不去管全局分析, 而专注于开发直线式代码的优化函数. "
      "也就是说, 如果能够为优化不含其他分支的代码序列构造一个优化函数" $f
      ", 那么就可以调用算法A来进行分支分析, 只要" $f "满足算法的条件.")
   (H2. "公共子表达式消除" #:id "common-subexpression-elimination")
   (P "全局公共子表达式消除涉及对程序结构的分析, 以便检测并消除对冗余表达式的计算. "
      "一个基本的假设是: 存储先前一次计算的结果, 并在遇到冗余表达式时加载这个值, 所需的执行时间更少.")
   (P "例如, 考虑表达式的简单序列:"
      (CodeB "... r:=a+b; ... r+x ... (a+b)+x ...")
      "它可能作为一个ALGOL 60程序的一部分出现. 图2把这个序列写成了一个有向图. 注意, 结点" $V
      "处的冗余表达式" (M "(a+b)") "很容易被识别出来. 然而, 结点" $V "处的整个表达式"
      (M "(a+b)+x") "也是冗余的, 因为在结点" $U "处" $r "与" (M "a+b") "有相同的值, 而"
      (M "r+x") "在结点" $U "处先于" $V "被计算. 只需要描述一个为直线式代码检测出这种情况的优化函数"
      $f "; 算法A将使这个函数全局地适用.")
   figure2.svg
   (Center "图2. 一个表示简单计算序列的无环程序图.")
   (P "在公共子表达式消除的情形下, 优化池的一种方便的表示是一个表达式集合的划分. "
      "在某个特定结点处的划分中的表达式, 是那些在执行时遇到该结点之前出现的表达式.")
   (P "公共子表达式消除的优化函数操纵划分的等价类. 如果已知两个表达式具有等价的值, "
      "就把它们放进划分的同一个类中. 例如, 考虑图2, 在遇到结点" $T "之前求值的表达式集合是空的; "
      "因此" (M "P_T=@") ". 在结点" $U "之前求值的表达式, 恰好是出现在结点" $T
      "处的那些, 包括部分计算. 结点" $T "处的 (部分) 计算的集合是" (M "{a,b,a+b,r}")
      ". 由于" $r "取" (M "a+b") "在结点" $T "处的值, 所以已知" $r "与" (M "a+b")
      "等价. 因此" (M "P_U={a|b|a+b,r}") ", 其中" (Q "|") "分隔池的各个等价类. 类似地, "
      (M "P_V={a|b|a+b,r|x|r+x}") "且" (M "P_W={a|b|a+b,r|x|r+x|(a+b)+x}")
      ". 结点" $V "处的表达式" (M "a+b") "是冗余的, 因为" (M "a+b") "在池" (M "P_V") "中.")
   (P "然而注意, 结点" $V "处的冗余表达式" (M "(a+b)+x") "不容易被检测到. 这是由于" (M "r+x")
      "是在结点" $U "处计算的, 而且如上所述, 对" (M "r+x") "的求值与在结点" $U "处对"
      (M "(a+b)+x") "的求值相同. 为了在输出优化池中考虑到这一点, 把" (M "(a+b)+x")
      "加入与" (M "r+x") "相同的类中. 因此, " (M "P_V") "成为"
      (MB* "{a|b|a+b,r|x|r+x,(a+b)+x}" "."))
   (P "这一过程称为对一个优化池进行" (Q "结构化") ". 结构化在于向划分中添加任何这样的表达式: "
      "它们的操作数与出现在所考虑结点处的表达式的操作数等价. 于是发现结点" $V "处的整个表达式"
      (M "(a+b)+x") "是冗余的, 因为结构化了的池" (M "P_V") "含有一个包含" (M "(a+b)+x") "的类.")
   (P "现在可以非形式地陈述用于公共子表达式消除的优化函数" (M "f_1(N,P)") ".")
   (Ol (Li "考虑结点" (M "N\\in N!") "处的表达式中的每个部分计算" $e ".")
       (Li "如果计算" $e "在" $P "的某个类中, 那么" $e "是冗余的; 否则")
       (Li "在" $P "中创建一个包含" $e "的新类, 并添加所有出现在程序图中且操作数与" $e
           "等价的 (部分) 计算 (即, 结构化池" $P ").")
       (Li "如果" $N "含有一个赋值" (M "d:=e") ", 则从" $P "中移除所有含有" $d
           "作为子表达式的表达式. 对于" $P "中每个含有" $e "作为子表达式的表达式" (M "e'")
           ", 创建把其中的" $e "替换为" $d "所得的" (&Prime $e) ", 并把" (&Prime $e) "放入"
           (M "e'") "的类中."))
   (P "必须为公共子表达式消除定义算法A的交运算" $conj ". 由于" $Pb^
      "中的优化池是表达式的划分, 自然的解释是按类求交, 记作" $fork ". 也就是说, 给定"
      (M "P_1,P_2\\in P!'") ", " (M "P=P_1\\fork P_2") "定义如下. 令"
      (MB (: (M "C=") (Cup (M "p\\in P_1") $p) $cap (Cup (M "p\\in P_2") $p)))
      "且"
      (MB* "P(c)=P_1(c)\\cap P_2(c)" $quad "\\forall c\\in C" "."))
   (P $C "是" (M "P_1") "和" (M "P_2") "共有的表达式的集合, 而" (M "P_1(c)") "与"
      (M "P_2(c)") "分别是" $c "在" (M "P_1") "和" (M "P_2") "中所属的类. 因此, 新划分" $P
      "中每个" (M "c\\in C") "的类, 是通过对类" (M "P_1(c)") "与" (M "P_2(c)") "求交而从"
      (M "P_1") "和" (M "P_2") "导出的. 例如, 若" (M "P_1={a,b|d,e,f}") "且"
      (M "P_2={a,c|d,f,g}") ", 则" (M "C={a,d,f}") "且" (M "P_1\\fork P_2={a|d,f}") ".")
   (P "容易证明" $fork "具有交运算所要求的性质; 因此, 定义一个" (Q "加细") "关系:"
      (MB* "P_1\\forkle P_2<=>P_1\\fork P_2=P_1" ".")
      "也就是说, " (M "P_1\\forkle P_2") "当且仅当" (M "P_1") "是" (M "P_2")
      "的一个加细. 加细关系提供了算法A在集合" $Pb^ "上所要求的序.")
   (P "函数" (M "f_1") "可以形式地陈述, 并且可以证明它具有全局分析算法所要求的同态性质 [33]:"
      (MB* "f_1(N,P_1\\fork P_2)=f_1(N,P_1)\\fork f_1(N,P_2)" "."))
   (P "在考虑把" (M "f_1") "与算法A一起使用的例子之前, 我们扩展函数" (M "f_1")
      ", 把常量传播与公共子表达式消除结合起来.")
   (H2. "常量传播与公共子表达式消除" #:id "cp-and-cse")
   (P "第4章的公共子表达式消除优化函数" (M "f_1") "很容易扩展以包括常量传播. "
      "例如, 考虑下面这段ALGOL 60程序:"
      (CodeB "... u:=20; ... v:=30; ... u+v ... x:=10;
... y:=40; ... x+y ... y-x ...")
      "图3展示了表示这段程序的一个程序图. 假定入口池为空; 即" (M "P_B=@")
      ". 分析与前面一样进行到结点" $E ", 结果为"
      (MB* "P_E={u,20|v,30}" "."))
   (P "注意, " $u "和" $v "都是" (M "P_E") "中的传播常量, 因为它们都在含有常量的类中. "
      "如果像" (M "f_1") "中那样处理结点" $E "处的表达式" (M "u+v") ", 输出池为"
      (MB* "{u,20|v,30|u+v}" "."))
   (P "注意到" $u "和" $v "在含有常量的类中, 那么" (M "u+v") "必定是传播常量"
      (M "20+30=50") ". 因此, 常量50被放进结果划分中" (M "u+v") "的类里. 于是,"
      (MB* "P_F={u,20|v,30|u+v,50}" "."))
   (P "分析与前面一样继续到结点" $H ", 结果为"
      (MB* "P_H={u,20|v,30|u+v,50|x,10|y,40}" "."))
   (P "在" (M "f_1") "优化函数的情形下, 结点" $H "处的表达式" (M "x+y")
      "被放进一个单独的类中. 然而, 操作数" $x "和" $y "是传播常量, 因为它们分别等价于10和40. "
      "表达式" (M "x+y") "等价于50, 而50已经在划分中. 因此, " (M "x+y") "被加入50的类中, 结果为"
      (MB* "P_I={u,20|v,30|u+v,50,x+y|x,10|y,40}" "."))
   (P "类似地, 结点" $I "的输出池为"
      (MB* "{u,20|v,30,y-x|u+v,50,x+y|x,10|y,40}" "."))
   (P "上面的分析依赖于两种能力: 识别某些表达式是常量的能力, "
      "以及当操作数都是传播常量时计算表达式的常量值的能力. 这里还隐含着: 没有两个不同的常量在同一个类中.")
   (P "一个把常量传播与公共子表达式消除结合起来的优化函数" (M "f_2") ", 可以通过修改"
      (M "f_1") "的步骤 (3) 构造如下:")
   (Ul #:attr* '((style "list-style: none"))
       (Li "3a. 在" $P "中创建一个包含" $e "的新类, 并添加所有出现在程序图中且操作数与" $e
           "的操作数等价的 (部分) 计算 (与前面一样结构化池).")
       (Li "3b. 如果" $e "基于传播常量操作数" (Em "不") "求值为一个常量值, 则不需要进一步的处理 "
           "(与" (M "f_1") "的步骤 (3) 相同); 否则, 令" $z "为" $e "的常量值. 如果" $z
           "已经在划分" $P "中, 则把" $z "的类与结果划分中" $e "的类合并. 如果" $z
           "不在划分" $P "中, 则把" $z "加入" $e "的类中. 在两种情况下, 表达式" $e "都成为一个传播常量."))
   (P "函数" (M "f_2") "的形式陈述以及它的性质在别处研究 [33].")
   figure3.svg
   (Center "图3. 展示常量传播效果的程序图.")
   (H2. "表达式优化" #:id "expression-optimization")
   (P "如前所定义, 表达式优化包括公共子表达式消除, 常量传播和寄存器优化. 前两种形式的优化由"
      (M "f_2") "优化函数覆盖; 只剩下寄存器优化需要考虑. 下面将展示" (M "f_2")
      "也提供了一种简单形式的寄存器优化.")
   (P "一般而言, 全局寄存器优化涉及在整个程序中分配高速寄存器 (累加器和变址寄存器), "
      "使得高速寄存器与中央存储器之间的存储-取数序列的数目最小. 存储-取数序列以两种方式出现. "
      "第一种形式涉及从存储器的冗余取数. 例如, 考虑表达式序列"
      (MB* "a:=b+c;d:=a+e;")
      "对于一台具有多个通用寄存器的机器, 这些语句的一种直接的翻译可能是"
      (MB (Tab "left"
               (list (M "r1:=b;r2:=c;r1:=r1+r2;a:=r1;"))
               (list (M "r1:=a;r2:=e;r1:=r1+r2;d:=r1.")))))
   (P "然而注意, 操作" (M "r1:=a") "是不必要的, 因为" (M "r1") "在该操作之前就含有变量" $a
      "的值. McKeeman [38] 讨论了一种称为" (Q "窥孔优化") "的技术, 它消除基本块内的这些冗余取数.")
   (P "图4展示了对应于上述寄存器操作的一个程序. 把" (M "f_2")
      "优化函数应用于图中的每个相继结点, 得到图中所示的优化池. 特别地, 注意"
      (MB* "P_E={a,r1|b|r2,c}" "."))
   (P "结点" $E "处的操作把变量" $a "赋给寄存器" (M "r1") ". 然而, 由于" $a "已经在"
      (M "r1") "的类中, 这个操作是冗余的, 可以消除. 因此, " (M "f_2")
      "优化函数可以用来推广窥孔优化. 此外, 算法A扩展了" (M "f_2")
      ", 使得冗余的寄存器加载操作可以被全局地消除.")
   figure4.svg
   (Center "图4. 冗余寄存器加载操作的消除.")
   (P "存储-取数序列的第二个来源, 出现在寄存器正在使用中, 又必须为了另一个目的而暂时释放的时候. "
      "忙碌的寄存器的内容被存入一个中央存储器单元, 并在程序中稍后的某一点恢复. "
      "一个最优的寄存器分配方案会使临时存储的数目最小. 这种形式的寄存器优化已经在局部的基础上得到处理, "
      "包括为减少求值所需的寄存器总数而安排算术计算的算法 [5,27,36,39,43,45,46]. "
      "Day [14] 也把全局寄存器分配表述成了一个整数规划问题, 前提是寄存器的干涉以及数据从寄存器中被替换出去的代价是已知的. "
      "据作者所知, 目前还没有全局寄存器分配问题的完整解法.")
   (P "在程序图的每个结点处对" (Q "活跃") "和" (Q "死亡")
      "变量的分析, 将有助于全局寄存器分配问题的解决. 如果变量" $v "可能在结点" $N
      "之后的某个表达式中被引用, 则" $v "在结点" $N "处是活跃的. 否则变量" $v
      "是死亡的. Kennedy [32] 最近的工作使用区间分析技术在全局的基础上检测活跃变量和死亡变量.")
   (P "可以构造一个优化函数" (M "f_3") ", 它在图中的每个结点处产生活跃" (Em "表达式")
      "的集合. 检测活跃表达式要求分析从程序的末尾向开头进行. 图5展示了图4的图, 其边的方向被反转. "
      "图的开头处的活跃表达式对应于程序执行结束时的活跃表达式; 因此, " (M "P_H=@")
      " (在执行结束时没有活跃表达式). 结点" $H "处的表达式" (M "d:=r1") "引用了表达式"
      (M "r1") ". 因此, " (M "r1") "在结点" $H "之前是活跃的. 这一事实通过在" (M "P_G")
      "中包含" (M "r1") "而记录下来,"
      (MB* "P_G={r1}" "."))
   (P "由于" (M "r1") "在结点" $G "处被赋予一个新值, 它成为一个死亡表达式, 但是, 由于"
      (M "r1") "也出现在表达式" (M "r1+r2") "中, 它立即又成为一个活跃表达式. 因此,"
      (MB* "P_F={r1,r2,r1+r2}" "."))
   (P "分析继续进行, 产生与图5中每个结点相联系的优化池. 例如, 在结点" $C "处活跃的表达式是"
      (MB* "P_B={e,r1,r2,r1+r2}" "."))
   figure5.svg
   (Center "图5. 在一个反转的程序图中检测活跃表达式.")
   (P "提供活跃表达式分析的优化函数" (M "f_3(N,P)") "可以非形式地陈述如下:")
   (Ol (Li "如果结点" $N "处的表达式涉及对一个变量的赋值, 令" $d "为赋值的目标; 置"
           (: (M "P<-P-") (setI $e (: $d (Mtext "是") $e (Mtext "中的一个子表达式"))))
           " (" $d "和所有含有" $d "的表达式成为死亡表达式).")
       (Li "考虑结点" $N "处的每个部分计算" $e ". 置" (M "P<-P\\cup{e}") " (" $e
           "成为一个活跃表达式). " (M "f_3(N,P)") "的值是" $P "被修改后的值."))
   (P "于是可以用优化函数" (M "f_3") "把算法A应用于反转的程序图. 原图的出口结点成为反转图的入口结点. "
      "此外, 算法A的交运算是集合并运算" $cup ". 并运算诱导出由下式给出的偏序"
      (MB* "P_1<=P_2<=>P_1\\cup P_2=P_1<=>P_1\\supe P_2," $quad "\\forall P_1,P_2\\in P!'" ",")
      "其中" $Pb "是出现在程序图中的 (部分) 计算的集合. 注意在这种情形下" (M "0!=P!'") "且"
      (M "1!=@") ". 因此, 算法A中所有初始的近似池都被置为" $empty ".")
   (P "活跃表达式的检测有一个简单的推广, 即" (Q "最小距离分析")
      ", 其中每个活跃表达式都附带有到该表达式的一次出现的最小距离. 这种情形下的优化池是有序对"
      (M "(e,d)") "的集合, 其中" $e "是一个活跃表达式, " $d "是到" $e
      "的一次出现的最小距离 (以程序步计). 优化函数通过在活跃表达式分析进行时把一个距离度量制成表格, "
      "而扩展了活跃表达式分析. 此外, 交运算既包含集合并, 也包含对每个活跃表达式所对应的距离的比较. "
      "这种最小距离信息于是可以用于寄存器替换的决策: 每当所有寄存器都忙并且都含有活跃表达式时, "
      "就把其中所含活跃表达式到其出现的距离最大的那个寄存器替换出去.")
   (P "下一章给出例子, 展示" (M "f_2") "和" (M "f_3") "优化函数与算法A一起使用时的情况.")
   (H2. "算法A的表格形式" #:id "tabular-form")
   (P "算法A的处理可以用一种表格形式来表达. 表格形式使得可以展示许多例子, "
      "并为实现这些优化技术提供了一个直觉性的基础. 特别地, 这种形式可以表示每个结点处的近似优化池, "
      $L "的元素以及结点遍历的决策. 如表I所示, 标为" (Q "N")
      "的列含有当前被处理的结点 (即步骤A5中" (M "L'=(N,P_i)") "里的" $N "). 标为"
      (Q (M "P_N<-P_N&P_i")) "的列展示了在步骤A5中遍历结点" $N "时该结点处近似池的变化. 标为"
      (Q (M "f(N,P_N)")) "的列含有遍历结点" $N "所产生的输出优化池 (为记号方便, 省略了集合的花括号). "
      "最后一列标为" (Q "L") ", 表示剩余待处理的结点的集合 (算法A的集合" $L ").")
   (P "转述算法A, 表格形式按如下方式处理.")
   (Ol (Li "在右边的各列中纵向列出所有入口结点和入口池, 入口结点" (M "e_i") "在" $L
           "列中, 对应的入口池" (M "x_i") "在" (M "f(N,P_N)") "列中. 通常只有一个入口结点, 以空集为入口池.")
       (Li "如下从" $L "中选择一个" (M "L'") ". 从" $L "列中选择任意一个结点, 比如说结点" $N
           ". 如果" $L "中没有剩余元素, 则算法停机. " $N "被加入" $L "的那一行在" (M "f(N,P_N)")
           "列中含有相应的输出池" (M "P_i") ". 通过在" $L "列中划掉" $N ", 从" $L "中消去" (M "L'") ".")
       (Li "利用步骤2中的" (M "L'=(N,P_i)") ", 自下而上扫描表格, 直到" $N "列中结点" $N
           "的第一次出现. 当前的近似池" (M "P_N") "在列" (M "P_N<-P_N&P_i") "中与之相邻. 如果结点"
           $N "尚未出现在" $N "列中, 则假定" (M "P_N") "的第一近似为" $1b " (因而"
           (M "P_N<-1!&P_i=P_i") ").")
       (Li "若" (M "P_N<=P_i") ", 则转到步骤2. 否则, 在" $N "列中写下结点名" $N ", 并在标为"
           (M "P_N<-P_N&P_i") "的列中写下由" (M "P_N&P_i")
           "确定的新近似池的值. 基于新的近似池" (M "P_N") "计算输出池, 写在" (M "f(N,P_N)")
           "列中, 并在" $L "列中写下" $N "的各个直接后继的名字. 回到步骤2."))
   (P "这个算法终止时, 自下而上扫描表格; 圈出每个结点" (M "N\\in N!") "的第一次出现. 列"
      (M "P_N<-P_N&P_i") "中与每个圈出的结点相联系的池, 就是该结点的最终池. " $Nb
      "中任何不出现在" $N "列中的结点都不能从入口结点到达, 可以从程序图中消去.")
   (P "表I展示了使用" (M "f_2") "优化函数对图1中给出的程序图的分析. 这一分析的入口结点集合为"
      (M "%E!={(A,@)}") ", 与前面相同. " $L "被当作一个栈; 元素在步骤2中从" $L
      "列的右下位置移除. 在处理完图之后, 每个结点处的最终池列在表中被圈出的结点的对面. "
      "例如, 结点" $E "处的最终池是"
      (MB* "P_E={a,1|b,2|d,a+b,3}" ".")
      "算法所确定的最终池与先前在第2章中确定的那些一致.")
   (Center "表I")
   (TraceTable
    (list "" #f "" "@" '("A"))
    (list "A" #t "@" "a,1" '("B"))
    (list "B" #t "a,1" "a,1|c,0" '("C"))
    (list "C" #f "a,1|c,0" "a,1|c,0|b,2" '("D"))
    (list "D" #f "a,1|c,0|b,2" "a,1|c,0|b,2|d,a+b,3" '("E"))
    (list "E" #f "a,1|c,0|b,2|d,a+b,3" "a,1|c,0|b,2,e,b+c|d,a+b,3" '("F"))
    (list "F" #f "a,1|c,0|b,2,e,b+c|d,a+b,3" "a,1|b,2,e|d,a+b,3|c,4" '("C"))
    (list "C" #t "a,1" "a,1|b,2" '("D"))
    (list "D" #t "a,1|b,2" "a,1|b,2|d,a+b,3" '("E"))
    (list "E" #t "a,1|b,2|d,a+b,3" "a,1|b,2|d,a+b,3|b+c,e" '("F"))
    (list "F" #t "a,1|b,2" "a,1|b,2|c,4" '("C")))
   (P "{译注: 原文表I第9步的" (M "f(N,P_N)") "一栏写作" (M "a,1|b,2")
      ", 应为笔误: 第10步结点" $E "处的池" (M "a,1|b,2|d,a+b,3")
      "是与这个输出池求交的结果, 因此这个输出池必定含有类" (M "d,a+b,3") ".}")
   (P "图6展示了一个具有两个并行反馈回路的程序图. 对这个程序图的分析在表II中给出, 使用的是"
      (M "f_2") "优化函数. 注意在步骤 (8) 中,"
      (MB* "P_F={10|y|x,5,u}" ".")
      "应用" (M "f_2(F,P_F)") ", 得到的输出池为"
      (MB* "{10|y|x,5,u|u.y,x.y}" "."))
   (P "在结构化划分时, 表达式" (M "x.y") "被放进" (M "u.y") "的类中. 也就是说, " (M "x.y")
      "是一个出现在程序中的表达式, 并且" (M "x.y") "与" (M "u.y") "操作数等价. 因此, "
      (M "x.y") "必须被加入输出池中" (M "u.y") "的类里. 结点" $G "处的冗余表达式" (M "x.y")
      "被检测出来了, 因为最终池" (M "P_G") "含有" (M "x.y") ".")
   figure6.svg
   (Center "图6. 一个具有两个并行反馈回路的程序图.")
   (Center "表II")
   (TraceTable
    (list "" #f "" "@" '("A"))
    (list "A" #t "@" "x,10" '("B"))
    (list "B" #t "x,10" "x,10|y|x.y" '("C"))
    (list "C" #f "x,10|y|x.y" "x,10|y|x.y" '("D" "G"))
    (list "G" #f "x,10|y|x.y" "x,10|y|x.y" '("C"))
    (list "D" #f "x,10|y|x.y" "10|y|x.y|x,5" '("E"))
    (list "E" #t "10|y|x,5" "10|y|x,5,u" '("F"))
    (list "F" #t "10|y|x,5,u" "10|y|x,5,u|u.y,x.y" '("C"))
    (list "C" #t "x|10|y|x.y" "x|10|y|x.y" '("D" "G"))
    (list "G" #t "x|10|y|x.y" "x|10|y|x.y" '("C"))
    (list "D" #t "x|10|y|x.y" "x,5|10|y" '("E")))
   (P "如图7所示, 通过反转图, 可以在图6的程序图上进行全局活跃表达式分析. 鉴于结点" $C
      "是原图的出口结点, 结点" $C "成为反转图的入口结点. 因此, 在表III所示的分析中, 使用"
      (M "f_3") "优化函数, " (M "%E!={(C,@)}") ". 例如, 最终池"
      (MB* "P_A={x,y,x.y}")
      "表明表达式" $x ", " $y "和" (M "x.y") "在原图中紧接结点" $A "之后是活跃的.")
   figure7.svg
   (Center "图7. 对应于图6的程序图的反转图.")
   (Center "表III")
   (TraceTable
    (list "" #f "" "@" '("C"))
    (list "C" #f "@" "x" '("B" "F" "G"))
    (list "G" #f "x" "x,y,x.y" '("C"))
    (list "C" #t "x,y,x.y" "x,y,x.y" '("B" "F" "G"))
    (list "G" #t "x,y,x.y" "x,y,x.y" '("C"))
    (list "F" #t "x,y,x.y" "x,y,x.y,u,u.y" '("E"))
    (list "E" #t "x,y,x.y,u,u.y" "x,y,x.y" '("D"))
    (list "D" #t "x,y,x.y" "y" '("C"))
    (list "B" #t "x,y,x.y" "x,y,x.y" '("A"))
    (list "A" #t "x,y,x.y" "y,10" '()))
   (P "这种表格形式可以用来处理任意程序图, 只要所用的优化函数满足算法A的条件.")
   (H2. "实现注记" #:id "implementation-notes")
   (P "下面考虑上述优化技术在实际编译器中的实现. 特别地, 优化器作用于程序的一种中间形式, "
      "例如树结构或波兰式 [24], 并附加了分支信息. 控制流分析器接受这种中间形式, "
      "并调用各个优化函数来处理每个基本块, 大致与前面给出的表格形式平行. "
      "可以用单个栈来列出尚未考察的基本块, 对应于表格形式中的" (Q "L")
      ". 对每个基本块, 必须维护与" (Q (M "P_N<-P_N&P_i"))
      "列相对应的池信息, 但是当该结点在分析中再次遇到时 (即该结点重新出现在" (Q "N")
      "列中时), 这些信息可以被丢弃并替换. 然而, " (Q (M "f(N,P_N)"))
      "列中求得的输出优化池可以在产生时就与所有直接后继求交, 因而在分析过程中不需要维护. "
      "最终的优化池 (通过" (Q "扫描") "表格形式确定) 简单地就是附着在每个基本块上的当前池.")
   (P "优化函数及其对应的交运算一般都很容易实现: 用位串表示集合, 用表表示有序对. "
      "然而, 公共子表达式消除需要进一步的考虑, 因为直接表示和操纵结构化划分特别笨拙.")
   (P "处理结构化划分的一种方法是允许直接表示各个类, 但限制出现的表达式的数目. "
      "通过预先扫描程序, 构造一个所有 (子) 表达式的表 (一个总是返回" $empty
      "的优化函数对这次扫描很有用). 在结构化一个划分时, 只包含出现在表达式表中的那些表达式. "
      "符合条件的表达式的集合可以通过先进行活跃表达式分析而进一步缩减. "
      "出现在一个划分中的表达式被限制为生成该划分的那一点处的活跃表达式. "
      "在公共子表达式消除之前使用活跃表达式分析, 一般会减小划分的大小, 并改进分析算法的收敛速度.")
   (P "表示结构化划分的第二种方法涉及给优化池中的表达式分配" (Q "值编号")
      " [13,24,33,34]. 值编号是分配给同一类中所有元素的唯一整数. 语句序列"
      (MB* "a:=b+c;d:=b;e:=a;")
      "得到结构化划分"
      (MB* "P_1={b,d|c|b+c,d+c,a,e}" "."))
   (P "接下来, 把值编号1, 2和3分配给这三个类, 并把表达式" (M "b+c") "和" (M "d+c")
      "替换为" (M "(1)+(2)") ", 它表示类 (1) 与类 (2) 的元素相加. 现在" (M "P_1") "可以写成"
      (MB (: (M "P_1=")
             (cur0 (: (VN (M "b,d") 1) $\| (VN (M "c") 2) $\| (VN (M "(1)+(2),a,e") 3)))
             "."))
      "{译注: 原文此处写作" (M "P_2=...") ", 应为笔误.} "
      "类似地, 赋值序列"
      (MB* "a:=d;b:=c;e:=b+c;")
      "产生由下式表示的结构化划分"
      (MB (: (M "P_2=")
             (cur0 (: (VN (M "a,d") 4) $\| (VN (M "b,c") 5) $\| (VN (M "(5)+(5),e") 6)))
             ","))
      "它展开为"
      (MB* "P_2={a,d|b,c|b+c,b+b,c+b,c+c,e}"))
   (P "因此, 值编号的分配提供了一种数据结构, 其大小与基本块中表达式的数目成线性关系. "
      "此外, 值编号表示特别容易构造, 也特别容易用于检测公共子表达式.")
   (P "给定两个值编号形式的划分" (M "P_1") "和" (M "P_2") ", 交运算" (M "P=P_1\\fork P_2")
      "可以迭代地计算. 计算按如下方式进行. 构造一个表" $C ", 它由" (M "P_1")
      "中每个值编号出现的次数构成. 因此, " $C "的元素给出了" (M "P_1")
      "的每个类中元素数目的计数. 每当处理该类的一个元素时, 这个计数就减一, "
      "直到计数变为零, 表明整个类已被处理完.")
   (P "还要维护一个表" $R ", 它给出" (M "P_1") "和" (M "P_2") "中的类编号到" $P
      "中结果类编号的映射. " $R "的元素具有" (M "r(r_1,r_2)") "的形式, 表示" (M "P_1")
      "中的值编号" (M "r_1") "和" (M "P_2") "中的值编号" (M "r_2") "映射到结果划分" $P
      "中的值编号" $r ". " $R "在构造" $P "的过程中建立.")
   (P "扫描并处理" (M "P_1") "的元素, 直到" (M "P_1") "的类被处理完. 假设" $q "是"
      (M "P_1") "中值编号为" (M "v_1") "的一个标识符. 首先把表" $C "中对应于" (M "v_1")
      "的计数减一. 如果" $q "不出现在" (M "P_2") "中, 就选择" (M "P_1")
      "的下一个元素. 否则, 令" (M "v_2") "为" $q "在" (M "P_2") "中对应的值编号. 在" $R
      "中查找一个元素" (M "v(v_1,v_2)") "; 如果没有找到, 就分配一个新的值编号" $v ", 并把"
      (M "v(v_1,v_2)") "加入" $R ". 标识符" $q "以值编号" $v "被放进" $P ".")
   (P "如果从" (M "P_1") "中选出的元素不是一个标识符, 那么它是一个形如"
      (M "(n_1)\\theta(m_1)") "的表达式, 值编号为" (M "v_1") ", 其中" (M "n_1") "和"
      (M "m_1") "是" (M "P_1") "中的值编号 (假定所有运算" $theta:op "都是二元的). 如果类"
      (M "(n_1)") "或" (M "(m_1)") "在" $C "中的计数不为零, 就推迟处理这个表达式; 否则, 如上所述在"
      $C "中把类" (M "(v_1)") "的计数减一. 在" $R "中查找元素" (M "n(n_1,n_2)") "与"
      (M "m(m_1,m_2)") "的序对, 其中" (M "n_2") "和" (M "m_2") "是" (M "P_2")
      "中的值编号. 对每个这样的序对, 在" (M "P_2") "中查找一个条目" (M "(n_2)\\theta(m_2)")
      ". 如果找到了, 令" (M "v_2") "为这个匹配的表达式的值编号. 在" $R "中查找形如"
      (M "v(v_1,v_2)") "的元素, 如果没有找到, 就如上所述建立一个新条目. 然后把值编号为" $v
      "的表达式" (M "(n)\\theta(m)") "放进交" $P "中.")
   (P "作为例子, 考虑前面给出的划分" (M "P_1") "和" (M "P_2")
      "的类交. 这些划分由下面的值编号表表示")
   (CTable
    (Tr (Td (ExpTable (M "P_1") "表达式" "值编号"
                      '("b" "(1)") '("d" "(1)") '("c" "(2)")
                      '("(1)+(2)" "(3)") '("a" "(3)") '("e" "(3)")))
        (Td (ExpTable (M "P_2") "表达式" "值编号"
                      '("a" "(4)") '("d" "(4)") '("b" "(5)")
                      '("c" "(5)") '("(5)+(5)" "(6)") '("e" "(6)")))))
   (P "划分" (M "P_1") "的类计数表" $C "初始时为")
   (CTable
    (Tr (Td (ExpTable "" "值编号" "计数"
                      '("(1)" "2") '("(2)" "1") '("(3)" "3")))))
   (P "首先处理标识符" $b ", " $d "和" $c ", 使" $C "中 (1) 和 (2) 的类计数减为零. 此时的类映射表为"
      (MB* "R={7(1,5),8(1,4),9(2,5)}" "."))
   (P "标识符" $b ", " $d "和" $c "分别以值编号7, 8和9被放进" $P ". 然后处理" (M "P_1")
      "中值编号为 (3) 的表达式" (M "(1)+(2)") ", 因为 (1) 和 (2) 的类计数都是零. 基于" $R
      "中的映射, 在" (M "P_2") "中查找" (M "(5)+(5)") "或" (M "(4)+(5)") "的出现. 由于"
      (M "(5)+(5)") "以值编号 (6) 出现在" (M "P_2") "中, 在" $R "中查找形如" (M "v(3,6)")
      "的元素, 而由于没有找到这样的元素, 把" (M "10(3,6)") "加入" $R ". 值编号为 (10) 的表达式"
      (M "(7)+(9)") "被包含进" $P "中. 然后处理标识符" $a ", 在" $R "中得到另一个映射"
      (M "11(3,4)") "; " $a "以值编号 (11) 被加入" $P ". 最后, 处理" (M "P_1")
      "中值编号为 (3) 的标识符" $e ". 在" (M "P_2") "中找到一个值编号为 (6) 的匹配. 由于元素"
      (M "10(3,6)") "已经在" $R "中, " $e "以值编号 (10) 被加入" $P ". 类映射表的最终值为"
      (MB* "R={7(1,5),8(1,4),9(2,5),10(3,6),11(3,4)}")
      "它现在可以被丢弃了. 结果划分" $P "的值为")
   (CTable
    (Tr (Td (ExpTable "" "表达式" "值编号"
                      '("b" "(7)") '("d" "(8)") '("c" "(9)")
                      '("(7)+(9)" "(10)") '("a" "(11)") '("e" "(10)")))))
   (P "它表示结构化划分"
      (MB* "{b|d|c|b+c,e|a}" ".")
      "注意, 谓词" (M "P_2>=P_1") "在这一过程中很容易计算.")
   (P "控制流分析算法已经被实现为一个通用的优化模块, 其中包括若干优化函数. 实现在别处有较为详细的描述 [33].")
   (H2. "结论" #:id "conclusions")
   (P "我们给出了一个算法, 它与各种优化函数结合起来, 提供了全局程序优化. "
      "我们描述了提供常量传播, 公共子表达式消除和一定程度的寄存器优化的优化函数.")
   (P "上面给出的函数绝没有穷尽对优化有用的函数. 诸如" (M "0+x=x+0=x")
      "这样的化简形式恒等式 {译注: 原文此处写作" (M "0+x=0+x=x") ", 应为笔误.} "
      "可以被纳入" (M "f_2") "优化函数的每次应用之中, 以进一步合并等价类. "
      "此外, 有可能发展出扩展活跃表达式分析的函数, 从而完全解决全局寄存器分配问题.")
   (H2 "参考文献")
   (Ol
    (Li "Aho, A., Sethi, R., and Ullman, J. A formal approach to code optimization. "
        "Proceedings of a Symposium on Compiler Optimization. University of Illinois at "
        "Urbana-Champaign, July, 1970.")
    (Li "Allen, F. Program optimization. In Annual Review in Automatic Programming, "
        "Pergamon Press, 5(1969), 239-307.")
    (Li -- " A basis for program optimization. IFIP Congress 71, Ljubljana, August, 1971, 64-68.")
    (Li -- " Control flow analysis. Proceedings of a Symposium on Compiler Optimization, "
        "University of Illinois at Urbana-Champaign, July, 1970.")
    (Li "Anderson, J. A note on some compiling algorithms. Comm. ACM 7, 3 (March 1964), 149-150.")
    (Li "Arden, B. Galler, B., and Graham, R. An algorithm for translating boolean expressions. "
        "Jour. ACM 9, 2(April 1962), 222-239.")
    (Li "Bachmann, P. A contribution to the problem of the optimization of programs. "
        "IFIP Congress 71, Ljubljana, August, 1971, 74-78.")
    (Li "Ballard, A., and Tsichritzis, D. Transformations of programs. IFIP Congress 71, "
        "Ljubljana, August, 1971, 89-93.")
    (Li "Breuer, M. Generation of optimal code for expressions via factorization. "
        "Comm. ACM 12, 6(June 1970), 333-340.")
    (Li "Busam, V., and Englund, D. Optimization of expressions in FORTRAN. "
        "Comm. ACM 12, 12(Dec. 1969), 666-674.")
    (Li "Cocke, J. Global common subexpression elimination. Proceedings of a Sybposium on "
        "Compiler Optimization. University of Illinois at Urbana-Champaign, July, 1970.")
    (Li -- ", and Miller, R. Some analysis techniques for optimizing computer programs. "
        "Proc. Second International Conference of System Sciences, Hawaii, January, 1969, 143-146.")
    (Li -- ", and Schwartz, J. Programming Languages and Their Compilers: Preliminary Notes. "
        "Courant Institute of Mathematical Sciences, New York University, 1970.")
    (Li "Day, W. Compiler assignment of data items to registers. IBM Systems Journal, 8, "
        "4(1970), 281-317.")
    (Li "Earnest, C., Balke, K., and Anderson, J. Analysis of graphs by ordering nodes. "
        "Jour. ACM 19, 1(Jan. 1972), 23-42.")
    (Li "Elson, M., and Rake, S. Code generation technique for large language compilers. "
        "IBM Systems Journal 3(1970), 166-188.")
    (Li "Fateman, R. Optimal code for serial and parallel computation. Comm. ACM 12, "
        "12(Dec. 1969), 694-695.")
    (Li "Finkelstein, M. A compiler optimization technique. The Computer Review (Feb. 1968), 22-25.")
    (Li "Floyd, R. An algorithm for coding efficient arithmetic operations. Comm. ACM 4, "
        "1(Jan. 1961), 42-51.")
    (Li "Frailey, D. Expression Optimization using unary complement operators. "
        "Proceedings of a Symposium on Compiler Optimization, University of Illinois at "
        "Urbana-Champaign, July, 1970.")
    (Li -- ", A study of optimization using a general purpose optimizer. (PhD Thesis) "
        "Purdue University, Lafayette, Ind., January 1971.")
    (Li "Freiburghouse, R. The MULTICS PL/I compiler. AFIPS Conf. Proc. FJCC (1969), 187-199.")
    (Li "Gear, C. High speed compilation of efficient object code. Comm. ACM 8, "
        "8(Aug. 1965), 483-488.")
    (Li "Gries, D. Compiler Construction for Digital Computers. John Wiley and Sons, Inc., "
        "New York, 1971.")
    (Li "Hill, V., Langmaack, H., Schwartz, H., and Seegm&uuml;ller, G. Efficient handling of "
        "subscripted variables in ALGOL-60 compilers. Proc. Symbolic Languages in Data "
        "Processing, Gordon and Breach, New York, 1962, 331-340.")
    (Li "Hopkins, M. An optimizing compiler design. IFIP Congress 71, Ljubljana, August, "
        "1971, 69-73.")
    (Li "Horowitz, L., Karp, R., Miller, R., and Winograd, S. Index register allocation. "
        "Jour. ACM 13, 1(Jan. 1966), 43-61.")
    (Li "Huskey, H., and Wattenberg, W. Compiling techniques for boolean expressions and "
        "conditional statements in ALGOL-60. Comm. ACM 4, 1(Jan. 1961), 70-75.")
    (Li "Huskey, H. Compiling techniques for algebraic expressions. Computer Journal 4, "
        "4(April 1961), 10-19.")
    (Li "Huxtable, D. On writing an optimizing translator for ALGOL-60. In Introduction to "
        "System Programming, Academic Press, Inc., New York, 1964.")
    (Li "IBM System/360 Operating System, FORTRAN IV (G and H) Programmer's Guide. "
        "C28-6817-1, International Business Machines, 1967, 174-179.")
    (Li "Kennedy, K. A global flow analysis algorithm. Intern. J. of Computer Mathematics, "
        "Section A, Vol. 3, 1971, 5-15.")
    (Li "Kildall, G. Global expression optimization during compilation. Technical Report "
        "No. TR# 72-06-02, University of Washington Computer Science Group, University of "
        "Washington, Seattle, Washington, June, 1972.")
    (Li -- " A code synthesis filter for basic block optimization. Technical Report No. "
        "TR# 72-01-01, University of Washington Computer Science Group, University of "
        "Washington, Seattle, Washington, January, 1972.")
    (Li "Lowry, E., and Medlock, C. Object code optimization. Comm. ACM 12, 1(Jan. 1969), 13-22.")
    (Li "Luccio, F. A comment on index register allocation. Comm. ACM 10,9 (Sept. 1967), "
        "572-572-574.")
    (Li "Maurer, W. Programming-An Introduction to Computer Language Technique. Holden-Day, "
        "San Francisco, 1968, 202-203.")
    (Li "McKeeman, W. Peephole optimization. Comm. ACM 8, 7(July 1965), 443-444.")
    (Li "Nakata, I. On compiling algorithms for arithmetic expressions. Comm. ACM 19, "
        "8(Aug. 1967), 492-494.")
    (Li "Nievergelt, J. On the automatic simplification of computer programs. Comm. ACM 8, "
        "6(June 1965), 366-370.")
    (Li "Painter, J. Compiler effectiveness. Proceedings of a Symposium on Compiler "
        "Optimization, University of Illinois at Urbana-Champaign, July, 1970.")
    (Li "Randell, B., and Russell, L. ALGOL 60 Implementation. Academic Press, Inc., "
        "New York, 1964.")
    (Li "Redziejowski, R. On arithmetic expressions and trees. Comm. ACM 12, 2(Feb. 1969), 81-84.")
    (Li "Ryan, J. A direction-independent algorithm for determining the forward and backward "
        "compute points for a term or subscript during compilation. Computer Journal 9, "
        "2(Aug. 1966), 157-160.")
    (Li "Schnieder, V. On the number of registers needed to evaluate arithmetic expressions. "
        "BIT 11(1971), 84-93.")
    (Li "Sethi, R., and Ullman, J. The generation of optimal code for arithmetic expressions. "
        "Jour. ACM 17, 4(Oct. 1970), 715-728.")
    (Li "Wagner, R. Some techniques for algebraic optimization with application to matrix "
        "arithmetic expressions. Thesis, Carnegie-Mellon University, June, 1968.")
    (Li "Yershov, A. On programming of arithmetic operations. Comm. ACM 1, 8(Aug. 1958), 3-6.")
    (Li -- " ALPHA-an automatic programming system of high efficiency. Jour. ACM 13, "
        "1(Jan. 1966), 17-24."))
   (H2 "附录A")
   (MB (keyword-apply
        Tab '(#:attr*) '(((columnspacing "1em 0.5em")))
        "left"
        (for/list ((row
                    (list
                     (list "A1" "L={(A,@)}")
                     (list "A3" "L'=(A,@),L=@")
                     (list "A4" (: (M "P_N=P_A=1!,P_i=@,") (M "P_A\\nle P_i,")
                                   (M "P_A<-P_A&P_i=P_i=@")))
                     (list "A5" "P_A=@,L={(B,{(a,1)})}")
                     (list "A3" "L'=(B,{(a,1)}),L=@")
                     (list "A5" "P_B={(a,1)},L={(C,{(a,1),(c,0)})}")
                     (list "A3" "L'=(C,{(a,1),(c,0)}),L=@")
                     (list "A5" "P_C={(a,1),(c,0)},L={(D,{(a,1),(c,0),(b,2)})}")
                     (list "A3" "L'=(D,{(a,1),(c,0),(b,2)}),L=@")
                     (list "A5" "P_D={(a,1),(c,0),(b,2)},L={(E,{(a,1),(c,0),(b,2),(d,3)})}")
                     (list "A3" "L'=(E,{(a,1),(c,0),(b,2),(d,3)}),L=@")
                     (list "A5" "P_E={(a,1),(c,0),(b,2),(d,3)},L={(F,{(a,1),(c,0),(b,2),(d,3),(e,2)})}")
                     (list "A3" "L'=(F,{(a,1),(c,0),(b,2),(d,3),(e,2)}),L=@")
                     (list "A5" "P_F={(a,1),(c,0),(b,2),(d,3),(e,2)},L={(C,{(a,1),(c,4),(b,2),(d,3),(e,2)})}")
                     (list "A3" "L'=(C,{(a,1),(c,4),(b,2),(d,3),(e,2)}),L=@")
                     (list "A5" "P_C={(a,1)},L={(D,{(a,1),(b,2)})}")
                     (list "A3" "L'=(D,{(a,1),(b,2)}),L=@")
                     (list "A5" "P_D={(a,1),(b,2)},L={(E,{(a,1),(b,2),(d,3)})}")
                     (list "A3" "L'=(E,{(a,1),(b,2),(d,3)}),L=@")
                     (list "A5" "P_E={(a,1),(b,2),(d,3)},L={(F,{(a,1),(b,2),(d,3)})}")
                     (list "A3" "L'=(F,{(a,1),(b,2),(d,3)}),L=@")
                     (list "A5" "P_F={(a,1),(b,2),(d,3)},L={(C,{(a,1),(b,2),(d,3),(c,4)})}")
                     (list "A3" (: (M "L'=(C,{(a,1),(b,2),(d,3),(c,4)}),") (Mtext "&nbsp;停机.")))))
                   (i (in-naturals 1)))
          (list (Mn (number->string i))
                (Mtext (string-append (car row) ":"))
                (if (string? (cadr row)) (M (cadr row)) (cadr row))))))
   (H2 "附录B")
   (P "定理2的证明如下. 首先注意, 给定一个具有多个入口结点的程序图" $G
      ", 可以构造一个只有一个入口结点, 入口池为" $0b "的扩充图" (M "G'") ". 构造如下. 令"
      (M "%E={e_1,e_2,...,e_k}") "为入口结点集合, "
      (M "%E!={(e_1,x_1),(e_2,x_2),...,(e_k,x_k)}") "为对应于某个特定分析的入口池集合. "
      "考虑扩充图" (: (M "G'=") (ang0 (M "N!',E!'"))) ", 其中"
      (MB (: (M "N!'=N!\\cup{v,v_1,...,v_k}")
             (Mtext "&nbsp;使得&nbsp;")
             (M "v,v_i\\notin N!") $quad (M "\\forall i,1<=i<=k,")))
      "且"
      (MB* "E!'=E!\\cup{(v,v_1),(v,v_2),...,(v,v_k),(v_1,e_1),...,(v_k,e_k)}" ".")
      "扩充图" (M "G'") "具有单一入口结点" $v "和入口结点集合" (M "%E'={v}") ". " $f
      "对这些结点的函数值定义为"
      (MB (Tab "left"
               (list (M "f(v,P)=0!") (M "\\forall P\\in P!,") (Mtext "以及"))
               (list (M "f(v_i,P)=x_i") (M "\\forall P\\in P!,1<=i<=k.") (Mtext ""))))
      "因此, 分析的进行就好像只有一个入口池为" $0b "的入口结点一样; 即"
      (M "%E!'={(v,0!)}") ".")
   ((lemma #:n "1")
    "若" (M "f(N,P_1&P_2)=f(N,P_1)&f(N,P_2)") ", 则对所有" (M "N\\in N!") ", "
    (M "P_1,P_2\\in P!") "有" (M "P_1<=P_2=>f(N,P_1)<=f(N,P_2)") ".")
   ((proof)
    "证明是直接的, 因为" (M "P_1<=P_2=>f(N,P_1&P_2)=f(N,P_1)=(f(N,P_1)&f(N,P_2))=>f(N,P_1)<=f(N,P_2)") ".")
   ((lemma #:n "2")
    "令" (M "X\\sube P!") ", 若对所有" (M "N\\in N!") ", " (M "P_1,P_2\\in P!") "有"
    (M "f(N,P_1&P_2)=f(N,P_1)&f(N,P_2)") ", 则"
    (MB (&= (appl $f $N (Conj (M "x\\in X") $x)) (Conj (M "x\\in X") (M "f(N,x)"))) "."))
   ((proof)
    "证明对" $X "的基数 (记作" (M "%C(X)") ") 进行归纳. 若" (M "%C(X)=1") ", 则"
    (&= (appl $f $N (Conj (M "x\\in X") $x)) (M "f(N,x)"))
    ", 引理平凡地成立. 若" (M "%C(X)=k,k>1") ", 假设引理对所有满足" (M "%C(X')<k") "的"
    (M "X'") "成立. 令" (M "y\\in X") "且" (M "X'=X-{y}") "."
    (MB (deriv (appl $f $N (Conj (M "x\\in X") $x))
               (appl $f $N (: $y $conj (par0 (Conj (M "x\\in X'") $x))))
               (: (M "f(N,y)") $conj (appl $f $N (Conj (M "x\\in X'") $x)))
               (: (M "f(N,y)") $conj (par0 (Conj (M "x\\in X'") (M "f(N,x)"))))
               (Conj (M "x\\in X") (M "f(N,x)")))))
   (P (B "定理2的证明.") " 首先通过对路径长度归纳来证明"
      (MB* "P_N<=X_N" $quad "\\forall N\\in N!" "."))
   (P "考虑下面这个关于" $n "的命题:")
   (Blockquote
    (P "对所有最终池" (M "P_N") ", 以及从入口池为" $0b "的入口结点" (M "p_1") "到结点" $N
       "的所有长度为" $n "的路径, " (M "P_N<=f(p_n,f(p_{n-1},...,f(p_1,0!))...)")
       ", 对所有" (M "N\\in N!") "成立."))
   (P "平凡情形很容易证明. 从入口结点" (M "p_1") "出发由长度为0的路径能到达的唯一结点是" (M "p_1")
      "自身. 因此, 只需证明" (M "P_{p_1}<=0!") ". 然而这是直接的, 因为" (M "(p_1,0!)")
      "在步骤A1中初始地被放入" $L ", 并在步骤A3中以" (M "L'=(p_1,0!)") "被取出. 但"
      (M "P_{p_1}") "初始为" $1b ", 因此在步骤A4中" (M "P_{p_1}\\nle P_i=0!") ". 于是在步骤A5中"
      (M "P_{p_1}<-P_{p_1}&0!=0!") ". 因此可得" (M "P_{p_1}=0!<=0!") ".")
   (Blockquote
    (P "假设命题对所有" (M "n<k") "成立, 其中" (M "k>0") ". 也就是说, 对每个结点"
       (M "N\\in N!") ", 对从" (M "p_1") "到结点" $N "的所有长度小于" $k "的路径, 有"
       (M "P_N<=f(p_n,...,f(p_1,0!))...)") "."))
   (P "令" (M "K\\in N!") ", 使得存在一条长度为" $k "的路径" (M "(p_1,...,p_k,K)")
      ". 下面将证明" (M "P_K<=f(p_k,f(p_{k-1},...,f(p_1,0!))...)") ".")
   (P "考虑" (M "I^{-1}(K)") "中的每个直接前驱. 令" (M "p_k") "表示这样的一个前驱, 并令"
      (M "T=f(p_{k-1},...,f(p_1,0!))...)") ". 由归纳假设, " (M "P_{p_k}<=T")
      ". 下面将证明" (M "P_K<=f(p_k,T)") ".")
   (P "由于" (M "P_{p_k}") "是对" (M "p_k") "处的池的最终近似, " (M "(K,f(p_k,P_{p_k}))")
      "必定已在步骤A5中被加入" $L ". 但由引理1, " (M "P_{p_k}<=T=>f(p_k,P_{p_k})<=f(p_k,T)")
      ". 序对" (M "(K,f(p_k,P_{p_k}))") "必定在算法停机之前于步骤A3中被处理. 因此, 要么在步骤A4中"
      (M "P_K<=f(p_k,P_{p_k})") ", 要么" (M "P_K<-P_K&f(p_k,P_{p_k})") ". 在任一情形下, "
      (M "P_K<=f(p_k,P_{p_k})") ". 但是,"
      (MB (Tab "left"
               (list (M "P_K<=f(p_k,P_{p_k})<=f(p_k,T)=>P_K<=f(p_k,T)"))
               (list (M "=>P_K<=f(p_k,f(p_{k-1},...,f(p_1,0!))...).")))))
   (P "因此, 由于命题对长度为" $k "的路径成立, 由归纳法可得, 对所有" (M "N\\in N!")
      ", 命题对从入口结点到结点" $N "的所有路径都成立.")
   (P "为了证明" (M "X_N<=P_N") "对所有" (M "N\\in N!") "成立, 我们将证明下面的断言: 在算法A处理"
      $G "的任意时刻, 对所有" (M "N\\in N!") ", 要么" $N "尚未在步骤A5中遇到过, 要么"
      (M "X_N<=P_N") ", 其中" (M "P_N") "是与结点" $N "相联系的当前近似池. "
      "证明对步骤A5已被执行的次数进行归纳. 假设步骤A5只执行了一次. 那么" (M "L'=(p_1,0!)")
      ", 并且在步骤A5中遇到的唯一结点是入口结点" (M "p_1") ". 入口池" $0b "对应于从"
      (M "p_1") "到" (M "p_1") "的一条长度为零的路径. 因此, " (M "0!\\in F_{p_1}=>X_{p_1}=0!")
      ", 命题平凡地成立, 因为" (M "X_{p_1}=0!<=P_{p_1}=0!") ".")
   (P "假设当步骤A5已被执行" (M "n<k") "次 (" (M "k>1") ") 时, 对所有" (M "N\\in N!")
      ", 要么" $N "尚未在步骤A5中遇到过, 要么" (M "X_N<=P_N") ". 考虑步骤A5的第" $k
      "次执行. 令" (M "L'=(N,T)") ", 其中对某个" (M "N'\\in I^{-1}(N)") "有"
      (M "T=f(N',P_{N'})") ". 序对" (M "(N,T)") "是在步骤A5的第" $n "次执行 (" (M "n<k")
      ") 中处理结点" (M "N'") "时被加入" $L "的. 因此, 由归纳假设, " (M "X_{N'}<=P_{N'}")
      ". 但是, 利用引理2,"
      (MB (Tab "left"
               (list (: (M "X_N<=")
                        (Conj (Tab "center" (list (Mtext "所有路径"))
                                   (list (M "(p_1,...,p_t,N',N)")))
                              (M "f(N',f(p_t,...,f(p_1,0!))...)"))
                        $=))
               (list (: (appl $f (M "N'")
                              (Conj (Tab "center" (list (Mtext "所有路径"))
                                         (list (M "(p_1,...,p_t,N')")))
                                    (M "f(p_t,f(p_{t-1},...,f(p_1,0!))...)")))
                        (M "=f(N',X_{N'}).")))))
      (M "X_{N'}<=P_{N'}") ", 因而利用引理1,"
      (MB (Tab "left"
               (list (M "X_N<=f(N',X_{N'})=>"))
               (list (M "X_N<=f(N',P_{N'})=T.")))))
   (P "如果这一步是结点" $N "在A5中的第一次出现, 那么" (M "P_N<-1!&T=T") ", 因为对任意"
      (M "N'\\in N!") ", " (M "P\\in P!") "有" (M "f(N',P)\\ne 1!") ". 在这种情形下, 步骤A5之后"
      (M "X_N<=P_N=T") ". 否则, 假设这不是结点" $N "在步骤A5中的第一次出现. "
      (M "X_N<=P_N") "且" (M "X_N<=T=>X_N<=P_N&T=>X_N<=P_N<-P_N&T") " (在步骤A5执行之后). "
      "因此, 命题对步骤A5的每次执行都成立. 特别地, 在算法A终止时, " (M "X_N<=P_N")
      "对所有" (M "N\\in N!") "成立. 因此定理得证, 因为"
      (MB* "P_N<=X_N\\and X_N<=P_N=>X_N=P_N" $quad "\\forall N\\in N!" "."))
   ))
