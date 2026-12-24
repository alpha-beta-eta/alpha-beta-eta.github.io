#lang racket
(provide jgs_p8)
(require "jgs_defs.rkt")
;code with subscripts: in (C "...") and (CB "..."), e_1 and e_{m+1} are subscripts,
;lambda^1 and lambda^ℓ are superscripts, ! is a prime, ... and ℓ are entities
;an underscore followed by a space stays an underscore
(define (script-end s i)
  (if (char=? (string-ref s i) #\{)
      (let iter ((j (+ i 1)) (depth 1))
        (cond ((= depth 0) j)
              ((char=? (string-ref s j) #\{) (iter (+ j 1) (+ depth 1)))
              ((char=? (string-ref s j) #\}) (iter (+ j 1) (- depth 1)))
              (else (iter (+ j 1) depth))))
      (+ i 1)))
(define (script-body s i j)
  (if (char=? (string-ref s i) #\{)
      (substring s (+ i 1) (- j 1))
      (substring s i j)))
(define script-attr* '((style "font-size: 75%; line-height: 0")))
(define (script-letters x*)
  (map (lambda (x)
         (if (and (string? x) (regexp-match? #rx"^[a-z]+$" x)) (I x) x))
       (append-map
        (lambda (x) (if (string? x) (regexp-match* #rx"[a-z]+|&[a-z]+;|[^a-z&]+" x) (list x)))
        x*)))
(define (code-parse s)
  (define n (string-length s))
  (define (flush i j rest)
    (if (= i j)
        rest
        (cons (string-replace (string-replace (substring s i j) "ℓ" "&ell;") "!" "&prime;") rest)))
  (let iter ((start 0) (i 0))
    (cond ((= i n) (flush start n '()))
          ((and (memv (string-ref s i) '(#\_ #\^))
                (< (+ i 1) n)
                (regexp-match? #rx"[a-zA-Z0-9{ℓ]" (string (string-ref s (+ i 1)))))
           (let* ((j (script-end s (+ i 1)))
                  (body (script-letters (code-parse (script-body s (+ i 1) j))))
                  (tag (if (char=? (string-ref s i) #\_) Sub Sup)))
             (flush start i
                    (cons (keyword-apply tag '(#:attr*) (list script-attr*) body)
                          (iter j j)))))
          (else (iter start (+ i 1))))))
(define (C s) (apply Code (code-parse s)))
(define (CB s) (apply CodeB (code-parse s)))
(define (S1) (Sup #:attr* script-attr* "1"))
(define-syntax-rule (define-code* (id str) ...)
  (begin
    (define id (C str))
    ...))
(define-code*
  (~let "let") (~letd "letd") (~lets "lets") (~if "if") (~ifd "ifd") (~calld "calld")
  (~calls "calls") (~reduce "reduce") (~redcps "redcps") (~lambdad "lambdad")
  (~x "x") (~z "z") (~e "e") (~h "h") (~g "g") (~f "f") (~b "b") (~w "w") (~r "r") (~K "K") (~d "d")
  (~e_0 "e_0") (~e_1 "e_1") (~e_2 "e_2") (~e_3 "e_3") (~r_1 "r_1") (~vv "vv") (~10 "10")
  (~ap "ap") (~s1 "s1") (~s2 "s2") (~R "R") (~S "S") (~S1 "S1") (~R1 "R1")
  (~first "first") (~next "next"))
(define border* '((border "1") (cellpadding "5") (cellspacing "0")))
;---- chapter 9: rules
(define split1 (&split 1))
(define (Gap . html*) (keyword-apply Div '(#:attr*) '(((style "margin: 1.3em 0"))) html*))
(define $... $..h)
(define (Idx x . i*) (_ x (apply : i*)))
(define Θ_1 (_ Θ $1))
(define Θ_n (_ Θ $n))
(define Θ_k (_ Θ $k))
(define Θ_1^ (_^ Θ $1 $prime))
(define Θ_k^ (_^ Θ $k $prime))
(define G^ (^ $G $prime))
(define G_1^ (_^ $G $1 $prime))
(define G_2^ (_^ $G $2 $prime))
(define G_3^ (_^ $G $3 $prime))
(define R_1^ (_^ $R $1 $prime))
(define R_k^ (_^ $R $k $prime))
(define G_21 (_ $G (Mn "21")))
(define G_2n (Idx $G $2 $n))
(define uG_1 (Uline $G_1))
(define uD_1 (Uline $D_1))
(define uD_m (Uline $D_m))
(define :semi (Tt ";"))
(define :fail (Tt "fail"))
(define :basic (Tt "basic"))
(define :not (Tt "not"))
(define :arrow (Tt "->"))
(define :comma (Tt ","))
(define $sq (Mo "&sqcup;"))
(define $unif (Mo "&succ;"))
(define (To env g . r*) (: env $vdash g $-> (apply split1 r*)))
(define (Ev env g . r*) (: env $vdash g $rArr (apply &cm r*)))
(define (Args . x*) (apply tu0 x*))
(define (N . x*) (apply appl $N x*))
(define (ThA . x) (apply app Θ x))
;rows of rules with side conditions
(define (Rules . row*)
  (apply Tab #:attr* '((columnspacing "2em") (rowspacing "1.3em")) "left left" row*))
(define static-G1 (Txt "若" $G_1 "是静态的"))
(define N_static (_ $N (Args (ThA $S_1) $... (ThA $S_n))))
;the names of ann-otated programs
(define (Ann x) (^ x (Mtext "ann")))
(define (Job out p . x*) (&= out (apply appl p x*)))
(define :data (Tt "data"))
(define :output (Tt "output"))
;---- chapter 10
(define $B_e (_ $BBBB $e))
(define :let-x (Tt "(let (x&nbsp;"))
(define :e_1 (_ :e $1))
(define :let-term (: :let-x :e_1 (Tt ")&nbsp;e)")))
(define (Bt x) (: $B_e (&db0 x) $psi $tau $delta))
(define $div (It "div"))
;grammar rows
(define (Gram . row*)
  (apply CTable #:attr* '((cellpadding "3")) (map (lambda (r) (apply Row r)) row*)))
(define $::= (Code "::="))
(define $bar (Code "|"))
(define (NT s) (string-append "&lang;" s "&rang;"))
(define E (NT "Expr"))
(define V (NT "Var"))
(define ch9
  (list
   (Ch "9" "Prolog的部分求值")
   (P "Torben Mogensen")
   (P "Prolog是作为一个形式逻辑系统 (一阶Horn子句) 在计算机上的实现而发展起来的. "
      "用这种逻辑语言编程, 本应就是把关于给定主题的相关事实和规律陈述为逻辑公式, "
      "这样计算机就能利用逻辑推理来回答以类似方式表述的关于该主题的问题. "
      "和Lisp的情形一样, 纯粹的数学形式系统被认为对于" (Q "真正的编程") "而言过于局限, "
      "于是各种特性被加进了语言, 包括控制算子, 副作用, 以及制造自修改程序的能力. "
      "然而, 过度使用这些特性被认为是不良风格, 所以在很大程度上Prolog程序会具有该逻辑形式系统的性质.")
   (P "Prolog最令人愉快的方面之一是能够" (Q "反向") "运行程序, 或者以不完整的输入运行程序. "
      "程序定义了查询变量之间的一个关系, 而没有清楚地指明哪些被视为输入, 哪些被视为输出. "
      "运行程序时, 其中一些变量的值被提供, 而计算机会试图找到其他变量的值, 使得该关系成立. "
      "如果没有" (Em "先验地") "给出任何值, 那么计算机会试图枚举满足该关系的所有值的组合. "
      "以下展示了这样的一个例子. 谓词" ~ap "刻画了第三个参数是前两个参数的列表拼接. "
      "以所有参数都已实例化的方式调用" ~ap ", 就只是测试第三个参数是否是前两个参数的拼接. "
      "以前两个参数实例化为列表的方式调用, 结果是一个解, 其中第三个参数被绑定到这两者的拼接. "
      "以仅有最后一个参数实例化的方式调用, 会导致Prolog枚举前两个参数的满足该关系的所有值的组合. "
      "注意, 当不存在更多的解时, Prolog回答" (Q "no") "."
      (CodeB "ap([],L,L).
ap([A|L],M,[A|N]) :- ap(L,M,N).")
      (CodeB "?- ap([1,2],[3,4],[1,2,3,4]).
yes

?- ap([1,2],[3,4],N).

N = [1,2,3,4] ? ;
no

?- ap(L,M,[1,2,3]).

L = [],
M = [1,2,3] ? ;

L = [1],
M = [2,3] ? ;

L = [1,2],
M = [3] ? ;

L = [1,2,3],
M = [] ? ;
no"))
   (P "表面上看, Prolog的部分求值似乎近乎平凡, 因为Prolog具有这种以" (Q "未知")
      "输入运行程序的能力: 任何参数都可以被替换为一个变量, 而程序照样可以运行.")
   (P "然而, 这种方法存在几个问题. 其一是, 参数实例化不充分的Prolog程序往往会陷入无限循环; "
      "并且即便它们终止, 结果也不是一个剩余程序, 而是一个回答替换的列表 "
      (Fn "然而, 这些可以被视为等价于一个Prolog事实的列表.")
      ". 因此, 需要一种不同于通常归结的部分求值策略. 另一个问题是, 在完整的Prolog中, "
      "元逻辑谓词, 控制算子和" (Q "否定即失败") "的存在, 使得将某些输入替换为变量的执行相对于具有完整输入的执行而言是不正确的. "
      "这方面的一个简单例子是程序"
      (CodeB "p(X,Y) :- var(X), X=7, Y=3.
p(7,5).")
      "如果我们以输入目标" (Code "p(A,B)") "运行这个程序, 我们会得到回答"
      (Code "A=7, B=3") "和" (Code "A=7, B=5")
      ". 这可能会让我们相信, 以目标" (Code "p(7,B)") "运行会产生" (Code "B=3") "和" (Code "B=5")
      ". 事实并非如此, 因为第一个子句会失败, 从而唯一的解是" (Code "B=5")
      ". 人们常常通过只考虑纯Horn子句来回避这个问题.")
   (P "在前面的各章里, 我们为剩余函数生成了特化的函数名, 并使用静态参数来生成它们. "
      "在Prolog中, 生成特化的谓词名的需要没有那么大, "
      "因为一个子句的静态参数可以成为特化的子句中的模式, 从而像不同的名字一样容易地区分这些子句. "
      "然而, 根据静态参数对于特化的子句进行重命名, 可以减小剩余程序的规模和时间需求.")
   (P "Prolog的部分求值的最早例子由Jan Komorowski在1980年代早期给出 " (Cites 151)
      ". 自那以后已有数人研究过这个主题, 目的是使元解释器的使用更加高效, "
      "本质上就是通过相对于程序来部分求值元解释器以编译这些程序. "
      "正因如此, 部分求值的早期尝试受到了元解释器风格的影响, "
      "不论是部分求值器的写法, 还是它们能够很好处理的程序.")
   (P "这方面的一个例子是Fujita和Furukawa的工作 " (Cites 88)
      ", 其扩展了经典的三行元解释器以执行部分求值, 产生了一个非常短的部分求值器. "
      "它被声称是可自应用的, 但是正如Bondorf, Frauendorf和Richter的一篇论文所指出的, "
      "当尝试自应用时, 操作语义并不总是得到保持 " (Cites 33)
      ". 主要的问题在于, 正在运行的部分求值器中的值和正在被特化的部分求值器中的值没有被充分地分离开来.")
   (P "Fuller使用了一种不同的方法 " (Cites 89) ": 源程序被表示为一个基项, 作为输入交给部分求值器. "
      "语言被限制为纯逻辑, 但是在执行自应用时小心地保持了语义. "
      "带有变量的运行时项由部分求值器中的基项表示, 而合一则由这些基项上的元合一来模拟. "
      "尽管自应用是成功的, 但它非常低效, 并且所得到的编译器非常大而且慢.")
   (P "Prolog的第一个可以高效地自应用且语义上安全的部分求值器, 似乎是Bondorf" (I "等人")
      "的论文 " (Cites 33) " 所报告的那一个. 和Fuller的工作一样, 源程序和值都被表示为基项. 通过使用"
      (SecRef "5.3") "中那样的" (Em "绑定时间注解")
      ", 高效的自应用得以实现: 使用由自应用生成的独立编译器进行编译, 要比通过特化解释器进行编译快上数倍. "
      "该语言得到了扩展, 包含了元逻辑谓词和有限的副作用. 操作语义得到了保持, 即便是在自应用时.")
   (P "Logimix " (Cites 192) " 对此作了改进, 办法是不再将值表示为基项 (尽管程序仍然如此表示). "
      "通过以底层系统中的合一来元循环地模拟合一, 这加快了执行速度, 带来了显著的效率提升. "
      "另外, Prolog的更多控制特性和元逻辑特性也得到了处理.")
   (P "Fujita和Furukawa的部分求值器 " (Cites 88) " 要求输入程序存储在数据库中. "
      "为了避免这在自应用时造成的作用域问题, 也为了有效利用多变特化 (见" (SecRef "4.4.2")
      "), Fuller的部分求值器, Bondorf" (I "等人") "的部分求值器, 以及Logimix, "
      "都要求将输入程序作为部分求值器的目标中的一个参数 " (Cites 89 33 192) ".")
   (P "关于Prolog的部分求值的大部分工作根本没有涉及自应用, 要么是因为它没有被认为是相关的, "
      "要么是因为所牵涉的实际问题. Sahlin的Mixtus系统 " (Cites 236)
      " 是一个强大的部分求值器, 适用于几乎全部的Prolog, "
      "但是不清楚能否不经大幅重写就使其成为可自应用的.")
   (P "Lloyd和Shepherdson呈现了一种Prolog的部分求值的理论 " (Cites 174)
      ". 他们将部分求值定义为一个目标相对于一集子句的不完全的SLD归结: "
      "通过反复展开选定的子目标来生成一棵部分的归结树. 最后, 树根处的目标被替换为树叶处的目标的序列. "
      "然后, 这些目标的子句可以以类似的方式被部分求值. 既没有给出决定如何展开的策略, "
      "也没有任何将谓词特化于其某些参数的概念. 否定得到了考虑, 但没有考虑其他元逻辑特性或控制特性. "
      "因此, 现有的部分求值器实现很少能为这个理论所涵盖.")
   (Sec "9.1" "一个例子")
   (P "让我们以一个例子来说明几点: 通过部分求值将正则表达式编译为确定性有限自动机. "
      "这个部分求值是用Logimix完成的.")
   (P (FigRef "9.1") "中的程序接受一个正则表达式和一个字符串 (一个字符的列表) 作为输入, "
      "并测试该字符串是否由该正则表达式生成. 这个程序使用了谓词"
      (Code "generate_empty") ", " ~first "和" ~next ".")
   (P "谓词" (Code "generate_empty") "测试一个正则表达式是否生成空串. 谓词"
      (Code "first(R,S)") "测试一个特定的符号" ~S "能否作为由正则表达式" ~R "生成的某个字符串的开头. 谓词"
      (Code "next(R,S,R1)") "用于在一个正则表达式中前进一步: " ~R1 "是一个生成字符串"
      (Code "S1 ... Sn") "的正则表达式, 当且仅当" ~R "生成完整的字符串" (Code "S S1 ... Sn")
      ". 因此, 谓词" (Code "next(R,S,R1)") "测试由正则表达式" ~R1 "生成的字符串是否恰好是" ~R
      "所生成的以符号" ~S "开头的字符串的尾部.")
   (P (FigRef "9.2") "展示了使用Logimix将" (FigRef "9.1") "中的程序特化于正则表达式"
      (Code "(a|b)" (Sup #:attr* script-attr* "*") "aba") "的结果. 谓词" (Code "generate")
      "以四个不同的特化版本出现, 即" (Code "generate_0") " ... " (Code "generate_3")
      ". 这说明了多变特化: 每个谓词都根据静态 (已知) 输入 (即正则表达式) 的不同值被特化. "
      "余下的参数 (即字符串) 是动态的 (在部分求值时未知), 因而仍然作为一个参数存在于剩余程序之中. 所有对"
      (Code "generate_empty") ", " ~first "和" ~next "的调用都已被完全求值, 因而不会出现在剩余程序中. "
      "剩余规则中" (Code ";") " (Prolog中的" (Q "或") ") 的使用源于对" ~first "的调用的不同结果. "
      "剩余程序等价于一个确定性有限自动机, 并且事实上等同于 " (Cites 4)
      " 中为同一正则表达式推导出的自动机.")
   ((Fig "9.1" "测试一个字符串是否由一个正则表达式生成.")
    (CodeB "generate(R,[]) :- generate_empty(R).
generate(R,[S|Ss]) :- first(R,S1),S=S1,next(R,S1,R1),generate(R1,Ss)."))
   ((Fig "9.2" "剩余程序.")
    (CodeB "generate_0([]) :- fail.
generate_0([S|Ss]) :- S=a, generate_1(Ss) ; S=b, generate_0(Ss).

generate_1([]) :- fail.
generate_1([S|Ss]) :- S=a, generate_1(Ss) ; S=b, generate_2(Ss).

generate_2([]) :- fail.
generate_2([S|Ss]) :- S=a, generate_3(Ss) ; S=b, generate_0(Ss).

generate_3([]).
generate_3([S|Ss]) :- S=a, generate_1(Ss) ; S=b, generate_2(Ss)."))
   (Sec "9.2" "Logimix的结构")
   (P "Logimix部分求值器由两部分构成: 一个元循环的自解释器, 用以执行程序的静态部分; "
      "以及一个特化器, 其展开动态目标或者将其相对于静态参数进行特化. "
      "特化器调用解释器来执行静态子目标. 部分求值器的这种划分反映了解释和特化的不同行为: "
      "解释可以失败或者返回多个解, 而特化应该总是成功, 并恰好产生一个特化的目标.")
   (SSec "9.2.1" "解释器")
   (P "元循环解释器将程序作为一个基参数, 但是直接以底层Prolog系统中的相同构造来模拟合一, 回溯以及其他控制. "
      "只有那些能够以这种方式解释的控制特性才被包括在内, 即"
      (Code "(_,_)") ", " (Code "(_;_)") ", " (Code "(not_)") ", " (Code "(_->_;_)")
      ", ..., 但不包括" (Code "!") " (cut). 在程序中没有定义的谓词被假定为基本 (预定义) 谓词.")
   (SSec "9.2.2" "特化器")
   (P "特化器要求将变量和目标注解为" (Em "静态") "或" (Em "动态")
      ", 并注解是否展开对用户定义的谓词的调用. 在部分求值期间, 静态变量所受的绑定与其在正常 (完全) 求值期间相比, 既不会"
      (Em "更多") "也不会" (Em "更少") ". 这确保了即便是元逻辑谓词 (例如" (Code "var/1")
      "), 在特化时也具有与正常求值期间相同的行为. "
      "目标被视为静态的, 如果它们能在部分求值时被完全求值, 同时保持语义. "
      "这意味着它们只包含静态变量, 并且既没有副作用, 也不依赖于可被副作用修改的状态. "
      "动态目标相对于静态变量的值被特化. 这牵涉到求值静态子目标, 展开某些用户定义的谓词 (取决于其注解), "
      "以及为没有被展开的调用创建特化的谓词. 对基本操作的调用只有在静态时才会被执行.")
   (P "静态变量的绑定只发生在求值静态目标之时, 并且这些绑定只对后面的静态目标 (它们可以是动态目标的部分) 可见. "
      "这意味着反向合一是不可能的. 正如我们在本章开头的例子中所看到的, "
      "这样的反向合一可能改变诸如" (Code "var/1") "这样的非逻辑谓词的行为. "
      "静态目标的求值会返回一个可能解的列表, 每个解都由该目标中的变量的值构成. "
      "这个列表的每个元素都被用来生成该静态目标之后的目标的一个特化版本. 然后, 这些版本以"
      (Code ";") "组合起来, 产生单一的剩余目标. 这可以在正则表达式例子的剩余程序中看到, 其中对应于"
      (Code "S1 = a") "和" (Code "S1 = b") "的剩余目标以一个" (Code ";") "组合起来.")
   (P "另外, 静态目标还以其解的潜在数目 (" (Q "至多一个") "或者" (Q "任意数目")
      ") 进行注解. 这不是必需的, 但是允许以更简单的过程来处理至多有一个解的情形.")
   (P "由于展开, 剩余程序可能包含显式合一的长链, 例如"
      (CodeB "X=[A|B], B=[C|D], D=[E|F], F=[].")
      "这些会在后处理阶段被折叠为单一的合一. 当这不会改变程序的语义时, 这些链会被折叠, 甚至是跨越谓词调用. "
      "上面的例子变成了"
      (CodeB "X=[A,C,E]."))
   (P "绑定时间分析是依赖分析, 基性 (groundness) 分析, 确定性分析和副作用分析的组合. "
      "依赖分析用于追踪哪些变量会通过合一而依赖于其他变量. 与基性分析相结合, "
      "它被用来确定在哪些情况下, 一个静态变量和一个动态变量的合一应该导致该静态变量被重新归类为动态的, "
      "即当该静态变量可能不是基的时候. 确定性分析用于查明一个静态目标是至多有一个解, 还是可能有多于一个解. "
      "副作用分析用于将包含有副作用的基本操作的目标归类为动态的. 所有这些信息都会在注解程序时使用. "
      "在部分求值时, 注解被用来指导部分求值器的行动, 正如前面所概述的那样.")
   (P (FigRef "9.1") "中的正则表达式程序在将正则表达式归类为静态而将字符串归类为动态的情况下进行注解, 产生了"
      (FigRef "9.3") "中的带注解程序, 它被用作Logimix的输入, 以得到" (FigRef "9.2")
      "中的剩余程序. 动态变量和模式, 以及不要展开的谓词调用, 都被加了下划线. "
      "除此以外, 至多能返回一个解的静态目标被标以上标" (Q "1") ".")
   ((Fig "9.3" "带注解的正则表达式程序.")
    (CodeB "generate(R," (U "[]") ") :- generate_empty" (S1) "(R).
generate(R," (U "[S|Ss]") ") :- first(R,S1), " (U "S=") "S1, next" (S1) "(R,S1,R1),
                      " (U "generate") "(R1," (U "Ss") ")."))
   (P "最后一个子句中的变量" ~S1 "似乎是多余的, 因为它将等于" ~S ". 然而, 如果在对"
      (Code "first/2") "的调用中用" ~S "取代" ~S1 ", 那么该目标就不再是静态的了 (由于动态变量" ~S
      "的存在). 照现在这样, " ~S1 "在调用" (Code "first/2")
      "时是静态且未绑定的, 而在调用之后则是静态且基的. 这意味着" ~S "和" ~S1 "的合一不会使" ~S1
      "成为动态的. 因此, " ~S1 "是" (Code "next/3") "的一个静态参数, 这使得它成为一个静态目标. 这又使" ~R1
      "成为对" (Code "generate/2") "的递归调用的一个静态参数, 而这个调用相对于它被特化. 使用" ~S1
      "对于程序的语义没有影响, 并且由于不必要的回溯, 它会使正常执行略微变慢, "
      "但是它通过使更多的东西成为静态的而改进了部分求值该程序的结果. "
      "为了改进部分求值的结果而对程序作的修改被称为" (Em "绑定时间改进") ", 并在"
      (SecRef "12") "中得到更详细的讨论.")
   (SSec "9.2.3" "目标的特化")
   (P (FigRef "9.4") "展示了Logimix在其所处理的Prolog子集中允许的目标的种类. "
      "如果一个项的列表为空, 那么括号会被省略. 关键字" (Code "basic") "和" (Code "call")
      "只有在必须区分对预定义谓词的调用和对用户定义谓词的调用时才会显示出来. "
      (FigRef "9.5") "和" (FigRef "9.6") "展示了动态目标的特化. 静态目标以正常方式执行. "
      "当遇到静态子目标时, 特化规则会调用求值规则. 特化规则没有涉及静态子目标的单解与多解的注解 (以上标1显示). "
      "这些注解只是导致一般规则的简化实例的应用, 并且主要在自应用中才有意思, 因为在那里简化的规则更容易特化.")
   ((Fig "9.4" "Prolog目标的句法.")
    (let ((G (I "Goal")) (T (I "Term")) (Nm (I "Name")))
      (define terms (Span T (Code ",...,") T))
      (define -> (Span $->))
      (Gram
       (list G -> (Span (Code "basic ") Nm (Code "(") terms (Code ")")) (Span -- "调用预定义谓词"))
       (list "" $bar (Span (Code "call ") Nm (Code "(") terms (Code ")")) (Span -- "调用用户定义谓词"))
       (list "" $bar (Span (Code "true") " | " (Code "fail")) "")
       (list "" $bar (Span G (Code " , ") G " | " (Code "not ") G) "")
       (list "" $bar (Span G (Code " ; ") G) "")
       (list "" $bar (Span (Code "(") G (Code " -> ") G (Code " ; ") G (Code ")")) "")
       (list "" $bar (Span (Code "if(") G (Code ",") G (Code ",") G (Code ")")) "")
       (list T -> (Span (I "Variable") " | " Nm (Code "(") terms (Code ")")) ""))))
   (P "记号" (To Θ $G G^) "陈述的是, 在替换" Θ "之下, 动态目标" $G "特化为剩余目标" G^ ". "
      (Ev Θ $G Θ_1 $... Θ_n) "陈述的是, 静态目标" $G "求值为一个可能的回答替换的列表"
      (&cm Θ_1 $... Θ_n) ". 如果这个列表为空 (" $epsilon "), 那么该目标失败了. "
      (: $S $sq $T $unif Θ) "陈述的是, " $S "和" $T "以" Θ "为最一般合一子而合一. "
      "静态目标的求值规则没有在这里展示.")
   (P "既然所有完全静态的目标都由前两条规则处理, 那么剩下的规则就只处理具有某个动态部分的目标 "
      "{译注: 原文写作" (Q "some static part") ", 应为笔误}. "
      "因此, 关于对基本谓词的调用的规则不会试图求值这些调用. "
      "具有数个子目标的控制结构可能会以不同的方式处理静态子目标和动态子目标的某些组合. "
      (Code "_,_") "就是这样的情形, 其中当第一个子目标是静态的时候, 它的替换会被传递给第二个子目标. "
      "注意, 两种条件式" (Code "_->_;_") "和" (Code "if(_,_,_)")
      "之间的差异反映在它们的第一个参数为静态时的处理之中. "
      "在关于对用户定义谓词的调用的规则里, 我们假定静态参数是前" $n
      "个参数. Logimix并不要求这一点, 但它使得描述中的记号更加简单. "
      "当一个调用被展开时, 子句定义中的变量会被重命名为新的互异的名字. "
      "这对应于正常Prolog执行中所使用的机制. 当一个目标没有被展开时, 则会生成对一个剩余谓词的调用. "
      "剩余谓词作为静态参数的值的函数而被重命名. 在规则中, 这通过将静态参数作为谓词名的下标来展示.")
   (P "在应用了规则之后, 会将一些没有在这里描述的局部归约应用于剩余目标.")
   ((Fig "9.5" "Prolog目标的特化 (第一部分).")
    (MB (Rules
         (list (Rule #f (Ev Θ $G Θ_1 $... Θ_n)
                     (To Θ $G :true :semi $... :semi :true))
               (Txt "若" $G "是静态的.&nbsp;" :true "出现" $n "次"))
         (list (Rule #f (Ev Θ $G $epsilon)
                     (To Θ $G :fail))
               (Txt "若" $G "是静态的"))
         (list (Rule #f ""
                     (To Θ (split1 (Uline :basic) (N $T_1 $... $T_n))
                         :basic (N (ThA $T_1) $... (ThA $T_n))))
               "")))
    (Gap
    (MB (Rule #f
              (Tab #:attr* '((columnspacing "2em")) "left left left"
                   (list (: (ThA (Args $S_1 $... $S_n)) $sq
                            (Args (_ $P (Mn "11")) $... (Idx $P $1 $n)) $unif Θ_1)
                         (&= Θ_1^ (&compose Θ Θ_1))
                         (To Θ_1^ $R_1 R_1^))
                   (list $... $... $...)
                   (list (: (ThA (Args $S_1 $... $S_n)) $sq
                            (Args (Idx $P $k $1) $... (Idx $P $k $n)) $unif Θ_k)
                         (&= Θ_k^ (&compose Θ Θ_k))
                         (To Θ_k^ $R_k R_k^)))
              (Tab #:attr* '((columnspacing "0.4em")) "left left"
                   (list (: Θ $vdash (split1 :call (N $S_1 $... $S_n uD_1 $... uD_m)) $->)
                         (Args (&= (Idx $P $1 $n $+ $1) (app Θ_1^ $D_1)) $...
                               (&= (Idx $P $1 $n $+ $m) (app Θ_1^ $D_m)) R_1^))
                   (list "" (: :semi $... :semi))
                   (list ""
                         (Args (&= (Idx $P $k $n $+ $1) (app Θ_k^ $D_1)) $...
                               (&= (Idx $P $k $n $+ $m) (app Θ_k^ $D_m)) R_k^))))))
    (P "其中诸" $S_i "是静态参数, 诸" $D_i "是动态参数, 并且"
       (MB (Tab "left"
                (list (split1 (N (_ $P (Mn "11")) $... (Idx $P $1 $n)
                                 (Uline (Idx $P $1 $n $+ $1)) $... (Uline (Idx $P $1 $n $+ $m)))
                              (Tt ":-") $R_1))
                (list $...)
                (list (split1 (N (Idx $P $k $1) $... (Idx $P $k $n)
                                 (Uline (Idx $P $k $n $+ $1)) $... (Uline (Idx $P $k $n $+ $m)))
                              (Tt ":-") $R_k))))
       "是" $N "的那些与该调用的静态参数合一的子句.")
    (MB (Rule #f "" (To Θ (split1 :call (N $S_1 $... $S_n uD_1 $... uD_m)) :fail)))
    (P "如果没有" $N "的子句与该调用合一.")
    (MB (Rule #f ""
              (To Θ (split1 (Uline :call) (N $S_1 $... $S_n uD_1 $... uD_m))
                  :call (appl N_static (ThA $D_1) $... (ThA $D_m)))))
    (P "其中诸" $S_i "是静态参数, 诸" $D_i "是动态参数. 剩余谓词" N_static
       "的定义会被加入剩余程序."))
   ((Fig "9.6" "Prolog目标的特化 (第二部分). {译注: 原图中第八条和最后一条规则的前提" (: $vdash (&-> $G_3 G_3^))
         "漏掉了" Θ ", 这里已补上.}")
    (let ()
      (define (Seq2 a b) (split1 a (Uline :comma) b))
      (define (Cond3 a b c) (split1 a (Uline :arrow) b (Uline :semi) c))
      (define (If3 a b c) (: (Uline :if) $af (Args a b c)))
      (define ev-1 (Ev Θ $G_1 Θ_1 $... Θ_n))
      (define ev-0 (Ev Θ $G_1 $epsilon))
      (define all (split8 ev-1 (To Θ_1 $G_2 G_21) $... (To Θ_n $G_2 G_2n)))
      (MB (Rules
           (list (Rule #f all (To Θ (Seq2 $G_1 $G_2) G_21 :semi $... :semi G_2n)) static-G1)
           (list (Rule #f ev-0 (To Θ (Seq2 $G_1 $G_2) :fail)) static-G1)
           (list (Rule #f (To Θ uG_1 G_1^) (To Θ $G_2 G_2^)
                       (To Θ (Seq2 uG_1 $G_2) G_1^ :comma G_2^)) "")
           (list (Rule #f (To Θ $G G^) (To Θ (split1 (Uline :not) $G) :not G^)) "")
           (list (Rule #f (To Θ $G_1 G_1^) (To Θ $G_2 G_2^)
                       (To Θ (split1 $G_1 (Uline :semi) $G_2) G_1^ :semi G_2^)) "")
           (list (Rule #f ev-1 (To Θ_1 $G_2 G_21)
                       (To Θ (Cond3 $G_1 $G_2 $G_3) G_21)) static-G1)
           (list (Rule #f ev-0 (To Θ $G_3 G_3^)
                       (To Θ (Cond3 $G_1 $G_2 $G_3) G_3^)) static-G1)
           (list (Rule #f (To Θ uG_1 G_1^) (To Θ $G_2 G_2^) (To Θ $G_3 G_3^)
                       (To Θ (Cond3 uG_1 $G_2 $G_3) G_1^ :arrow G_2^ :semi G_3^)) "")
           (list (Rule #f all (To Θ (If3 $G_1 $G_2 $G_3) G_21 :semi $... :semi G_2n)) static-G1)
           (list (Rule #f ev-0 (To Θ $G_3 G_3^)
                       (To Θ (If3 $G_1 $G_2 $G_3) G_3^)) static-G1)
           (list (Rule #f (To Θ uG_1 G_1^) (To Θ $G_2 G_2^) (To Θ $G_3 G_3^)
                       (To Θ (If3 $G_1 $G_2 $G_3) (appl :if G_1^ G_2^ G_3^))) "")))))
   (Sec "9.3" "结论")
   (P "Logimix已被成功地应用于解释器, 产生了几乎消除了所有解释开销的编译后的程序. "
      "Logimix的自应用产生了独立的编译器和编译器生成器 (见下表). "
      "这些数字是在SPARCstation 2上的SICStus Prolog 0.6版中执行得到的. 这里的" (Code "sint")
      "是Logimix中用于执行静态子目标的自解释器, 作为一个独立的程序使用, 而" (Code "mix")
      "就是Logimix自身. 所生成的编译器生成器" (Code "cogen")
      "的规模大约是30KB的未经美化排版的Prolog源代码.")
   (CTable #:attr* border*
           (Row "任务" "时间/秒" "加速比")
           (Row (Job :output :sint :sint :data) "2.25" "13.7")
           (Row (Job :output :target :data) "0.16" "")
           (Row (Job :target :mix (Ann :sint) :sint) "19.2" "1.78")
           (Row (Job :target :comp :sint) "10.8" "")
           (Row (Job :comp :mix (Ann :mix) (Ann :sint)) "19.3" "1.35")
           (Row (Job :comp :cogen (Ann :sint)) "14.4" "")
           (Row (Job :cogen :mix (Ann :mix) (Ann :mix)) "172.0" "1.14")
           (Row (Job :cogen :cogen (Ann :mix)) "152.0" ""))
   (P "由部分求值进行编译所获得的加速与函数式语言的情形处于同一量级, 但是由自应用获得的加速则相对较小. "
      "这是因为特化器中的很大一部分操作在自应用时是动态的. 罪魁祸首是将动态合一的序列折叠为单一合一 "
      "(正如前面所描述的, 这是一个完全动态的后处理), 以及静态值的比较 (其在部分求值时是静态的, 但在自应用时是动态的).")
   (H4 "改进Logimix")
   (P "一般而言, Logimix对于程序的写法相当敏感. 正则表达式的例子展示了这一点的一个实例, "
      "但是值不会从动态目标传播到静态目标这一事实也起了作用. 作为一个例子, 考虑目标"
      (Code "(s1,(d,s2))") ", 其中" ~s1 "和" ~s2 "是静态子目标, 而" ~d "是动态子目标. " ~s1
      "中的静态变量的绑定会传播到第二个子目标" (Code "(d,s2)") ", 并通过它传播到" ~s2 ". 如果我们改写成"
      (Code "((s1,d),s2)") ", 那么" ~s1 "中的静态变量的绑定仍然会传播到" ~d ", 但是由于子目标"
      (Code "(s1,d)") "是动态的, 没有静态绑定会从它传播到" ~s2
      ". 这通常不是问题, 因为人们一般会省略括号而写成" (Code "s1,d,s2")
      ", 其会以" (Q "正确") "的方式被解析.")
   (P "当展开对一个动态谓词的调用时, 在其静态子目标中发生的绑定不会向外传播到调用它的那个子句的后面的目标. "
      "本质上, 被展开的目标周围有括号, 其阻止了静态绑定的传播. 解决这个问题要么需要在编写要被特化的程序时多加思考, "
      "要么需要重写Logimix以使其限制更少. 特化恰好返回一个特化的目标 (而没有绑定) 这一要求必须被取消, "
      "这样特化转而返回一个序对 (剩余目标, 静态绑定) 的列表. 然后, 静态绑定可以被用来产生后续子目标的特化版本. "
      "能达到相同效果的另一种方法是, 将后面的目标作为一个参数传递给特化一个目标的过程, 从而刻画了某种延续. "
      "每当出现一个静态绑定, 它都会对整个延续产生影响. 这类似于用于改进Similix的结果的策略 "
      (Cites 31 28) ".")
   (Sec "9.4" "练习")
   ((Ex "9.1")
    "考虑用于拼接列表的谓词" ~ap ":"
    (CodeB "ap([],L,L).
ap([A|L],M,[A|N]) :- ap(L,M,N).")
    "假定" ~ap "预期的调用模式是前两个参数已实例化, 而第三个参数可能 (但不总是) 未实例化."
    (Ol (Li "假设我们想要相对于静态的第一个参数来特化" ~ap ", 通过给动态变量加下划线来注解该谓词. "
            "使用如下规则: 静态变量在正常求值和部分求值期间必须具有" (Em "完全") "相同的值.")
        (Li "使用上述假定, 考虑在特化期间展开递归调用 (就特化的终止性而言) 是否安全. "
            "相应地注解该调用, 如果它不应该被展开, 那就给它加上下划线.")
        (Li "手工将" ~ap "特化于静态的第一个参数" (Code "[1,2,3]") ". 使用"
            (FigRef "9.5") "和" (FigRef "9.6") "中的规则.")
        (Li "特化的程序会包含多余的合一链. 仅使用正向合一来归约它们.")))
   ((Ex "9.2")
    "同" (ExRef "9.1") ", 但是以静态且等于" (Code "[1,2,3]") "的" (Em "第二个") "参数进行特化.")
   ((Ex "9.3")
    "同" (ExRef "9.1") ", 但是特化以下所示的谓词" (Code "generates") ", 其第二个参数是静态的且等于"
    (Code "[a,b,b]") ". 可以假定基本谓词" (Code "generates_empty") ", " ~first "和" ~next
    "不使用副作用."
    (CodeB "generates(R,[]) :- generates_empty(R).
generates(R,[S|Ss]) :- first(R,S),next(R,S,R1),generates(R1,Ss)."))
   ((Ex "9.4")
    "假定操作" (Code "generates_empty") ", " ~first "和" ~next "相对昂贵, 估计" (ExRef "9.3")
    "的剩余程序相对于原程序的加速比. 对程序进行改进绑定时间的重新表述 (如正文中的例子所讨论的那样) 是否会改善结果?")))
(define ch10a
  (list
   (Ch "10" "Similix的诸方面: Scheme的一个子集的部分求值器")
   (P "本章描述动态类型的函数式语言Scheme的一个子集的部分求值, 包括高阶函数和有限的副作用. "
      "我们的呈现基于Bondorf和Danvy在部分求值器Similix中所采取的方法, "
      "但是我们在这里集中于原理, 而不对实际的Similix系统给出完全忠实的描述. "
      "Similix使用具名函数的多变特化, 并且是一个离线部分求值器, 正如" (SecRef "5")
      "的Scheme0特化器一样. 然而, 除了处理一种更复杂的语言, "
      "Similix还以一种新颖而有启发性的方式处理了无限展开和重复的问题, 并强调保持程序的终止性质.")
   (P "绑定时间分析可以处理高阶函数, 其使用了" (SecRef "15") "所描述的闭包分析.")
   (P "Similix部分求值器比前面各章所描述的那些部分求值器更具实用性. "
      "例如, 基本函数的集合是可扩展的, 基本函数可以根据其效应进行分类, 副作用得到了正确的处理, "
      "并且剩余程序的终止性质更好. 此外, Similix系统包含一个绑定时间调试器, "
      "其提供了关于程序的绑定时间性质的有用反馈. "
      "结果是一个比前面描述的那些更加复杂的部分求值器, 但也是一个已有许多实际应用的部分求值器.")
   (P "Similix最初由Bondorf和Danvy开发; 近来的版本则主要归功于Bondorf. 本章基于他们的论文 "
      (Cites 28 30 31 32) " 以及Bondorf的学位论文 " (Cites 27) ".")
   (Sec "10.1" "Similix概览")
   (P "我们这个版本的Similix主体语言被称为Scheme1. 它用lambda抽象 (高阶函数) 和" ~let
      "绑定扩展了" (SecRef "5") "的Scheme0. lambda抽象要求对绑定时间分析和特化作出一些改变, "
      "主要是因为它们可能是" (Em "部分静态") "的. 相对于高阶值和部分静态的lambda进行的特化在"
      (SecRef "10.2") "中解释. 处理" ~let "表达式需要一种新的" (Em "出现计数分析")
      ", 以决定是否可以展开" ~let "而没有重复的风险.")
   (P "另外, 真正的Similix有一种定义新的基本函数的灵活方式, 并允许在基本函数中有有限的副作用. "
      "所有的副作用都必须是动态的 (也就是说, 它们必须在特化之后发生). "
      "而且, 具有副作用的表达式不能被丢弃, 不能被重复, 也不能被重新排序. "
      "本章不会进一步讨论基本函数和副作用.")
   (P "Similix近来的版本使用基于延续的归约, 其改进了许多程序的绑定时间. 这在"
      (SecRef "10.5") "中解释. 基于延续的归约也使得我们可以处理部分静态的数据结构而不重复或丢弃表达式 (见"
      (SecRef "10.6") ").")
   (SSec "10.1.1" "Similix的结构")
   (P "Similix以三个主要阶段工作: 预处理, 特化和后处理. " (Em "预处理")
      "阶段仅仅基于对主体程序的输入的描述来分析, 变换并注解该主体程序. " (Em "特化")
      "阶段将带注解的主体程序相对于给定的静态输入进行特化. " (Em "后处理")
      "阶段展开对平凡的剩余函数的调用.")
   (P (B "1. 预处理") " 预处理以四个主要步骤完成."
      (Ul #:attr* '((style "list-style: none"))
          (Li "1.1 对于每个变量" ~x ", 在每个函数和lambda的体周围插入一个恒等" ~let "绑定"
              (C "(let (x x) ...)") ". 其目的在于将重复的问题与无限展开的问题隔离开来.")
          (Li "1.2 进行绑定时间分析, 包括检测可能出现在动态上下文中的lambda. "
              "这样的lambda必须具有动态的参数和体, 并且不能在特化时被应用.")
          (Li "1.3 为每个动态的" ~if "和每个动态的lambda创建一个新的具名函数, 称为" (Em "sp函数")
              ". 所有的sp函数 (以及目标函数) 由动态调用 (" ~calld ") 调用; 所有其他函数由静态调用 ("
              ~calls ") 调用.")
          (Li "1.4 分析动态的由" ~let "绑定的变量的出现次数; 将" ~let "表达式注解为动态的 ("
              ~letd ") 或静态的 (" ~lets ").")))
   (P (B "2. 特化") " 从程序点" (C "(g, vs0)") "开始, 其中" ~g "是目标函数而" (C "vs0")
      "是静态输入, 反复构造特化的函数, 直到程序完整为止 (如果会有这样的时候), 正如Scheme0那样. "
      "将一个函数相对于静态的基本值 (非闭包) 进行特化, 其工作方式与Scheme0相同. 将一个函数" ~f
      "相对于一个静态的lambda抽象进行特化时, 剩余函数必须为该lambda中的每个动态自由变量都有一个新的参数, "
      "并且要为绑定于该lambda的静态自由变量的静态lambda的每个动态自由变量都有一个新的参数, "
      "如此等等, 递归地进行下去.")
   (P (B "3. 后处理") " 对于至多在一处被调用的每个剩余函数 (目标函数除外), 展开对它的调用. "
      "这消除了平凡的没有被共享的函数.")
   (SSec "10.1.2" "高阶语言Scheme1")
   (P "我们使用的主体语言Scheme1与Similix的主体语言类似, 但更简单. 它就是" (FigRef "5.1")
      "的Scheme0扩展以" ~let "绑定以及lambda抽象和应用, 也就是说, 一种按值调用的动态类型的函数式语言. "
      "为了记号的简单, lambda抽象被限制为一个参数.")
   (P "和Scheme0一样, 一个Scheme1程序" (C "pgm") "是具名函数" (C "f_1") ", ..., " (C "f_n")
      "的定义的一个列表:"
      (CB "(define (f_1 x_{11} ... x_{1a_1})  body_1)
       &vellip;
(define (f_n x_{n1} ... x_{na_n}) body_n)"))
   ((Fig "10.1" "Scheme1的句法, 一种高阶函数式语言.")
    (Gram
     (list E $::= (NT "Constant") "常量")
     (list "" $bar V "变量")
     (list "" $bar (Span (C "(if ") E " " E " " E (C ")")) "条件")
     (list "" $bar (Span (C "(call ") (NT "FuncName") " " (NT "Arglist") (C ")")) "函数应用")
     (list "" $bar (Span (C "(") (NT "Op") " " E " ... " E (C ")")) "基本应用")
     (list "" $bar (Span (C "(lambda^ℓ (") V (C ") ") E (C ")")) "lambda抽象")
     (list "" $bar (Span (C "(") E " " E (C ")")) "lambda应用")
     (list "" $bar (Span (C "(let (") V " " E (C ") ") E (C ")")) "let绑定")
     (list (NT "Arglist") $::= (Span E " ... " E) "参数表达式")
     (list (NT "Constant") $::= (NT "Numeral") "")
     (list "" $bar (Span (C "(quote ") (NT "Value") (C ")")) "")))
   (P "每个函数体" (C "body_i") "都是一个Scheme1表达式. 表达式的句法展示于" (FigRef "10.1")
      ". 我们将诸如" (C "f_1") "这样的" (Em "具名函数") "和诸如" (C "(lambda^ℓ (x) e)")
      "这样的带标号的" (Em "lambda抽象") "区分开来. 具名函数必须总是被完全应用. 对于给定的lambda"
      (C "(lambda^ℓ (x) e)") ", " (C "FreeVars(ℓ)")
      "表示其自由变量, 以某种固定的顺序 (例如按字母顺序) 列出.")
   (SSec "10.1.3" "双层Scheme1表达式")
   (P "一如既往, 部分求值分阶段完成. 预处理阶段产生一个带注解的双层Scheme1程序, 然后将其提交给特化阶段. "
      "注解遵循" (SecRef "5") "和" (SecRef "8") "的模式, 即每个算子" ~if ", " (C "call") ", "
      (NT "Op") ", " (C "lambda") ", 应用, 以及" ~let
      ", 在双层Scheme1的句法中都有一个静态版本和一个动态版本. 另外, 其还有" (C "lift") "表达式 ("
      (FigRef "10.2") ").")
   ((Fig "10.2" "双层Scheme1表达式的句法.")
    (let ((Fn (NT "FuncName")) (A (NT "SDArgs")) (O (NT "Op")))
      (Gram
       (list E $::= (NT "Constant") "常量")
       (list "" $bar V "变量")
       (list "" $bar (Span (C "(ifs ") E " " E " " E (C ")")) "静态条件")
       (list "" $bar (Span (C "(ifd ") E " " E " " E (C ")")) "动态条件")
       (list "" $bar (Span (C "(calls ") Fn " " A (C ")")) "静态函数应用")
       (list "" $bar (Span (C "(calld ") Fn " " A (C ")")) "动态函数应用")
       (list "" $bar (Span (C "(") O (C "s ") E " ... " E (C ")")) "静态基本应用")
       (list "" $bar (Span (C "(") O (C "d ") E " ... " E (C ")")) "动态基本应用")
       (list "" $bar (Span (C "(lift ") E (C ")")) "提升一个静态表达式")
       (list "" $bar (Span (C "(lambdas^ℓ (") V (C ") ") E (C ")")) "静态lambda")
       (list "" $bar (Span (C "(lambdad^ℓ (") V (C ") ") E (C ")")) "动态lambda")
       (list "" $bar (Span (C "(") E " " E (C ")")) "静态lambda应用")
       (list "" $bar (Span (C "(") E (C " @d ") E (C ")")) "动态lambda应用")
       (list "" $bar (Span (C "(lets (") V " " E (C ") ") E (C ")")) "静态let绑定")
       (list "" $bar (Span (C "(letd (") V " " E (C ") ") E (C ")")) "动态let绑定")
       (list A $::= (Span (C "(") (NT "Arglist") (C ") (") (NT "Arglist") (C ")")) "参数列表"))))
   (SSec "10.1.4" "Scheme1的绑定时间分析")
   (P "Scheme1的绑定时间分析是" (SecRef "5.2") "中给出的Scheme0的绑定时间分析" $B_e
      "的一个扩展. 然而, 有三个新问题: (1) 高阶应用" (C "(e_0 e_1)")
      ", (2) 动态上下文中的静态lambda抽象, 以及 (3) " ~let "表达式.")
   (Hd "(1) 高阶应用")
   (P "当分析一个高阶应用" (C "(e_0 e_1)")
      "时, 知道哪个函数被应用, 或者更一般地说, 哪些函数可能被应用, 是很有用的. "
      (SecRef "15.2") "所呈现的闭包分析提供了这样的信息: " ~e_0 "的可能的值. "
      "使用这个信息, 高阶应用的绑定时间分析与一阶应用的绑定时间分析基本上颇为相似. 该绑定时间分析将在"
      (SecRef "15.3") "中呈现, 在闭包分析之后.")
   (Hd "(2) 动态上下文中的lambda")
   (P "在Scheme0中, 所有的值都是基本值, 因此一个静态值" (C "v") "总是可以被转换为一个动态值, 即表达式"
      (C "(quote v)") ". 这种转换被称为" (Em "提升") ", 并在双层Scheme0的句法中由算子" (C "lift")
      "指明. 当静态值出现在" (Em "动态上下文") "中时, 提升就是必要的. 动态的" ~ifd
      "的一个分支是动态上下文的典型例子: 我们必须为" ~if "表达式生成代码, 因此也必须为每个分支生成代码, 即便其值"
      (C "v") "是静态的.")
   (P "提升函数值要复杂得多. 事实上, 这样的值从不在特化" (Em "期间") "被提升. "
      "取而代之的是, 所有可能需要提升的lambda抽象都在特化" (Em "之前") "就被归类为动态的" ~lambdad
      ". 原因在于, 提升会影响程序中其他函数的绑定时间.")
   (P "为了看出这一点, 考虑提升一个函数值. 提升的结果应该是一个lambda表达式" (C "(lambda (x) e)")
      ", 也就是一段Scheme1代码. 但是, 那么lambda变量" ~x
      "就必须是动态的: 它在特化期间不会被绑定到一个静态值. 而且, 如果" ~e "包含一个对具名函数的调用"
      (C "(f x)") ", 那么将" ~x "(重新)归类为动态的会影响函数" ~f
      "的绑定时间, 从而影响程序的其余部分. 因此, 绑定时间分析必须检测所有需要提升的lambda, "
      "并且必须在特化之前将它们的绑定变量重新归类为动态的.")
   (P "如果一个lambda出现在动态上下文中, 那么它就需要被提升. 一个lambda处于一个" (Em "动态上下文")
      "中, 如果它是以下之一的可能的值: 一个绑定时间为动态的(子)表达式, "
      "一个动态变量 (不论是由函数, lambda还是let绑定), 一个动态lambda应用的参数, 或者一个动态lambda的体.")
   (Hd "(3) let表达式的绑定时间分析")
   (P "人们很容易认为, 当" ~e "的结果是静态的时候, " (C "(let (x e_1) e)") "的结果也是静态的, 即便" ~e_1
      "是动态的 (例如, 当" ~x "没有出现在" ~e "中时). 然而, 这并不安全, 因为它会要求特化器丢弃动态表达式"
      ~e_1 ". 如果" ~e_1 "的求值不终止, 那么丢弃它会改变程序的终止性质. "
      "因此, 绑定时间分析必须假定, 如果" ~e_1 "是动态的, 那么" (C "(let (x e_1) e)")
      "的结果也是动态的, 即便" ~e "是静态的.")
   (P "因此, 在" (SecRef "15.3") "将要呈现的Scheme1绑定时间分析中, "
      (Bt :let-term) "等于" (: (Bt :e_1) $sq (Bt :e)) ". 不过, " (SecRef "10.5")
      "展示了改进对" ~let "表达式的处理的一种方式.")
   (SSec "10.1.5" "Scheme1程序的特化")
   (P "和Scheme0中一样, 具名程序点就是具名函数, 而一个特化的程序点是由一个具名函数及其静态参数的值构成的序对"
      (C "(f . vs)") ". 我们为每个特化的程序点生成一个剩余函数, 正如Scheme0特化器 (" (SecRef "5")
      ") 那样. lambda抽象和应用像在Lambdamix (" (SecRef "8") ") 中那样处理, 只有一个例外: 一个具名函数"
      ~f "现在可以相对于一个静态函数值被特化.")
   (P "当没有静态lambda" (C "(lambdas (x) ...)")
      "具有任何自由的动态变量时, Scheme1特化器可以不加修改地复用Scheme0特化器的主循环 (" (FigRef "5.6") ").")
   (P "当一个静态lambda可能具有自由的动态变量时, 函数特化就变得更加复杂了. 这在下面的"
      (SecRef "10.2.2") "中解释.")
   (SSec "10.1.6" "函数值的表示和相等性")
   (P "为了以多变的程序点特化生成一个合理的程序, 有必要比较静态参数的值. Scheme0特化器在计算"
      (FigRef "5.6") "中的" (C "newpending") "时进行这种比较.")
   (P "在Similix和本章中, 一个静态参数的值可能是一个函数, 所以我们需要比较" (Em "函数")
      "是否相等. 因此, 我们应该以闭包来表示函数值, 本质上如" (SecRef "3.3.1") "所示. 在这里, 一个"
      (Em "闭包") (C "(closure ℓ vv)") "包含一个lambda抽象的标号" $ell ", 以及该lambda的自由变量的值" ~vv
      ". 在lambda中不自由的变量的值也可以被包含在" ~vv
      "中, 但是这样的变量将会是死的并导致代码重复, 正如" (SecRef "4.9.2") "中那样.")
   (P "注意, Lambdamix特化器 (" (SecRef "8") ") 没有使用多变特化, 因而从不需要比较函数值: "
      "函数上仅有的操作是定义和应用. 因此, 在Lambdamix中, 以特化器中的函数来表示主体程序中的函数就足够了.")
   (P "令函数" (C "map") "在Scheme1中定义如下:"
      (CB "(define (map f xs)
   (if (null? xs)
       '()
       (cons (f (car xs)) (map f (cdr xs)))))")
      "考虑特化调用" (C "(calld map (lambda (x) (+ 1 x)) xs)") ", 其中" (C "xs")
      "是动态的. 将特化的函数命名为" (C "map1+") ", 剩余程序应该包含如下形式的一个定义:"
      (CB "(define (map1+ xs)
   (if (null? xs)
       '()
       (cons (+ 1 (car xs)) (...))))")
      "为了给" (C "(...)") "生成恰当的代码, 即递归调用" (C "(map1+ (cdr xs))")
      ", 我们必须发现函数参数" ~f "具有与先前对" (C "map") "的调用相同的值.")
   (P "两个函数" $f "和" $g "是" (Em "外延相等") "的, 当且仅当" (: $forall $x $: (&= (app $f $x) (app $g $x)))
      ". 外延相等性是不可判定的, 所以我们必须满足于一种近似: 闭包相等性. "
      "两个闭包相等, 如果 (1) 它们的标号" $ell "相等, 并且 (2) 它们的环境成分" ~vv
      "相等. 相等的闭包定义了外延相等的函数. 反过来则不成立.")
   (SSec "10.1.7" "双层Scheme1表达式的归约")
   (P "双层Scheme1表达式的归约几乎和Scheme0的 (" (FigRef "5.7") ") 一样简单. 唯一复杂的情形是动态函数应用 ("
      ~calld "), 其牵涉到函数特化. 由于我们可能需要相对于高阶值进行特化, 我们在下面的" (SecRef "10.2")
      "中单独讨论" ~calld ".")
   (P "用于归约Scheme1表达式的函数" ~reduce "展示于" (FigRef "10.3") ". 辅助函数" (C "successors")
      " (没有展示) 必须扩展以遍历Scheme1表达式. " ~reduce "的新情形解释如下.")
   (P "静态lambda" (C "(lambdas^ℓ (x) e)") "归约为闭包" (C "(closure ℓ vv)") ", 其中" ~vv
      "是该lambda中自由变量的 (静态和动态) 值的一个列表.")
   (P "动态lambda" (C "(lambdad^ℓ (x) e)") "归约为剩余lambda表达式" (C "(lambda (z) e!)") ", 其中体"
      (C "e!") "是" ~e "的归约后的形式, 而" ~z "是一个新鲜的变量.")
   (P "静态lambda应用" (C "(e_0 e_1)") "的归约方式是, 将" ~e_0 "归约为一个闭包" (C "(closure ℓ vv)")
      ", 然后在一个将" ~x "绑定到" ~e_1 "的归约后的形式" (C "e!_1") "的环境中归约相应的lambda体" (C "e^ℓ")
      ". {译注: 原文将这里的" ~e_1 "误作" ~e ".}")
   (P "动态lambda应用" (C "(e_0 @d e_1)") "归约为剩余应用" (C "(e!_0 e!_1)") ", 其中" (C "e!_0") "是" ~e_0
      "的归约后的形式, 而" (C "e!_1") "是" ~e_1 "的归约后的形式.")
   (P "静态" ~let "绑定" (C "(lets (x e_1) e)") "归约为在一个将变量" ~x "绑定到" ~e_1 "的归约后的形式"
      (C "e!_1") "的环境中归约" ~e "的结果.")
   (P "动态" ~let "绑定" (C "(letd (x e_1) e)") "归约为剩余" ~let "绑定" (C "(let (z e!_1) e!)") ", 其中"
      (C "e!_1") "和" (C "e!") "分别是" ~e_1 "和" ~e "的归约后的形式, 而" ~z "是一个新鲜的变量.")
   ((Fig "10.3" "Scheme1表达式的归约.")
    (P "环境由可能出现在" ~e "中的变量的一个列表" (C "vn = (y_1 ... y_k)") "以及相应的值的一个列表"
       (C "vv = (v_1 ... v_k)") "表示.")
    (CB "(define (reduce e vn vv)
   case e of
      number n       => n
      (quote c)      => c
      y_j             => v_j
                        其中 (y_1 ... y_j ... y_k) = vn
                             (v_1 ... v_j ... v_k) = vv
      (ifs e_1 e_2 e_3) => if (reduce e_1 vn vv)
                        then (reduce e_2 vn vv)
                        else (reduce e_3 vn vv)
      (ifd e_1 e_2 e_3) => (list 'if (reduce e_1 vn vv)
                                  (reduce e_2 vn vv)
                                  (reduce e_3 vn vv))
      (calls f (e_1 ... e_m) (e_{m+1} ... e_a)) =>
                        (reduce e_f (x_1 ... x_a) (e!_1 ... e!_a))
                        其中 e!_j = (reduce e_j vn vv)  对于j = 1,...,a
                             (define (f (x_1...x_m) (x_{m+1}...x_a)) e_f)
                                     = (lookup f program)
      (calld f (e_1 ... e_m) (e_{m+1} ... e_a)) =>
                        (list 'call (f :: (e!_1 ... e!_m)) e!_{m+1} ... e!_a)
                        其中 e!_j = (reduce e_j vn vv)  对于j = 1,...,a
      (ops e_1 ... e_a) => (op (reduce e_1 vn vv) ... (reduce e_a vn vv))
      (opd e_1 ... e_a) => (list 'op (reduce e_1 vn vv)...(reduce e_a vn vv))
      (lift e)       => (list 'quote (reduce e vn vv)))
      (lambdas^ℓ (x) e)=> (list 'closure ℓ (v_{i_1} ... v_{i_j}))
                        其中 (y_{i_1} ... y_{i_j}) = FreeVars(ℓ)
                             (y_1 ... y_k) = vn
                             (v_1 ... v_k) = vv
      (lambdad^ℓ (x) e)=> (list 'lambda (z) (reduce e (x::vn) (z::vv)))
                        其中 z 是一个新鲜的标识符
      (e_0 e_1)        => (reduce e^ℓ (x y_1 ... y_i) (e!_1 v_1 ... v_i))
                        其中 (closure ℓ (v_1...v_i)) = (reduce e_0 vn vv)
                             (y_1 ... y_i) = FreeVars(ℓ)
                             (lambdas^ℓ (x) e^ℓ) = (lookup ℓ program)
                             e!_1 = (reduce e_1 vn vv)
      (e_0 @d e_1)     => (list (reduce e_0 vn vv) (reduce e_1 vn vv))
      (lets (x e_1) e) => (reduce e (x :: vn) (e!_1 :: vv))
                        其中 e!_1 = (reduce e_1 vn vv)
      (letd (x e_1) e) => (list 'let (z e!_1) e!)
                        其中 e!_1 = (reduce e_1 vn vv)
                             e! = (reduce e (x :: vn) (z :: vv))
                             z 是一个新鲜的标识符"))
   (Sec "10.2" "相对于函数值的特化")
   (SSec "10.2.1" "相对于完全静态函数的特化")
   (P "让我们首先考虑简单的情形, 其中没有静态lambda" (C "(lambdas^ℓ (x) ...)")
      "具有任何自由的动态变量. 那么, 每个静态lambda都归约为一个静态闭包, 由一个标号" $ell
      "和其自由变量的值 (根据假定全都是静态的) 构成. 例如, 考虑程序"
      (CB "(define (f b)
   (g (lambda^1 (z) (+ z b))))
(define (g h)
   (h 3))")
      "并假定" ~b ", " ~z "和" ~h "是静态的. 上标1是一个标号. 为了论述的缘故, 进一步假定" ~g "要相对于"
      (Em "完全静态函数") (C "(lambda^1 (z) (+ z b))") "进行特化. 如果" ~b
      "的静态值是10, 那么剩余程序可以是:"
      (CB "(define (f x)
   (g_1))
(define (g_1)
   13)")
      "在这种情形下, 特化的函数的代码生成可以恰好像Scheme0那样进行. "
      "所有的静态参数都会从被调用函数的参数列表中移除, 不论其值是一阶的还是高阶的.")
   (SSec "10.2.2" "相对于部分静态函数的特化")
   (P "相对于一个部分静态lambda (即具有自由的动态变量的lambda) 的特化更加复杂. 再次考虑程序"
      (CB "(define (f x)
   (g (lambda^1 (z) (+ z x))))
(define (g h)
   (h 3))")
      "但是现在假定" ~x "是动态的, 而" ~z "和" ~h "仍然是静态的. 那么, " ~g "的参数"
      (C "(lambda^1 (z) (+ z x))") "是一个" (Em "部分静态函数") ", 并且归约" ~g "的体中的应用" (C "(h 3)")
      "会给出剩余表达式" (C "(+ 3 x)") ". 动态变量" ~x "出现在" ~g "的特化版本" (C "g_1") "中, 因此" ~x
      "必须在剩余程序中被传递给" (C "g_1") ".")
   (P "剩余程序可以是:"
      (CB "(define (f x)
   (g_1 x))
(define (g_1 x)
   (+ 3 x))")
      "作为一个稍微复杂一点的例子, 考虑"
      (CB "(define (f x)
   (g (let (w (* x x)) (lambda^2 (z) (+ z w))))
)
(define (g h)
   (h 3))")
      "假定" ~x "和" ~w "是动态的, 而" ~z "和" ~h "是静态的. " ~let "将" ~w "绑定到动态表达式"
      (C "(* x x)") ", 并返回一个闭包" (C "(closure 2 (* x x))") ", 其中" ~w
      "是一个自由的动态变量, 绑定到" (C "(* x x)") ".")
   (P "将" ~g "相对于闭包" (C "(closure 2 (* x x))") "进行特化, 我们必须将" ~w "的动态值" (C "(* x x)")
      "传递给" ~g "的剩余版本:"
      (CB "(define (f x)
   (g_2 (* x x)))
(define (g_2 w)
   (+ 3 w))"))
   (SSec "10.2.3" "找出自由的动态变量")
   (P "当像上面那样将一个函数" ~g "相对于一个静态闭包" (C "(closure ℓ vv)") "进行特化时, lambda " $ell
      "的每个自由的动态变量" ~w "都会产生特化的函数的一个新的形式参数. 相应的新的参数表达式是闭包的环境" ~vv
      "中绑定到" ~w "的动态值.")
   (P "观察到" ~vv "中的" (Em "静态") "变量可能绑定其他静态闭包. 这些闭包可能又有动态的自由变量和(部分)静态闭包, "
      "而后者又有动态的自由变量, 如此等等. 因此, 必须递归地遍历闭包的环境" ~vv
      "来找出所有的动态自由变量及其值. 一般来说, 新的形式参数必须使用新鲜的名字以避免名字冲突. "
      "这是因为一个函数可能 (通过不同的参数) 以同一个lambda生成的两个闭包" (C "(closure ℓ vv)") "和"
      (C "(closure ℓ vv!)") "作为参数. 而且, 一个闭包" (C "(closure ℓ vv)") "可能在" ~vv
      "中包含由同一个lambda抽象生成的另一个闭包" (C "(closure ℓ vv!)") ", 因而具有相同的(动态)变量名.")
   (P "部分静态闭包的递归遍历 (和重命名) 由以下的辅助函数" (C "new-names") "和" (C "get-dynamic")
      "完成. 参数" (C "newx") "用于新鲜名字的生成. 新鲜的名字本身并不重要, 但是它们必须系统性地生成, 并且必须与函数"
      (C "get-static") "在构造闭包的静态骨架 (见下一小节) 时所使用的名字相同."
      (CB "(define (new-names v newx)
   case v of
      &lang;一个静态基本值&rang;        => ()
      &lang;一个动态值&rang;            => (list newx)
      (closure ℓ (v_1 ... v_k))  =>
              (append (new-names v_1 (cons x_1 newx))
                      ... (new-names v_k (cons x_k newx))))
              其中 (x_1 ... x_k) = FreeVars(ℓ)
(define (get-dynamic v)
   case v of
      &lang;一个静态基本值&rang;        => ()
      &lang;一个动态值&rang;            => (list v)
      (closure ℓ (v_1 ... v_k))  =>
              (append (get-dynamic v_1) ... (get-dynamic v_k)))")
      "函数" (C "new-names") "返回要成为特化的函数的新的形式参数的 (重命名后的) 动态自由变量的列表. 函数"
      (C "get-dynamic") "返回相应的动态值的列表, 这些动态值会成为剩余调用中的新的参数.")
   (P "当特化一个调用" (C "(calld f ...)") "时 {译注: 原文写作" (C "calls") ", 应为笔误}, "
      (C "new-names") "返回的新鲜变量名具有一般形式" (C "(z_h . ... (z_2 . (z_1 . z_0)) ...)") ", "
      (&>= $h $1) ". 这里" (C "z_0") "是 (" ~f "的) 一个静态形式参数, 其值是一个部分静态闭包"
      (C "(closure ℓ_0 vv_0)") ". 对于" (&= $j (&cm $1 $... (&- $h $1))) ", 变量" (C "z_j") "是闭包"
      (_ $ell (&- $j $1)) "的一个静态自由变量, 而其值是一个部分静态闭包" (C "(closure ℓ_j vv_j)")
      ". 最后, " (C "z_h") "是" (_ $ell (&- $h $1)) "的一个动态自由变量.")
   (SSec "10.2.4" "找出静态骨架")
   (P "一个特化的程序点" (C "(f . vs)") "是由一个函数名" ~f "及其静态参数的值" (C "vs")
      "构成的序对. 一个特化的程序点应该只包含实际上可以被使用的静态信息 (参见" (SecRef "4.9.2") ").")
   (P "一个部分静态闭包" (C "(closure ℓ vv)") "只有静态的" (Q "骨架") "对特化是有用的. 更确切地说, 标号" $ell
      "是有用的, " ~vv "中完全静态的变量的值也是有用的. " ~vv
      "中的动态变量的动态值在特化期间没有用处. 对于" ~vv
      "中的部分静态闭包, 有用的部分以与顶层闭包相同的方式递归地找出.")
   (P "闭包的静态骨架的递归提取由函数" (C "get-static") "完成:"
      (CB "(define (get-static v newx)
   case v of
      &lang;一个静态基本值&rang;        => v
      &lang;一个动态值&rang;            => newx
      (closure ℓ (v_1 ... v_k))  =>
              (list 'closure ℓ
                    (get-static v_1 (cons x_1 newx))
                    ... (get-static v_k (cons x_k newx)))
              其中 (x_1 ... x_k) = FreeVars(ℓ))"))
   (P "函数" (C "get-static") "提取一个闭包的静态" (Q "骨架") ", 将闭包的环境成分" ~vv
      "中的每个动态值递归地替换为一个新鲜的变量. 所得到的新环境将静态的基本类型变量映射到其值, "
      "将动态变量映射到其新鲜的名字, 并将静态的闭包类型变量映射到其值的静态骨架. " (C "get-static")
      "所使用的新鲜变量恰好就是" (C "new-names") "所返回的那些.")
   (P "注意, " (C "get-dynamic") "提取闭包的环境成分" ~vv "中绑定的所有动态值, 而" (C "get-static")
      "则将它们丢弃. 因此, 它们的结果是互补的.")
   (SSec "10.2.5" "修订后的函数特化处理")
   (P "函数特化有两个方面: 对特化的函数的调用的生成 (在" ~reduce "的" ~calld
      "情形中), 以及剩余函数定义的生成 (在特化器的主循环中). "
      "为了处理相对于部分静态lambda的特化, 这两处都需要改变.")
   (P ~reduce "中对动态调用" ~calld "的修订后的处理展示如下. 函数" (C "get-dynamic")
      "被用来构建特化的函数的新的动态参数的列表" (C "(a_1 ...a_k)") ". 函数" (C "get-static")
      "返回部分静态闭包的静态部分."
      (CB "(define (reduce e vn vv)
   case e of
      ...
      (calld f_i (e_1 ... e_m) (e_{m+1} ... e_a)) =>
               (list 'call (f_i::(e!!_1...e!!_m)) a_1...a_k e!_{m+1}...e!_a)
               其中 e!_j = (reduce e_j vn vv)  对于j = 1,...,a
                    e!!_j = (get-static e!_j x_{ij})  对于j = 1,...,m
               以及 (a_1 ... a_k) = (append (get-dynamic e!_1)
                                         ... (get-dynamic e!_m))
      ... )"))
   (P "修订后的剩余函数生成 (修订后的主特化循环) 展示于" (FigRef "10.4") ". 与Scheme0特化器的主循环 ("
      (FigRef "5.6") ") 相比, 仅有的改变在于: " (C "new-names") "找出新的形式参数"
      (C "(y_1 ... y_k)") ", 并且它们被加进了特化的函数" (C "(f . vs)") ". 新的形式参数"
      (C "(y_1 ... y_k)") "对应于上面的" ~reduce "中由" (C "get-dynamic") "找出的新的参数"
      (C "(a_1 ... a_k)") ".")
   (P "为了在自应用Scheme1特化器时获得良好的结果, " (FigRef "10.4") "中修订后的主循环仍然需要按照"
      (FigRef "5.8") "中可自应用的Scheme0特化器的方式进行重写.")))
(define ch10b
  (list
   ((Fig "10.4" "Scheme1特化算法的主循环.")
    (P "修改过的行在下面以星号" (C "*") "标记.")
    (CB "(define (specialize program vs_0)
   let ((define (f_1 _ _ ) _ ) . _ ) = program
   in (complete (list (f_1 :: vs_0)) () program)
)

(define (complete pending marked program)
  if pending 为空 then
     ()
  else
     let (f . vs) &isin; pending
     let (define (f (x_1...x_m) (x_{m+1}...x_a)) e) = (lookup f program)
     let (vs_1 ... vs_m) = vs
*    let (y_1...y_k) = (append (new-names vs_1 x_1)...(new-names vs_m x_m))
     let e_{vs} = (reduce e (x_1...x_m x_{m+1}...x_a) (vs_1...vs_m x_{m+1}...x_a))
     let newmarked = marked &cup; {(f . vs)}
     let newpending = (pending &cup; (successors e_{vs})) \\ newmarked
*    let newdef = (list 'define (list (f . vs) y_1...y_k x_{m+1}...x_a) e_{vs})
     in (newdef :: (complete newpending newmarked program))
)"))
   (Sec "10.3" "避免重复")
   (P "重复以" (SecRef "5.5.4") "所概述的方式避免. 对于每个自由变量" ~x ", 一个恒等" ~let "绑定"
      (C "(let (x x) body)") "被插入到每个函数体和每个lambda体的周围. 然后, 在一个出现计数分析之后, 这些" ~let
      "绑定被注解为静态的" (Q ~lets) " (可展开的) 或动态的" (Q ~letd) " (剩余的).")
   (P (Em "出现计数") "分析找出" ~let "绑定的变量" ~x "可能在" (Em "剩余") "表达式中出现的次数的一个上界. "
      "这可以通过分析" (Em "主体") "程序完成, 因为出现计数是在绑定时间分析之后进行的, "
      "所以程序的哪些部分是静态的而哪些部分是动态的都已知晓. 使用出现计数分析的结果, 如果绑定的值" ~x
      "是静态的, 或者在剩余代码中至多出现一次, 那么一个" ~let "就被" (Em "注解") "为" ~lets
      ", 否则它被注解为" ~letd ".")
   (P ~let "绑定的插入意味着可以展开一个函数调用而没有重复的风险: 函数参数总是恰好被使用一次, 即在" ~let
      "绑定中. " ~let "绑定上的注解控制着该" ~let "的展开, 并且只在不可能有代码重复时才展开.")
   (P "将一个" ~let "归类为静态的或动态的, 并不影响其绑定时间. 特别地, 使其成为" ~letd
      "并不意味着其体从一个静态上下文变成了一个动态上下文. 为了看出这一点, 注意到一个" ~let
      "表达式只有在绑定变量是动态的时候才能被归类为动态的" ~letd
      ". 在这种情形下, 绑定时间分析已经认定整个" ~let "表达式的结果是动态的 (参见" (SecRef "10.1.4")
      "), 所以其体已经处于一个动态上下文之中.")
   (P "作为一个例子, 考虑" (C "(let (x e_1) (lambda (x) e))") ". 假定" ~e_1 " (因而" ~x
      ") 是动态的, 所以绑定时间分析将整个" ~let "的结果归类为动态的. " ~let "体中的lambda是整个" ~let
      "表达式的一个可能的结果, 因此处于一个动态上下文之中. 将该" ~let "归类为" ~lets "还是" ~letd
      "并不会改变这一点.")
   (Sec "10.4" "即时的调用展开")
   (P "Similix使用一种新的即时调用展开策略, 为每个动态条件和每个动态lambda创建一个所谓的" (Em "特化点")
      ". 特化点是一个新的具名函数 (在这里称为" (Em "sp函数")
      "), 其参数是该条件或lambda的自由变量, 而其体是整个条件或lambda.")
   (P "对一个sp函数 (或目标函数) 的调用从不被展开: 它必须是一个" ~calld
      ". 对一个已有函数 (目标函数除外) 的调用总是被展开: 它必须是一个" ~calls
      ". 如果主体程序不包含任何仅由静态数据控制的 (或者根本不受控制的) 循环, 那么这种方法就避免了无限展开; "
      "也就是说, 在这种情形下, 一个无限展开循环必然牵涉到一个动态条件, 或者通过Y组合子 (或类似物) 的递归, "
      "而后者必然牵涉到一个动态lambda.")
   (P "特化点的插入对应于Scheme0中在动态条件周围插入特化点 (参见" (SecRef "5.5.4")
      "). 在Scheme0中, 如果我们不展开动态条件, 那么无限展开只可能因为静态无限循环而发生. "
      "在Scheme1中 (但不在Scheme0中), 递归可以使用Y组合子 (写成一个lambda抽象) 来表达, 而真值 ("
      (C "true") "和" (C "false") ") 以及条件也可以被编码为lambda表达式:"
      (CTable (Row (C "true") "为" (C "(lambda (x) (lambda (y) x))"))
              (Row (C "false") "为" (C "(lambda (x) (lambda (y) y))"))
              (Row (C "(if e_1 e_2 e_3)") "为" (C "(((e_1 (lambda (z) e_2)) (lambda (z) e_3)) ())")))
      "新变量" ~z "不能出现在" ~e_2 "和" ~e_3
      "中. 因此, 受控制的递归不必牵涉到任何条件, 但是一个动态真值现在由一个动态lambda表示. "
      "因此, 通过也在每个动态lambda处进行特化, 我们避免了无限展开, 除非它对应于一个静态无限循环.")
   (P "在由特化器生成的剩余程序中, 条件和lambda抽象只能出现在剩余函数体的最外层. "
      "然而, 在剩余程序生成之后, 一个后处理阶段会展开对每个" (Em "恰好在一处")
      "被调用的剩余函数 (目标函数除外) 的调用, 从而消除许多平凡的函数. "
      "正如以下的论证所表明的, 这种后展开必然会停止. 所有的无限展开都牵涉到一个循环地互相调用的函数的环 "
      "(可能只有一个函数). 考虑这样的一个环. 如果目标函数在这个环上, 那么展开就会在那里停止. "
      "如果目标函数不在这个环上, 那么环上存在一个可以从环外被调用的函数. 因此, 至少存在两个对该函数的调用, "
      "而其中没有一个会被展开, 从而使展开在该函数处停止.")
   (Sec "10.5" "基于延续的归约")
   (P "基于延续的归约的目标是利用动态表达式的静态子表达式.")
   ((Example "10.1")
    "考虑表达式"
    (CB "(+ 3 (let (x e) 10))")
    "并假定" ~e "是动态的. 那么, 整个" ~let
    "表达式的结果会被绑定时间分析认为是动态的, 即便其体是静态的. 使用上面通常的" ~reduce
    "函数, 剩余程序会是"
    (CB "(+ 3 (let (x e!) 10))")
    "其中" (C "e!") "是" ~e "的归约后的形式. 也就是说, 3和" ~10 "的加法没有被完成. 然而, 如果上下文"
    (Q (C "(+ 3 ...)")) "被传播到静态表达式" ~10 ", 那么就可以得到一个更好的剩余表达式:"
    (CB "(let (x e!) 13)")
    "上下文被传播到了一个静态子表达式, 导致了一个" (Em "绑定时间改进") ".")
   (P "带有上下文传播的表达式归约被称为" (Em "基于延续的归约")
      ". 然而, 这个例子非常简单, 只要在归约之前将" ~let "表达式" (Em "局部地") " (过程内地) 变换为"
      (C "(let (x e!) (+ 3 10))") ", 就可以得到相同的改进.")
   (P "一般的基于延续的归约也允许上下文跨越可展开的 (静态) 函数调用进行传播. "
      "这可能会相当大地改进一个程序的绑定时间, 而且无法由局部变换达成.")
   (P "Consel和Danvy已经表明, 一般的基于延续的归约可以由主体程序的一个全局变换得到: 在归约之前将主体程序转换为"
      (Em "延续传递风格") " (" (Em "CPS") ") " (Cites 56) ". 关于CPS转换本身的呈现, 见Fischer "
      (Cites 87) ", Plotkin " (Cites 219) ", 或者Danvy和Filinski " (Cites 68) ".")
   (P "Consel和Danvy的技术允许上下文在动态条件以及动态" ~let
      "绑定之下进行传播. 在这种情形下, 剩余程序也会是CPS的, 而这有时并不可取. "
      "然而, Danvy已经表明, 在满足某些限制的情况下, 延续传递风格的程序可以系统性地转换回直接风格, "
      "从而消除延续参数 " (Cites 67) ".")
   (P "Bondorf已经表明, 基于延续的归约的一些好处可以通过修改特化器来获得, 从而避免了到CPS的变换 "
      (Cites 31) ". 当将" ~reduce "函数应用于一个表达式" ~e "时, 归约后的值的上下文" ~K "也被传递给" ~reduce
      ". 然后, 修改对动态" ~letd "的处理, 就可以将上下文" ~K "传播到该" ~let
      "的(可能静态的)体. 这已被内置于Similix近来的版本之中, 但是 (目前) 不允许在动态条件之下传播上下文. "
      "原因在于, Similix将动态条件封装在sp函数中, 从而封装在动态函数调用中, 而上下文不能跨越动态函数调用进行传播.")
   (P "本节的剩余部分更详细地呈现这个想法. 它基于Bondorf的论文, 其中给出了精确的定义, 定理和证明 "
      (Cites 31) ". 在本节的剩余部分里, 请记住Scheme1具有按值调用的语义.")
   (SSec "10.5.1" "延续传递风格")
   (P "在延续传递风格 (CPS) 中, 每个函数都接受一个额外的参数: 一个" (Em "延续")
      ". 延续是一个函数, 其消耗该函数的结果并产生计算的最终结果. "
      "因此, 延续代表了当前计算的剩余部分, 或者说当前子表达式归约的上下文.")
   (P "例如, 通常的阶乘函数"
      (CB "(define (fac n)
   (if (zero? n)
       1
       (* n (fac (- n 1)))))")
      "在CPS中具有以下形式:"
      (CB "(define (faccps n K)
   (if (zero? n)
       (K 1)
       (faccps (- n 1) (lambda (r) (K (* n r))))))")
      "参数" ~K "就是延续. 它被应用于函数调用的结果, 正如第一个分支" (C "(K 1)")
      "中所看到的那样. 在第二个分支中, 递归调用的延续是" (C "(lambda (r) (K (* n r)))")
      ". 这个延续会接受递归调用的结果" ~r ", 将其乘以" (C "n") ", 并将结果传递给原来的延续" ~K
      ". 注意, CPS的程序具有与原来的程序相同的操作行为.")
   (P "对于每个函数 (延续) " ~K "和非负整数" (C "n") ", " (C "fac") "和" (C "faccps") "之间的关系如下:"
      (CB "(K (fac n)) = (faccps n K)")
      "特别地, " (C "(fac n) = (faccps n id)") ", 其中" (C "id") "表示恒等函数" (C "(lambda (r) r)")
      ". 由此也可以得出" (C "(faccps n K) = (K (faccps n id))") ".")
   (P "延续发明于1960年代后期, 并被用于编程语言的变换, 证明和数学描述; 例如见 " (Cites 223)
      ". 延续也被用于诸如Scheme和Standard ML这样的函数式编程语言的实现之中.")
   (SSec "10.5.2" "Scheme1的基于延续的归约")
   (P "Scheme1的基于延续的归约的想法是, 将" (FigRef "10.3") "中的函数" ~reduce
      "替换为延续传递风格的版本. 这本身没有达成任何东西, 但它允许我们之后改进对动态" ~letd
      "的处理; 这将在下面的" (SecRef "10.5.4") "中完成.")
   (P ~reduce "的基于延续的版本" ~redcps "展示于" (FigRef "10.5") ". 在该图中, " (C "id") "表示恒等函数"
      (C "(lambda (r) r)")
      ". 为了简短起见, 动态函数调用, 动态基本函数, 静态lambda抽象以及lambda应用的情形被省略了, "
      "因为它们没有带来新的问题.")
   (P (FigRef "10.4") "中特化器的主循环必须被改为以"
      (C "(redcps e (x_1...x_m x_{m+1}...x_a) (vs_1...vs_m x_{m+1}...x_a) id)") "的方式调用函数" ~redcps
      ", 其中" (C "id") "是恒等函数" (C "(lambda (r) r)") ". 这与原来对" ~reduce "的调用达成了同样的效果, 因为"
      (C "(redcps e vn vv id) = (reduce e vn vv)") ".")
   ((Fig "10.5" "Scheme1表达式的基于延续的归约.")
    (CB "(define (redcps e vn vv K)
   case e of
      number n        => (K n)
      (quote c)       => (K c)
      y_j              => (K v_j) 其中 (y_1 ... y_j ... y_k) = vn
                                   (v_1 ... v_j ... v_k) = vv
      (ifs e_1 e_2 e_3)  =>
          (redcps e_1 vn vv
                  (lambda (r_1) (if r_1 (redcps e_2 vn vv K)
                                      (redcps e_3 vn vv K))))
      (ifd e_1 e_2 e_3)  =>
          (redcps e_1 vn vv
                  (lambda (r_1)
                          (K (list 'if r_1 (redcps e_2 vn vv id)
                                          (redcps e_3 vn vv id)))))
      (calls f (e_1 ... e_m) (e_{m+1} ... e_a)) =>
          (redcps e_1 vn vv
                  (lambda (r_1) ...
                        (redcps e_a vn vv
                                (lambda (r_a)
                                      (redcps e_f (x_1...x_a)(r_1...r_a) K)))
                          ...))
          其中 (define (f (x_1...x_m)(x_{m+1}...x_a)) e_f)=(lookup f program)
      (calld f (e_1 ... e_m) (e_{m+1} ... e_a)) => ...
      (ops e_1 ... e_a)  =>
          (redcps e_1 vn vv
                  (lambda (r_1) ...
                          (redcps e_a vn vv
                                  (lambda (r_a)
                                          (K (op r_1 ... r_a)))) ...))
      (opd e_1 ... e_a)  => ...
      (lift e)        => (redcps e vn vv
                                 (lambda (r) (K (list 'quote r))))
      (lambdas^ℓ (x) e) => ...
      (lambdad^ℓ (x) e) =>
          (K (list 'lambda (z) (redcps e (x :: vn) (z :: vv) id)))
          其中 z 是一个新鲜的标识符
      (e_0 e_1)         => ...
      (e_0 @d e_1)      => ...
      (lets (x e_1) e)  =>
          (redcps e_1 vn vv
                  (lambda (r_1) (redcps e (x :: vn) (r_1 :: vv) K)))
      (letd (x e_1) e)  =>
          (redcps e_1 vn vv
                  (lambda (r_1) (K (list 'let (z r_1)
                                    (redcps e (x::vn) (z::vv) id)))))
          其中 z 是一个新鲜的标识符"))
   (SSec "10.5.3" "良态的延续")
   (P "以下成立:"
      (CB "(redcps e vn vv K) = (K (redcps e vn vv id))")
      "对于每个函数" ~K ". 这个等价已在" ~ifd ", " ~lambdad "和" ~letd
      "的情形中被使用, 以使递归调用的延续是良态的. 粗略地说, 一个延续" ~K "是" (Em "良态") "的, 如果每当"
      (C "(K r)") "是一个表达式时, 都有 (1) " ~K "将其参数" ~r "嵌入到一个严格的位置, 也就是说, "
      (C "(K r)") "的求值蕴涵了" ~r "的求值; 并且 (2) " ~K "不会引入对" ~r
      "可见的新的变量绑定. 精确的定义可以在 " (Cites (list 31 "第4节")) " 中找到.")
   (P "良态的延续的重要性将在" (SecRef "10.5.4") "所展示的对" ~let "的改进处理中变得清楚.")
   (P "在" ~ifd "情形的" (Q "自然的") "CPS版本中, 会有一个形式为" (C "(lambda (r_3) (K! (list 'if r_1 r_2 r_3)))")
      "的延续" ~K ", 其会将参数表达式" (C "r_3") "嵌入到一个" ~if "表达式的一个分支中. 由于当该" ~if
      "被求值时该分支可能不会被求值, " ~K "就不会是良态的.")
   (P "同样地, 在" ~letd "情形的" (Q "自然的") "CPS版本中, 会有一个形式为"
      (C "(lambda (r) (K! (list 'let (x r_1) r)))") "的延续" ~K ", 其会将参数表达式" ~r "嵌入到一个" ~let
      "表达式中. 由于这使得" ~x "的绑定对" ~r "可见, " ~K "就不会是良态的.")
   (P "在" ~lambdad "情形的" (Q "自然的") "CPS版本中, 会有一个延续, 其会将其参数" ~r "嵌入到一个非严格的位置, "
      (Em "并且") "引入对" ~r "可见的新的变量绑定, 从而既违反了要求 (1) 也违反了要求 (2).")
   (P "使用上面所示的等价, 所有非良态的延续都已被避免.")
   (SSec "10.5.4" "从动态let中提取静态信息")
   (P "到目前为止, 构造" ~reduce "的CPS版本" ~redcps
      "没有达成任何东西; 这两个函数是等价的. 然而, 现在我们可以改进对" ~letd "的处理, 方法是使用等价"
      (CB "(K (let (x r_1) r)) = (let (x r_1) (K r))")
      "这只在" ~K "是良态的时候才成立. 对于非良态的" ~K "它并不成立, 因为 (1) 如果" ~r_1
      "是未定义的, 那么右边是未定义的, 然而如果" ~K "没有将其参数嵌入到一个严格的位置, 那么左边可能是有定义的; 并且 (2) 如果"
      ~K "可以引入新的绑定, 那么这些绑定在左边会对" ~r_1 "可见, 但在右边则不会.")
   (P "使用这个等价, 我们将" ~letd "情形的右边替换为"
      (CB "(redcps e_1 vn vv
        (lambda (r_1)
                (list 'let (z r_1)
                      (K (redcps e (x :: vn) (z :: vv) id)))))")
      "然后, 我们使用等价" (C "(K (redcps e vn vv id)) = (redcps e vn vv K)")
      "来再次对其进行变换, 从而得到" ~redcps "的" ~letd "情形的以下右边:"
      (CB "(redcps e_1 vn vv
        (lambda (r_1)
                (list 'let (z r_1) (redcps e (x::vn) (z::vv) K))))")
      "注意, 整个动态表达式" (C "(letd (x e_1) e)") "的延续" ~K "被传播到了体" ~e ". 当" ~e "是静态的而" ~e_1
      "是动态的时候, 这是有利的. 在这种情形下将" ~K "传播到" ~e ", 就允许在归约" ~let "表达式的上下文时利用来自"
      ~e "的静态信息, 正如" (ERef "例子" "10.1") "所说明的那样.")
   (P "重要的是, 当以" (FigRef "10.5") "中的" ~redcps "归约一个静态函数调用 (" ~calls ") 时, 其上下文" ~K
      "被传播到了被调用函数的体. 这意味着上下文可以传播到另一个函数中的一个" ~let
      "表达式, 而事实证明这在实践中极大地改进了程序的绑定时间. 这无法以源程序的局部 (过程内) 变换来达成.")
   (SSec "10.5.5" "Scheme1的改进的绑定时间分析")
   (P "绑定时间分析必须反映对" (C "(let (x e_1) e)") "的改进处理. 到目前为止, 当" ~e_1 "或" ~e "是动态的时候, "
      ~let "表达式的结果就被认定为动态的 (参见" (SecRef "10.1.4") "). 然而, 现在" ~let
      "表达式的结果恰好在" ~e "是动态的时候被认定为动态的, 而不论" ~e_1
      "如何, 所以现在在Scheme1的绑定时间分析中有" (&= (Bt :let-term) (Bt :e)) ".")
   (Sec "10.6" "处理部分静态结构")
   (P "假定在以下表达式中" ~e_1 "是静态的而" ~e_2 "是动态的:"
      (CB "(let (z (cons e_1 e_2)) (car z))")
      "在如上所呈现的Scheme1特化器中, 表达式" (C "(cons e_1 e_2)") "会被认为是动态的, 因为" ~e_2
      "是动态的. 因此, " ~z "会是动态的, 表达式" (C "(car z)") "会是动态的, 而整个" ~let
      "表达式的结果也会是动态的. 这是因为基本值必须要么是完全静态的, 要么就是动态的.")
   (SSec "10.6.1" "部分静态结构")
   (P "如果我们允许" (Em "部分静态") "的基本值, 那么" ~z
      "的值会是一个序对, 其第一个成分是静态的, 而第二个成分是动态的. 因此, " (C "(car z)")
      "会是静态的, 并且如果, 比如说, " ~e_1 "的值是10, 那么整个" ~let "表达式可以被归约为" ~10 ".")
   (P "显然, 处理部分静态的基本值会要求对绑定时间分析以及特化器作出相当大的改变. "
      "递归的部分静态结构尤其有趣. 例如, 考虑函数" (C "mkenv")
      ", 其由变量名的一个 (静态) 列表和相应的值的一个动态列表来构建一个环境关联列表 (" (C "cons")
      "上的上标是标号, 被称为cons点):"
      (CB "(define (mkenv names values)
   (if (null? names)
       ()
       (cons^1 (cons^2 (car names) (car values))
                    (mkenv (cdr names) (cdr values)))))")
      "函数" (C "mkenv") "返回序对的一个列表, 其第一个成分全都是静态的, 而其第二个成分全都是动态的. "
      "在一个相对于源程序但没有其输入而被特化的解释器中, 该函数很可能会以这种方式被使用. "
      "这个例子来自Mogensen, 其使用文法来描述无类型语言中的部分静态的绑定时间 " (Cites 187) ". "
      (C "mkenv") "的结果可以由以下文法描述:"
      (CTable (Row (C "mkenv") $-> (C "S | cons^1"))
              (Row (C "cons^1") $-> (C "P(cons^2, mkenv)"))
              (Row (C "cons^2") $-> (C "P(S, D)")))
      "这里" (C "S") "表示一个静态值, " (C "D") "表示一个动态值, 而" (C "P") "表示值的一个序对. 非终结符"
      (C "mkenv") "描述了该函数的所有可能的结果, 非终结符" (C "cons^1") "描述了由标号为1的" (C "cons")
      "算子构建的所有结构, 诸如此类. 因此, 这个文法说的是, " (C "mkenv") "的一个结果要么是完全静态的 (即"
      (C "()") "), 要么是" (C "cons^1") "的一个结果. " (C "cons^1") "的一个结果是由一个由" (C "cons^2")
      "构建的值和" (C "mkenv") "的一个结果构成的序对. " (C "cons^2")
      "的一个结果是由一个静态值和一个动态值构成的序对.")
   (P "使用这种形式的文法, Mogensen设计了第一个带有部分静态的绑定时间的绑定时间分析. Consel使用"
      (Em "cons点分析") "为一种无类型的高阶语言收集本质上相同的信息 " (Cites 53)
      ". Launchbury使用投影来分析一种有类型的语言 " (Cites 165 167) ". 我们将在" (SecRef "15.4")
      "中解释Launchbury的方法.")
   (P "Mogensen还展示了如何使用 (部分静态的) 绑定时间信息来预处理一个主体程序, 以分离静态计算和动态计算. "
      "每个值为部分静态结构的函数参数都被拆分为 (本质上) 一个静态参数和一个动态参数. "
      "每个返回部分静态结果的函数都被拆分为两个函数, 一个返回静态部分, 而另一个返回动态部分. "
      "静态部分只依赖于静态参数, 因而可以在特化时被完全计算出来. "
      "在这种预处理之后, 就可以使用一个简单的特化器 (其不处理部分静态结构) " (Cites 190) ".")
   (SSec "10.6.2" "元数提升")
   (P "带有部分静态结构的程序的特化蕴涵着元数提升. 借助" (Em "元数提升")
      ", 主体程序中的一个动态 (或部分静态) 函数参数可以产生剩余程序中的数个函数参数. "
      "例如, 如果主体程序中的一个动态函数参数总是一个三元素的列表, "
      "那么它在剩余程序中可以被替换为三个简单的参数, 从而可能提升该函数的元数.")
   (P "元数提升最初是以手工注解完成的, 这些注解指导了如何根据一个静态变量的值来拆分一个动态变量 " (Cites 245)
      ". 然后, Sergei Romanenko为一种无类型的函数式语言给出了对动态变量的结构的一个自动的正向分析, "
      "以及对它们的使用的一个反向分析 " (Cites 228) ". 使用闭包分析 (" (SecRef "15.2")
      "), Steensgaard和Marquard将Romanenko的工作扩展到了一种高阶语言 " (Cites 253) ".")
   (SSec "10.6.3" "部分静态结构的安全特化")
   (P "回忆前面的表达式" (C "(let (z (cons e_1 e_2)) (car z))") ". 如果, 比如说, " ~e_1
      "的值是10, 那么它可以被归约为" ~10 ". 然而, 这会完全丢弃动态表达式" ~e_2
      ", 而这并不可取: 它可能会改变程序的终止性质.")
   (P "类似地, 表达式"
      (CB "(let (z (cons e_1 e_2)) (+ (cdr z) (cdr z)))")
      "是一个动态表达式, 其可以归约为剩余表达式" (C "(+ e!_2 e!_2)") ", 其中" (C "e!_2") "是" ~e_2
      "的归约后的形式. 然而, 这会重复动态表达式" ~e_2 ", 而这也不可取.")
   (P "这个问题可以通过将每个动态的" (C "cons") "参数绑定在一个动态的 (不可展开的) " ~letd "中来解决, 如:"
      (CB "(let (z (letd (y e_2) (cons e_1 y))) (car z))")
      "使用一个普通的特化器, 这不会有什么收获, 因为" ~letd "表达式会产生一个剩余的" ~let ", 所以" ~z "以及"
      (C "(car z)") "会是动态的.")
   (P "使用" (SecRef "10.5") "中的新的基于延续的" ~redcps "函数, 这个修改就有意义了. 现在, 上下文"
      (C "(let (z ...) (car z))") "会被传播到表达式" (C "(cons e_1 y)") ", " (Em "就好像") "表达式本来写成了"
      (CB "(letd (y e_2) (let (z (cons e_1 y)) (car z)))")
      "然后, 归约给出" (C "(let (y e!_2) 10)") ", 假定" ~e_1 "归约为10. 动态表达式" ~e_2
      "没有被丢弃. 注意, 使用基于延续的归约, 就" (Em "没有")
      "必要真的以这种方式来变换源表达式. 而且, 使用基于延续的归约, 即便表达式" (C "(letd (y e_2) ...)")
      "隐藏在一个由静态调用 (" ~calls ") 所调用的函数的体中, 这也行得通.")
   (P "类似地, 上面的第二个表达式会归约为" (C "(let (y e!_2) (+ y y))") ", 其中" ~e_2 "没有被重复.")
   (P "Bondorf的Similix的近来版本包含了对部分静态结构的安全处理.")
   (Sec "10.7" "Similix的实现")
   (P "Bondorf的部分求值器Similix (在撰写本书时为5.0版), 包括用户手册, 可以通过匿名ftp从"
      (Code "ftp.diku.dk") "获取, 文件为" (Code "pub/diku/dists/jones-book/Similix-5.0.tar.Z") " " --
      " 见本书第123页 {译注: 原书页码, 位于" (SecRef "5.6") "}.")
   (P "Similix 5.0版以Scheme编写, 并遵从 (非官方的) " (Q "R4RS") "标准 " (Cites 49)
      ", 因而具有高度的可移植性. 它已在Unix下以Aubrey Jaffer的免费的" (Q "scm")
      "系统 (其可用于Unix, VMS, MS-DOS和MacOS) 以及R. Kent Dybvig的商业的" (Q "Chez Scheme")
      "系统进行了测试.")
   (Sec "10.8" "练习")
   ((Ex "10.1")
    "对于以下程序中的每个高阶应用 (" ~h "中" ~g "的两个应用), 确定哪些闭包可以被应用. 插入恒等let表达式, 并在" ~x
    "是动态的假定下进行绑定时间分析. 相应地注解该程序. 分析动态的由" ~let "绑定的变量的出现次数, 并相应地注解"
    ~let "表达式."
    (CB "(define (f x)
  (if (zero? x)
      (+ (h (lambda (y) (+ y 1))) 42)
      (+ (h (lambda (y) (+ y 1))) (h (lambda (y) (+ y x))))))
(define (h g)
  (+ (g 17) (g 42)))"))
   ((Ex "10.2")
    "对以下程序执行预处理阶段, 并在" ~x "是动态的假定下特化" (C "f1") ". 以静态的" ~x "重复这个过程, 并相对于"
    (&= :x (Mn "25")) "进行特化."
    (CB "(define (f1 x)
  (f2 (lambda (y) (if (&lt; x y) x y))))
(define (f2 g)
  (+ (g 17) (g 42)))"))
   ((Ex "10.3")
    "在" ~x "为动态的情况下特化以下程序中的" ~f
    ", 不插入恒等let表达式. 然后再次特化, 这次插入恒等let表达式. 插入恒等let表达式有什么收获?"
    (CB "(define (f x)
  (g (fak x) (fak (+ x 5)) (power 2 8)))
(define (g x y z)
  (+ x x y y z z))
(define (fak x)
  (if (equal? x 1) 1 (* x (fak (- x 1)))))
(define (power x n)
  (if (equal? n 0) x (* x (power x (- n 1)))))"))
   ((Ex "10.4")
    "考虑以下的" (C "append") "函数, 并假定真值和条件按照" (SecRef "10.4") "所描述的方式编码, 也就是说, "
    (C "(null? xs)") "要么返回" (C "(lambda (x) (lambda (y) x))") ", 要么返回"
    (C "(lambda (x) (lambda (y) y))") ". 尝试在" (C "xs") "为动态而" (C "ys")
    "为静态的情况下进行特化 (同时进行即时的调用展开), 而不为动态lambda插入特化点. 为什么即时调用展开的策略会失败?"
    (CB "(define (append xs ys)
  ((((null? xs)
     (lambda (z) ys))
    (lambda (z) (cons (car xs) (append (cdr xs) ys)))) '()))"))
   ((Ex "10.5")
    "考虑以下程序, 其中以" (C "n") " (其是动态的) 在一个静态环境中进行索引 (" (C "ns") "持有名字, 而"
    (C "vs") "持有值). 为简单起见, 我们假定索引总是成功. 由于静态的" (C "ns") "在每次对" (C "lookup")
    "的递归调用时都会减小, 完全展开是安全的; 终止性得到了保证. 因此, 没有必要在动态的if处插入特化点. "
    "执行预处理阶段, 不为动态的if插入特化点, 并使用直接风格的特化器来特化" ~f
    ". 再使用CPS风格的特化器进行特化. 使用CPS风格的特化器有什么收获?"
    (CB "(define (f n)
  (+ 1 (lookup n '(a b c) '(1 2 3))))
(define (lookup n ns vs)
  (if (null? (cdr ns))
      (car vs)
      (if (equal? n (car ns))
          (car vs)
          (lookup n (cdr ns) (cdr vs)))))"))
   ((Ex "10.6")
    "编写一个执行冒泡排序的程序. 输入参数必须是一个数组" $a "及其长度" $n
    ". 使用Similix将该程序相对于一个已知的" $n "进行特化. 评论剩余程序的长度和效率 (复杂度).")
   ((Ex "10.7")
    "考虑以下程序, 其在有向图" (C "G") "中找出一条从结点" ~x "到结点" (C "y") "的长度为" (C "n") "的路径."
    (CB "(define (sons G a) (cdr (assoc a G)))
(define (path G n x y)
  (if (&lt; n 0)
      '#f
      (if (= n 0)
          (if (equal? x y)
              (list y)
              '#f)
          (let ((p (path* G (- n 1) y (sons G x))))
            (if (null? p)
                '#f
                (cons x p))))))
(define (path* G n y xs)
  (if (null? xs)
      '#f
      (let ((p (path G n (car xs) y)))
        (if (null? p)
            (path* G n y (cdr xs))
            '()))))")
    "使用Similix, 尝试将" (C "path") "特化于动态的" (C "y") ", " (C "x = 1") ", " (C "n = 1") ", 以及"
    (CB "G = ((a . (b c))        ;; edges from a to b and c
     (b . (d))          ;; edge from b to d
     (c . (d))          ;; edge from c to d
     (d . (e))          ;; edge from d to e
     (e . ()))          ;; no edges from e")
    "现在以" (C "n = 3") "再次进行特化. 记号: " (: $a (_ $-> $n) $b) "意味着存在一条从" $a "到" $b "的长度为" $n
    "的路径. 可以基于以下观察得到一个更好的算法: " (: $a (_ $-> $m) $b) "当且仅当要么" (&= $m $0) "且"
    (&= $a $b) ", 要么" (&> $m $0) "且存在一个结点" $c "满足"
    (: $a (_ $-> (split1 $m $div $2)) $c) "和" (: $c (_ $-> (&- $m (@ (split1 $m $div $2)))) $b)
    ". 在Scheme中实现这个更好的算法, 并将其特化于已知参数的各种组合.")
   ((Ex "10.8")
    "在Scheme中实现" (FigRef "3.1") "中的按值调用的lambda演算的解释器. 使用Similix将该解释器特化于各种lambda表达式, "
    "从而将它们编译到Scheme. 将Similix特化于该解释器, 从而生成一个lambda到Scheme的编译器. "
    "将所生成的编译器用于与之前相同的lambda表达式. 哪一种是最高效的编译方式? 为什么?")
   ((Ex "10.9")
    "通过部分求值消除类型检查. 假定有一个假想的非常高级的部分求值器" (C "supermix") "可供使用. 我们打算使用"
    (C "supermix") ", 在给定一种静态类型的 (像Pascal, C, ML, Miranda那样的) 语言" (C "S") "的一个解释器"
    (C "sint") "的情况下, 将该语言" (C "S") "编译到" (C "L") "."
    (Ol (Li "将" (C "supermix") "应用于解释器" (C "sint") ", 一个" (C "S") "程序" (C "p") ", 以及" (C "p")
            "的输入的类型. 剩余程序中还会留下多少类型检查?")
        (Li "同样的问题, 但是针对一种动态类型的 (像Lisp, Scheme那样的) 语言" (C "D") ".")))))
(define jgs_p8
  (append ch9 ch10a ch10b))
