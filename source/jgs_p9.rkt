#lang racket
(provide jgs_p9)
(require "jgs_defs.rkt")
(define $sqsub (Mo "&#8847;"))
(define $prec (Mo "&pr;"))
(define $trile (Mo "&#8884;"))
(define $tril (Mo "&#8882;"))
(define $tri (Mo "&#8883;"))
(define-infix*
  (&prec $prec)
  (&sqsub $sqsub)
  (&trile $trile)
  (&tri $tri))
(define $tight* (Mo "&lowast;" #:attr* '((lspace "0") (rspace "0"))))
;a static pointer to an object of binding time T
(define (Ptr T) (: $tight* T))
(define $e^ (Msup $e $prime))
(define $e_1^ (Msubsup $e $1 $prime))
(define $e_2^ (Msubsup $e $2 $prime))
(define $S_1^ (Msubsup $S $1 $prime))
(define $S_2^ (Msubsup $S $2 $prime))
(define $S^ (Msup $S $prime))
(define $S^^ (Msup $S (Mo "&Prime;")))
(define $e_i (_ $e $i))
(define $e_n (_ $e $n))
(define $dyn (It "dyn"))
(define $dyn^ (Msup $dyn $prime))
(define $op (It "op"))
(define $loc-x (It "loc-x"))
(define $loc-s (It "loc-s"))
(define $loc-s1 (It "loc-s1"))
(define $f^ (Msup $f $prime))
(define $f_i^ (Msubsup $f $i $prime))
(define $BTT (Rm "BTT"))
;type variables, plain and lifted
(define (Ty x) (_ $T x))
(define (LTy x) (_ (Oline $T) x))
(define $T_e (Ty $e))
(define ~T_e (LTy $e))
(define $T_f (Ty $f))
(define $T_i (Ty $i))
(define $T_n (Ty $n))
(define $T_v (Ty $v))
(define $T_op (Ty $op))
(define $T_e1 (Ty $e_1))
(define $T_e2 (Ty $e_2))
(define $T_ei (Ty $e_i))
(define ~T_e1 (LTy $e_1))
(define ~T_ei (LTy $e_i))
(define $T_Node (Ty (It "Node")))
(define $Cexp (_ $C:script (It "exp")))
(define $Cstmt (_ $C:script (It "stmt")))
(define (Cexp e) (app $Cexp e))
(define (Pt x) (app $P:script x))
;encoded data
(define (Enc x t) (^ (Oline x) (Rm t)))
(define (Pgm x) (Enc x "Pgm"))
(define (Value x) (Enc x "Value"))
;typing judgements
(define (Ty: e T) (: $tau $vdash (&: e T)))
(define s4 (&split 1))
(define split6 (&split 6))
;inference rule without label, premises set closer than in Rule
(define (Infer . j*)
  (let-values (((p* c) (split-at-right j* 1)))
    (~ #:attr* '((displaystyle "true")) (apply split6 p*) (car c))))
;two listings side by side
(define (Side2 a b)
  (CTable #:attr* '((cellpadding "8"))
          (Tr #:attr* '((valign "top")) (Td a) (Td b))))
(define (Indent . html*)
  (keyword-apply Div '(#:attr*) '(((style "margin: 1em 3em"))) html*))
;grammar figures
(define (Nt s) (ang0 (Rm s)))
(define (Nt* s) (^ (Nt s) (Mo "*")))
(define (Nt+ s) (^ (Nt s) (Mo "+")))
(define (Alt . x*) (apply s4 x*))
(define (Grammar . row*)
  (apply Tab #:attr* '((columnspacing "0.4em 0.4em 2em") (rowspacing "0.3em"))
         "left center left left" row*))
(define $lab: (: (It "lab") $:))
(define id (It "id"))
(define fid (It "fid"))
(define eid (It "eid"))
(define lab (It "lab"))
(define const (It "const"))
(define uop (It "uop"))
(define bop (It "bop"))
(define base (It "base"))
(define (UOp s) (Uline (Mo s)))
;constraint figures
(define (Case . x*) (den (apply s4 x*)))
(define (Cases h . row*)
  (Tab "left"
       (list h)
       (list (Ind 1 (apply Tab #:attr* '((columnspacing "1em 0.4em") (rowspacing "0.4em"))
                           "left center left"
                           (map (lambda (r) (list (car r) $rArr (cadr r))) row*))))))
(define border* '((border "1") (cellpadding "5") (cellspacing "0")))
(define (R x) (Td #:attr* '((align "right")) x))
(define (R2 x y) (Td #:attr* '((align "right")) x (Br) y))
(define (L2 x y) (Td x (Br) y))
(define (Bench . row*)
  (keyword-apply
   CTable '(#:attr*) (list border*)
   (Tr (Td #:attr* '((rowspan "2")) "程序运行")
       (Td #:attr* '((colspan "2") (align "center")) "运行时间")
       (Td #:attr* '((colspan "2") (align "center")) "代码大小"))
   (Tr (Td "时间") (Td "比率") (Td "大小") (Td "比率"))
   row*))
(define jgs_p9
  (list
   (Ch "11" "C语言的部分求值")
   (P "Lars Ole Andersen")
   (P "本章描述对注重实用的C编程语言的一个子集的离线部分求值. C是一种广泛使用的命令式语言, "
      "它有若干前面各章研究的语言所没有的特性. 它有结构体, 多维数组和指针这样的数据结构; "
      "有种类丰富的语句和表达式; 还有函数.")
   (P "大规模命令式语言的部分求值目前是一个活跃的研究领域. 这里我们呈现适合于自动特化C的一个相当大的子集的原理, "
      "但这些技术也可以搬到Pascal和Fortran这样的相关语言上. 本章以对一个C特化器的内核的描述结束.")
   (Sec "11.1" "引论")
   (P "部分求值的目标是" (Em "效率") ": 通过将程序特化于其部分输入, 往往可以构造出一个更快的"
      (Em "特化") "版本. 本章的目的在于描述应用于一种现实的大规模命令式编程语言的部分求值. "
      "我们将会看到, 前面各章的若干基本技术可以采用, 但由于C的语义更加复杂, 必须考虑新的方面. "
      "这尤其包括带有副作用的函数的特化, 以及指针和动态内存分配.")
   (P "我们只考虑离线部分求值, 其中特化分两个阶段进行: 首先对程序进行" (Em "绑定时间分析")
      ", 随后对它进行" (Em "特化") ". 我们主张, 绑定时间的显式分离是成功处理利用了指针和地址的程序的重要垫脚石. "
      "没有事先的绑定时间分析, 部分求值器就必须过于保守, 从而减少特化可能带来的收益.")
   (P "我们期望读者对C编程语言有一些知识和经验, 例如相当于Kernighan和Ritchie " (Cites 147) " 的程度.")
   (SSec "11.1.1" "什么是C的部分求值?")
   (P "我们考虑的语言是C编程语言 " (Cites 124 147) " 的一个相当大的子集, 包括全局变量, "
      "既有参数又有局部变量的函数, 通常的语句和表达式, 以及结构体, 多维数组和指针这样的数据结构.")
   (P "只给定部分输入时, 并非所有语句都能在特化期间执行. 能够执行的语句称为" (Em "静态的")
      ", 不能执行的称为" (Em "动态的") ", 对于表达式也是类似. 绑定时间分析的目标是将所有语句标记为静态的或动态的. "
      "给定一个带注解的程序, 特化以" (Em "符号执行") "的方式进行, 其中静态语句被执行, 而为动态语句生成代码.")
   ((Example "11.1")
    "考虑格式化打印函数" (Code "printf()") "的一个迷你版本 "
    (Fn "这个例子可以在Kernighan和Ritchie " (Cites 147) " 中找到, 也曾用Scheme语言演示过 " (Cites 58) ".")
    ", 其中为简单起见, 我们假定只能打印整数."
    (CodeB "void mini_printf(char *fmt, int *value)
{
     int i;
     for (i = 0; *fmt != '\\0'; fmt++)
        if (*fmt != '%') putchar(*fmt);
        else switch (*++fmt) {
                 case 'd': printf(\"%d\", value[i++]); break;
                 case '%': putchar('%'); break;
                 default:  abort(); /* Error */
               }
}")
    (P "例如, 这个函数可以出现在一个实现科学计算的程序里, 其中会有若干像"
       (Code "mini_printf(\"Result is %d\\n\", v)") "这样的调用. 既然格式字符串是给定的 (静态的), 将"
       (Code "mini_printf()") "相对于静态的" (Code "fmt") "特化就是有意义的.")
    (P "考虑" (Code "mini_printf()") "的每条语句. 显然, " (Code "for") "循环完全由"
       (Code "fmt") "字符串控制, " (Code "if") "和" (Code "switch")
       "也是如此. 因此它们可以被归类为静态的. 另一方面, 输出函数必须视为动态的, 因为输出应当在运行时给出.")
    (P "设想一次非标准的符号执行, 其输入为格式字符串" (Code "fmt") "的值" (Code "\"n = %d\"") ", 但没有"
       (Code "value") "的值. 静态语句照常执行, 而为动态语句生成代码. 静态表达式, 即只依赖于静态值的表达式, 被求值, "
       "而动态表达式被归约. 这产生以下的剩余程序."
       (CodeB "/* " (I "Computes") " mini_printf(\"n = %d\", v) " (I "for all v") " */
void mini_printf_fmt(int *value)
{
     putchar('n');
     putchar(' ');
     putchar('=');
     putchar(' ');
     printf(\"%d\", value[0]);
}")
       "{译注: 原文注释中的格式字符串写作" (Code "\"n% = %d\"") ", 应为笔误.}")
    (P "在运行时解释格式字符串的代价常常被称为" (Em "解释开销")
       ". 通过特化, 解释开销被完全消除了. 显然, 特化的版本会比一般的版本更快."))
   (P "C的自动绑定时间分析是一个主要的问题, 我们将在" (SecRef "11.6")
      "中简要地考虑它. 然而, 本章的重点主要在特化阶段, 所以从现在起, 我们大体上直接假定所考虑的程序中已有绑定时间注解. "
      (SecRef "11.2") "描述语句和表达式的特化. 由于副作用和全局数据结构, 函数特化是有问题的"
      -- "保持副作用的顺序是重要的, 而由于" (Q "隐藏") "的副作用, 剩余函数的共享是复杂的. 这是"
      (SecRef "11.3") "的主题. 接着, 在" (SecRef "11.4")
      "中我们讨论数据结构, 特别是指针的处理. 我们描述将结构体特化于静态字段, 通过" (Code "malloc()")
      "进行的动态内存分配, 以及如何借助指针信息改进绑定时间分离.")
   (SSec "11.1.2" "C语言")
   (P "C的标准对其使用者只施加了很少的限制. 我们只对自动的方法感兴趣, 这显然限制了可以允许的" (Q "棘手")
      "特性的种类. 例如, 有的程序利用未初始化的指针, 而程序员碰巧知道它们会指向某个有意义的东西, "
      "这样的程序就很难处理. 因此, 需要某种" (Q "干净") "的编程风格.")
   (P "我们拒绝使用了诸如将" (Code "void") "指针强制转换为不同类型这类特性的程序. "
      "反复出现的问题是绑定时间分析, 它此时必须过于保守, 在最坏的情况下要假定一个指针可以指向程序中的任何动态对象. "
      "自然, 在这种情况下不能期望得到好的结果. 另一方面, 如果目标是处理以C的更大子集写成的程序, "
      "用我们的方法也可以做到, 风险在于从特化中得到的收益可能是有限的.")
   (P "一般而言, 一个C程序可以看作一个模块的集合: 有包含" (Code "main()")
      "函数的文件, 有打开和读取文件的函数, 有实现计算的函数, 等等. 我们提议将部分求值应用于后一类函数, "
      "而为简单起见, 我们假定所有静态输入都是通过一个目标函数 (goal function) 的参数传入的. 实践中, 从文件读取输入是方便而且可能的, "
      "但需要额外的注意 " (Fn "例如, 要避免一个流被反复读取, 而正常的执行只会读取它一次.") ".")
   (Sec "11.2" "控制流的特化")
   (P "构成函数体的语句可以通过简单的变换化为类似于" (SecRef "4") "的流程图语言的形式. 例如, 一个"
      (Code "while") "循环可以变换为" (Code "L: if () ... goto L") ". 一种" (Code "mix") "语言的抽象句法定义于"
      (SecRef "11.5") "; 不过暂时我们让这种转换保持隐含. 设所有语句都已被一致地标记为静态的或动态的.")
   (SSec "11.2.1" "多变程序点特化")
   (P "首先考虑控制流完全静态时语句的特化. 这意味着测试表达式可以求值, 分支可以执行.")
   ((Example "11.2")
    "众所周知的函数" (Code "power()") " " (Fn "见Kernighan和Ritchie, 第1章 " (Cites 147) ".")
    " 计算" (Code "base") "的" (Code "n") "次幂."
    (CodeB "int power(int base, int n)
{
   int pow;
   for (pow = 1; n; n--)
      pow *= base;
   return pow;
}")
    (P "假定要将" (Code "power") "相对于" (Code "n") "特化. 那么" (Code "for")
       "循环可以在特化期间执行, 因为它只依赖于静态的" (Code "n") ". 局部变量" (Code "pow") "由于赋值"
       (Code "pow *= base") "必须是动态的, 这迫使初始化" (Code "pow = 1") "也被挂起.")
    (P "令" (Code "n") "等于3, 并设" (Code "power") "在这个输入上被符号执行. " (Code "for") "循环中的测试由静态的"
       (Code "n") "决定, 所以循环可以展开三次. 在循环体中, 对" (Code "pow")
       "的动态赋值引起一条剩余语句的生成, 如下所示."
       (CodeB "/* " (I "This program computes") " base " (I "to the 3'rd.") " */
int power_3(int base)
{
   int pow;
   pow = 1;
   pow *= base;
   pow *= base;
   pow *= base;
   return pow;
}")))
   (P "当然, 这个程序可以通过折叠和常量传播这样的传统优化进一步优化, 但这可以由一个好的优化C编译器完成. "
      "另一方面, 既然C编译器缺乏绑定时间信息, 期望编译器去执行静态语句就不合理了. "
      "这个例子也刻画了速度和大小之间典型的权衡. 剩余程序的大小随着静态输入" (Code "n") "的大小而增长, 对于巨大的"
      (Code "n") ", 特化可能是不可取的.")
   (P "现在考虑动态控制流语句的处理, 例如测试表达式为动态的" (Code "if")
      ". 分支不能在特化时确定, 因而" (Em "两个") "分支都必须相对于静态变量的值进行特化.")
   ((Example "11.3")
    "函数" (Code "strcmp()") "在两个字符串相等时返回0."
    (CodeB "int strcmp(int *s, int *t)
{
   for (; *s == *t; s++, t++) if (*s == '\\0') return 0;
   return *s - *t;
}")
    (P "这个" (Code "for") "循环可以视为以下等价代码的句法:"
       (CodeB "L: if (*s == *t) {
         if (*s == '\\0') return 0;
         s++; t++;
         goto L;
     }
   else return *s - *t;"))
    (P "假定字符串" (Code "s") "是静态的 (" (Code "'ab'") "), 但" (Code "t") "是动态的. 那么" (Code "if")
       "不可避免地必须注解为动态的, 因而它的两个分支都必须特化, 正如编译器会编译两个分支, "
       "即便运行时只有一个会被执行. 内层的" (Code "if") "是完全静态的, 但是注意, 两条" (Code "return")
       "语句都必须是动态的, 因为函数应当在运行时返回."
       (CodeB "int strcmp_s(int *t)
{
  L_0: if ('a' == *t)
        { t++; L_1: if ('b' == *t)
                     { t++; L_2: if ('\\0' == *t) return 0;
                                 else return '\\0' - *t;
                     }
                     else return 'b' - *t;
        }
       else return 'a' - *t;
}"))
    (P "在这个特定的例子里, 特化只不过是循环展开. 在其他情况下, 分支里可能出现一些静态计算, 从而会消失."))
   (P "一般而言, 动态的" (Code "if (" $e ") " $S_1 " else " $S_2) "按以下方式特化. 表达式" $e
      "使用静态变量的值尽可能地归约. 然后制作静态值的副本 (每个分支一份), 并将" $S_1 "和" $S_2
      "都相对于它们特化. 最后生成一条剩余语句" (Code "if (" $e^ ") " $S_1^ " else " $S_2^)
      ". 注意这与" (SecRef "4") "中给出的流程图语言的特化算法的相似之处. " (SecRef "11.5") "给出了一个C的算法.")
   (SSec "11.2.2" "管理可变的内存")
   (P "如上所述, 每当处理一个特化点时, 都必须制作内存 (或存储) 的一份副本. 指针的存在使这一过程变得复杂, "
      "因为必须调整它们, 以反映它们原本指向的对象可能具有的新位置, 而且必须考虑循环的数据结构.")
   (P "为了实现特化点的共享, 即检测出某个程序点已经相对于特定的静态值特化过了, 必须能够将存储的不同副本相互"
      (Q "比较") " " (Cites 6) ". 我们在下面会再次考虑这一点.")
   (Sec "11.3" "函数特化")
   (P (Em "函数特化") "是指生成一个相对于静态数据" $s "特化的函数" (_ $f $s) ". 例如, 在"
      (SecRef "11.2") "中, 函数" (Code "power()") "被特化于3, 产生" (Code "power_3()")
      " {译注: 原文此处写作第11.1节, 应为笔误.}. 在上一节中我们考虑了函数体的特化. 在本节中我们讨论副作用, 共享和特化策略这样的问题. "
      "由于C的语义, 这比前面各章中所见的要复杂得多.")
   (SSec "11.3.1" "函数特化, 指针和共享")
   (P "函数自然必须既相对于静态参数又相对于静态全局变量特化 "
      (Fn "这一小节的许多讨论也适用于控制流的特化.")
      ". 既然引用堆上分配的对象的唯一方式是通过指针变量, 所以无需采取特别的行动. 然而, 相对于一个指针特化是什么意思呢?")
   (P "设函数" (Code "foo(int *p)") "有一个指针类型的静态形式参数, 并且由于调用" (Code "foo(" $e ")")
      "而要被特化, 给出剩余函数" (Code "foo'()") ". 特化必须既相对于 (" $e "的)" (Em "地址") ", 又相对于"
      (Em "间接内容") ", 即当实际参数表达式为" $e "时, " (Code "p") "可以合法指向的所有位置的内容. 例如, 如果" $e "是" $a
      ", 其中" $a "是一个静态数组" (Code "int a[10]") ", 那么" (Code "p") "可以引用"
      (Code "a[0]") ", ..., " (Code "a[9]") ".")
   (P "设程序中还有另一个对" (Code "foo()") "的调用. 如果两个调用的" (Em "调用签名") "相等, 即调用时静态变量的值等于"
      (Code "foo()") "被特化时所相对的那些值, 那么看起来" (Code "foo'()") "可以被" (Em "共享")
      ". 为了判定这一点, 必须比较特化时的存储. 注意, 一般而言, 直到特化时才能确定必须比较哪些位置"
      -- "例如, 考虑两个调用" (Code "foo(a)") "和" (Code "foo(&amp;x)") "之间的差异"
      -- "因此在特化期间必须有关于静态对象大小的信息. "
      "实现这一点的一种方法是维护一张表, 记录在特化时分配的所有对象的起始和结束地址.")
   (SSec "11.3.2" "函数和非局部副作用")
   (P "函数式语言的特征是" (Em "引用透明性")
      ", 即以相同的参数对一个函数的两次调用总是产生相同的结果. 众所周知, 由于全局变量和非局部副作用, 这一性质在C中不成立.")
   ((Example "11.4")
    "假定有一个全局的整数栈" (Code "int stack[STACK_SIZE]") "和一个整数栈指针" (Code "sp") "."
    (Side2
     (CodeB "int main(void)
{
    int x;
    push(" $e_1 ");
    push(" $e_2 ");
    x = pop() + pop();
    push(x);
}")
     (CodeB "void push(int v)
{
    stack[++sp] = v;
}
int pop(void)
{
    return stack[sp--];
}"))
    (P "在许多情形下, 栈的内容是动态的, 而栈指针是静态的. 设我们想要特化函数" (Code "push()") "和" (Code "pop()") ".")
    (P "首先注意到, 为了保持副作用的顺序, 函数特化必须是" (Em "深度优先的")
       ". 这意味着一个函数必须在调用之后的语句之前被特化. 在这个例子中, 当遇到动态调用" (Code "push(" $e_1 ")")
       "时, 必须在" (Code "main()") "中剩下的语句之前特化" (Code "push()") ". 因此, " (Code "sp") "会在考虑下一个"
       (Code "push()") "之前被正确地递增. 既然" (Code "sp") "的值现在与第一次调用时不同, "
       (Code "push()") "必须再次特化.")
    (P "然而, 在第三次调用时, 似乎可以直接共享" (Code "push()") "的第一个剩余版本, 因为" (Code "sp")
       "具有和原先相同的值. 但是这么做的话, " (Code "sp")
       "的静态值就不会递增, 这在语义上是错误的. 为了补救, 有必要在共享剩余函数之后" (Em "更新") "静态变量的值."
       (Side2
        (CodeB "int main(void)
{  int x;
   /* sp " (I "= 3") " */
   push_0(" $e_1^ ");
   push_1(" $e_2^ ");
   x = pop_0() + pop_1();
   push_0(x)
   /* sp " (I "= 4") " */
}")
        (CodeB "void push_0(int v)
{ stack[4] = v; }

void push_1(int v)
{ stack[5] = v; }

int pop_0(void)
{ return stack[5]; }

int pop_1(void)
{ return stack[4]; }"))
       "在特化时, 在最后一次调用" (Code "push_0()") "之后, " (Code "sp") "的静态值已被更新为4.")
    (P "当然, 实践中对" (Code "push()") "和" (Code "pop()")
       "的调用会被展开. 此外, 如下一节所述, 表示栈的数组可以被拆分."))
   (P "如果没有在共享一个调用之后更新变量静态值的机制, 那么要么每个动态调用都必须引起函数再次特化 "
      "(或者至少重新执行其静态部分), 随之而来的是不终止的风险; 要么所有非局部副作用都必须挂起.")
   (SSec "11.3.3" "动态控制下的非局部静态副作用")
   (P "上一小节刻画了剩余函数中静态(非局部)副作用的问题. 然而, 副作用甚至可以处于动态控制之下, 如下所示. "
      "情景是, 在一个函数中, 一个非局部变量在一个动态的" (Code "if") (Em "之下") "被赋以静态值. 在特化时, "
      (Code "if") "不能执行, 因而两个分支都被特化. 这意味着最终两个静态赋值都会被求值.")
   ((Example "11.5")
    "设" (Code "global") "被归类为静态的, 并且下面的函数" (Code "foo()") "被特化."
    (Side2
     (CodeB "int global;
int main(...)
{
   global = 0;
   foo(...);
   " $S "
}")
     (CodeB "
int foo(...)
{
   if (" $dyn ") global = 1;
   else global = -1;
   return " $dyn ";
}"))
    "其中" $dyn "代表一个动态表达式. 注意到, 即便" (Code "global") "在" (Code "foo()") "中动态" (Code "if")
    "的每个分支里都被赋以静态值, 其" (Em "具体") "值在调用之后 (在特化时) 是未知的.")
   (P "这被称为" (Em "动态控制") "之下的非局部" (Em "静态副作用")
      ". 问题在于, 处理了一个剩余调用 (即特化了一个函数) 之后, 看似静态的变量变成了动态的. 在特化语句序列"
      (Indent (Code "if (" $e ") " $S_1 " else " $S_2 "; " $S))
      "时, 其中" $e "是动态的, 这个问题的解决办法是将剩余的语句" $S
      "展开到各分支里, 但是这一解决办法在这里不能直接应用, 因为" (Code "if")
      "隐藏在另一个函数里. 要么必须加强特化器的能力以处理这样的情形, 要么必须将动态控制之下的非局部变量归类为动态的.")
   (Hd "挂起动态控制下的副作用")
   (P "直接的解决办法是挂起动态控制之下的所有(非局部)副作用. 这样特化就可以在调用之后照常进行, "
      "因为可能受副作用影响的静态变量在调用之后至多只能取一个值. "
      "读者应该意识到, 堆上分配的数据结构与全局变量属于同一类别, 所以这一策略可能会对特化所得的结果产生重大影响.")
   (P "一个稍加改进的策略是通过插入所谓的" (Em "显化子") " (explicator) " (Cites 85)
      ", 即赋值" (Code "global = 1") ", 将动态控制之下变量的绑定时间从静态变为动态. "
      "然而, 这与将变量单变地划分为静态和动态相冲突, 我们不再进一步探讨这一想法.")
   (Hd "展开具有动态控制下副作用的函数")
   (P "设对于一个包含动态控制下静态副作用的函数的所有调用都被展开. 那么我们可以将调用之后的语句展开到现在显露出来的动态"
      (Code "if") "里, 并将它们相对于受副作用影响的变量的不同值进行特化.")
   ((Example "11.6")
    "重新考虑" (ERef "例子" "11.5") ". 通过将" (Code "foo()") "展开到" (Code "main()")
    "里, 可以生成以下剩余程序:"
    (CodeB "int main(...)
{
   if (" $dyn^ ")  /* global " (I "= 1") " */   " $S^ "
   else       /* global " (I "= -1") " */  " $S^^ "
}")
    "其中附加的撇号表示" (Q "特化的") ". 特别注意, 剩余的语句" $S "已分别相对于" (Code "global") "为1和-1进行了特化.")
   (P "当候选函数是递归的, 并且递归处于动态控制之下时, 展开策略会失败; 而即便递归是静态控制的, 也可能出现终止性问题. "
      "此外, 不加限制的展开可能导致代码大小爆炸, 因为没有函数的共享.")
   (P "在线的函数展开在" (SecRef "11.5") "中讨论.")
   (Hd "通过特化处理动态控制下的静态副作用")
   (P "注意到, 如果特化终止, 那么一个静态变量只能取有限多个值. 一个诱人的想法是将函数调用之后的语句相对于这有限多个"
      (Em "不同") "的值进行特化, 但是不展开函数. 例如, 在贯穿本节的例子里, 我们会将" $S "相对于" (Code "global")
      "为1和-1进行特化. 然后, 我们需要剩余程序中的某种机制, 它在运行时能将控制流引向" $S
      "的正确的特化版本. 注意, 执行哪个特定版本的决定是由被调用函数中的" (Code "return")
      "语句确定的, 这引出了一个简单的想法: 引入一个" (Em "延续") "变量在C中的等价物, 在每个" (Code "return") "之前将其设为一个唯一的值.")
   ((Example "11.7")
    "以下是一个使用了延续变量的剩余程序的例子."
    (Side2
     (CodeB "int endconf; /* " (I "Continuation variable") " */
int main(...)
{
   foo_0(...);
   switch (endconf) {
   case 1: /* global " (I "= 1") " */
       " $S^ "; break;
   case 2: /* global " (I "= -1") " */
       " $S^^ "; break;
   }
}")
     (CodeB "
int foo_0(...)
{
   if (" $dyn^ ")
      endconf = 1; return " $dyn^ ";
   else
      endconf = 2; return " $dyn^ ";
}"))
    "在" (Code "foo()") "的特化版本中, 延续变量" (Code "endconf")
    "在每次返回之前被设为一个唯一的值. 在调用之后, 分支到与实际经过" (Code "foo_0()")
    "的路径相对应的代码. 注意, 这允许剩余函数的共享.")
   (P "更一般地说, 想法是在每个" (Code "return") "之后立即记录非局部静态变量的值. 例如, 在这个例子中, 我们会记录"
      (Code "global") "在返回语句1处为1, 在返回语句2处为-1.")
   (P "然后, 在处理了一个调用之后, 我们将剩余的语句特化于这样得到的存储: "
      "将调用前活跃的存储相对于累积的终结格局 (end-configuration) 进行更新. 例如, " (Code "global")
      "会被更新为1, 因为这是被调用函数返回时它具有的值. 在剩余程序中, 我们在每条" (Code "return")
      "语句之前生成一个对延续变量的赋值, 并在调用之后生成根据延续变量分支到各个特化版本的代码.")
   (P "终结格局也可以用于在共享剩余函数之后更新静态存储 (参见" (SecRef "11.3.1") "). 我们只需略去函数特化即可.")
   (P "与展开策略类似, 这种方法不能处理递归函数. 原因在于, 为了特化一个函数调用, 被调用的函数必须已被完全处理. "
      "此外, 剩余程序中引入了额外的调用开销. 不过, 在大多数情况下, 这一开销会被其他的节省所弥补. "
      "更成问题的是复制在动态控制下受副作用影响的可能巨大的静态数据结构. 出于实用的理由, 可能需要将这样的结构挂起.")
   (Sec "11.4" "数据结构及其绑定时间分离")
   (P "在本节中我们考虑数据结构, 特别是指针的特化. 指针对于C来说是核心的: 它们与数组, 地址运算符"
      (Code "&amp;") "相联系地出现, 而动态分配的内存只能通过指针来引用.")
   (P "主要问题是绑定时间分离. 例如, 考虑一个动态分配列表的程序, 使用" (Code "p = malloc(sizeof(struct Node))")
      ", 其中" (Code "Node") "是一个带有" (Q "next")
      "指针字段的结构体. 如果赋给next字段的所有指针都是静态的, 那么我们可以在特化时分配该列表并使用它. 然而, 设赋值"
      (Code "p->next = " (I "dynamic-value"))
      "出现在程序的后面. 这意味着列表的结构变为动态的, 因而所有分配调用都必须挂起. 如果没有全局分析, 孤立地看"
      (Code "malloc()") "调用是无法确定这一点的. 然而, 绑定时间分析可以在特化之前标记出所有可以求值的分配调用和必须挂起的分配调用.")
   (SSec "11.4.1" "部分静态的数组")
   (P "考虑一个程序, 其中包含一个数组" (Code "a[n+1]") ", 其元素是动态的, 但" (Code "a")
      "的所有下标表达式都是静态的. 那么, 在一些限制之下, 可以将" (Code "a") "拆分为单独的变量"
      (Code "a_0") ", ..., " (Code "a_n") ". 目标是消除下标计算和一次间接访问, 使寄存器分配成为可能, 等等.")
   ((Example "11.8")
    "考虑以下使用栈实现两个数的加法的代码片段."
    (CodeB "stack[++sp] = 2;
stack[++sp] = 3;
sp--;
stack[sp] = stack[sp+1] + stack[sp];")
    (P "常见的情况是, 栈的内容是动态的, 而栈指针本身是静态的. 这意味着栈可以拆分为单独的变量, 如下所示."
       (CodeB "stack_13 = 2;
stack_14 = 3;
stack_13 = stack_14 + stack_13;")
       "在部分求值期间, 对栈指针的所有操作都已执行, 并且栈已被拆分为单独的变量 "
       (Fn "此外, 在另一个后处理阶段应用常量折叠会给出" (&= (&+ $3 $2) $5) ".") "."))
   (P "程序中" (Code "a[" $e "]") "里的" (Em "每个") "下标表达式" $e "都是静态的, 这一点至关重要, 否则"
      (Code "a[" $e "]") "不能被替换为" (Code "a_3") " (假定" $e "求值为3). 不过, 这还不充分. 假定有一个动态指针"
      (Code "p") ". 除非能够确定" (Code "p") "永远不会指向" (Code "a") ", 否则数组不能拆分, 因为表达式"
      (Code "*p") "不能被替换为恰当的变量, 比如说" (Code "a_7") ".")
   (P "接着, 回忆一下, 在C中数组是按引用传递的. 设" (Code "a") "被传递给一个剩余函数" (Code "f")
      ", 并且它被拆分了. 如果在剩余程序中, 它以" (Code "f(a_1,...,a_n)")
      "的形式传递, 那么传递语义就从按引用调用变成了按值调用, 而这一般是不可靠的 "
      (Fn "传递指向变量的指针也不可取, 因为这会增加调用开销.")
      ". 因此, 禁止拆分传递给函数的数组似乎是合理的.")
   (P "是否拆分一个数组的决定依赖于全局信息, 因而很难在特化期间在线作出. "
      "然而, 绑定时间分析可以揭示所需的信息, 并标记出可以安全拆分的数组.")
   (SSec "11.4.2" "结构体特化")
   (P "考虑一个单词计数程序, 它计算输入流中各单词的出现次数 "
      (Fn "见Kernighan和Ritchie, 第6.3节 " (Cites 147) ".") ". 一种自然的数据表示是结构体的数组"
      (CodeB "struct key { char *word; int count; } keytab[NKEYS];"))
   (P "设单词是静态的, 但出现次数是动态的. 如果将" (Code "struct key") "当作单一的实体, "
      (Code "word") "的静态性就会丢失, 因而我们必须将数据结构拆分为两个单独的数组:"
      (CodeB "char *keyword[NKEYS];  int keycount[NKEYS];")
      "以恢复静态信息 " (Fn "回忆一下" (SecRef "4") "流程图" (Code "mix") "中环境的双列表表示.") ".")
   (P "为了避免这一点, 似乎可取的是给结构体中的每个字段赋以各自的绑定时间, 然后将" (Em "结构体类型")
      "特化于静态字段. 对静态字段的引用在部分求值期间求值, 而其他所有引用都挂起到运行时.")
   ((Example "11.9")
    "假定我们采用一个二分搜索例程来查找一个单词在" (Code "keytab") "中的下标."
    (CodeB "struct key { char *word; int count; };
struct key keytab[NKEYS];
/* " (I "Update word with count and return count") " */
int update(char *word, int count)
{
    int n = binsearch(word); /* " (I "Find index of word") " */
    return keytab[n].count = count;
}")
    (P "当将函数" (Code "update()") "特化于一个静态的单词时, 对" (Code "binsearch()")
       "的调用可以完全求值, 因为它只依赖于" (Code "keytab") "中静态的" (Code "word") ". 剩余程序中只出现对动态字段"
       (Code "count") "的引用."
       (CodeB "struct key_word { int count; } keytab[NKEYS];
int update_word(int count)
{ return keytab[13].count = count;  }")))
   (P "后处理可以消除像" (Code "struct { int count; }") "这样的单字段结构体. 另一种策略是将结构体"
      (Em "拆分") "为单独的变量. 然而注意, 对封装了数组的结构体执行在线拆分一般是不可靠的, "
      "因为这可能将参数传递的语义从按值调用变为按引用调用.")
   (SSec "11.4.3" "驯服指针")
   (P "如果一个指针只指向其位置在特化时已知的对象, 那么它被归类为" (Em "静态的") ". 否则, 称指针是" (Em "动态的")
      ". 例如, 如果" (Code "x") "是一个局部变量, 那么" (Code "p = &amp;x") "中的" (Code "p")
      "可以归类为静态的, 即便" (Code "x") "可能是动态的. 令所有动态对象都包含其" (Em "符号地址") ", 例如, "
      (Code "x") "可以包含符号地址 (或运行时地址) " $loc-x ". 考虑以下几行代码的部分求值:"
      (CodeB "int x, *p;
p = &amp;x;   /* " (I "Take address of dynamic x") " */
*p = 2;   /* " (I "Assign constant to x") " */")
      "第一个表达式可以完全求值, 因此" (Code "p") "可以绑定到" (Code "x") "在特化时的地址. 随后, 对"
      (Code "p") "解引用产生符号运行时地址" $loc-x ", 它可以用来如预期那样生成剩余表达式" (Code "x = 2") ".")
   ((Example "11.10")
    "在下面的程序片段中, 指针" (Code "p") "必然要归类为动态的."
    (CodeB "int a[10], *p;
p = &amp;a[" (I "dynamic expression") "]")
    "即便" (Code "a") "在特化期间存在, 这个赋值也不能静态地求值.")
   (P "类似地, 结构体类型的对象包含其符号运行时地址. 例如, 变量" (Code "struct key s") "可以绑定到" $loc-s
      ". 表达式" (Code "s.word") "可以在特化时完全求值, 因为" (Code "word") "是静态的. 在选择子表达式"
      (Code "s.count") "的情况下, 可以从符号地址" $loc-s "和" (Code "count") "生成剩余表达式" (Code "s.count") " "
      (Fn "回忆一下, 部分静态的结构体不是被拆分, 而是被特化.") ".")
   (P "同样的技术也适用于指针. 令静态的" (Code "p") "为指向一个符号地址为" $loc-s1 "的" (Code "struct key")
      "的指针. 表达式" (Code "p->count") "在语义上等价于" (Code "(*p).count") ", 于是可以归约为" (Code "s1.count")
      ". 首先" (Code "*p") "被求值为结构体对象" $loc-s1 ", 然后生成剩余的结构体字段访问表达式.")
   ((Example "11.11")
    "指向非局部对象的指针必须小心对待. 设一个全局指针" (Code "p") "被赋以一个局部动态变量" (Code "x")
    "的地址, 然后调用函数" (Code "foo()") ". 在" (Code "foo()") "中, 对" (Code "p") "的任何解引用都会求值为" $loc-x
    ", 因此" (Code "x") "会出现在" (Code "foo()")
    "的剩余版本中, 这显然是错误的. 当部分静态的变量使用按引用调用传递时, 会出现类似的问题. "
    "因此, 指向本来已不在作用域内的变量的指针必须挂起, 而且必须避免名字冲突.")
   (P "我们已经看到, " (Em "当") "指针已被归类为静态的或动态的之后, 特化是直接的, 只要没有指针能够指向具有不同绑定时间的对象, "
      "并且特化器模拟运行时的内存管理. 真正的问题是" (Em "获得")
      "一个安全的绑定时间分离. 例如, 什么时候一个指针必须因为(可能的)非局部引用而挂起, 什么时候拆分一个数组是安全的 "
      (Fn "回忆一下, 如果一个数组由动态指针寻址, 那么它不能被拆分.") "?")
   (P "考虑一种分析, 它能说出一个指针在程序执行期间可能指向哪些对象. 如果分析说没有动态指针能够指向数组"
      (Code "a") ", 那么该数组可以标记为要拆分的. 类似地, 如果分析说一个指针可能引用一个非局部变量, "
      "那么在需要时这个变量可以归类为动态的. 如果没有关于指针的详细信息, 绑定时间分析就必须保守地假定任何指针都能指向所有对象, "
      "因而大多数指针操作都会被挂起.")
   (SSec "11.4.4" "用静态分配取代动态内存分配")
   (P "在C中, 动态内存分配是直接或间接地通过调用库函数" (Code "malloc()")
      "执行的. 既然特化器必须知道堆的管理, 为简单起见, 我们将假定所有内存分配都是通过一个" (Code "mix") "函数"
      (Code "alloc(" $S ")") "完成的, 其中" $S "是所需结构体的名字 "
      (Fn "这一讨论也适用于基本类型对象和数组对象的动态分配.") ".")
   ((Example "11.12")
    "以下程序动态地分配一个有" (Code "n") "个元素的列表. 设" (Code "key") "和" (Code "next") "字段是静态的, 但"
    (Code "data") "是动态的."
    (CodeB "struct Node { int key, data; struct Node *next; } *p, *list;
/* " (I "Built a list") " */
for (list = p = alloc(Node); n--; )
   { p = p->next = alloc(Node); p->key = n; p->data = ...; }
list = list->next;
/* " (I "Look up the N element") " */
for (p = list; p != NULL &amp;&amp; p->key != N; p = p->next);
printf(\"Key = %d\\n\", p != NULL ? p->data : -1);")
    (P "关键的观察是, 即便" (Code "struct Node") "是一个部分静态的结构体, 最终" (Em "整个")
       "列表都会在特化时被分配和构建. 这允许我们用" (Em "静态") "分配取代" (Em "动态") "分配:"
       (CodeB "struct Node_key { int data; } alloc_0, ..., alloc_n;
alloc_0.data = ...;
...
alloc_n.data = ...;
printf(\"Key = %d\\n\", alloc_N.data);"))
    (P "在特化期间, 列表已被分配, 而在剩余程序中, 各结点以单独的变量出现. 此外, " (Code "struct Node")
       "已被特化于静态字段" (Code "key") "和" (Code "next")
       ". 所有的指针链都已被解析, 所以可以直接引用所要的结点."))
   (P "这一优化的好处是双重的. 对" (Code "alloc()")
      "的昂贵调用被更廉价的静态分配所取代, 并且所有指针间接访问都在特化期间执行.")
   (P "如果一个" (Code "alloc()") "的结果被赋给一个动态指针, 那么该调用被挂起. 例如, 设一个" (Code "next")
      "字段被赋以一个动态指针. 那么整个列表的分配都会被挂起. 这是合理的, 因为此时列表不能在特化时遍历.")
   (SSec "11.4.5" "改进绑定时间的分离")
   (P "如果没有关于指针使用的详细知识, 绑定时间分析就必须实现最保守的假设"
      -- "任何指针都可能指向其类型的所有对象. 例如, 考虑变量声明" (Code "struct key k, l, *p") ". 如果"
      (Code "k") "中的" (Code "word") "字段是动态的, 那么" (Code "l") "中的" (Code "word")
      "字段也必须归类为动态的, 因为" (Code "p") "可能指向这两个变量中的任何一个. 然而, 如果能够揭示" (Code "p")
      "至多只能指向其中之一, 例如" (Code "k") ", 那么" (Code "l") "中的" (Code "word") "可以归类为静态的.")
   (P "正如变量可以由其名字刻画, 堆上分配的对象可以用它所源自的" (Code "alloc()") "来命名.")
   (P "令所有" (Code "alloc()") "调用都带有唯一的标号. 称调用" (Code (_ (Tt "alloc") $l) "(" $S ")")
      "为一个" $S "对象的第" $l "个" (Em "出生地") ". 将此推广, 使得静态分配的变量的出生地是其(唯一的)名字.")
   ((Example "11.13")
    "令" (Pt :p) "表示指针变量" (Code "p") "在程序执行期间" (Em "可能") "指向的对象的集合, 对象由其出生地标识. 我们有: "
    (: (&= (Pt :p) (Pt (Tt "list"))) $supe (setE $0 $1)) ", " (: (Pt :q) $supe (setE $2)) ", "
    (: (Pt (Tt "1.next")) $supe (setE $1)) ","
    (CodeB "list = p = " (_ (Tt "alloc") $0) "(Node);
for (; n--; ) { p = p->next = " (_ (Tt "alloc") $1) "(Node); ...; }
list = list->next;
q = " (_ (Tt "alloc") $2) "(Node);")
    "其中" (Code "1.next") "表示1-对象中的" (Code "next") ".")
   (P "于是, 绑定时间的同余原则可以精化为: 对于所有指针变量" (Code "p") ", " (Pt :p) "中的任何变量都具有相同的绑定时间 "
      (Fn "这类似于闭包分析在高阶部分求值 (" (SecRef "10") ") 中的使用.")
      ". " (SecRef "11.6") "概述了一种将指针分析和绑定时间分析部分地混合在一起的分析.")
   (Sec "11.5" "通过双层执行对C进行部分求值")
   (P "在本节中, 我们借助Core C的双层执行来刻画C的部分求值. 首先我们定义一种" (Em "内核语言")
      "Core C, 并将其扩展为一种具有显式绑定时间分离的" (Em "双层") "Core C语言. 然后我们陈述" (Em "良注解性")
      "的要求, 最后我们呈现特化内核.")
   (P "我们在本节中考虑的C的子集不包括函数指针和联合.")
   ((Fig "11.1" "Core C的抽象句法.")
    (MB (Tab #:attr* '((rowspacing "1em")) "left"
             (list
              (Tab #:attr* '((columnspacing "0.5em")) "left center left"
                   (list (&cm id fid eid) $in (Txt "标识符"))
                   (list lab $in (Txt "标号"))
                   (list const $in (Txt "常量 (int, char, double, ...)"))
                   (list (&cm uop bop) $in (Txt "一元和二元运算符"))
                   (list base $in (Txt "基本类型 (" (Tt "int") ",&nbsp;" (Tt "char") ",&nbsp;" (Tt "double") ", ...)"))))
             (list
              (Grammar
               (list (Nt "CC") $::= (Alt (Nt* "decl") (Nt+ "fundef")) (Txt "Core C"))
               (list (Nt "decl") $::= (Alt (Nt "type") id (Nt "typespec")) (Txt "声明"))
               (list (Nt "type") $::=
                     (Alt base $\| (Nt "type") $tight* $\| (Tt "struct") id $lc0 (Nt+ "decl") $rc0) "")
               (list (Nt "typespec") $::= (Alt $epsilon $\| (Nt "typespec") $lb0 const $rb0) "")
               (list (Nt "fundef") $::=
                     (Alt (Nt "type") fid $lp0 (Nt* "decl") $rp0 $lc0 (Nt* "decl") (Nt+ "stmt") $rc0) (Txt "函数"))
               (list (Nt "stmt") $::= (Alt $lab: (Tt "expr") (Nt "exp")) (Txt "语句"))
               (list "" $\| (Alt $lab: :return (Nt "exp")) "")
               (list "" $\| (Alt $lab: :goto lab) "")
               (list "" $\| (Alt $lab: :if $lp0 (Nt "exp") $rp0 lab lab) "")
               (list "" $\| (Alt $lab: :call id $= fid $lp0 (Nt* "exp") $rp0) "")
               (list (Nt "exp") $::= (Alt (Tt "cst") const $\| (Tt "var") id) (Txt "表达式"))
               (list "" $\| (Alt (Tt "struct") (Nt "exp") (Mo ".") id) "")
               (list "" $\| (Alt (Tt "index") (Nt "exp") $lb0 (Nt "exp") $rb0 $\| (Tt "indr") (Nt "exp")) "")
               (list "" $\| (Alt (Tt "addr") (Nt "exp")) "")
               (list "" $\| (Alt (Tt "unary") uop (Nt "exp") $\| (Tt "binary") (Nt "exp") bop (Nt "exp")) "")
               (list "" $\| (Alt (Tt "ecall") eid $lp0 (Nt* "exp") $rp0 $\| (Tt "alloc") (par0 id)) "")
               (list "" $\| (Alt (Tt "assign") (Nt "exp") $= (Nt "exp")) ""))))))
   (SSec "11.5.1" "Core C内核语言")
   (P "部分求值一种大规模语言的一个好方法是" (Q "句法去糖") ": 将其翻译到一种更小的" (Em "内核语言")
      ", 后者捕获了主体语言的本质构造. Core C的抽象句法展示于" (FigRef "11.1")
      ". 类型名声明, 作用域, 嵌套声明等所有句法事宜, 都假定在从C到Core C的变换期间已得到解决. 显然, "
      "大多数符合Ansi C的程序都可以自动地变换为等价的Core C表示, 甚至还能保持程序的结构.")
   (P "一个Core C程序由可选数目的全局变量声明, 后跟至少一个函数定义构成. 函数既可以声明参数也可以声明局部变量, "
      "但是不可能进一步嵌套作用域. 一个变量可以是基本类型或结构体类型的, 可以是多维数组, 也可以是指针. "
      "Core C的语义正如预期 " (Cites 6) ".")
   (P "一个函数的体是一个带标号语句的序列. 一条语句可以是一个表达式 (" (Code "expr") "), 一个条件跳转 ("
      (Code "if") "), 一个无条件跳转 (" (Code "goto") "), 一个函数返回 (" (Code "return") "), 或者一个函数调用 ("
      (Code "call") "). 与普通的C不同, 对用户定义函数的调用都在语句层次上, 而不在表达式层次上. "
      "这样做是为了将控制流与表达式的求值分离开来. 显然, 将调用" (Q "提升")
      "出表达式可以通过引入新的局部变量自动完成.")
   (P "一个表达式可以是一个常量, 一个变量, 一次结构体或数组的索引, 一次指针解引用, 地址运算符的一次应用, "
      "一元或二元运算符的一次应用, 一次对" (Code "external") "函数的调用, 内存分配调用" (Code "alloc()") ", 或者一次赋值.")
   ((Example "11.14")
    "来自" (ERef "例子" "11.2") "的函数" (Code "power()") "可以表示为如下的Core C程序."
    (CodeB "int power(int base int n)
{
   int pow
   1: expr assign var pow = cst 1
   2: if (var n) 3 6
   3:    expr assign var pow = binary var pow * var base
   4:    expr assign var n = binary var n - cst 1
   5: goto 2
   6: return var pow
}"))
   (SSec "11.5.2" "使绑定时间显式化")
   (P "为了使绑定时间显式化, 我们将Core C语言扩展为一个双层版本, 其中动态构造以下划线注解. 双层Core C的抽象句法刻画于"
      (FigRef "11.2") ".")
   ((Fig "11.2" "双层Core C的抽象句法.")
    (MB (Grammar
         (list (Nt "2CC") $::= (Alt (Nt* "2decl") (Nt+ "2fundef")) (Txt "双层Core C"))
         (list (Nt "2decl") $::= (Alt (Nt "2type") id (Nt "2typespec") $\| (Rm "decl")) (Txt "双层声明"))
         (list (Nt "2type") $::=
               (Alt (Uline base) $\| (Nt "2type") (Uline $tight*) $\| (UTt "struct") id $lc0 (Nt+ "2decl") $rc0) "")
         (list "" $\| (Rm "type") "")
         (list (Nt "2typespec") $::=
               (Alt (Nt "2typespec") (Uline $lb0) const (Uline $rb0) $\| (Rm "typespec")) "")
         (list (Nt "2fundef") $::=
               (Alt (Nt "2type") fid $lp0 (Nt* "2decl") $rp0 $lc0 (Nt* "2decl") (Nt+ "2stmt") $rc0) (Txt "双层函数"))
         (list (Nt "2stmt") $::= (Nt "stmt") (Txt "双层语句"))
         (list "" $\| (Alt $lab: (UTt "expr") (Nt "2exp")) "")
         (list "" $\| (Alt $lab: (UTt "return") (Nt "2exp")) "")
         (list "" $\| (Alt $lab: (UTt "goto") lab) "")
         (list "" $\| (Alt $lab: (UTt "if") $lp0 (Nt "2exp") $rp0 lab lab) "")
         (list "" $\| (Alt $lab: (UTt "call") id $= fid $lp0 (Nt* "2exp") $rp0) "")
         (list (Nt "2exp") $::= (Alt (Nt "exp") $\| :lift (Nt "exp")) (Txt "双层表达式"))
         (list "" $\| (Alt (UTt "struct") (Nt "2exp") (Mo ".") id) "")
         (list "" $\| (Alt (UTt "index") (Nt "2exp") $lb0 (Nt "2exp") $rb0 $\| (UTt "indr") (Nt "2exp")) "")
         (list "" $\| (Alt (UTt "addr") (Nt "2exp")) "")
         (list "" $\| (Alt (UTt "unary") uop (Nt "2exp") $\| (UTt "binary") (Nt "2exp") bop (Nt "2exp")) "")
         (list "" $\| (Alt (UTt "ecall") eid $lp0 (Nt* "2exp") $rp0 $\| (UTt "alloc") (par0 id)) "")
         (list "" $\| (Alt (UTt "assign") (Nt "2exp") $= (Nt "2exp")) ""))))
   (P "Core C的句法中已加入了语句和表达式的带下划线版本. 直觉上, 在双层语言中, "
      "不带下划线的构造的语义是标准语义, 而带下划线的构造的含义是" (Q "生成代码") ".")
   (P "设给定一个双层Core C程序. " (Code "assign") "以正常的方式求值, 而对于" (Code (U "assign"))
      "则生成一个剩余赋值, 其中两个子表达式都已被归约.")
   (P "运算符" (Code "lift") "已加入到双层表达式的集合里. 其目的是指示出现在动态上下文里的静态值. "
      "其双层含义是: 对表达式求值, 并生成一个剩余常量. 没有带下划线的" (Code "var")
      ", 因为所有动态变量都应当绑定到其符号地址, 因而可以求值.")
   ((Example "11.15")
    "来自" (ERef "例子" "11.14") "的函数" (Code "power()") "的Core C版本在下面以双层版本给出."
    (CodeB "int power(" (U "int") " base int n)
{
    " (U "int") " pow
    1: " (U "expr") " " (U "assign") " var pow = " (U "lift") " cst 1
    2: if (var n) 3 6
    3:     " (U "expr") " " (U "assign") " var pow = " (U "binary") " var pow * var base
    4:     expr assign var n = binary var n - cst 1
    5: goto 2
    6: " (U "return") " pow
}")
    "注意, 第一条语句中插入了一个" (Code "lift") ", 因为静态常量1出现在动态上下文里.")
   (P "跳转的含义是在目标标号处继续(双层)程序执行. " (Code (U "goto"))
      "的含义是生成一个剩余的goto, 并将目标语句特化于静态变量的当前值. " (Code "call")
      "语句的含义是执行函数 (它必须是完全静态的), 而" (Code (U "call")) "的含义是特化该调用.")
   (P "为了指示函数调用所要的处理方式, 双层语言还进一步扩展以形式:"
      (Indent (Code (U "rcall")) "和" (Code (U "ucall")) ".")
      "在前一种情况下, 函数在这样的假设下被特化, 即被调用函数中" (Em "没有") "动态控制之下的静态副作用 (参见"
      (SecRef "11.3") ") " (Fn "这是" (Em "良注解性") "要求的一个例子, 下一小节将讨论它.") ". 形式"
      (Code (U "ucall")) "指示函数要被展开.")
   (SSec "11.5.3" "良注解的双层Core C")
   (P "并非所有的双层Core C程序都能很好地特化. 不可或缺的同余要求, 即静态计算必须独立于动态值, "
      "并未被双层语言的纯句法定义所捕获. 满足这一原则的程序称为" (Em "良注解的")
      ". 我们需要一集规则, 使得如果一个程序满足它们, 那么特化期间不会出现绑定时间错误.")
   (P "绑定时间可以看作双层语言中的类型. 例如, 常量具有静态类型" $S ", 依赖于动态值的表达式具有动态类型" $D
      ". 这可以借助一个" (Em "双层绑定时间") "类型系统来形式化. 绑定时间类型 (BTT) " $T:script "由以下文法归纳地给出:"
      (MB (split2 (&::= $T:script $S) $\| $D $\| (&c* $T:script $..c $T:script) $\| (Ptr $T:script)))
      "其中" $S "和" $D "是" (Em "基本类型") ". 构造子" $c* "描述结构体类型的值的各分量. 例如, "
      (Code "struct { int x, y; }") "可以被赋以绑定时间" (&c* $S $D) ", 意即" (Code "x") "是静态的, 而" (Code "y")
      "是动态的. 最后, 星号构造子" (Ptr $T) "表示一个指向绑定时间为" $T "的对象的" (Em "静态") "指针.")
   ((Example "11.16")
    "考虑" (SecRef "11.4") "中定义的" (Code "struct Node") ", 并设" (Code "key") "和" (Code "next") "是静态字段, 而"
    (Code "data") "是动态的. 因此类型" $T_Node "为"
    (MB (&= $T_Node (&c* $S $D (Ptr $T_Node))))
    "其中的递归定义是由于" (Code "struct Node") "是递归定义的. 形式上, 我们必须给双层类型系统加入一个不动点算子" $mu ", 定义为"
    (&= (: $mu $T (Mo ".") $T:script) (: $T:script (bra0 (: $mu $T (Mo ".") $T:script (Mo "/") $T))))
    ", 但是为简单起见略去了.")
   ((Fig "11.3" "双层表达式的良注解性规则.")
    (MB (Tab #:attr* '((columnspacing "3em") (rowspacing "1em")) "left left"
             (list (Ty: (s4 (Tt "cst") $c) $S) "")
             (list (Ty: (s4 (Tt "var") $v) (app $tau $v))
                   (Infer (Ty: $e $S) (Ty: (s4 :lift $e) $D)))
             (list (Infer (Ty: $e_1 (&c* $T_1 $..c $T_n)) (Ty: (s4 (Tt "struct") (: $e_1 (Mo ".") $i)) $T_i))
                   (Infer (Ty: $e_1 $D) (Ty: (s4 (UTt "struct") (: $e_1 (Mo ".") $i)) $D)))
             (list (Infer (Ty: $e_1 (Ptr $T)) (Ty: $e_2 $S) (Ty: (s4 (Tt "index") (: $e_1 (bra0 $e_2))) $T))
                   (Infer (Ty: $e_1 $D) (Ty: $e_2 $D) (Ty: (s4 (UTt "index") (: $e_1 (bra0 $e_2))) $D)))
             (list (Infer (Ty: $e (Ptr $T)) (Ty: (s4 (Tt "indr") $e) $T))
                   (Infer (Ty: $e $D) (Ty: (s4 (UTt "indr") $e) $D)))
             (list (Infer (Ty: $e $T) (: $T $!= $D) (Ty: (s4 (Tt "addr") $e) (Ptr $T)))
                   (Infer (Ty: $e $D) (Ty: (s4 (UTt "addr") $e) $D)))
             (list (Infer (Ty: $e_1 $T_1) (&= (app $O:script $op) (&-> (par0 $T_1) $T))
                         (Ty: (s4 (Tt "unary") $op $e_1) $T))
                   (Infer (Ty: $e_1 $D) (Ty: (s4 (UTt "unary") $op $e_1) $D)))
             (list (Infer (Ty: $e_i $T_i) (&= (app $O:script $op) (&-> (tu0 $T_1 $T_2) $T))
                         (Ty: (s4 (Tt "binary") $e_1 $op $e_2) $T))
                   (Infer (Ty: $e_1 $D) (Ty: $e_2 $D) (Ty: (s4 (UTt "binary") $e_1 $op $e_2) $D)))
             (list (Infer (Ty: $e_i $T_i) (&= (app $O:script $f) (&-> (tu0 $T_1 $..h $T_n) $T))
                         (Ty: (s4 (Tt "ecall") (appl $f $e_1 $..h $e_n)) $T))
                   (Infer (Ty: $e_i $D) (Ty: (s4 (UTt "ecall") (appl $f $e_1 $..h $e_n)) $D)))
             (list (Ty: (Tt "alloc(S)") (Ptr (Ty $S)))
                   (Ty: (UTt "alloc(S)") $D))
             (list (Infer (Ty: $e_1 $T) (Ty: $e_2 $T) (: $T $!= $D) (Ty: (s4 (Tt "assign") (&= $e_1 $e_2)) $T))
                   (Infer (Ty: $e_1 $D) (Ty: $e_2 $D) (Ty: (s4 (UTt "assign") (&= $e_1 $e_2)) $D))))))
   (P "{译注: 原文" (FigRef "11.3") "右列" (Code (U "unary")) "规则的结论中漏掉了运算符" $op ".}")
   (P "令" (&: $tau (&-> (Rm "Id") $BTT)) "为一个类型指派, 它将标识符映射到绑定时间类型. 例如, 对于函数"
      (Code "power()") ", " (&= (app $tau (Tt "base")) $D) ". 此外, 令"
      (&: $O:script (&-> (Rm "OId") (^ $BTT (Mo "*")) $BTT))
      "将运算符和外部函数映射到其静态绑定时间类型. 例如, " (Q "+") "将静态的基本值映射到静态的基本值: "
      (&= (app $O:script (Mi "+")) (&-> (tu0 $S $S) $S)) ".")
   (P "设" $e "是一个双层表达式, 并且" $e "中的所有标识符都在" $tau "的定义域中. 那么" $e "是" (Em "良注解的")
      ", 当且仅当存在绑定时间类型" $T "使得" (Ty: $e $T) ", 其中关系" $vdash "定义于" (FigRef "11.3") ".")
   (P "常量是静态的, 而变量的绑定时间类型由环境" $tau "给出. 运算符" (Code "lift")
      "将一个静态的基本值转换为一个动态常量 " (Fn "注意, 结构体类型或指针类型的值不允许被提升.") ".")
   (P "在对动态结构体的任何索引中, 子表达式必须是动态的. 否则, 结果的类型由相应的字段给出. "
      "如果一个索引表达式的左表达式具有静态指针类型, 并且下标表达式是静态的, 那么该索引表达式是静态的. "
      "否则, 两个子表达式都必须是动态的, 并且索引被挂起. 在解引用运算符的情况下, "
      "要使应用不带下划线, 子表达式必须具有静态指针类型.")
   (P "一元和二元运算符以及外部函数的应用的各情形都是类似的. 要么参数如类型指派给出的那样是静态的, "
      "要么所有参数都是动态的, 并且应用被挂起. 调用" (Code "alloc")
      "返回一个静态指针, 而如果两个子表达式都是非动态的, 那么赋值不带下划线.")
   (P "关于结构体的规则比前面各节所假定的更为宽松. 回忆一下, 我们不想拆分结构体, 而是想特化其静态字段. "
      "因此, 我们可以额外要求任何相关字段为非静态的结构体表达式都带下划线.")
   (P "给定了表达式的良注解性的定义, 就可以定义语句的良注解性. 例如, 如果测试表达式是静态的, 那么一个"
      (Code "if") "是静态的. 如果一个函数定义不包含动态语句, 那么它是静态的. 在一个动态函数中, 每个" (Code "return")
      "都必须是动态的, 因为剩余函数应当在运行时" -- "而非特化时" -- "返回一个值. "
      "最后一步是施加关于递归函数和非局部副作用的处理的条件: 例如, 使所有对非局部变量的赋值都是动态的 " (Cites 6 10)
      ". 为此, 指针分析的输出对于检测一个函数是否可能引用非局部变量, 以及" -- "在肯定的情况下"
      -- "可能引用哪些非局部变量, 是有用的.")
   (SSec "11.5.4" "Core C的双层执行")
   (P "在本节中我们呈现一个双层Core C特化器的核心. 它由两部分构成: 语句的双层执行, 以及外围的用于程序点的多变特化的内核.")
   (Hd "语句的双层执行")
   (P "令参数, 局部变量和全局变量的值分别由三个单独的数组" (Code "pstore") ", " (Code "lstore") "和" (Code "gstore")
      "表示. 堆由数组" (Code "heap") "表示, 由" (Code "alloc()") "管理.")
   (P "程序表示假定是通过外部函数封装的. 一个例子是" (Code "stmt_kind()")
      ", 它返回一个函数中某条特定语句的标签. 整个程序由变量" (Code "pgm") "表示.")
   (P "剩余代码由诸如" (Code "gen_()") "这样的外部库函数生成, 它将一条语句添加到当前正在制作的剩余函数中.")
   (P "双层语句的双层执行在" (FigRef "11.4") "中给出. 变量" (Code "pp") "是当前程序点, 而" (Code "func")
      "是当前的函数下标. 给定一条语句的标号, 直到下一条动态控制语句 (" (Code (U "goto")) ", " (Code (U "if")) ", "
      (Code (U "call")) ", " (Code (U "return")) ") 为止的所有后续语句都被特化.")
   (P "函数" (Code "eval()") "对表达式求值, 产生一个值, 而函数" (Code "reduce()") "对表达式进行归约, 给出一个剩余表达式 "
      (Fn "我们假定存在适合于表示表达式和值的数据类型.") ".")
   ((Fig "11.4" "语句的双层执行.")
    (CodeB "while (pp != HALT)                            /* " (I "Two-level execution of statements/") " */
    switch (stmt_kind(func,pp,pgm))
    {
    case EXPR:                                /* " (I "Static expression") " */
       eval(" (I "exp") ", pstore, lstore, gstore);
       pp += 1; break;
    case _EXPR_:                              /* " (I "Dynamic expression") " */
       gen_expr(reduce(" (I "exp") ", pstore, lstore, gstore));
       pp += 1; break;
    case GOTO:                                /* " (I "Static jump") " */
       pp = " (I "target-label") "; break;
    case _GOTO_:                              /* " (I "Dynamic jump") " */
       lab = seenB4(" (I "target-label") ", pstore, lstore, gstore);
       if (!lab) lab = insert_pending(" (I "target-label") ", pstore, lstore, gstore);
       gen_goto(lab);
       pp = HALT; break;
    case IF:                                  /* " (I "Static conditional") " */
       if (eval(" (I "test-exp") ", pstore, lstore, gstore)) pp = " (I "then-lab") ";
       else pp = " (I "else-lab") ";
       break;
    case _IF_:                                /* " (I "Dynamic conditional") " */
       lab1 = seenB4(" (I "then-lab") ", pstore, lstore, gstore);
       if (!lab1) lab1 = insert_pending(" (I "then-lab") ", pstore, lstore, gstore);
       lab2 = seenB4(" (I "else-lab") ", pstore, lstore, gstore);
       if (!lab2) lab2 = insert_pending(" (I "else-lab") ", pstore, lstore, gstore);
       gen_if(reduce(" (I "test-exp") ", pstore, lstore, gstore), lab1, lab2);
       pp = HALT; break;
    case CALL:                                /* " (I "Static function call") " */
       store = eval_param(" (I "parameters") ", pstore, lstore, gstore);
       *eval_lexp(" (I "var") ", pstore, lstore, gstore) = exec_func(" (I "fun") ", store);
       pp += 1; break;
    case _CALL_:                              /* " (I "Residual call: specialize") " */
       store = eval_param(" (I "parameters") ", pstore, lstore, gstore);
       if (!(lab = seen_call(" (I "fun") ", store, gstore)))
           { code_new_fun(); spec_func(" (I "fun") ",store); code_restore_fun(); }
       gen_call(" (I "var") ", " (I "fun") ", store);
       for (n = 0; n &lt; # " (I "endconfigurations") "; n++) {
            update(" (I "n'th endconf") ", pstore, lstore, gstore);
            insert_pending(pp+1, pstore, lstore, gstore);
         }
       gen_callbranch();
       pp = HALT; break;
    case _RCALL_:                             /* " (I "Recursive residual call: specialize") " */
       store = eval_param(" (I "parameters") ", pstore, lstore, gstore);
       if (!(lab = seen_call(" (I "fun") ", store, gstore)))
           { code_new_fun(); spec_func(" (I "fun") ", store); code_restore_fun(); }
       update(" (I "end-conf") ", pstore, lstore, gstore);
       gen_call(" (I "var") ", " (I "fun") ", store);
       pp += 1; break;
    case _UCALL_:                             /* " (I "Residual call: unfold") " */
       store = eval_param(" (I "parameters") ", pstore, lstore, gstore);
       gen_param_assign(store);
       spec_func(" (I "fun") ", store);
       pp = HALT; break;
    case _RETURN_:                            /* " (I "Dynamic return") " */
       n = gen_endconf_assign();
       gen_return(reduce(" (I "exp") ", pstore, lstore, gstore));
       save_endconf(n, func, pstore, gstore);
       pp = HALT;

    }"))
   (P "静态表达式被求值, 动态表达式被归约.")
   (P "在动态" (Code "goto") "的情况下, 目标程序点被特化. 如果它尚未相对于静态变量的当前值特化过, 就将它插入到一个待处理列表中 ("
      (Code "insert_pending()") "). 最后生成一个到剩余目标点的剩余跳转.")
   (P "动态" (Code "if") "以类似的方式处理. 检查两个分支以确定它们之前是否已特化过, 并将一个剩余的" (Code "if")
      "添加到剩余代码中.")
   (P "考虑函数特化. 首先检查该函数是否已相对于这些静态值特化过. 如果是, 就共享剩余函数, 否则通过对" (Code "spec_func")
      " {译注: 原文此处写作" (Code "spec_fun") ", 与" (FigRef "11.4") "和" (FigRef "11.5") "不一致.} "
      "(定义于下文) 的递归调用将其特化. 接着生成终结格局分支 (" (Code "gen_callbranch()")
      "), 并将后续程序点插入到待处理列表中, 以相对于每个静态存储进行特化, 这些静态存储是根据保存的终结格局进行更新 ("
      (Code "update()") ") 得到的.")
   (P "为了生成一个对应于被调用函数的新剩余函数, 使用了库函数" (Code "code_new_fun()") ". 这使得" (Code "gen(_)")
      "的输出被累积起来. 当该函数已被特化后, 通过调用" (Code "code_restore_fun()") "使代码生成过程返回到先前的函数.")
   (P "在线的函数展开可以按以下方式完成. 首先, 制作将动态实际参数赋给形式参数的赋值 (" (Code "gen_param_assign()")
      "). 接着, 特化被调用的函数, 但是使得剩余语句被添加到当前函数中. 通过将被调用函数中的" (Code "return")
      "当作到调用之后语句的" (Code (U "goto")) "来处理, 剩余的语句会得到相应的特化. 不过在实践中, "
      "这一过程更为复杂, 因为必须小心避免名字冲突, 并且必须更新静态存储以应对副作用.")
   (P "在" (Code (U "return")) "的情况下, 表达式被归约, 并制作一个剩余的" (Code "return")
      ". 此外, 静态变量的值作为剩余函数的一部分被保存 (" (Code "save_endconf()") ").")
   (Hd "待处理循环")
   (P "驱动多变特化的待处理循环概述于" (FigRef "11.5")
      ". 它以要特化的函数的下标和参数存储作为参数. 然后, 它为局部变量分配存储空间, "
      "并通过将第一个程序点插入到待处理列表中来初始化特化.")
   (P "令" (ang0 (&cm $p $s)) "为待处理列表中的一个特化点, 其中" $p "是一个程序点, " $s "是静态存储的一份副本. 为了将" $p
      "相对于" $s "特化, " (Code "pp") "被初始化为" $p ", 并根据" $s "恢复静态变量的值 (" (Code "pending_restore()")
      "). 最后, 将该特化点标记为" (Q "已处理") " (" (Code "pending_processed()")
      "), 使得以后对同一程序点的特化能够共享.")
   (P "实际的特化由双层执行完成 (见" (FigRef "11.4") "). 这一过程不断重复, 直到所有待处理的特化点都已被处理, 即直到待处理列表为空.")
   ((Fig "11.5" "函数特化.")
    (CodeB "Value *gstore;                             /* " (I "Global store") " */
Value heap[HEAP]                           /* " (I "Heap") " */

int spec_func(int func, Value *store)
{
    int pp;                                /* " (I "Program point") " */
    Value *store;                          /* " (I "Store for actual parameters") " */
                                           /* " (I "Initialize") " */
    lstore = alloc_store(func);
    pending_insert(1, pstore, lstore, gstore);
                                           /* " (I "Specialize all reachable program points") " */
    while (!pending_empty())
       {                                   /* " (I "Restore configuration according to pending") " */
           pending_restore(pstore, lstore, gstore);
           pp = pending_pp();
           pending_processed(pp);
                                           /* " (I "Two-level execution") " */
           &lang;" (FigRef "11.4") "&rang;
       }
    return " (I "function index") ";
}"))
   (P "{译注: 原文" (FigRef "11.5") "中局部变量" (Code "store") "与参数重名, 而" (Code "pstore") "和" (Code "lstore")
      "没有声明; 参数当为" (Code "pstore") ", 局部变量当为" (Code "lstore") ".}")
   (Sec "11.6" "绑定时间的分离")
   (P "在本节中我们简要地考虑C的绑定时间分析, 重点在于基本原理而非细节 " (Cites 10)
      ". 由于C的语义以及复杂的良注解性条件, 这一分析比(例如)lambda演算的分析要复杂得多, "
      "但尽管如此, 仍可以采用同样的基本原理. 该分析由三个主要步骤构成:"
      (Ol (Li "调用图分析: 找出(可能)递归的函数.")
          (Li "指针分析: 近似指针的使用.")
          (Li "绑定时间分析: 计算所有变量, 表达式, 语句和函数的绑定时间.")))
   (SSec "11.6.1" "调用图分析")
   (P "调用图分析的目的是以" (Code "rcall")
      "注解对可能递归的函数的调用. 为了挂起剩余递归函数中的非局部副作用, 需要这一信息. 该分析可以实现为一个不动点分析.")
   (P "该分析为每个函数记录它直接或间接地调用了哪些其他函数. 最初, 描述是空的. 在每次迭代中, "
      "根据调用更新描述, 直到达到一个不动点 " (Cites 4) ". 显然, 该分析会终止, 因为只有有限多个函数.")
   (SSec "11.6.2" "指针分析")
   (P "指针分析的目的是为每个指针变量近似其" (Em "可能") "指向的对象的集合, 正如" (SecRef "11.4") "中所引入的那样.")
   (P "指针分析可以实现为程序上的一个抽象解释, 其中(指针)变量被映射到一个对象标识符的集合 " (Cites 121)
      ". 在每次迭代中, 抽象存储根据赋值进行更新, 例如在" (Code "p = &amp;x") "的情况下, "
      (Q (Code "x")) "被包括到" (Code "p") "的映射里. 如此重复, 直到达到一个不动点.")
   (SSec "11.6.3" "绑定时间分析")
   (P "绑定时间分析可以使用" (SecRef "8") "的想法来实现, 在那里, lambda演算的类型推断规则被变换为一个约束集, 随后对其求解.")
   (P "分析分三个阶段进行. 最初, 收集一个约束的集合. 这些约束捕获了" (FigRef "11.3")
      "中陈述的要求, 以及因处理具有非局部副作用的递归函数而施加的额外条件. "
      "接着, 通过穷尽地应用若干重写步骤来规范化约束. 最后, 找出规范化的约束集的一个解. "
      "输出是一个程序, 其中每个表达式都被映射到其绑定时间.")
   (P "我们引入绑定时间类型之间的五种句法约束:"
      (MB (split4 (&= $T_1 $T_2) (&preceq $T_1 $T_2) (&sqsube (Ptr $T_1) $T_2)
                   (&sqsube (&c* $T_1 $..c $T_n) $T) (&trile $T_1 $T_2) (&tri $T_1 $T_2)))
      "它们定义如下. " (Q $prec) "表示提升: " (&prec $S $D) ". " (Q $sqsub) "表示动态数组的拆分: "
      (&sqsub (Ptr $D) $D) ". 此外, 它捕获了完全动态的结构体: " (&sqsub (&c* $D $..c $D) $D) ". " (Q $tril)
      "用于表达运算符的绑定时间. 其定义由此给出: " (&trile $T_1 $T_2) "当且仅当" (&= $T_1 $T_2) "或" (&= $T_2 $D)
      ". 最后一种约束" (Q $tri) "引入了一种依赖: 给定" (&tri $T_1 $T_2) ", 如果" (&= $T_1 $D) ", 那么" (&= $T_2 $D) ".")
   (P "一个表达式" $e "的约束在" (FigRef "11.6") "中归纳地定义.")
   ((Fig "11.6" "表达式的约束.")
    (MB (Cases (&= (Cexp $e) (Txt "case&nbsp;" $e "&nbsp;of"))
               (list (Case (Tt "cst") $c) (setE (&= $S $T_e)))
               (list (Case (Tt "var") $v) (setE (&= $T_v $T_e)))
               (list (Case (Tt "struct") (: $e_1 (Mo ".") $i))
                     (&union (setE (&sqsube (&c* $T_1 $..c $T_e $..c $T_n) $T_e1)) (Cexp $e_1)))
               (list (Case (Tt "index") (: $e_1 (bra0 $e_2)))
                     (&union (setE (&sqsube (Ptr $T_e) $T_e1) (&tri $T_e2 $T_e1)) (Cexp $e_i)))
               (list (Case (Tt "indr") $e_1)
                     (&union (setE (&sqsube (Ptr $T_e) $T_e1)) (Cexp $e_1)))
               (list (Case (Tt "addr") $e_1)
                     (&union (setE (&sqsube (Ptr $T_e1) $T_e) (&tri $T_e1 $T_e)) (Cexp $e_1)))
               (list (Case (Tt "unary") $op $e_1)
                     (&union (setE (&trile (Ty (_ $op $1)) ~T_e1) (&preceq $T_e1 ~T_e1) (&tri ~T_e1 $T_e)
                                   (&trile $T_op $T_e) (&tri $T_e ~T_e1))
                             (Cexp $e_1)))
               (list (Case (Tt "binary") $e_1 $op $e_2)
                     (&union (setE (&trile (Ty (_ $op $i)) ~T_ei) (&preceq $T_ei ~T_ei) (&tri ~T_ei $T_e)
                                   (&trile $T_op $T_e) (&tri $T_e ~T_ei))
                             (Cexp $e_i)))
               (list (Case (Tt "ecall") (appl $f $e_1 $..h $e_n))
                     (&union (setE (&trile (Ty (_ $f $i)) ~T_ei) (&preceq $T_ei ~T_ei) (&tri ~T_ei $T_e)
                                   (&trile $T_f $T_e) (&tri $T_e ~T_ei))
                             (Cexp $e_i)))
               (list (Case (Tt "alloc(S)")) (setE (&sqsube (Ptr (Ty $s)) $T_e)))
               (list (Case (Tt "assign") (&= $e_1 $e_2))
                     (&union (setE (&= $T_e $T_e1) (&preceq $T_e2 $T_e1)) (Cexp $e_i))))))
   (P "这些约束捕获了表达式自身与其子表达式之间的依赖. 给每个变量, 表达式结点, 语句结点和函数都赋以一个唯一的类型变量 "
      (Fn "与lambda演算的分析 (" (SecRef "8") ") 相反, 我们只给每个表达式" $e "赋以一个变量" $T_e
          ". 作为替代, 我们在需要时引入一个" (Q "提升的") "变量" ~T_e ".") ".")
   (P "常量" $e "是静态的, 由约束" (&= $T_e $S) "捕获. 变量引用" $e "的绑定时间由每个变量" $v "的唯一的类型变量给出, 因此"
      (&= $T_e $T_v) ".")
   (P "考虑索引表达式" (Code $e_1 "[" $e_2 "]")
      "的双层类型指派. 要么左表达式是一个静态指针并且下标是静态的, 要么两个子表达式都是动态的. 这包含在约束"
      (&sqsube (Ptr $T_e) $T_e1) "中, 而约束" (&tri $T_e2 $T_e1) "确保如果" $e_2 "是动态的, 那么" $e_1 "也是.")
   (P "为一元, 二元和外部函数的应用生成的约束是类似的. 考虑" (Code "ecall")
      "的情形. 在类型规则中定义了要么参数全是静态的, 要么参数全是动态的. 在后一种情况下, 可能希望插入一个"
      (Code "lift") ", 以避免迫使一个静态计算成为动态的. 我们引入" $n "个" (Q "提升的") "变量" ~T_ei
      ", 对应于可能被提升的参数. 它们受到被调用函数的静态绑定时间类型的约束, " (&trile (Ty (_ $f $i)) ~T_ei)
      ", 参见良注解性规则中映射" $O:script "的使用. 接着, 通过提升约束" (&preceq $T_ei ~T_ei)
      "捕获实际参数可以被提升这一事实. 最后, 加入依赖约束以确保如果一个参数是动态的, 那么应用被挂起.")
   (P "在赋值的情形中, 如果左表达式是动态的, 那么静态的右表达式可以被提升, 这由" (&preceq $T_e2 $T_e1) "捕获.")
   (P "语句的约束在" (FigRef "11.7") "中给出. 对于所有语句, 都建立了函数的绑定时间" $T_f
      "与该语句之间的一个依赖. 这是为了保证如果一个函数包含动态语句, 那么它会成为剩余的.")
   ((Fig "11.7" "语句的约束.")
    (MB (Cases (&= (app $Cstmt $s) (Txt "case&nbsp;" $s "&nbsp;of"))
               (list (Case (Tt "expr") $e) (&union (setE (&tri $T_e $T_f)) (Cexp $e)))
               (list (Case :goto $m) (: $lc0 (Mspace #:attr* '((width "0.3em"))) $rc0))
               (list (Case :if (par0 $e) $m $n) (&union (setE (&tri $T_e $T_f)) (Cexp $e)))
               (list (Case :return $e)
                     (&union (setE (&preceq $T_e ~T_e) (&tri ~T_e $T_f) (&trile (Ty (_ $f $s)) ~T_e) (&tri $T_f ~T_e))
                             (Cexp $e)))
               (list (Case :call (&= $x (appl $f^ $e_1 $..h $e_n)))
                     (&union (setE (&preceq $T_ei (Ty $f_i^)) (&= (Ty $f^) (Ty $x)) (&tri (Ty $x) $T_f))
                             (Cexp $x) (: (_ $Union $i) (Cexp $e_i)))))))
   (P "使用由调用图分析和指针分析收集的信息, 可以加入额外的约束, 以确保例如递归函数中非局部副作用的挂起. "
      "例如, 如果在一个递归函数中指针" (Code "p") "被设为指向一个全局变量" (Code "v") ", 那么必须加入约束" (&= $T_v $D) ".")
   (P "给定一个约束的多重集, 寻找其解. 一个解是一个将类型变量映射到绑定时间类型的替换, 它满足所有约束 ("
      (SecRef "8") ") " (Cites 10) ". 由此很容易导出一个良注解的双层程序.")
   (Sec "11.7" "自应用, 类型和双重编码")
   (P "到目前为止, 我们还没有考虑自应用. 与之前研究的语言相反, C具有有类型的数据结构, 而这会干扰自应用.")
   (P "部分求值器是一个通用程序, 期望它能作用于接受各种输入 (例如整数和字符) 的程序. 为了满足这一点, 有必要将静态输入"
      (Em "编码") "为单一的统一数据类型Value. 在C中, Value可以是一个巨大的结构体, 具有int, char, double等字段. 令记号"
      (Enc :d "t") "表示数据" $d " (具有某种类型) 在类型为" $t "的数据结构中的一个未指明的表示. 于是, "
      (Code "mix") "的恰当的外延类型 (为简单起见忽略注解) 可以写成如下形式:"
      (MB (&= (appl (den :mix $C) (Pgm :p) (Value :s)) (Pgm (_ :p :s))))
      "其中结果是剩余程序的一个表示, 而下标指明所用的语言.")
   (P "考虑自应用" (appl (den :mix $C) :mix :int) ", 其中" (Code "int") "是一个解释器. 作为" (Code "mix")
      "的输入, " (Code "int") "当然必须编码为程序表示" (Pgm :int) ". 和运行中的" (Code "mix")
      "的任何程序输入一样, 这必须编码到Value类型里. 结果可能是一个巨大的数据结构, 它会减慢自应用并引起内存问题.")
   (P "这也可见于二村投影, 它们可以重述如下."
      (MB (Tab #:attr* '((columnspacing "1em 0.4em 0.4em") (rowspacing "0.8em")) "left left center left"
               (list (Txt "1. 二村投影") (appl (den :mix $C) (Pgm :int) (Value (Pgm :p))) $= (Pgm :target))
               (list (Txt "2. 二村投影") (appl (den :mix $C) (Pgm :mix) (Value (Pgm :int))) $= (Pgm :compiler))
               (list (Txt "3. 二村投影") (appl (den :mix $C) (Pgm :mix) (Value (Pgm :mix))) $= (Pgm :cogen)))))
   (P "注意" (Code "mix")
      "的第二个参数的双重编码, 尤其是程序的推测性的双重编码. 为了克服这个问题, 可以将程序表示的类型作为一种新的基本类型加入. "
      "由此可以消除一层编码, 这一技术在别处也有使用 " (Cites 6 69 169) ".")
   (Sec "11.8" "C-mix: 一个C程序的部分求值器")
   (P "C-mix是一个基于本章所描述的技术的可自应用部分求值器 " (Cites 6 9 10)
      ". 它可以处理Ansi C编程语言的一个相当大的子集, 并且是全自动的. 在本节中我们报告一些基准测试. "
      (SecRef "11.5") "中描述的特化内核占500行代码. 包括库函数在内的整个特化器由大约2500行C代码构成.")
   (SSec "11.8.1" "基准测试")
   (P "所有实验都在具有64M内存的Sun Sparc II工作站上运行. 没有观察到异常大的内存使用. "
      "报告的时间 (cpu秒) 包括Core C的句法分析, 特化, 以及剩余程序的输出, 但不包括预处理.")
   (Hd "一般程序的特化")
   (P "程序" (Code "least_square") "实现以正交多项式对函数值的近似. 输入是近似多项式的次数" $m ", " $x
      "-值的向量, 以及相应的函数值. 它相对于固定的" $m "和" $x "-值进行特化. 程序" (Code "scanner")
      "是一个通用的词法分析器, 它以一个词元集的定义和一个字符流作为输入. 输出是识别出的词元. 它被特化于一个固定的词元集."
      (Bench
       (Tr (L2 (appl (den (Tt "least_square")) $m (It "Input"))
               (app (den (_ (Tt "least_square") $m)) (It "Input")))
           (R2 "6.3" "3.7") (R2 "&nbsp;" "1.9") (R2 "82" "1146") (R2 "&nbsp;" "0.07"))
       (Tr (L2 (appl (den (Tt "scanner")) (It "Table") (It "Input"))
               (app (den (_ (Tt "scanner") (It "Table"))) (It "Input")))
           (R2 "1.9" "0.7") (R2 "&nbsp;" "2.7") (R2 "65" "1090") (R2 "&nbsp;" "0.06"))))
   (P "程序" (Code "least_square") "被特化于次数3和100个固定的" $x "-值. 所得的加速比为1.9 "
      (Fn "这些程序在输入上运行了100次.")
      ". 相当令人惊讶的是, 特化于最小二乘算法的这些看似无关紧要的参数竟能带来如此的加速. 此外, 应该注意, 所谓的"
      (Q "权函数") "是完全静态的, 它决定了允许的误差. 因此, 更复杂的权函数会带来更大的加速. 付出的代价是剩余程序的大小, 它随静态"
      $x "-值的数目线性增长.")
   (P "程序" (Code "scanner")
      "被特化于C关键字的一个子集, 并应用于一个具有100 000个词元的流. 加速比为2.7. 这也是相当令人满意的, "
      "它表明高效的词法分析器可以从通用的扫描器自动生成. 剩余程序相当大, 但是与同一语言的由" (Code "lex")
      "生成的词法分析器相当 " (Fn "这个例子也用于" (SecRef "6") ", 在那里扫描器被特化于双字符的词元.") ".")
   (Hd "通过自应用生成编译器")
   (P "C-mix特化器内核是可自应用的. 编译器生成通过将" (Code "spec") "特化于一种汇编语言的解释器" (Code "int")
      "来演示. 这个例子取自Pagan, 其手工制作了该解释器的一个生成扩展 " (Cites 213) ". 被解释的程序" (Code "Primes")
      "计算前" $n "个素数."
      (Bench
       (Tr (L2 (appl (den (Tt "Int")) (Tt "Primes") (Mn "500"))
               (app (den (_ (Tt "Int") (Tt "Primes"))) (Mn "500")))
           (R2 "61.9" "8.9") (R2 "&nbsp;" "7.0") (R2 "123" "118") (R2 "&nbsp;" "1.0"))
       (Tr (L2 (appl (den :spec) (Tt "Int") (Tt "Primes"))
               (app (den (_ :spec (Tt "Int"))) (Tt "Primes")))
           (R2 "0.6" "0.5") (R2 "&nbsp;" "1.2") (R2 "474" "760") (R2 "&nbsp;" "0.6"))
       (Tr (L2 (appl (den :spec) :spec (Tt "Int"))
               (app (den :cogen) (Tt "Int")))
           (R2 "2.2" "0.7") (R2 "&nbsp;" "3.1") (R2 "474" "2049") (R2 "&nbsp;" "0.2"))))
   (P "编译后的" (Code "primes") "程序 (以C写成) 大约比被解释的版本快7倍. 使用" (Code "cogen")
      "的编译器生成比自应用快3倍. 编译器生成器" (Code "cogen") "是2000行代码外加库例程.")
   (Sec "11.9" "迈向完整Ansi C的部分求值")
   (P "在本章中, 我们描述了C的一个相当大的子集的部分求值, 包括其大多数句法构造. 然而, "
      "这并不意味着任意的C程序都能很好地特化. 这有两个主要原因.")
   (P "有些C程序就是不适合特化. 如果将部分求值应用于并非专门考虑到特化而编写的程序, 往往有必要重写程序, "
      "以获得绑定时间的干净分离, 从而尽可能多的事情可以在特化时完成. 绑定时间工程师可以采用的各种窍门描述于"
      (SecRef "12") ", 其中大多数也适用于C. 这样的变换最好能够自动化, 但这仍是一个开放的研究领域.")
   (P "一个更严重的问题来自语言的语义. 在C中, 只要程序员知道自己在做什么, 就允许他们做几乎所有(不)可能的事情. "
      "通过开发更强的分析, 或许可以处理诸如" (Code "void")
      "指针这样的特性而不过于保守, 但显然, 依赖于整数或类似事物的特定实现的程序不能被安全地处理. "
      "反复出现的问题是, 当要自动地执行" (Em "保持含义") "的变换时, 相当开放的C语义不是一个足够坚实的基础.")
   (Sec "11.10" "练习")
   ((Ex "11.1")
    "使用本章所描述的方法特化" (ERef "例子" "11.1") "中的" (Code "mini_printf()")
    ", 即变换到Core C, 进行绑定时间分析以得到一个双层Core C程序, 并特化它.")
   ((Ex "11.2")
    "在双层Core C语言中, 既存在静态的" (Code "goto") ", 也存在动态的" (Code "goto") ", 即便" (Code "goto")
    "总是可以保持为静态的. 找出一个示例程序, 其中将" (Code "goto") "注解为动态的是有用的.")
   ((Ex "11.3")
    "在Core C语言中, 所有循环都表示为" (Code "L: if () ... goto L;") ". 考虑扩展Core C语言以及"
    (FigRef "11.4") "中的双层算法以包括" (Code "while") ". 讨论其优点和缺点.")
   ((Ex "11.4")
    "考虑二分搜索函数" (Code "binsearch()") "."
    (CodeB "#define N 10
int binsearch(int n)
{
   int low, high;
   low = 0; high = N - 1;
   while (low &lt;= high) {
      mid = (low + high) / 2;
      if (table[mid] &lt; n)
         high = mid - 1;
      else if (table[mid] > n)
         low = mid + 1;
      else
         return mid;
    }
}")
    "假定整数数组" (Code "table[N]") "是静态的. 相对于动态的" (Code "n")
    "进行特化. 预测加速比. 程序的大小与" (Code "N") "有关吗?")
   ((Ex "11.5")
    (SecRef "6") "中的加速定理陈述了" (Code "mix") "至多能够达到" (Em "线性加速")
    ". 该定理对于C的部分求值成立吗? 扩展" (SecRef "6") "中的加速分析以应对函数.")
   ((Ex "11.6")
    "考虑" (FigRef "11.3") "中地址运算符的推理规则. 注意, 如果表达式求值为一个动态值, 那么应用被挂起. 这在表达式"
    (Code "&amp;a[" $e "]") "其中" $e "为动态的情况下是可取的, 但在" (Code "&amp;x") "其中" (Code "x")
    "为动态的情况下则不然. 找出补救这个问题的方法.")
   ((Ex "11.7")
    "形式化语句, 函数和Core C程序的良注解性要求.")
   ((Ex "11.8")
    "按照" (SecRef "11.6") "中的描述开发调用图分析. 开发指针分析.")))
