#lang racket
(provide p523_assign1.html)
(require SMathML "p523_utils.rkt")
(define (Ii s) (Mi s #:attr* '((mathvariant "italic"))))
(define $int32 (Ii "int32"))
(define $int64 (Ii "int64"))
(define $31 (Mn "31"))
(define $63 (Mn "63"))
(define p523_assign1.html
  (TnTmPrelude
   #:title "P523 作业1"
   #:css "styles.css"
   (H1. "P523 作业1")
   (P523Head 1 "2009年1月15日")
   (H2 "翻译术语对照")
   (CTable
    (Row "英文" "中文")
    (Row "pass" "趟")
    (Row "verifier" "验证器")
    (Row "code generator" "代码生成器")
    (Row "boilerplate code" "样板代码")
    (Row "run-time system" "运行时系统")
    (Row "driver" "驱动程序"))
   (H2. "背景" #:id "background")
   (P "在这门课程中, 我们将编写一个Scheme子集的编译器, 它为64位的x86_64架构产生汇编语言代码. "
      "实际上, 我们在这学期的每一周 (包括本周) 都要做这件事, "
      "只不过随着学期的推进, 这个Scheme子集会越来越大. "
      "编译器也会在其他方面变得更加精巧, 主要是为了生成更高效的代码.")
   (P "本周的作业是为" (Ref "subset") "给出的Scheme子集实现一个编译器. "
      "这个编译器应当由两趟组成:"
      (Ul (Li "一个验证器")
          (Li "一个代码生成器")))
   (P "验证器应当接受任意Scheme值作为参数, "
      "但在该值不表示当前Scheme子集中的程序时报错 (并给出描述性的信息). "
      "代码生成器应当接受一个已知属于当前Scheme子集的程序, "
      "并为该程序生成等价的x86_64代码. 生成的代码应当打印到当前输出端口.")
   (P "验证器应当叫做" (Code "verify-scheme") ", 代码生成器应当叫做"
      (Code "generate-x86-64")
      ". 你应当能够用类似下面这样的简单驱动程序把它们一起运行在一个Scheme程序上:"
      (CodeB "(define driver
  (lambda (program)
    (with-output-to-file \"t.s\"
      (lambda ()
        (generate-x86-64 (verify-scheme program))))))")
      "它把输出留在文件" (Code "t.s") "中.")
   (P "要产生的代码的结构在" (Ref "boilerplate") "中给出. "
      (Ref "runtime") "给出了一个平凡的运行时系统的C代码, "
      "它调用生成的Scheme程序并打印其结果; "
      (Ref "assembly") "描述了如何用gcc汇编生成的代码, 编译运行时系统, "
      "把两者链接在一起, 并运行所得的程序. "
      (Ref "hints") "和" (Ref "testing") "给出了编码提示和测试编译器的说明.")
   (P "我们需要了解的X86_64架构和指令集的知识在" (I "X86_64 Primer") "中描述.")
   (H2. "初始的Scheme子集" #:id "subset")
   (P "下面是我们要处理的初始的Scheme子集:"
      (Grammar
       (Rule "Program"
             (Alt (Tt "(begin ") (Nt "Statement") (Sup "+") (Tt ")")))
       (Rule "Statement"
             (Alt (Tt "(set! ") (Nt "Var" "1") " " (Nt "int64") (Tt ")"))
             (Alt (Tt "(set! ") (Nt "Var" "1") " " (Nt "Var" "2") (Tt ")"))
             (Alt (Tt "(set! ") (Nt "Var" "1") (Tt " (") (Nt "Binop") " "
                  (Nt "Var" "1") " " (Nt "int32") (Tt "))"))
             (Alt (Tt "(set! ") (Nt "Var" "1") (Tt " (") (Nt "Binop") " "
                  (Nt "Var" "1") " " (Nt "Var" "2") (Tt "))")))
       (Rule "Var"
             (Tt "rax | rcx | rdx | rbx | rbp | rsi | rdi")
             (Tt "r8 | r9 | r10 | r11 | r12 | r13 | r14 | r15"))
       (Rule "Binop"
             (Tt "+ | - | *"))))
   (P "注意: 在最后两种语句形式中, " (Code "set!")
      "左边的变量和二元运算符的第一个操作数必须是同一个变量, 例如, "
      (Code "(set! rdx (+ rdx r11))") "是可以的, 但"
      (Code "(set! rdx (+ r11 rdx))") "不行.")
   (P (I "Int32") "和" (I "int64") "是32位和64位的精确整数, 即"
      (&<= (&- (^ $2 $31)) $int32 (&- (^ $2 $31) $1)) "和"
      (&<= (&- (^ $2 $63)) $int64 (&- (^ $2 $63) $1)) ".")
   (P "这些运算符受限的句法, 以及变量名受限的选择, "
      "是由x86_64架构的寄存器和指令集所决定的. 我们很快就会解除这两个限制.")
   (H2. "样板代码" #:id "boilerplate")
   (P "生成的代码必须包在一个包装里, 这个包装使入口点对C运行时系统可见, "
      "并在生成的代码运行完之后返回到C. 样板代码如下, 其中"
      (I "生成的代码") "表示要由生成的代码填充的空洞."
      (CodeB ".globl _scheme_entry
_scheme_entry:
        " (I "生成的代码") "
        ret"))
   (P "生成的代码必须把" (Code "rax") "设置为最终计算出的值. 例如, 程序"
      (CodeB "(begin
  (set! rax 8)
  (set! rcx 3)
  (set! rax (- rax rcx)))")
      "可能产生如下的汇编代码:"
      (CodeB ".globl _scheme_entry
_scheme_entry:
        movq $8, %rax
        movq $3, %rcx
        subq %rcx, %rax
        ret")
      "它通过把5留在" (Code "rax") "寄存器中来返回值5.")
   (H2. "运行时系统" #:id "runtime")
   (P "运行时系统由一个主例程和一个打印器组成; 目前两者都是平凡的."
      (CodeB "#include &lt;stdlib.h>
#include &lt;stdio.h>

#ifdef __APPLE__ /* MacOS */
#define SCHEME_ENTRY scheme_entry
#else
#define SCHEME_ENTRY _scheme_entry
#endif

extern long SCHEME_ENTRY(void);

void print(long x) {
  printf(\"%ld\\n\", x);
}

int main(int argc, char **argv) {

 /* no arguments at this point */
  if (argc != 1) {
    fprintf(stderr, \"usage: %s\\n\", argv[0]);
    exit(1);
  }

  print(SCHEME_ENTRY());

  return 0;
}"))
   (P "之所以要对" (Code "scheme_entry") "作特殊处理, 是因为MacOS会隐式地在"
      (Code "scheme_entry") "前面加上一个下划线, 而我们不希望它认为这个名字以两个下划线开头.")
   (P "把运行时系统的代码放在文件" (Code "runtime.c")
      "中. 你可以选择别的名字, 但如果这样做, 就要相应地调整 (下面描述的) C编译器的调用.")
   (H2. "汇编说明" #:id "assembly")
   (P "你必须运行一个64位的x86_64 (AMD或Intel) Linux或MacOS系统, "
      "才能构建并运行包含生成的汇编代码的可执行程序. "
      "如果你自己没有这样的系统可用, 就使用" (Code "hulk.cs.indiana.edu") ".")
   (P "生成的汇编代码必须被汇编 (翻译) 成机器码, 处理器才能运行它. "
      "类似地, C运行时代码也必须被编译成机器码. 两者必须链接在一起, 形成单个可执行文件. "
      "这三步可以通过一次GNU C编译器的调用完成, 它知道如何处理汇编文件 (以"
      (Code ".s") "文件扩展名标识) 以及C文件. "
      "假设生成的汇编代码 (塞在" (Ref "boilerplate") "描述的样板代码里) 在文件"
      (Code "t.s") "中, 而运行时系统在文件" (Code "runtime.c")
      "中, 那么在shell (例如bash或tcsh) 中键入下面的命令就能完成这项工作."
      (CodeB "hulk% cc -m64 -o t t.s runtime.c")
      "其中" (Code "hulk%") "是shell的提示符.")
   (P (Code "-m64") "选项指明我们使用的是x86_64指令集, 它可能是也可能不是默认的. "
      (Code "-o") " " (I "filename") "选项指明产出的可执行文件的名字, 在这里是"
      (Code "t") ". 其余的参数是要汇编或编译的文件.")
   (P "所得的可执行文件" (Code "t") "只需在shell中键入" (Code "./t")
      "就能运行, 如下所示."
      (CodeB "hulk% ./t")
      "如果你的路径中有" (Code "\".\"") ", 你可以只键入" (Code "t") "而不是"
      (Code "./t") ".")
   (P "因此, 对于" (Ref "boilerplate") "中给出的例子, 与shell的构建并运行的交互可能如下所示."
      (CodeB "hulk% cc -m64 -o t t.s runtime.c
hulk% ./t
5"))
   (P (B "Windows用户: ")
      "这门课不能使用Microsoft C编译器和汇编器. 它的汇编句法不同, "
      "而我们没有准备好用GNU工具所接受的句法之外的任何句法来测试或评分代码. "
      "我们尝试过在64位版本的Windows上安装Cygwin工具, 包括gcc编译器, "
      "但Cygwin安装的编译器不支持64位编译. "
      "如果你运行的是64位版本的Windows, 你应该能够建立一个Linux虚拟机, 例如使用vmware, "
      "但最简单的办法是使用hulk.cs.indiana.edu.")
   (H2. "编码提示" #:id "hints")
   (P "为了让你能够使用像" (Code "Statement")
      "这样的名字的辅助函数来反映文法的结构, 我们建议你把参数"
      (Code "case-sensitive") "设为真, 方法是在你的文件开头加上下面的代码:"
      (CodeB "(case-sensitive #t)"))
   (P "如果你使用Chez Scheme的" (Code "format") "和/或" (Code "printf")
      "过程, " (Code "generate-x86-64")
      "的编写会更顺利. 定义一些辅助工具 (过程或句法形式) 来格式化操作数, 输出指令和输出标签, "
      "现在以及在以后的作业中大概都会让你受益.")
   (P "尽管这些趟短到可以用" (Code "if") "和" (Code "cond")
      "写出来, 但如果你使用" (Code "match")
      ", 你的代码会更加干净和健壮; " (Code "match") "定义在文件"
      (Code "match.ss") "中, 并在" (I "Using match") "中有简要描述.")
   (P "如果你使用" (Code "optimize-level")
      " 2, 你的编译器会运行得更快, 你也可能得到更好的反馈; 方法是在你的文件开头加上下面的代码:"
      (CodeB "(optimize-level 2)")
      "这告诉系统, 它可以假定像" (Code "cons")
      "这样的原语的名字不会被重新定义或赋值. 缺点是, 如果你确实重新定义或赋值了一个原语的名字 (包括通过"
      (Code "trace") "), 这对你的代码不会有任何效果.")
   (H2. "测试" #:id "testing")
   (P "文件" (Code "tests.ss")
      "中有一小集简短的测试程序, 包括合法的和不合法的程序. "
      "你应当确保你的编译器的各趟至少在这集测试上能正常工作.")
   ))
