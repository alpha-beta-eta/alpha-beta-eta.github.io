#lang racket
(provide p523.html)
(require SMathML)
(define p523.html
  (Prelude
   #:title "P523: 编译器课程作业"
   #:css "styles.css"
   (H1 "P523: 编译器课程作业")
   (P "P523是Indiana University的编译器课程, 下面是R. Kent Dybvig和Andy Keep为2009年春季学期编写的作业讲义的中文翻译. "
      "这门课程从第一周起就要求写出一个完整的编译器: 它把一个Scheme子集编译成x86_64汇编代码, "
      "而此后每一周都在前一周的基础上扩大源语言, 增加新的趟, 或者改进生成的代码. "
      "因此, 这些作业连起来读就是一个以许多小趟 (nanopass) 组织起来的Scheme编译器的构造过程: "
      "前半学期自底向上地建立起与源语言无关的中间语言UIL, "
      "包括寄存器分配, 帧分配和调用约定; 后半学期自顶向下地实现Scheme特有的部分, "
      "包括对象表示, 闭包转换, 赋值转换以及若干优化, 最后用句法分析器取代验证器.")
   (TITLE "作业1: 初始的Scheme子集" "p523_assign1.html")
   (P "两趟: " (Code "verify-scheme") "和" (Code "generate-x86-64")
      ". 源语言只是对寄存器的" (Code "set!") "; 运行时系统, 样板代码与汇编方法.")
   (TITLE "作业2: 帧变量与标签" "p523_assign2.html")
   (P "加入帧变量, 标签和" (Code "letrec") "; 新增" (Code "expose-frame-var")
      "和" (Code "flatten-program") ". 开头给出了整个学期的最终源语言.")
   (TITLE "作业3: 条件表达式与唯一变量" "p523_assign3.html")
   (P "加入" (Code "if") "表达式和" (Code "locate") "形式; 新增"
      (Code "finalize-locations") "和" (Code "expose-basic-blocks") ".")
   (TITLE "作业4: 活跃分析与图着色寄存器分配" "p523_assign4.html")
   (P "活跃分析, 冲突图, 寄存器指派; 新增" (Code "uncover-register-conflict")
      ", " (Code "assign-registers") "和" (Code "discard-call-live") ".")
   (TITLE "作业5: 溢出与帧分配" "p523_assign5.html")
   (P "把被溢出的变量放进帧, 迭代地进行寄存器分配; 新增"
      (Code "uncover-frame-conflict") ", " (Code "select-instructions")
      ", " (Code "assign-frame") "等趟.")
   (TITLE "作业6: 调用约定" "p523_assign6.html")
   (P "由编译器处理参数和返回值, 允许表达式任意嵌套; 新增"
      (Code "remove-complex-opera*") ", " (Code "flatten-set!") "和"
      (Code "impose-calling-conventions") ".")
   (TITLE "作业7: 非尾调用" "p523_assign7.html")
   (P "加入非尾调用及其对调用约定的影响; 新增" (Code "pre-assign-frame")
      "和" (Code "assign-new-frame") ".")
   (TITLE "作业8: 通用中间语言UIL" "p523_assign8.html")
   (P "加入" (Code "alloc") ", " (Code "mref") "和" (Code "mset!")
      ", 完成与源语言无关的中间语言UIL.")
   (TITLE "作业9: let表达式" "p523_assign9.html")
   (P "编译器中依赖于语言的部分由此开始: 用" (Code "let") "取代" (Code "locals")
      "和" (Code "set!") "; 新增" (Code "uncover-locals") "和" (Code "remove-let") ".")
   (TITLE "作业10: 对象表示" "p523_assign10.html")
   (P "fixnum, 布尔值, 空表, 序对, 向量等Scheme数据类型及其原语; 新增"
      (Code "specify-representation") ".")
   (TITLE "作业11: 上下文规范化与跳转优化" "p523_assign11.html")
   (P "解除原语调用和常量出现位置的限制, 允许" (Code "letrec")
      "出现在任意位置; 新增" (Code "lift-letrec") ", " (Code "normalize-context")
      "和" (Code "optimize-jumps") ".")
   (H2 "作业12: 闭包转换")
   (P "没有这次作业的讲义. 从代码来看, 这次作业新增了" (Code "uncover-free") ", "
      (Code "convert-closures") "和" (Code "introduce-procedure-primitives")
      ", 允许" (Code "lambda") "表达式含有自由变量.")
   (TITLE "作业13: 匿名lambda与已知调用优化" "p523_assign13.html")
   (P "允许" (Code "lambda") "表达式出现在任意位置; 新增"
      (Code "optimize-direct-call") ", " (Code "remove-anonymous-lambda") ", "
      (Code "sanitize-binding-forms") "和" (Code "optimize-known-call") ".")
   (TITLE "作业14: 复杂常量, letrec净化与赋值转换" "p523_assign14.html")
   (P "加入被引用的表和向量常量, 任意的" (Code "letrec") "右侧和" (Code "set!") "; 新增"
      (Code "convert-complex-datum") ", " (Code "uncover-assigned") ", "
      (Code "purify-letrec") "和" (Code "convert-assignments") ".")
   (TITLE "作业15: 句法分析器" "p523_assign15.html")
   (P "用" (Code "parse-scheme") "取代" (Code "verify-scheme")
      ", 接受更丰富的源语言, 完成整个编译器.")
   ))
