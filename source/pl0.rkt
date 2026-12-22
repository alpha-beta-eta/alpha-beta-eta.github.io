#lang racket
(provide pl0.html)
(require SMathML)
(define pl0.html
  (TnTmPrelude
   #:title "PL笔记0"
   #:css "styles.css"
   (H1. "PL笔记0")
   (P "我似乎很少真的记笔记, 这姑且算作第一篇吧.")
   (H2. "效应处理?")
   (P "其实我到现在也不懂代数效应和效应处理器. "
      "有人说这种机制在Common Lisp中已经有了, "
      "也有人说其和定界延续有着直接的联系, "
      "还有人说其和free(r) monad有关, "
      "这些我也都不懂. "
      "不过, 现在我似乎多懂了一些, "
      "但是这完全是在LLM的辅助之下. "
      "我并不能判断是否LLM说的就是对的, "
      "但是看起来还是挺有道理的.")
   (P "最近我将Matthias Felleisen的"
      "Extensible Denotational Language Specifications"
      "以及Oleg Kiselyov的相关博客喂给了LLM进行阅读理解, "
      "翻译, 以及编写Racket原型. "
      "虽然听说它用到了mixin的时候我有点恐慌, "
      "因为我从来都没严肃学习过各种OOP的机制. "
      "不过, 稍加仔细地进行阅读, "
      "我发现我其实还是能够理解程序的大意. "
      "当然了, 我目前也没完全掌握细节, "
      "所以也很难举一反三.")
   (P "首先, 我稍微理解了一下以下的程序."
      (CodeB "(struct Val (v) #:transparent)
(struct FX (k a) #:transparent)
(define (bind comp consume)
  (match comp
    [(Val v) (consume v)]
    [(FX k a) (FX (λ (x) (bind (k x) consume)) a)]))")
      (Code "Val") "和" (Code "FX")
      "都是" (Q "计算") "的形式. " (Code "Val")
      "代表这个计算已经是变成了一个值, 而" (Code "FX")
      "则代表这个计算还有效应(没有处理). "
      (Code "FX") "的参数" (Code "a")
      "是一种请求, 或者说" (Q "效应") ", 而" (Code "k")
      "则是所谓的延续. " (Code "k")
      "接受一个实际的值, 然后产生一个计算. "
      (Code "bind") "的作用在于对计算进行分析, "
      "如果计算已经是一个值了, 那么就把实际的值拆出来传给延续"
      (Code "consume") ", 否则的话就将" (Code "consume")
      "挂载到尾端, 当然此时仍然得到的是一个" (Code "FX")
      ". " (Code "consume") "作为延续和" (Code "k")
      "是一致的, 都是接受一个实际的值而产生一个计算.")
   (P "基于这套框架, 或许我们立即应该写下以下这些方便的函数."
      (CodeB "(define inV Val)
(define (inA a)
  (FX inV a))")
      (Code "in") "前缀的意思是" (Q "注入")
      ", 或者说" (Q "嵌入") ", 或者说"
      (Q "包装") ". " (Code "inV")
      "就是将一个值包装为一个计算, " (Code "inA")
      "是将一个请求, 或者说动作, 包装为一个计算, "
      "而且该计算对于请求的回答立即将其包装返回.")
   (P "另外, 以下的宏" (Code "bind*")
      "在某种意义上也是相当自然的."
      (CodeB "(define-syntax bind*
  (syntax-rules ()
    ((_ () body) body)
    ((_ ((var comp) more ...) body)
     (bind comp (λ (var) (bind* (more ...) body))))))")
      "其将计算串起来, 并且我们可以方便地为中间结果命名.")
   (P "为了刻画这套框架, 我们先给出一个极其简单的例子."
      (CodeB "(struct choose (v*) #:transparent)
(define (Choose* v*)
  (inA (choose v*)))
(define (Choose . v*)
  (Choose* v*))
(define (Fail) (Choose))
(define (undet comp)
  (match comp
    ((Val v) (list v))
    ((FX k (choose v*))
     (append-map (compose undet k) v*))))")
      "这个例子里我们只有一种效应" (Code "choose")
      ", 其是非确定计算的基本原语, "
      "意即可以从这些分支中作出选择. "
      (Code "(Fail)") "也就是没有选择. "
      (Code "undet")
      "推进非确定的计算, 直到走到尽头, "
      "得到所有可能的值, 作为一个值的列表.")
   (P "以下是一个例子, 这个例子是从SICP第4章的"
      "非确定性计算的内容改编而来的."
      (CodeB "(define c0
  (let ((C (Choose 1 2 3 4 5)))
    (bind* ((baker C)
            (cooper C)
            (fletcher C)
            (miller C)
            (smith C))
      (if (and (not (check-duplicates
                     (list baker cooper fletcher miller smith)))
               (not (= baker 5))
               (not (= cooper 1))
               (not (= fletcher 5))
               (not (= fletcher 1))
               (> miller cooper)
               (not (= (abs (- smith fletcher)) 1))
               (not (= (abs (- fletcher cooper)) 1)))
          (inV `((baker ,baker)
                 (cooper ,cooper)
                 (fletcher ,fletcher)
                 (miller ,miller)
                 (smith ,smith)))
          (Fail)))))")
      "然后运行一下."
      (CodeB "> (undet c0)
'(((baker 3) (cooper 2) (fletcher 4) (miller 5) (smith 1)))")
      )
   ))