#lang racket
(provide index.html)
(require SMathML "utils.rkt")
(define index.html
  (Prelude
   #:title "愚者"
   #:css "styles.css"
   (H1 (LINK "愚者" "intro.html"))
   (P "如果你想要学习编程, 可以看看"
      (LINK "程序设计的邀请" "programming.html")
      ", 可惜尚未完成. 如果你想初步了解编程语言, 可以看看"
      (LINK "编程语言的邀请" "notes/pl.pdf")
      ", 而程序集可以在"
      (LINK "alpha-beta-eta/pl"
            "https://github.com/alpha-beta-eta/pl")
      "中找到. 如果你想要了解编写这个博客的工具, 可以看看"
      (LINK "SMathML" "smathml_everything.html")
      ". 我无聊的时候会写"
      (LINK "一些程序" "some_programs.html") ", 例如"
      (LINK "Brzozowski导数" "brzozowski.html") ", "
      (LINK "摆弄SICP图形语言" "picture.html") ", "
      (LINK "关于数组语言的随想" "array.html") "以及"
      (LINK "P423笔记" "p423.html")
      ". 另外一些无聊的时候, 我会选择翻译, 例如"
      (LINK "Hoffman &amp; Kunze" "hoffman.html") ", "
      (LINK "指称语义学讲义"
            "denotational_semantics_notes.html")
      ", " (LINK "The Little Typer" "little_typer.html")
      ", " (LINK "The Zipper" "zipper.html")
      ", " (LINK "实用逻辑和自动推理手册" "automated.html")
      ", " (LINK "范畴论笔记" "cat_awodey.html")
      ", " (LINK "Hoare逻辑笔记" "hoare.html") "以及"
      (LINK "构造性逻辑笔记" "constructive_logic_notes.html")
      ". 不过, 随着大语言模型的能力变得愈来愈强, 我日渐沉迷于"
      (LINK "AI翻译" "ai_translations.html")
      ". 最后, 这是我的" (LINK "cv" "cv.html") ".")
   #;
   (columnize
    (TITLE "Curry-Howard同构讲义" "curry-howard.html")
    (TITLE "Proofs and Types第一章翻译" "notes/prot-ch1.pdf")
    (TITLE "EoPL3笔记" "eopl.html")
    (TITLE "一些没用的笔记" "useless.html")
    (TITLE "书籍推荐" "books.html")
    (TITLE "有趣的链接" "ilinks.html")
    (TITLE "胡言乱语" "huyan.html")
    (TITLE "友情链接" "links.html")
    (TITLE "The Ship of Theseus" "Ship-of-Theseus.html")
    (TITLE "monad的Schemer之见" "monad.html")
    (TITLE "证明论和逻辑代数笔记"
           "proof_theory_and_algebra_in_logic.html")
    (TITLE "语义学讲义笔记" "aczel1997.html")
    (TITLE "无聊的日记" "diary.html")
    (TITLE "格论笔记" "lattice_theory.html")
    )))