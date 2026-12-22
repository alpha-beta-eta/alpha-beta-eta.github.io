#lang racket
(provide cordis.html)
(require SMathML)
(define cordis.html
  (TnTmPrelude
   #:title "Cordis形式化"
   #:css "styles.css"
   (H1. "Cordis形式化")
   (columnize
    (TITLE "Cordis笔记0 (核心演算)" "dsh0.html")
    (TITLE "Cordis笔记1 (扩展)" "dsh1.html")
    (TITLE "Cordis笔记2 (相邻框架的对照)" "dsh2.html")
    (TITLE "Cordis原始论文" "cordis_paper.html")
    (TITLE "Cordis原始论文翻译" "cordis_paper_zh.html")
    
    )))