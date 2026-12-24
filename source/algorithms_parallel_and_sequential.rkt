#lang racket
(provide algorithms_parallel_and_sequential.html)
(require "aps_defs.rkt"
         "aps_p1.rkt" "aps_p2.rkt" "aps_p3.rkt" "aps_p4.rkt" "aps_p5.rkt" "aps_p6.rkt"
         "aps_p7.rkt" "aps_p8.rkt" "aps_p9.rkt" "aps_p10.rkt" "aps_p11.rkt" "aps_p12.rkt"
         "aps_p13.rkt" "aps_p14.rkt" "aps_p15.rkt" "aps_p16.rkt" "aps_p17.rkt" "aps_p18.rkt")
(define front
  (list
   (P "Umut A. Acar, Guy E. Blelloch. 原文标题为" (Q "Algorithms: Parallel and Sequential")
      ", 2022年5月的版本. 译文省略了目录.")
   (P "原书每章的节都从1开始重新编号, 译文在节号之前加上了章号. 书中的插图除了几幅照片和装饰性图片之外均已重绘, 省略之处有译注说明.")
   (H2 "翻译术语对照")
   (SimpleTable
    ("英文" "中文")
    ("specification / cost specification" "规格 / 代价规格")
    ("work / span / parallelism" "功 / 跨度 / 并行度")
    ("work efficient / speedup" "功高效的 / 加速")
    ("critical section / mutual exclusion" "临界区 / 互斥")
    ("cost model / recurrence" "代价模型 / 递推")
    ("brick method / root dominated / leaf dominated" "砖方法 / 根主导的 / 叶主导的")
    ("sequence comprehension" "序列概括")
    ("reduction / scan / aggregation" "归约 / 扫描 / 聚合")
    ("persistent / ephemeral / single-threaded" "持久的 / 瞬态的 / 单线程的")
    ("divide and conquer / contraction / strengthening" "分而治之 / 收缩 / 加强")
    ("probability mass function / indicator random variable" "概率质量函数 / 指示随机变量")
    ("union bound / with high probability" "并界 / 以高概率")
    ("order statistics / pivot" "次序统计量 / 枢轴")
    ("augmentation / reduced value" "扩充 / 归约值")
    ("leftist heap / meld" "左偏堆 / 合并")
    ("separate chaining / open addressing / probe sequence" "分离链接 / 开放寻址 / 探查序列")
    ("memoization / bottom-up / top-down" "记忆化 / 自底向上 / 自顶向下")
    ("adjacency table / adjacency sequence" "邻接表格 / 邻接序列")
    ("graph search / frontier" "图搜索 / 边界")
    ("star partition / center / satellite" "星划分 / 中心 / 卫星")
    ("quotient graph / supervertex" "商图 / 超顶点")
    ("light-edge property / vertex bridge" "轻边性质 / 顶点桥"))))
(define algorithms_parallel_and_sequential.html
  (apply
   TnTmPrelude
   #:title "算法: 并行与顺序"
   #:css "styles.css"
   (H1. "算法: 并行与顺序")
   (append front
           aps_p1 aps_p2 aps_p3 aps_p4 aps_p5 aps_p6
           aps_p7 aps_p8 aps_p9 aps_p10 aps_p11 aps_p12
           aps_p13 aps_p14 aps_p15 aps_p16 aps_p17 aps_p18)))
