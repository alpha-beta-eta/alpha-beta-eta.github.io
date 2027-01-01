#lang racket
(provide hakmem_p6)
(require "hakmem_defs.rkt" "hakmem_figs.rkt"
         "hakmem_circuits1.rkt" "hakmem_circuits2.rkt")
(define (Title str) (B (string-append str ". ")))
(define hakmem_p6
  (list
   (Item 159 "Gosper, Schroeppel"
    (P "(此处的数是十进制的.)")
    (P "在像前面的SIN这样的函数中, 正确的" (m eps) "测试, 一般是使得加上第二项对第一项没有影响的最大参数. 在SIN中, 第一项是"
       (m x) ", 第二项是" (m (neg (/ (^ x 3) 6))) ", 所以答案大致是使得这两项之比为" (m (/ 1 (^ 2 27))) "的"
       (m x) "; 所以" (m (= x (/ (sqrt 3) (^ 2 13))))
       ". 但是这并不精确, 因为精确的截止点是这样的地方, 在那里被忽略的项是2的幂, 其1位与小数部分第一个被忽略的 (第28个) 位重合. 因此, "
       (m (= (/ (^ x 3) 6) (* (/ 1 (^ 2 27)) (/ 1 (^ 2 13))))) ", 所以"
       (m (= x (/ (root 3 3) (^ 2 13)))) "."))
   (Item 160 "Gosper"
    (P "下面是得到以2为底的对数的一种方法. A和B是相继的. 以A中的浮点参数, 用" (C "PUSHJ P,LOG2") "来调用."
       (Cb "
LOG2:   LSHC A,-33
        MOVSI C,-201(A)
        TLC C,211000    ;Speciner's bum
        MOVEI A,200     ;exponent and sign sentinel
LOGL:   LSH B,-9
REPEAT 7, FMPR B,B      ;moby flunderflo
        LSH B,2
        LSHC A,7
        SOJG A,LOGL     ;fails on 4th try
        LSH A,-1
        FADR A,C
        POPJ P,         ;answer in A")
       "基本上, 你只要平方七次, 并将指数的低七位用作对数的接下来的七位."))
   (Item 161 "Gosper"
    (P "为了交换存储器中两个位置的内容:"
       (Cb "
        EXCH A,LOC1
        EXCH A,LOC2
        EXCH A,LOC1")
       "注意: LOC1绝不能等于LOC2! 如果可能发生这种情况, 那就使用MOVE-EXCH-MOVEM, 这会破坏A."))
   (Item 162 "Gosper"
    (P "为了交换累加器中的两个位:"
       (Cb "
        TRCE A,BITS
        TRCE A,BITS
        TRCE A,BITS")
       "注记 (Nelson): 最后一个TRCE从不跳过, 它以前是TRC, 但是TRCE不那么容易忘记. 另外, "
       "如果这些位不在右半, 那就使用TLCE或者TDCE."))
   (Item 163 "Sussman"
    (P "为了在LISP中不用第三个变量而交换两个变量:"
       (Cb "(SETQ X (PROG2 0 Y (SETQ Y X)))")))
   (Item 164 "Samson"
    (P "为了在A中取两个字节指针的最大值 (其中A和B是相继的累加器):"
       (Cb "
        ROTC A,6
        CAMG A,B
        EXCH A,B
        ROTC A,-6")))
   (Item 165 "Freiberg"
    (P "字节指针可以通过" (C "MULI A,<# bytes/word>") "后接" (C "SUBI B,1-<# b/w>(A)")
       "来转换为" (m (row < (^ 2 18))) "的字符地址. 为了得到全字的字符地址, 使用从魔法表中取数的SUB."))
   (Item 166 "Gosper, Liknaitzky"
    (P "为了将三个相继的累加器旋转" (m (< N 37.)) "个位置:"
       (Cb "
        ROTC A,N
        ROT B,-N
        ROTC B,N")
       "因此" (m M) "个AC可以用" (m (- (: 2 M) 3)) "条指令来作ROTC. (Stallman): 对于"
       (C "73. > N > 35.") ":"
       (Cb "
        ROTC A,N-36.
        EXCH A,C
        ROT B,36.-N
        ROTC A,N-72.")))
   (Item 167 "Gosper, Freiberg"
    (Cb "
;B gets 7 bit character in A with even parity
        IMUL A,[2010040201]     ;5 adjacent copies
        AND A,[21042104377]     ;every 4th bit of left 4 copies + right copy
        IDIVI A,17←7            ;casting out 15.'s in hexadecimal shifted 7

;odd parity on 7 bits (Schroeppel)
        IMUL A,[10040201]       ;4 adjacent copies
        IOR A,[7555555400]      ;leaves every 3rd bit+offset+right copy
        IDIVI A,9←7             ;powers of 2^3 are ±1 mod 9
;changing 7555555400 to 27555555400 gives even parity

;if A is a 9 bit quantity, B gets number of 1's (Schroeppel)
        IMUL A,[1001001001]     ;4 copies
        AND A,[42104210421]     ;every 4th bit
        IDIVI A,17              ;casting out 15.'s in hexadecimal

;if A is 6 bit quantity, B gets 6 bits reversed (Schroeppel)
        IMUL A,[2020202]        ;4 copies shifted
        AND A,[104422010]       ;where bits coincide with reverse repeated base 2^8
        IDIVI A,377             ;casting out 2^8-1's

;reverse 7 bits (Schroeppel)
        IMUL A,[10004002001]    ;4 copies sep by 000's base 2 (may set arith. o'flow)
        AND A,[210210210010]    ;where bits coincide with reverse repeated base 2^8
        IDIVI A,377             ;casting out 377's

;reverse 8 bits (Schroeppel)
        MUL A,[100200401002]    ;5 copies in A and B
        AND B,[20420420020]     ;where bits coincide with reverse repeated base 2^10
        ANDI A,41               ;\"
        DIVI A,1777             ;casting out 2^10-1's"))
   (Item 168 "PDP-1黑客"
    (Cb "
foo,    lat       /DATAI switches
        adm a     /ADDB
        and (707070
        adm b
        iot 14    /output AC sign bit to a music flip-flop
        jmp foo")
    (P "仅用AC的符号就能产生令人吃惊的和弦, 琶音和滑音. 它翻译到PDP-6上 (大致) 是:"
       (Cb "
FOO:    DATAI 2
        ADDB 1,2
        AND 2,[707070707070]     ;or 171717171717, 363636363636, 454545454545, ...
        ADDB 2,3
        LDB 0,[360600,,2]
        JRST FOO")
       "倾听来自0的低位的方波."))
   (Item 169 "按胜人一筹的顺序: Gosper, Mann, Lenard, [Root和Mann]"
    (P "为了计数一个PDP-6/10字中的一的数目:"
       (Cb "
        LDB B,[014300,,A]      ;or MOVE B,A then LSH B,-1
        AND B,[333333,,333333]
        SUB A,B
        LSH B,-1
        AND B,[333333,,333333]
        SUBB A,B               ;each octal digit is replaced by number of 1's in it
        LSH B,-3
        ADD A,B
        AND A,[070707,,070707]
        IDIVI A,77             ;casting out 63.'s")
       "这十条指令, 在扩展常数之后, 对于直到62.的字长都有效; 直到254.则十一条就足够了."))
   (Item 170 "Jensen"
    (P "当把精心挑选的负数喂给毫无戒心的十进制打印例程时, 可以产生有用的非数字和零的串. "
       "不同的字符到数字的转换方法会产生不同的集合. 例子 (Gosper):"
       (Cb "
DPT:    IDIVI F,12
        HRLM G,(P)      ;tuck remainder on pushdown list
        SKIPE F
        PUSHJ P,DPT
        LDB G,[220600,,(P)]   ;retrieve low 6 bits of remainder
        TRCE G,\"0       ;convert digit to character
        SETOM CCT       ;that was no digit!

TYO:    .IOT TYOCHN,G   ;or DATAO or IDPB ...
        AOS G,CCT
        POPJ P,")
       "这是F中的正数的标准的递归十进制打印, 但是用LDB代替了HLRZ. 它直接落入打字输出例程, "
       "后者在G中返回自上一个回车以来的字符数目. 当以-36.来调用时, DPT打出回车, 换行, "
       "并重置字符位置计数器CCT."))
   (Item 171 "Gosper"
    (P "既然整数除法绝不会产生比被除数更大的商, 那么在除以零什么也不做的情况下, 预先将被除数和除数加倍, "
       "就能够将除以零与除以1或者任何其他数区分开来."))
   (Item 172 "Gosper"
    (P "构建列表结构的基本操作, 称为CONS, 定义为: 在存储器中找到一个空闲单元, 将参数存储在其中, "
       "将它从空闲单元的集合中移去, 返回指向它的指针, 并且在该集合为空时调用垃圾收集器. 这可以用两条指令来完成:"
       (Cb "
CONS:   EXCH A,[EXCH A,[...[PUSHJ P,GC]...]]
        EXCH A,CONS")
       "当然, 嵌套的方括号所表明的以地址链接的EXCH链是由垃圾收集器调制出来的. 这种方法还有额外的好处, "
       "即不必限定一个累加器用作空闲存储指针."
       (Cb "
UNCONS: HRLI A,(EXCH A,)
        EXCH A,CONS
        EXCH A,@CONS")
       "将A所寻址的单元归还给空闲存储列表; 在A中返回单元以前的内容."))
   (Item 173 "Gosper"
    (P "将浮点数定点化的咒语通常是"
       (Cb "
        MULI A,400            ;exponent to A, fraction to A+1
        TSC A,A               ;1's complement magnitude of excess 200 exponent
        ASH A+1,-200-27.-8(A) ;answer in A+1")
       "如果已知数是正的, 那么可以省略TSC. 在PDP-10上"
       (Cb "
        UFA A,[±233000,,]     ;not in PDP-6 repertoire
        TLC A+1,233000        ;if those bits really bother you")
       "当你知道A的符号, 并且" (m (< (abs A) (^ 2 26))) "时, 你可以"
       (Cb "
        FAD A,[±233400,,]     ;or FADR for rounded fix!
        TLC A,233400          ;if those bits are relevant")
       "其中常数的符号必须与A的符号匹配. 这在两种机器上都有效, 并且不涉及A+1. 在10上, "
       "FADRI节省了一个周期和一个常数, 并且会舍入."))
   (Item 174 "Gosper, Nelson"
    (P "21963283741. = 243507216435是PDP-6/10上float函数的不动点, "
       "也就是说, 它是浮点表示等于其定点表示的唯一的正数."))
   (Item 175 "Gosper"
    (P "为了 (在A中) 得到具有相同数目的1位的下一个更大的数: (A, B, C, D不必是相继的)"
       (Cb "
        MOVE B,A
        MOVN C,B
        AND C,B
        ADD A,C
        MOVE D,A
        XOR D,B
        LSH D,-2
        IDIVM D,C
        IOR A,C")))

   (Ch "algorithms" "编程算法, 启发式方法")
   (Item 176 "Gosper"
    (P (Q "banana现象") "是在这样处理字符串时遇到的: 取最后打出的3个字母, 在文本中搜索该序列的一次随机的出现, "
       "取这次出现之后的那个字母, 将它打出, 并且迭代. 这确保了输出的每个4字母串都在原文中出现. "
       "程序打出了BANANANANANANANA.... 我们注意到短语" (Q "的第N次出现")
       "中有一个歧义. 在一种意义下, 0000000000中有五个00; 在另一种意义下则有九个. 编辑程序TECO找到五个. 因此它只找到BANANA中的第一个ANA, "
       "因而接下来不得不打出N. 根据Murphy定律, 只有一个NAN, 因此迫使打出A, 从而产生循环. "
       "一个能够找到重叠实例的选项将会是有用的, 尽管在寻找下一个N个字符的串之前, 它会需要倒退N-1个字符."))
   (Item 177 "Gosper"
    (P (Title "以增量方式画曲线")
       "某些绘图仪和显示器受到约束, 只能用格子的点之间的一列王步来近似曲线.")
    (P "许多曲线和轮廓线都可以由" (m (= (@ F X Y) 0)) "来定义, 其中" (m F)
       "在曲线的相对两侧改变符号. 以下的算法能够画出大多数这样的曲线, 它比多边形逼近更加精确, 并且比搜索只有一步之遥的"
       (Q "下一个") (m X) "和" (m Y) "的技术更加容易.")
    (P "我们观察到, 格点的一种好的选择恰恰是这样的点, 在其中某一个上求值时, " (m F)
       "与它的四个直接邻居中的一个或多个上的值相比, 符号相反且绝对值更小. {原注: 在平局的情况下, 即"
       (m F) "在相邻的点上具有绝对值相等而符号相反的值时, 不要两个点都选取, 而是要对 (比方说) "
       "外侧的那个点有某种任意但一致的偏好. 在例子中, 这个问题在C2处不可能产生, 因为不等式" (m (>= F X)) "其实是"
       (m (> F (neg (par (+ (- F (: 2 X)) 1))))) "或者" (m (> F (- X .5)))
       ".} 如果在曲线附近, " (m F) "随着到曲线的距离是单调的, "
       "那么这倾向于选取曲线所穿过的每条方格纸线段的较近的端点.")
    (P "首先, 将曲线分成若干段弧, 使得在每段弧内, 曲线的切线都位于某一个45度的半象限之内. 我们可以证明, 对于合理的"
       (m F) ", 只需要两种不同的增量 (比方说北和西北) 就可以访问所要的点.")
    (P "因此, 我们每一步都会改变一个坐标 (递增" (m Y) "), 而我们只需检查改变另一个坐标 (递减" (m X)
       ") 是否会减小" (m F) "的绝对值. (如果" (m F) "随" (m Y) "增加, 那么"
       (m (> (@ F X (+ Y 1)) (neg (@ F (- X 1) (+ Y 1))))) "意味着递减" (m X) ".) 常常可以对" (m F)
       "加以处理, 使得不等式简化, 并使得" (m F) "易于从" (m X) "和" (m Y) "以增量方式计算.")
    (P "作为例子, 以下计算圆"
       (mb (= F (- (+ (^ X 2) (^ Y 2)) (^ R 2)) 0))
       "的第一个半象限.")
    (CTable #:attr* '((cellpadding "4"))
     (Row "C0:" (m (seq (<- F 0) (<- Y 0) (<- X R))))
     (Row "C1:" (m (seq (<- F (+ F (: 2 Y) 1)) (<- Y (+ Y 1)))))
     (Row "C2:" (Span "如果" (m (>= F X)) ", 那么"
                      (m (seq (<- F (+ (- F (: 2 X)) 1)) (<- X (- X 1))))))
     (Row "C3:" (Span "如果" (m (< Y (- X 1))) ", 转到C1"))
     (Row "C4:" (Span "(连接到下一段弧) 如果" (m (= Y (- X 1))) ", 那么"
                      (m (seq (<- Y (+ Y 1)) (<- X (- X 1)))))))
    (P "通过维护" (m (= Z (+ (: 2 Y) 1))) "而不是" (m Y)
       ", 还可以再抠一抠. 可以利用对称性来一次计算全部八个半象限, 或者在C2和C3处用两个PUSHJ来封闭循环, "
       "以提供第一象限的判定的回文. 对于每个象限的步数存在一个表达式, 但是它有一个依赖于中点几何的三路条件. 然而, "
       "如果知道了这个值, 那么我们可以用一个简单的循环计数来代替C3和C4, 并为C4用一个奇偶测试.")
    (P "如果可能出现有四条对角线段的" (Q "圆") (m (= R 1)) ", 那么循环必须在顶部测试 (C3在C1之前).")
    (P "所有这些都暗示, 显示器也许可以设计成具有一种增量模式, 它接受位串以及形如"
       (Q "0意味着北, 1意味着西北") "的声明. 对于曲率有限的曲线, 1100 (或者0011) 不会出现; 因此, "
       "它可以用作转义码, 但是这将会是一个恼人的限制.")
    (P "以这种方式画出的圆, 见以下插图.")
    (Fig "9" fig9 "用增量式曲线绘制算法画出的一列圆."))
   (Item 178 "Schroeppel, Salamin"
    (P "设" (m Y) "满足形如"
       (mb (= (+ (: (@ P X) (^ Y (par N))) etc (@ Q X)) (@ R X)))
       "的微分方程, 其中" (m (^ Y (par N))) "是第" (m N) "阶导数, " (m (seq P etc Q)) "和" (m R) "是"
       (m X) "的多项式 (例如, Bessel方程"
       (m (= (+ (: (^ X 2) (^ Y "&Prime;")) (: X (prime Y)) (: (- (^ X 2) (^ N 2)) Y)) 0)) "), 而"
       (m A) "是代数数. 那么" (m (@ Y A)) "可以在与" (m (: N (^ (par (ln N)) 3))) "成比例的时间内求值到"
       (m N) "位.")
    (P "此外, 对于实数" (m X) ", " (m (^ e X)) "和" (m (ln X)) "或者任何初等函数都可以在"
       (m (: N (^ (par (ln N)) 2))) "内求值到" (m N) "位. 如果" (m (@ F X)) "能够在这样的时间内求值, 那么"
       (m (@ F X)) "的逆 (用Newton法) 以及" (m (@ F X)) "的一阶导数也能. 另外, " (m (@ zeta 3)) "和"
       (m gamma) "可以在" (m (: N (^ (par (ln N)) 3))) "内完成."))
   (Item 179 "Gosper"
    (P "在字符串中搜索给定子串的程序, 总是可以通过对所寻找的串中的每个字符迭代一次取--比较--转移的序列 "
       "(在PDP6/10上是ILDB-CAIE-JRST) 来写出. 不过, 转移的目的地 (JRST的地址字段) "
       "必须作为所寻找的串的函数来计算. 令"
       (Cb "
0 1 2 3 4
  S A S S Y
  0 1 0 2 2")
       "代表程序"
       (Cb "
T0:     ILDB C,A        ;C gets next char from pointer in A
T1:     CAIE C,\"S       ;skip if it's an S
        JRST T0         ;loop back on failure
        ILDB C,A        ;next
T2:     CAIE C,\"A       ;skip if A
        JRST T1         ;could be an S
        ILDB C,A
T3:     CAIE C,\"S
        JRST T0         ;S, A, non S, so start over
        ILDB C,A        ;next
T4:     CAIE C,\"S
        JRST T2         ;could be SAS.ASSY
        ILDB C,A
        CAIE C,\"Y
        JRST T2         ;could be SASS.ASSY
;found SASSY")
       "换言之, 顶行中" (m (row > 0)) "的数是程序中的一个位置, 在那里将中间行的相应字母与输入串的一个字符作比较. "
       "如果它们不同, 那么底行中的数指明了恢复比较的位置. 如果它们匹配, 那么将中间行的下一个字符与输入串的下一个字符作比较.")
    (P "令" (m J) "为顶行中的一个数, 而" (m K) "为" (m J) "下面的数, 于是" (C "TK") "就是第" (m J)
       "个JRST的地址字段. 对于每个" (m (= J (seq 1 2 etc))) ", 我们按照如下方式计算" (m (@ K J)) ": "
       (m (= (@ K 1) 0)) ". 令" (m P) "为一个计数器, 起初为0. 对于每个后继的" (m J) ", 递增" (m P)
       ". 如果第" (m P) "个字母等于第" (m J) "个, 那么" (m (= (@ K J) (@ K P))) ". 否则的话, "
       (m (= (@ K J) P)) ", 并且" (m P) "重置为0. (" (m (@ P J))
       "是使得最初" (m P) "个字符与所寻找的串的最初" (m J) "个字符中的最后" (m P) "个字符匹配的最大的数.)"
       (Cb "
J=      0 1                             0 1 2 3 4 5
          M I S S I S S I P P I           I S S I S S I P P I
K(J)=     0 1 1 1 1 1 1 1 1 1 1           0 1 1 0 1 1 0 5 1 0

        0 1 2 3                         0 1 2 3
          C O C A C O L A                 S A S S A F R A S
          0 1 0 2 0 1 3 1                 0 1 0 2 1 3 1 1 0")
       "{译注: 表是正确的, 但是将" (m P) "一律重置为0的做法并不总能得到它们. 例如, 对于SASSY它给出0 1 0 2 1, "
       "对于SASSAFRAS中的F它给出1而不是3. 在不匹配时, 应该按照括号中" (m (@ P J)) "的定义来确定新的" (m P) ".}")
    (P "为了推广这种方法以一次搜索" (m N) "个串, 我们为每个所寻找的串产生一个由ILDB-CAIE-JRST构成的程序, "
       "并从除第一个之外的所有程序中省去最初的ILDB. 我们必须计算第" (m I) "个程序中的第" (m J)
       "个JRST的目的地" (m (@ TKM I J)) ", 它是第" (m M) "个程序中的第" (m K) "次比较的位置.")
    (P "每当启动搜索时就编译这样一个指令序列, 这也许是合理的, 因为其他方案通常需要保存字符指针或者使其倒退."))
   (Item 180 "Gosper"
    (P "在视觉信息的机器处理中可能产生的一个问题是, 在多边形的有噪声的边界上识别出角. "
       "假定你有一条折线. 如果它是一个闭合的环, 那么找出离形心 (或者任何地方) 最远的顶点. "
       "通过将这个地方当作两个端点并称其为一个角, 来打开这个环. 我们将一条折线段的角定义为到两个端点的距离之和为最大的点. "
       "这会将该段一分为二, 使得我们可以递归地进行下去, 直到我们的角并不比沿线的其他点更像角多少为止.")
    (P "向量" (m C) "离连接向量" (m A) "和" (m B) "的直线的垂直距离就是"
       (mb (% (x (- C A) (- B A)) (abs (- A B))) ",")
       "但是将它最大化可能会在非常尖的V上失败. 距离和的技巧可能会在压得非常扁的Z上失败. "
       "{译注: 原文的分母写作" (m (: 2 (abs (- A B)))) ", 应为笔误; 除以2得到的是三角形的面积与底边之比.}"))

   (Ch "hardware" "硬件")
   (Item 181 "Gosper"
    (P "这里是一个在设计浮点硬件时你也许想要设法避免的bug, 它与余200的反码指数, 补码小数的约定有关:")
    (P "1) 一个优点是, 对于定点数和浮点数, 取负和数值比较都可以用相同的指令来完成.")
    (P "2) 一个缺点是, 规格化过程的终止是有歧义的. 通常, 当符号位不等于小数的最高位时, 该数就是规格化的. "
       "对于取负的2的幂, 会出现一种特殊情形. (也就是说, " (m (neg (par (^ 2 n)))) ", 而不是"
       (m (^ 2 (neg n))) ".) 那时小数是400,,0, 而符号也是-.")
    (P "这意味着有必要检查再左移一位是否会带入一个一:"
       (Ul (Li "如果它带入一个零, 你将会过度规格化")
           (Li "如果它带入一个一, 你就应该这样做"))
       "如果你应该做却没有做, 那么舍入将会去规格化, 而当你随后重新规格化时, 规格化量将会加倍, "
       "所以你将会偏差2丁点儿 (也就是次低位). 注意舍入既可能去规格化, 也可能过度规格化, "
       "所以你不能在舍入之后就停止规格化.")
    (P "你也许可以在你的PDP-6/10上检查这一点. 例如, 将" (m (+ "201400,,0" delta)) "与负的"
       (m (+ "200777,,777777" (: 2 delta))) "相组合. 对于" (m (chain 0 <= delta <= 7777))
       ", 正确的FMP结果是负的200777,,777776, 而正确的FMPR结果是负的200777,,777777.")
    (P "过度规格化的负的2的幂在比较和大多数浮点算术中都有效. 它们在MOVN中以及作为被除数时会失败. "
       "未规格化的浮点运算对象在PDP-10上完全可行, 除了作为除数和被除数之外, 后者会遭受截断误差."))
   (Item 182 "Roe"
    (P (Title "稳压器")
       "Fairchild现在供应正电压稳压器, 按1个一批购买, 价格大约是2美元 (例如, 用于+5伏的uA7805)."))
   (Item 183 "Roe"
    (P (Title "电流镜")
       "CA3083 (和CA3084) 晶体管阵列可以用来制作精巧的电流镜. (电流镜在一根导线上提供的电流, "
       "等于从第二根导线上汲取的电流.)"))
   (Item 184 "Roe"
    (P (Title "单稳电路")
       "双MOS D型触发器 (例如CD4013AE) 可以按照如下方式来制作单稳电路:")
    one-shot)
   (Item 185 "Roe"
    (P (Title "振荡器")
       "每个人都有自己最喜欢的振荡器电路; 下面是我们喜欢的一些.")
    (P "I. 晶体, 泛音, 晶体管."
       (Br) "II. 晶体, 基频, 晶体管 (驱动至少1个TTL负载).")
    oscillator-1-2
    (P "III. 晶体, 基频, CMOS, 低频 (驱动1个TTL负载; 在5.4伏且无负载时, 汲取330微安; 使用165 KHz, 32 pf的晶体, "
       "Vcc每伏变化大约10 Hz).")
    oscillator-3
    (P "IV. 晶体, 基频, IC (Nelson的最爱, 但是要小心并且要走运, 否则它可能会以由晶体座的电容而不是由晶体决定的频率振荡; "
       "注意与非晶体振荡器V的相似性)."
       (Br) "V. 非晶体控制; 用于与IV比较.")
    oscillator-4-5
    (P "VI. 以下的间歇振荡器对于元件的值相当不挑剔, 只不过匝数比必须使得-Vb (见图) 不超过BVebo "
       "(对于硅晶体管大约是5伏).")
    oscillator-6)
   (Item 186 "Roe"
    (P (Title "FM无线电链路")
       "在我们实验室的教育工作中, 我们制造了一只电动的" (Q "海龟")
       ", 由面向儿童的语言" (Q "Logo") "中的计算机命令来控制. 以下是一个设计为计算机和海龟之间的无线电链路的发射机. "
       "输入 (调制) 是0或者+12伏; 输出大约是88MHz. 使用市售的FM调谐器作为接收机. 注意: 不管怎样, 这个发射机都是"
       (Em "非法") "的; 第15部分的低功率规则只在工作时间每15分钟少于大约1秒时才允许. "
       "除非你干扰了广播电台, 否则不用担心.")
    fm-transmitter)
   (Item 187 "Roe"
    (P (Title "电话线发射机, 接收机")
       "当我们实验室编写的国际象棋程序在参加国际象棋锦标赛时, 比赛现场的一名人类服务员移动棋子, 按棋钟, "
       "并通过一台耦合到电话线上的便携式终端与程序通信. 我们希望程序知道它的棋钟什么时候在走, "
       "即便服务员可能没有立即注意到对手已经走了棋并按了钟. 因此我们制造了一个带有微动开关的钟座来感知棋钟的状态. "
       "以下是一个10 mw的发射机, 其输入是微动开关, 其输出进入电话线. 它在两个频率之间切换, 大约是320和470 Hz. "
       "另外还画出了接收机. 输入应该至少是100 mv rms (阈值是20 mv, 过载在68伏以上), 且峰峰信噪比大于4:1. "
       "正如我们都知道的那样, 连接到电话线是非法的, 除非通过由TPC (电话公司) 提供的数据耦合器.")
    phone-transmitter
    phone-receiver)
   (Item 188 "Roe"
    (P (Title "直流电机速度伺服")
       "上面提到的 (见无线电链路, " (IRef 186) ") " (Q "海龟")
       "的一个版本使用直流电机来驱动其两个动力轮中的每一个. 既然它的路径要尽可能地直, 我们就产生一个三角形脉冲 (以代表电机的一"
       (Q "步") "), 并使电机的速度伺服于这个模拟命令. 一个额外的数字命令使能前进或者后退的运动. "
       "图I显示了一个简化的速度伺服电路. 它的缺点是, 在任意时刻, 只有可用的最大电压 (-V到+V) 的一半能够加在电机上. "
       "图II显示了海龟中实际使用的电路.")
    servo-1
    servo-2)
   (Item 189 "Roe"
    (P (Title "光耦合器")
       "当两个电路处于相差几百伏的电位, 但又希望彼此通信时, 一种解决方案是使用光耦合器. "
       "它们采用一个靠近光敏器件放置的发光器件. 二极管是响应非常快的传感器, 但是来自光敏晶体管的信号要强得多. "
       "图中所示是一种折衷方案, 它将晶体管用作二极管, 并辅以巧思, 以使 (从输入到输出的) 延迟从10微秒降到1微秒.")
    optical-coupler)
   (Item 190 "Roe"
    (P (Title "光电阴极电流振荡器")
       "在我们的第四个与计算机接口的图像感知设备TVD (其实是析像管, 而不是TV) 中, 光电阴极处于负几千伏. 尽管如此, "
       "我们仍希望感知它所汲取的电流, 因为过电流时应该关闭光电阴极电压, 以避免损坏光电阴极. 以下的电路在10伏时汲取不超过400微安 "
       "(输出20 KHz时; 10 KHz时大约200微安), 并且将电流信息作为送往T2的频率耦合出去, T2的线圈缠绕在一个陶瓷铁氧体的相对两侧.")
    photocathode-oscillator)
   (Item 191 "Roe"
    (P (Title "偏转放大器")
       "上面提到的TVD使用一个经过非常仔细的设计的印刷电路放大器, 来为其磁偏转线圈提供电流. 除了随图的注释之外, "
       "我们提交它时不再作进一步的解释或提醒.")
    (P "注释:"
       (Ol (Li "除非另有注明, 电阻为10%, 1/4瓦.")
           (Li "电容以微法/伏为单位; 电解电容为铝质.")
           (Li "二极管1N4727, 1N4154, 1N4009等; 在1毫安正向电流下, 存储电荷不超过80皮库仑.")
           (Li "1D103 = GE热敏电阻, 安装在主散热器的中央.")
           (Li "220J = Analog Devices斩波放大器.")
           (Li "* = 温度保护电路 (过温切断).")
           (Li "Q2, Q3, Q4, Q5, Q6, Q12, Q13, Q14, Q15, Q16安装在一个每瓦1摄氏度的散热器上 (例如Wakefield 621K, "
               "在Rotron Muffin风扇前1/2英寸). 外壳温度最高大约70摄氏度. 将散热器接地并使晶体管绝缘.")
           (Li "所有晶体管均为Motorola.")
           (Li "所有齐纳二极管均为1瓦.")
           (Li "VE48X = Varo; 可以是两个2 A 50 PIV的快恢复二极管.")
           (Li "输出电容大约800 pf; 临界阻尼的阻尼R大约150欧姆.")
           (Li "在4微秒内从+ (或-) 2 A摆到- (或+) 2 A; 偏转线圈热端的dE/dt大约是十亿v/sec.")
           (Li "布局是关键的, 就像大多数快速高增益电路那样."
               (Ol #:attr* '((type "A"))
                   (Li "旁路和引线电感: 应该使用短而宽的条带 (或者更好的是接地平面) 作为接地母线, 并使用引线尽可能短的陶瓷电容来旁路. "
                       "最好的旁路电容是Allen-Bradley CL系列.")
                   (Li "接地环路: 参考地 (三角形) 和电源地必须只在感测电阻的冷端互连; 注意避免杂散电流流经信号输入的冷端.")
                   (Li "一般地, 这个设备应该像144 MHz发射机那样来构造, 以避免它变成一台发射机.")))
           (Li "100 pf的稳定电容也许需要更大一些, 以减小追摆和振铃, 这对建立时间的改善可能会超过减小了的增益带宽使其增加的量.")))
    (CTable #:attr* '((cellpadding "3"))
     (Row "Q1, Q12, Q13" "MPS-U01") (Row "Q11, Q2, Q3" "MPS-U51") (Row "Q4, Q5, Q6" "2N5194")
     (Row "Q14, Q15, Q16" "2N5191") (Row "Q7" "MPS-U02") (Row "Q17" "MPS-U52")
     (Row "Q8, Q19" "2N3906") (Row "Q9, Q18" "2N3904"))
    deflection-amplifier)
   ))
