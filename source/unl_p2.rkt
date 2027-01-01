#lang racket
(provide unl_p2)
(require "unl_defs.rkt" "unl_scene.rkt")
;what the person types without a number
(define (Reply en)
  (Div #:attr* '((style "margin: 0.3em 0")) (C en)))
;the sentences written above the scenes: (Cap "Build one." "搭一个.")
(define (Cap en zh)
  (Div #:attr* '((style "text-align: center")) (I en) (if (> (string-length en) 60) (Br) "&emsp;") zh))
(define-syntax-rule (Shot n (cap ...) #:hand hand o* caption ...)
  (Fg n
      (Div (Cap . cap) ...
           (parameterize ((origin-y 440)) (apply Scene #:hand hand o*)))
      caption ...))
;where the hand grasps an object
(define (top-of name o*)
  (match-define (obj _ _ _ (list x y z) (list w d h) _)
    (findf (lambda (o) (eq? (obj-name o) name)) o*))
  (list (+ x (/ w 2)) (+ y (/ d 2)) (+ z h)))
(define-syntax-rule (Grasp n cap* name o* caption ...)
  (Shot n cap* #:hand (top-of name o*) o* caption ...))
;the successive states of the scene
(define s4 initial*)
(define s5 (with s4 (lab (move B7 '(510 280 0)) 62 12) (lab B6 12 255) (lab B10 65 345)))
(define s6 (with s5 (lab (move B6 '(0 300 500)) 12 12)))
(define s7 (with s5 (lab (move B6 '(60 440 0)) 12 255) (lab (move B10 '(600 850 1)) 25 345)))
(define s9 (with s7 (lab (move B6 '(200 650 0)) 12 255) (lab (move B7 '(200 700 300)) 15 150)))
(define s10 (with s9 (move B2 '(750 250 0))))
(define s11 (with s10 (move B1 '(230 793 500))))
(define s12 (with s10 (lab (move B7 '(200 700 300)) 45 150) (lab (move B6 '(200 650 0)) 42 258)
              (lab B5 54 30) (move B1 '(450 0 200)) (move B2 '(450 0 300))))
(define s15 (with s12 (move B4 '(600 800 401)) (lab (move B10 '(600 850 1)) 12 12)))
(define s17 (with s15 (lab (move B7 '(100 230 0)) 85 145) (lab (move B6 '(200 650 0)) 12 255)
              (move B2 '(150 80 0))))
(define s18 (with s17 (lab (move B7 '(100 230 0)) 20 150) (move B1 '(745 275 0))
              (lab (move B5 '(0 470 0)) 30 205)))
(define s19 (with s18 (move B3 '(110 210 200)) (move B5 '(150 270 400)) (lab (move B6 '(200 650 0)) 12 12)))
(define stack-en "Will you please stack up both of the red blocks and either a green cube or a pyramid.")
(define stack-zh "请你把两块红色积木和一个绿色立方体或者一个棱锥堆起来好吗.")
(define unl_p2
  (list
   (Sec "1.3" "示例对话")
   (P "本节包含一段与这个语言理解系统进行的对话的样本. 系统在一个简单的场景中执行动作, 并回答有关它的问题, "
      "场景里有一张桌子, 一只手, 一个盒子, 以及若干积木和棱锥. 小写的行由人键入, 大写的行是计算机的回应. "
      "缩进的行是评论, 描述所展示的一些特征.")
   (P "这段对话是实时进行的, " (Q "机器人") "的反应显示在一个CRT屏幕上. 文中附有插图, 以表明场景在各个时刻的状态.")
   (Say "1" "pick up a big red block." "拿起一块大的红色积木.")
   (Ans "OK." "好的.")
   (Note "系统执行一条命令时回答" (Q "OK") ". 为了拿起红色积木, 它必须把上面清空, 办法是为绿色的那块找一个空位, "
         "再把绿色的那块移走. " (FigRef "4") "表明命令发出时的场景, " (FigRef "5") "表明绿色积木正被放到一边, "
         (FigRef "6") "表明最后的结果.")
   (Shot "4" (("Pick up a big red block." "拿起一块大的红色积木.")) #:hand '(0 200 367) s4 "命令发出时的场景")
   (Grasp "5" (("Pick up a big red block." "拿起一块大的红色积木.")) 'B7 s5 "绿色积木被放到一边")
   (Grasp "6" (("Pick up a big red block." "拿起一块大的红色积木.") ("OK." "好的.")) 'B6 s6 "最后的结果")
   (Say "2" "grasp the pyramid." "抓住那个棱锥.")
   (Ans "I DON'T UNDERSTAND WHICH PYRAMID YOU MEAN." "我不明白你指的是哪个棱锥.")
   (Note "场景中有三个棱锥, 所以程序什么也不做.")
   (Say "3" "find a block which is taller than the one you are holding and put it into the box."
        "找一块比你拿着的那块更高的积木, 把它放进盒子里.")
   (Note "系统必须弄清" (Q "one") "和" (Q "it") "是什么意思, 还要用演绎来判定自己正拿着哪一块积木.")
   (Ans "BY \"IT\", I ASSUME YOU MEAN THE BLOCK WHICH IS TALLER THAN THE ONE I AM HOLDING."
        (Span "我假定你说的" (Q "它") "是指比我拿着的那块更高的积木."))
   (Note "打印出来让我们知情.")
   (Ans "OK." "好的.")
   (Note "手必须放下红色积木, 才能拿起更高的蓝色积木. " (FigRef "7") "表明其结果.")
   (Grasp "7" (("Find a block which is taller than the one you are holding and put it into the box."
                "找一块比你拿着的那块更高的积木, 把它放进盒子里.")
               ("By &ldquo;it&rdquo;, I assume you mean the block which is taller than the one I am holding."
                "我假定你说的&ldquo;它&rdquo;是指比我拿着的那块更高的积木.")
               ("OK." "好的."))
          'B10 s7 "蓝色积木被放进盒子")
   (Say "4" "what does the box contain?" "盒子里有什么?")
   (Ans "THE BLUE PYRAMID AND THE BLUE BLOCK." "蓝色棱锥和蓝色积木.")
   (Say "5" "what is the pyramid supported by?" "那个棱锥由什么支撑?")
   (Note "先前系统对" (Q "the pyramid") "的回应是" (Q "I don't understand which pyramid you mean")
         ". 现在它知道我们指的必定是刚才提到的那个.")
   (Ans "THE BOX." "盒子.")
   (Say "6" "how many blocks are not in the box?" "有多少块积木不在盒子里?")
   (Note (Q "not") "和" (Q "no") "这样的否定词, 无论出现在小句中还是名词词组中 (例如" (Q "no boxes") "), 都能处理.")
   (Ans "FOUR OF THEM." "四块.")
   (Say "7" "is at least one of them narrower than the one which i told you to pick up?"
        "它们当中至少有一块比我叫你拿起的那块更窄吗?")
   (Note "短语" (Q "at least one of them") "必须被分析为回指前一个问题, 而" (Q "the one which...") "也必须指积木. "
         "名词词组可以有复杂的数, 例如" (Q "at least one") ", " (Q "more than three") ", " (Q "exactly seven")
         "等等. 对过去事件的记忆被用来演绎出哪一块积木是" (Q "the one which I told you to pick up")
         ". 请注意其复杂的语法结构: " (Q "the one") "实际上是一个嵌得更深两层的小句的宾语.")
   (Ans "YES, THE RED CUBE." "是的, 红色立方体.")
   (Say "8" "is it supported?" "它被支撑着吗?")
   (Note "被动语态可以不带" (Q "by ...") "短语.")
   (Ans "YES, BY THE TABLE." "是的, 由桌子支撑.")
   (Say "9" "can the table pick up blocks?" "桌子能拿起积木吗?")
   (Ans "NO." "不能.")
   (Note "语义规则使这成为一个荒谬的问题, 因而答案必定是否定的.")
   (Say "10" "can a pyramid be supported by a block?" "棱锥能由积木支撑吗?")
   (Ans "YES." "能.")
   (Note "演绎系统找到了一个实际的例子, 所以它知道这是可能的.")
   (Say "11" "can a pyramid support a pyramid?" "棱锥能支撑棱锥吗?")
   (Ans "I DON'T KNOW." "我不知道.")
   (Note "这个问题有意义, 但场景中没有例子, 所以若不能考察机器人的程序, 就没有容易的办法来判断.")
   (Say "12" "stack up two pyramids." "把两个棱锥堆起来.")
   (Ans "I CAN'T." "我做不到.")
   (Note "机器人尝试, 然后失败.")
   (Say "13" "the blue pyramid is nice." "蓝色棱锥很好看.")
   (Ans "I UNDERSTAND." "我明白了.")
   (Note "这项数据被加入数据库.")
   (Say "14" "i like blocks which are not red, but i don't like anything which supports a pyramid."
        "我喜欢不是红色的积木, 但是我不喜欢任何支撑着棱锥的东西.")
   (Ans "I UNDERSTAND." "我明白了.")
   (Note "创建了两条新定理, 用来证明有关" (Q "喜欢") "的事情.")
   (Say "15" "do i like the box?" "我喜欢盒子吗?")
   (Ans "NO." "不喜欢.")
   (Note "盒子支撑着它所装的一切, 包括一个棱锥.")
   (Say "16" "do i like anything in the box?" "我喜欢盒子里的什么东西吗?")
   (Ans "YES, TWO THINGS: THE BLUE BLOCK AND THE BLUE PYRAMID." "是的, 两样东西: 蓝色积木和蓝色棱锥.")
   (Note "想来我们喜欢任何好看的东西, 而蓝色积木肯定不是红色的.")
   (Say "17" "will you please stack up both of the red blocks and either a green cube or a pyramid?"
        "请你把两块红色积木和一个绿色立方体或者一个棱锥堆起来好吗?")
   (Ans "OK." "好的.")
   (Note (Q "and") ", " (Q "or") ", " (Q "either") "等逻辑联结词在语法和语义中都有处理. 一条命令即使看上去像疑问句, "
         "也会被执行. 机器人通过" (FigRef "8") "至" (FigRef "11") "所示的一系列步骤执行这条命令. "
         "它把一个绿色立方体放到大的红色积木上 (注意它选择的是上面没有东西的那个绿色立方体), "
         "然后把小棱锥从小的红色立方体上移开, 以便用那个立方体来完成所指定的堆.")
   (Grasp "8" ((stack-en stack-zh)) 'B10 s7 "开始时的场景")
   (Grasp "9" ((stack-en stack-zh)) 'B7 s9 "绿色立方体被放到大的红色积木上")
   (Grasp "10" ((stack-en stack-zh)) 'B2 s10 "小棱锥被移开")
   (Grasp "11" (("Will you please stack up both of the red blocks and either the green cube or a pyramid."
                 "请你把两块红色积木和那个绿色立方体或者一个棱锥堆起来好吗.")
                ("OK." "好的."))
          'B1 s11 "堆搭成了")
   (Say "18" "which cube is sitting on the table?" "哪个立方体放在桌子上?")
   (Ans "THE LARGE GREEN ONE WHICH SUPPORTS THE RED PYRAMID." "支撑着红色棱锥的那个大的绿色立方体.")
   (Note "通常系统会满足于称它为" (Q "a big green cube") ", 但是既然我们问的是" (Q "which cube")
         ", 它就必须说得更具体. 在回答中使用替代名词 (例如" (Q "one") ") 和代词, 使语篇更加自然.")
   (Say "19" "is there a large block behind a pyramid?" "有大积木在棱锥后面吗?")
   (Ans "YES, THREE OF THEM: A LARGE RED ONE, A LARGE GREEN CUBE AND THE BLUE ONE."
        "是的, 有三块: 一块大的红色积木, 一个大的绿色立方体, 还有蓝色的那块.")
   (Say "20" "put a small one onto the green cube which supports a pyramid."
        "把一块小的放到支撑着棱锥的那个绿色立方体上.")
   (Note (Q "a small one") "必定与先前的短语" (Q "a large block") "形成对比, 所以这里的意思是"
         (Q "a small block") ".")
   (Ans "OK." "好的.")
   (Say "21" "put the littlest pyramid on top of it." "把最小的棱锥放到它上面.")
   (Note (Q "littlest") "这样的词不在词典中, 而是根据" (Q "little") "这样的词根形式来解释的. 现在场景如"
         (FigRef "12") "所示.")
   (Ans "OK." "好的.")
   (Grasp "12" (("Put the littlest pyramid on top of it." "把最小的棱锥放到它上面.") ("OK." "好的."))
          'B2 s12 "最小的棱锥放在小的红色立方体上")
   (Say "22" "does the shortest thing the tallest pyramid's support supports support anything green?"
        "最高的棱锥的支撑物所支撑的最矮的东西支撑着什么绿色的东西吗?")
   (Note (Q "support") "这样的词既是动词又是名词, 语法能够处理而不致混淆, 也能理解所有格. 要推算答案, 可看"
         (FigRef "13") "中的场景.")
   (Ans "YES, THE GREEN PYRAMID." "是的, 绿色棱锥.")
   (Grasp "13" (("Does the shortest thing the tallest pyramid's support supports support anything green?"
                 "最高的棱锥的支撑物所支撑的最矮的东西支撑着什么绿色的东西吗?"))
          'B2 s12 "提问时的场景")
   (Say "23" "what color is it?" "它是什么颜色?")
   (Ans "BY \"IT\", I ASSUME YOU MEAN THE SHORTEST THING THE TALLEST PYRAMID'S SUPPORT SUPPORTS."
        (Span "我假定你说的" (Q "它") "是指最高的棱锥的支撑物所支撑的最矮的东西."))
   (Note "假如我们问的是" (Q "what size is it?") " (它是多大?), 系统就会假定" (Q "it")
         "指的是绿色棱锥, 但是没有人会去问一个刚刚被称为" (Q "the green pyramid")
         "的东西的颜色, 所以它必须到更远处去寻找" (Q "it") "的指称.")
   (Ans "RED" "红色")
   (Say "24" "how many things are on top of green cubes?" "有多少东西在绿色立方体上面?")
   (Ans "I'M NOT SURE WHAT YOU MEAN BY \"ON TOP OF\" IN THE PHRASE \"ON TOP OF GREEN CUBES \"."
        (Span "我不确定你在短语" (Q "在绿色立方体上面") "中说的" (Q "在...上面") "是什么意思."))
   (Ans "DO YOU MEAN:" "你的意思是:")
   (Ans "1 - DIRECTLY ON THE SURFACE" "1 - 直接在表面上")
   (Ans "2 - ANYWHERE ON TOP OF ?" "2 - 在上面的任何地方?")
   (Note "若有多种解释, 而没有一种明显更好, 系统就必须向用户询问更多的信息. 这些释义是随" (Q "on")
         "的词典定义一起给出的, 而当消解歧义的启发式不够用时, 就会自动询问更多的信息. "
         "当" (Q "it") "或" (Q "they") "这样的代词意义不清时, 也会出现这样的询问.")
   (Reply "2")
   (Ans "THREE OF THEM." "三样.")
   (Say "25" "had you touched any pyramid before you put the green one on the little cube?"
        "在你把绿色的那个放到小立方体上之前, 你碰过任何棱锥吗?")
   (Ans "YES, THE GREEN ONE." "是的, 绿色的那个.")
   (Note "系统根据它的记忆演绎出所指的是哪个事件, 并且能在时间上把其他事件与之联系起来. 分析包括动词词组的复杂时态, "
         "还有专门的设施来记录" (Q "have") "这样的不规则动词的各种形式.")
   (Say "26" "when did you pick it up?" "你是什么时候把它拿起来的?")
   (Ans "WHILE I WAS STACKING UP THE RED CUBE, A LARGE RED BLOCK AND A LARGE GREEN CUBE."
        "在我把红色立方体, 一块大的红色积木和一个大的绿色立方体堆起来的时候.")
   (Note "通过说出当时正在处理的主要目标来描述一个时间.")
   (Say "27" "why?" "为什么?")
   (Note "系统记住紧接在前的句子, 以便理解像这样以及下面那些问题.")
   (Ans "TO GET RID OF IT." "为了把它弄走.")
   (Note "通过记录原来的子目标树中选定的部分, 系统对它自己的动机有一定的理解.")
   (Say "28" "why did you do that?" "你为什么那样做?")
   (Ans "TO CLEAN OFF THE RED CUBE." "为了清空红色立方体的上面.")
   (Note (Q "that") "指的是回答中提到的动作.")
   (Say "29" "why did you clear off that cube?" "你为什么要清空那个立方体的上面?")
   (Note "这里, " (Q "that") "意为刚刚指称过的那个.")
   (Ans "TO PUT IT ON A LARGE GREEN CUBE." "为了把它放到一个大的绿色立方体上.")
   (Say "30" "why did you do that?" "你为什么那样做?")
   (Ans "TO STACK UP THE RED CUBE , A LARGE RED BLOCK AND A LARGE GREEN CUBE."
        "为了把红色立方体, 一块大的红色积木和一个大的绿色立方体堆起来.")
   (Say "31" "why did you do that?" "你为什么那样做?")
   (Ans "BECAUSE YOU ASKED ME TO." "因为你叫我这样做.")
   (Note "它记得的是它做了什么, 而不是请求的措辞.")
   (Say "32" "how did you do it?" "你是怎样做的?")
   (Note (Q "it") "指的是上一个问题中提到的动作, 而不是回答中的.")
   (Ans (string-append "BY PUTTING A LARGE RED BLOCK ON THE TABLE ; THEN LETTING GO OF IT ; "
                       "THEN PUTTING A LARGE GREEN CUBE ON IT ; THEN LETTING GO OF THAT CUBE ; "
                       "THEN PUTTING THE RED CUBE ON THAT CUBE ; THEN LETTING GO OF THAT CUBE.")
        (string-append "先把一块大的红色积木放到桌子上; 然后松开它; 然后把一个大的绿色立方体放到它上面; 然后松开那个立方体; "
                       "然后把红色立方体放到那个立方体上; 然后松开那个立方体."))
   (Note "这是对为达到目标而使用的顶层子目标的描述.")
   (Say "33" "how many objects did you touch while you were doing it?" "你在做这件事的时候碰了多少个物体?")
   (Note "使用" (Q "while") "这样的词, 时间指称可以指一段时间.")
   (Ans "FOUR OF THEM." "四个.")
   (Say "34" "what did the red cube support before you started to clean it off?"
        "在你开始清空红色立方体的上面之前, 它支撑着什么?")
   (Ans "THE GREEN PYRAMID." "绿色棱锥.")
   (Note "通过记住什么被移动过, 就可能演绎出有关场景早先状态的事情. 我们可以使用小句的复杂嵌套, 例如"
         (Q "before you started to clean it off") ".")
   (Say "35" "there were five blocks to the left of the box then." "那时盒子左边有五块积木.")
   (Note (Q "then") "必定是指上一句中提到的时间.")
   (Ans "NO, ONLY FOUR OF THEM: THE RED CUBE , TWO LARGE GREEN CUBES AND A LARGE RED BLOCK."
        "不, 只有四块: 红色立方体, 两个大的绿色立方体和一块大的红色积木.")
   (Note "在对话的前面, 有关" (Q "喜欢") "的信息是照单全收的. 但是系统知道它对物体的基本性质 (包括位置) 有完全的信息. "
         "它检查任何有关位置或其他这类性质的陈述, 看看自己是同意还是不同意.")
   (Say "36" "put the blue pyramid on the block in the box." "把蓝色棱锥放到盒子里的积木上.")
   (Note "这在句法上有歧义, 但是理解起来没有歧义, 因为对应于" (Q "put the blue pyramid which is on the block in the box.")
         " (把在积木上的蓝色棱锥放进盒子里) 的分析结果在当前场景中没有意义, 而对应于"
         (Q "put the blue pyramid on the block which is in the box") " (把蓝色棱锥放到在盒子里的积木上) 的则有意义. "
         "我们可以在" (FigRef "14") "中看到当时的情形, 在" (FigRef "15") "中看到结果.")
   (Ans "OK." "好的.")
   (Grasp "14" (("Put the blue pyramid on the block in the box." "把蓝色棱锥放到盒子里的积木上."))
          'B2 s12 "命令发出时的场景")
   (Grasp "15" (("Put the blue pyramid on the block in the box." "把蓝色棱锥放到盒子里的积木上.") ("OK." "好的."))
          'B4 s15 "结果")
   (Say "37" "is there anything which is bigger than every pyramid but is not as wide as the thing that supports it?"
        "有什么东西比每个棱锥都大, 但是不如支撑它的东西宽吗?")
   (Note "系统理解" (Q "every") ", " (Q "any") ", " (Q "some") "等量词, 以及" (Q "bigger than") ", "
         (Q "as wide as") "等结构. 这里" (Q "it") "指的是同一句中的一个名词词组, 但它在分析树中高出两层.")
   (Ans "YES, THE BLUE BLOCK." "是的, 蓝色积木.")
   (Say "39" "does a steeple" "一个尖塔是否 {译注: 原文的编号从37直接跳到39, 没有38.}")
   (Ans "SORRY, I DON'T KNOW THE WORD \"STEEPLE\". PLEASE TYPE TWO SPACES."
        (Span "抱歉, 我不认识单词" (Q "STEEPLE") ". 请键入两个空格."))
   (Note "系统一看到它弄不明白的词就立即中断. 那两个空格是为了从输入缓冲区中清除在消息发出之后, 打字者看到它之前键入的任何东西.")
   (Say "40" "a \"steeple\" is a stack which contains two green cubes and a pyramid."
        (Span "一个" (Q "尖塔") "是一个包含两个绿色立方体和一个棱锥的堆."))
   (Note "引号表明我们正在定义一个新词.")
   (Ans "I UNDERSTAND." "我明白了.")
   (Say "41" "are there any steeples now?" "现在有尖塔吗?")
   (Ans "NO." "没有.")
   (Note "新定义被当作一种描述, 用来识别尖塔.")
   (Say "42" "build one." "搭一个.")
   (Ans "OK." "好的.")
   (Note "定义中给出的描述不仅足以识别物体, 也足以演绎出搭建新物体的计划. 词" (Q "one") "意为" (Q "a steeple")
         ", 而计划得到执行. 首先, 移走红色立方体和两个棱锥, 把其中一个大的绿色立方体上面清空. "
         "然后把两个绿色立方体和高的红色棱锥堆起来, 以符合描述. "
         (FigRef "16") "至" (FigRef "19") "表明初始状态, 一些中间步骤, 以及结果.")
   (Grasp "16" (("Build one." "搭一个.")) 'B4 s15 "初始状态")
   (Grasp "17" (("Build one." "搭一个.")) 'B2 s17 "中间步骤: 绿色棱锥被移开")
   (Grasp "18" (("Build one." "搭一个.")) 'B5 s18 "中间步骤: 红色棱锥被移开")
   (Grasp "19" (("Build one." "搭一个.") ("OK." "好的.")) 'B5 s19 "结果")
   (Say "43" "call the biggest block \"superblock\"." (Span "把最大的积木叫做" (Q "superblock") "."))
   (Ans "OK." "好的.")
   (Note "我们还可以给物体命名.")
   (Say "44" "have you picked up superblock since we began?" "从我们开始以来, 你拿起过superblock吗?")
   (Ans "YES." "拿起过.")
   (Say "45" "why did you drop it?" "你为什么丢下它?")
   (Ans "BY \"IT\", I ASSUME YOU MEAN THE SUPERBLOCK." (Span "我假定你说的" (Q "它") "是指superblock."))
   (Ans "I CAN'T EXPLAIN A NON-EXISTENT EVENT." "我无法解释一个不存在的事件.")
   (Note "记忆中没有任何积木被丢下的记录.")
   (Say "46" "is there anything to the right of the red pyramid?" "红色棱锥的右边有什么东西吗?")
   (Ans "YES, FOUR THINGS: THE BOX , THE RED CUBE, THE BLUE PYRAMID AND THE BLOCK NAMED SUPERBLOCK"
        "是的, 四样东西: 盒子, 红色立方体, 蓝色棱锥和名为superblock的积木")
   (Note "一旦一个物体有了名字, 这个名字就会在回应中被用来帮助识别它.")
   (Say "47" "thank you." "谢谢你.")
   (Ans "YOU'RE WELCOME!" "不客气!")
   (Note "专门的习语定义能力使我们能够加入这样的客套话, 而无需修改语法.")
   ))
