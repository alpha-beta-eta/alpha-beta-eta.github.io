#lang racket
(provide datatypes.html)
(require SMathML)
(define-syntax-rule (define-code* (id str) ...)
  (begin
    (define id (Code str))
    ...))
(define-code*
  (:repr "'a repr")
  (:basic "basic")
  (:tf2 "tf2")
  (:r1 "r1")
  (:r2 "r2")
  (:r3 "r3")
  (:ES "ES")
  (:EL "EL")
  (:PPO "PPO")
  (:PPL "PPL")
  (:trilean "trilean")
  (:trilean_shape "trilean_shape")
  (:con "con")
  (:decon "decon")
  (:decon^ "decon'")
  (:con3 "con3")
  (:decon3 "decon3")
  (:ES3 "ES3")
  (:EL3 "EL3")
  (:PPO3 "PPO3")
  (:PPL3 "PPL3")
  (:Ex3 "Ex3")
  (:tree "tree")
  (:tree_shape "tree_shape")
  (:ExT "ExT")
  (:ES3T "ES3T")
  (:EL3T "EL3T")
  (:PPO3T "PPO3T")
  (:PPL3T "PPL3T")
  (:leaf "leaf")
  (:node "node")
  (:t1 "t1")
  (:t2 "t2")
  (:complete "complete")
  (:incr "incr")
  (:sum "sum")
  (:let- "let-")
  (:lam "lam")
  (:lam2 "lam2")
  (:nil "nil")
  (:cons "cons")
  (:map "map")
  (:fexp "fexp")
  (:append "append")
  (:fold_right "fold_right")
  (:zip_with "zip_with")
  (:unused "unused")
  (:l "l")
  (:l2 "l2"))
(define-syntax SimpleTable
  (syntax-rules ()
    ((_ (x ...) ...)
     (Table
      (Tr (Td x) ...)
      ...))))
(define (Href url . html*)
  (keyword-apply A '(#:attr*) `(((href ,url))) html*))
(define (CTable #:attr* [attr* '()] . html*)
  (keyword-apply Table '(#:attr*) `(((style "margin: auto") . ,attr*)) html*))
(define (Row . x*) (apply Tr (map Td x*)))
(define (Not x) (: $neg x))
(define adts.ml
  (Li (Href "https://okmij.org/ftp/tagless-final/adts.ml" "adts.ml")
      -- "本文的完整代码."))
(define datatypes.html
  (TnTmPrelude
   #:title "代数数据类型与模式匹配"
   #:css "styles.css"
   (H1. "代数数据类型与模式匹配")
   (P "Oleg Kiselyov (okmij.org). 原文标题为" (Q "Algebraic Data Types and Pattern-Matching")
      ", 页面最后更新于2024年2月14日.")
   (H2 "翻译术语对照")
   (set-attr*
    (SimpleTable
     ("英文" "中文")
     ("tagless-final" "tagless-final (保留英文)")
     ("embedding" "嵌入")
     ("object language / metalanguage" "对象语言 / 元语言")
     ("algebraic data type (ADT)" "代数数据类型 (ADT)")
     ("pattern-matching" "模式匹配")
     ("interpretation / interpreter" "解释 / 解释器")
     ("meta-circular evaluator" "元循环求值器")
     ("pretty-printer" "美观打印器")
     ("second-class function" "第二级函数")
     ("trilean" "三值")
     ("shape" "形状")
     ("constructor / deconstructor" "构造子 / 解构子")
     ("reflect / reify" "反射 / 具化")
     ("handler" "处理函数")
     ("strictly-positive" "严格正的")
     ("unrolling" "展开")
     ("strict / non-strict / lazy" "严格 / 非严格 / 惰性")
     ("call-by-value / call-by-name / call-by-need" "按值调用 / 按名调用 / 按需调用")
     ("sharing" "共享")
     ("memoized" "记忆化的")
     ("counting interpreter" "计数解释器"))
    'align "center")
   (H2 "序言")
   (P "我们给出一种系统的方法, 用来嵌入代数数据类型以及用模式匹配对它们进行的(递归)处理, "
      "并用和以及积的递归和 (严格的和惰性的树) 的例子加以说明. "
      "该方法保留了tagless-final风格的所有优点, 特别是多重解释"
      -- "例如对同一个DSL项进行严格求值和非严格求值, 以及把它美观打印成OCaml和Lua代码. "
      "实际上, 我们可以写出带模式匹配和类型安全的Lua代码. "
      "作为另一个应用, 我们研究了在按值调用, 按名调用和按需调用下, 用右折叠模拟左折叠的效率.")
   (H2. "引言" #:id "intro")
   (P "许多tagless-final DSL嵌入的例子以带有数和函数的语言为中心. "
      "数组和列表偶尔会临时出场. 然而, 人们可能想要嵌入带元组, 和 (例如" (Code "option")
      ", 又称" (Code "Maybe") ") 以及各种树的语言. 与其为每一个特定的数据类型从头设计嵌入, "
      "理想的做法是应用一种一般的方法, 几乎是机械地完成. 迄今为止, 这样一种一般而方便的嵌入秘方一直付之阙如.")
   (P "tagless-final风格中嵌入ADT的例子很少, 因为ADT总是让人想起模式匹配" -- "ADT最大的吸引力"
      -- "而众所周知, tagless-final风格中的模式匹配很别扭. 我原本是这么以为的.")
   (P "本文展示一种" (Em "系统的") "方法, 来嵌入带ADT的语言, 以及用模式匹配对ADT进行的递归处理 "
      "(构造, 变换, 消费). 主要的想法是把对象语言 (DSL) 中的模式匹配表示为元语言中的模式匹配. "
      "以OCaml为元语言, 用" (Code "function") " (或" (Code "match") ") 对对象项进行模式匹配就变得相当方便.")
   (P "原则上, 用tagless-final风格表示数据类型并不困难. 其原理可以追溯到Gödel System T, "
      "它嵌入了自然数 (Peano数) 的数据类型, 带有构造子" (Code "0") "和" (Code "S")
      -- "以及, 重要的是, 解构子: 递归子" (Code "R") ". 下一个里程碑是Boehm和Berarducci的工作, "
      "他们证明了每个严格正的数据类型都可以在纯的有类型多态lambda演算 (System F) 中被忠实地表示, "
      "包括构造和解构.")
   (P "问题在于嵌入的方便性" -- "即在元语言中表示对象语言 (DSL) 数据类型的构造和解构的方便性. "
      "(对于Boehm-Berarducci编码, 另一个大问题是性能.) 元语言可能有方便的模式匹配语法糖 (例如"
      (Code "case") "或" (Code "match") ")" -- "但它对嵌入的DSL项的模式匹配不起作用, "
      "因为这些项可能被编码为函数或字符串. 一般而言, 嵌入的DSL项的编码是抽象的;"
      "我们只能使用所提供的构造函数和解构函数. 以单纯的" (Q "函数式") " (应用式) 风格解构DSL数据类型, "
      "很快就会变得相当丑陋. 事后看来很显然, 一切都取决于数据类型操作, 特别是解构子, 是如何设计的. "
      "毕竟, 人们可以利用元语言的模式匹配语法糖. "
      "有些讽刺的是, 关键的想法来自Boehm和Berarducci的论文 (它是许多洞见的来源).")
   (P (B "参考文献")
      (Ul (Li "William W. Tait: Intensional Interpretations of Functionals of Finite Type I. "
              "Journal of Symbolic Logic, 1967, v32, N2, pp. 198--212. Gödel System T的现代表述.")
          (Li (Href "https://okmij.org/ftp/tagless-final/course/Boehm-Berarducci.html"
                    "Beyond Church encoding:")
              " Boehm-Berarducci isomorphism of algebraic data types and polymorphic lambda-terms")))
   (H2. "基本DSL" #:id "basic")
   (P "我们从基本的DSL出发, 之后再用数据类型扩展它. 为了便于讲解, 它非常简朴, 只有整数和递归函数. "
      "带第一级函数的DSL此前已经介绍过很多次. 这一次, 为了换换花样, 也为了简单, 我们嵌入第二级函数. "
      "该语言由如下签名定义:"
      (CodeB "module type basic = sig
  type 'a repr
  val int : int -> int repr
  val (+) : int repr -> int repr -> int repr
  val recfun : (('a repr -> 'b repr) -> 'a repr -> 'b repr) ->
    ('a repr ->'b repr)

  type 'a obs
  val observe : 'a repr -> 'a obs
end"))
   (P "这个签名借助其他tagless-final教程应该可以看懂. 下面的示例基本项"
      -- "两个函数和一个函数应用" -- "进一步说明了这个语言."
      (CodeB "module ExBasic(S:basic) = struct
  open S
  let tf1 = recfun @@ fun self x -> x + int 1
  let tf2 = recfun @@ fun self x -> self (x + int 1)
  let r1 = tf1 (int 3)
end")
      "函数" :tf2 "不会终止: 我们还没有条件.")
   (P :basic "语言最直接的解释器是元循环求值器 (称为" :ES "): 它把" :repr "的DSL项映射为类型为"
      (Code "'a") "的OCaml项, 把DSL运算 (加法) 映射为OCaml的加法. 这个求值器平凡得都不值一提: "
      "如有需要, 请参见附带的源代码. 它把示例项" :r1 "求值为" (Code "4") ".")
   (P "tagless-final风格的一个特点是多重解释: 以(许多)不同的方式解释同一个DSL. "
      "例如, 我们还可以定义一个惰性求值器:"
      (CodeB "module EL = struct
  type 'a repr = unit -> 'a
  let (+) = fun x y -> fun () -> Stdlib.(+) (x ()) (y ())
  ...
  type 'a obs = 'a
  let observe : 'a repr -> 'a obs = fun x -> x ()
end")
      "目前, 它与严格的" :ES "等价. 另一类求值器是(美观)打印器. 例如, 我们可以把DSL项打印成OCaml代码:"
      (CodeB "module PPO = struct
  type 'a repr = string
  let int : int -> int repr = string_of_int

  let (+) = Printf.sprintf \"(%s + %s)\"
  ...
  type 'a obs = string
  let observe : 'a repr -> 'a obs = Fun.id
end")
      "用这个解释器, 同一个示例项" :r1 "现在求值为字符串"
      (CodeB "let rec fn_1 x_2 = (x_2 + 1) in fn_1 (3)")
      "OCaml解释器把它求值为" (Code "4") " (与" :ES "解释器直接给出的结果相同.)")
   (P "显示DSL项的方式有很多. 例如, 我们可以把它们美观打印成Lua代码"
      -- "实际上就得到了一个从DSL到Lua的编译器. 这远没有那么直接: Lua是一种面向语句的语言, "
      "就像C或Pascal一样, 区分表达式 (产生值) 和语句 (不产生值)."
      (CodeB "module PPL = struct
  type 'a repr = (string -> string) -> string
  type 'a obs = string
  ...
end")
      "用" :PPL "解释器, 同一个示例项" :r1 "现在被观察为"
      (CodeB "local function fn_1 (x_2) return (x_2 + 1)
end
print(fn_1(3))")
      "执行时, 这段Lua代码如预期打印出4.")
   (P "接下来的几章用数据类型扩展" :basic "语言, 并给出构造和处理它们的例子. 四个解释器 (两个求值器"
      :ES "和" :EL ", 两个美观打印器" :PPO "和" :PPL ") 也相应地得到扩展.")
   (P (B "版本"))
   (P "当前版本为2024年2月.")
   (P (B "参考文献") (Ul adts.ml))
   (H2. "简单的和: 三值" #:id "trilean")
   (P "现在我们通过例子来介绍系统地嵌入带数据类型的语言的方法. 第一个例子是一个简单的和数据类型. "
      "为了更有意思, 我们尝试三元的和: 三值 (trilean), 或者说符号数据类型. 因此我们定义" :trilean
      "语言, 它在" :basic "的基础上加入了三值的(抽象)类型以及它们的构造子和解构子."
      (CodeB "module type trilean = sig
  include basic

  type trilean                         (* abstract *)
  type trilean_shape = Neg | Zero | Pos

  val con : trilean_shape -> trilean repr (* general constructor *)
  val compare : int repr -> trilean repr  (* specific constructor *)
  val decon : trilean repr -> (trilean_shape -> 'w repr) -> 'w repr
  val failure : string -> 'w repr
end")
      "这个签名还引入了三值的" (Em "形状") ". 由于三值是简单的和, 它的形状同样是一个为各个分支命名的和. "
      "(在下一章我们会看到, 一般而言, 数据类型与它的形状类型差别很大.) 我们必须强调, " :trilean
      "的DSL实现是隐藏的" -- :trilean "可以是一个ADT, 也可以用别的方式实现 (两种例子我们都会看到). "
      "然而, " :trilean_shape "给了我们这个对象语言数据类型的一个" (Em "元语言视图") ". 一般构造子" :con
      "把具体的, 显式的" :trilean_shape (Em "反射") "为不透明的DSL项: 换言之, 它构造DSL数据类型的值, "
      "全部三个值. 解构子, 照字面意思, 是其逆: 它把(抽象的)DSL项" (Em "具化") "为具体的形状, "
      "让我们能够分析它. Boehm-Berarducci的一般方法会为解构子导出如下纯lambda项:"
      (CodeB "val decon' : trilean repr ->
   on_neg:(unit -> 'w) -> on_zero:(unit -> 'w) -> on_pos:(unit -> 'w) -> 'w")
      "也就是说, " :decon^ "接受三个函数 (" (Q "处理函数") "), 并根据被解构的项是哪个三值分支来调用其中之一. "
      "我们的" :decon "是它的de Morgan对偶, 把积表示为一个" (Q "否定的") "和:"
      (MB (&= (&c* (@ (Not $A)) (@ (Not $B)) (@ (Not $C)))
              (Not (@ (&+ $A $B $C)))))
      "其中" $A ", " $B "和" $C "是类型, 且" (&= (Not $X) (&-> $X $F)) ".")
   (P "我们来看看处理三值有多方便. 三值作为和, 给了我们条件处理, 让我们能写出有用的递归函数:"
      (CodeB "module Ex3(S:trilean) = struct
   open S

   let sumtorial = recfun @@ fun self n ->
   decon (compare n) @@ function
   | Zero -> int 0
   | Pos  -> n + self (n + int (-1))
   | Neg  -> failure \"neg\"

   (* This is actually a DSL macro *)
   let not x = decon x @@ function
   | Pos  -> con Neg
   | Neg  -> con Pos
   | Zero -> con Zero

   let r1 = sumtorial (int 5)
   let r2 = not (compare ((sumtorial (int 1)) + int (-2)))
end")
      "诀窍就清楚了: 解构子和显式的OCaml数据类型" :trilean_shape
      "让我们可以对本质上是DSL数据类型的项使用OCaml的模式匹配语法. 准确地说, 我们对"
      (Em "具化后的") "DSL项使用OCaml的模式匹配, 而具化后的项是OCaml数据类型的值.")
   (P "要真正运行这个例子, 我们需要" :trilean "语言的解释器. 对于元循环解释器" :ES3 " ("
      :basic "求值器" :ES "的扩展), 我们选择同样元循环的" :trilean "实现: " :trilean_shape "本身."
      (CodeB "module ES3 = struct
  include ES
  type trilean_shape = Neg | Zero | Pos
  type trilean = trilean_shape

  let con = Fun.id
  let decon = fun x k -> k x
  let compare : int repr -> trilean repr = fun x ->
    if x > 0 then Pos else if x = 0 then Zero else Neg
  ...
end")
      :Ex3 "的示例" :r1 "求值为15. {译注: 原文此处写作" (Code "Ext") ", 应为笔误.}")
   (P "对于惰性解释器, 我们以不同的方式实现三值, 即实现为整数: 仅仅因为可以这么做."
      (CodeB "module EL3 = struct
  include EL
  type trilean_shape = Neg | Zero | Pos
  type trilean = int

  let con : trilean_shape -> trilean repr = function
    | Neg  -> int (-1)
    | Zero -> int 0
    | Pos  -> int 1

  let decon : trilean repr -> (trilean_shape -> 'w repr) -> 'w repr = fun x k -> fun () ->
      match x () with
      | 0 -> k Zero ()
      | n when n > 0 -> k Pos ()
      | _  -> k Neg ()

  let compare : int repr -> trilean repr = Fun.id
  ...
end")
      "尽管三值的表示不同, DSL代码 (例子" :Ex3 ") 无从知晓, 因为" :trilean "是抽象的. 因此, "
      :EL3 "同样可以解释" :Ex3 "例子, 得到与" :ES3 "相同的结果.")
   (P "对于美观打印器, 我们使用同样的把三值表示为有符号整数的方式: " :PPO3 "是OCaml美观打印器, "
      :PPL3 "是Lua美观打印器. 后者远没有那么平凡: Lua中的" (Code "if ... then ... else ... end")
      "是语句, 不能产生值. 细节请参见附带的源代码. 下面是" :Ex3 "的示例" :r2 "被" :PPO "求值的结果:"
      (CodeB "begin match (let rec fn_9 x_10 =
begin match x_10 with
| 0 -> 0
| n when n > 0 -> (x_10 + (fn_9 ((x_10 + -1))))
| _  -> failwith \"neg\"
end in fn_9 (1) + -2) with
| 0 -> 0
| n when n > 0 -> -1
| _  -> 1
end")
      "以及被" :PPL "求值的结果:"
      (CodeB "local function fn_7 (x_8) local temp_9 = x_8
if temp_9 > 0 then return (x_8 + fn_7((x_8 + -1))) elseif temp_9 == 0 then return 0 else error(\"neg\") end
end
local temp_6 = (fn_7(1) + -2)
if temp_6 > 0 then print(-1) elseif temp_6 == 0 then print(0) else print(1) end"))
   (P (B "版本"))
   (P "当前版本为2024年2月.")
   (P (B "参考文献") (Ul adts.ml))
   (H2. "树" #:id "tree")
   (P "逻辑上, 下一步是给我们的DSL添加简单的积, 即元组. 元组能让我们写出带多个参数的递归函数. "
      "然而, 元组是一个非常简单的扩展, 比和还简单, 留作给读者的练习.")
   (P "我们直接跳到ADT的典型而有趣的情形: 积的递归和, 即树. 嵌入的思路与三值相同, 乍看之下似乎很直接:"
      (CodeB "module type tree = sig
  include trilean

  type 'a tree

  type 'a tree_shape =
    | Leaf of 'a repr
    | Node of 'a tree repr * int repr * 'a tree repr

  val con3   : trilean_shape -> trilean repr
  val decon3 : trilean repr -> (trilean_shape -> 'w repr) -> 'w repr

  val con   : 'a tree_shape -> 'a tree repr
  val decon : 'a tree repr -> ('a tree_shape -> 'w repr) -> 'w repr
end")
      "我们在" :trilean "语言中加入了抽象的树数据类型 (擅自用叶子值的类型对它进行参数化). "
      "形状数据类型说明了它究竟是哪种树: 一棵节点上为整数, 叶子类型为" (Code "'a")
      "的二叉树. 一般构造子" :con "和解构子" :decon "在树与形状之间转换. (三值的构造子和解构子被重命名为"
      :con3 "和" :decon3 ".)")
   (P "仔细观察" (Code "'a tree_shape") "就会发现它是" (Em "非递归的")
      ". 尽管树当然是一个递归的(归纳的)数据类型, 它的形状视图却不是. " :tree_shape "只揭示树的"
      (Q "表层") "形状 (可以说是展开一次), 而不是完整的形状. 这种单次展开正是Boehm和Berarducci论文的洞见.")
   (P "定义了" :tree "DSL之后, 我们来看看如何用树编写DSL程序."
      (CodeB "module ExT(S:tree) = struct
  open S
  let leaf x     = Leaf x |> con
  let node l x r = Node (l,x,r) |> con

  let t1 = node (leaf (con3 Zero)) (int 3) (leaf (con3 Pos))
  let t2 = node t1 (int 4) t1

  let complete = recfun @@ fun complete n ->
    decon3 (compare n) @@ function
      | Zero -> con (Leaf (con3 Pos))
      | Pos  -> node (complete (n + int (-1))) n (complete (n + int (-1)))
      | Neg  -> node (complete n) n (complete n)

  let not = ... (* borrow not from Ex3 *)

  let incr = recfun @@ fun incr t ->
    decon t @@ function
      | Leaf n -> leaf (not n)
      | Node (l,n,r) -> node (incr l) (n + (int 1)) (incr r)

  let sum = recfun @@ fun sum t ->
    decon t @@ function
    | Leaf n -> begin decon3 n @@ function
        | Zero | Pos -> int 0 | _ -> int (-1)
        end
    | Node (l,n,r) -> sum l + n + sum r

  let r1 = sum t2
  let r2 = t2 |> incr |> sum
  let r3 = complete (int 2) |> incr |> sum
end"))
   (P "便利的" (Q "宏") :leaf "和" :node "让我们可以轻松构造" :t1 "和" :t2
      "这样的示例树. 我们也可以用程序构造树: " (Code "complete n") "构造一棵深度为" (Code "n")
      ", 叶子为三值的完全二叉树. 深度" (Code "n") "可以是负数, 这会产生一棵无限树 "
      "(在惰性解释器中它确实可以被构造和处理). 函数" :incr "是树变换器: "
      "它把一棵树重建为节点值增加, 叶子值取反的树. 最后, " :sum "是树消费者, 对节点值和叶子值求和. "
      "示例项" :r3 "展示了一条由生产者, 变换器和消费者组成的流水线. DSL的树代码自始至终依赖模式匹配. "
      "多亏了" :tree_shape ", DSL的模式匹配几乎和OCaml的一样方便.")
   (P :tree "DSL的元循环解释器" :ES3T " (" :ES3 "的扩展)"
      (CodeB "module ES3T = struct
  include ES3
  let con3   = con
  let decon3 = decon

  type 'a tree =
    | L of 'a repr
    | N of 'a tree repr * int repr * 'a tree repr

  type 'a tree_shape =
    | Leaf of 'a repr
    | Node of 'a tree repr * int repr * 'a tree repr

  let con   : 'a tree_shape -> 'a tree repr = function
    | Leaf n -> L n
    | Node (l,n,r) -> N (l,n,r)

  let decon : 'a tree repr -> ('a tree_shape -> 'w repr) -> 'w repr = function
    | L n -> fun k -> k (Leaf n)
    | N (l,n,r) -> fun k -> k (Node (l,n,r))
end")
      "清楚地表明了树与其形状的区别: 前者是递归的(归纳的)数据类型, 后者则不是. 解构子把树"
      (Q "展开") ", 但只展开一次; 构造子" :con "再把它" (Q "卷回") ". 现在我们可以运行DSL代码"
      :ExT "; 例如, " :r3 "求值为" (Code "3") ".")
   (P "惰性求值器同样直接:"
      (CodeB "module EL3T = struct
  include EL3

  type 'a tree =
    | L of 'a repr
    | N of 'a tree repr * int repr * 'a tree repr

  type 'a tree_shape =
    | Leaf of 'a repr
    | Node of 'a tree repr * int repr * 'a tree repr
  ...
end")
      "这里我们让" :tree "本身以及它的节点值和叶子值都是非严格的. 我们也可以让树在叶子上是严格的 (把"
      (Code "L of 'a repr") "换成" (Code "L of 'a") "), 或者在节点值上严格, 或者两者都严格. "
      :EL3T "求值器同样能解释示例代码" :ExT ", 结果也相同. 它还能做更多: 它让我们可以构造一棵带无限分支的树, "
      "对它进行变换, 并有意义地处理它 (找出从根到树的最短路径的长度). 附带的代码给出了完整的例子. "
      "只要树中至少有一条有限路径, 程序就会终止并返回其长度. 我们原样使用了" :ExT "中的" :complete
      "构造函数: " (Code "complete (int (-1))") "并不发散, 而是真的产生一棵无限树. 因此, 严格性不是DSL的性质"
      -- "它是解释器的性质. 同一份DSL代码确实可以用不同的方式解释" -- "这正是tagless-final方法的特点.")
   (P "DSL代码也可以被解释为产生代码的打印表示, 打印成OCaml (用" :PPO3T ") 或Lua (用" :PPL3T
      "): 参见源代码. 例如, " :ExT "的示例项" :r3 "打印成Lua时是这样的:"
      (CodeB "local function fn_41 (x_42) local temp_50 = x_42
if temp_50.left then return ((fn_41(temp_50.left) + temp_50.nv) + fn_41(temp_50.right)) else local temp_51 = temp_50.leaf
if temp_51 > 0 then return 0 elseif temp_51 == 0 then return 0 else return -1 end end
end

local function fn_43 (x_44) local temp_48 = x_44
if temp_48.left then return {left=fn_43(temp_48.left); nv=(temp_48.nv + 1); right=fn_43(temp_48.right)} else local temp_49 = temp_48.leaf
if temp_49 > 0 then return {leaf=-1} elseif temp_49 == 0 then return {leaf=0} else return {leaf=1} end end
end

local function fn_45 (x_46) local temp_47 = x_46
if temp_47 > 0 then return {left=fn_45((x_46 + -1)); nv=x_46; right=fn_45((x_46 + -1))} elseif temp_47 == 0 then return {leaf=1} else return {left=fn_45(x_46); nv=x_46; right=fn_45(x_46)} end
end

print(fn_41(fn_43(fn_45(2))))"))
   (P "与" :r3 "项本身相比较, 可以说我们获得了一种编写带模式匹配" -- "以及类型安全" -- "的Lua代码的方法.")
   (P (B "版本"))
   (P "当前版本为2024年2月.")
   (P (B "参考文献") (Ul adts.ml))
   (H2. "代数数据类型与严格性的度量" #:id "data-type")
   (P "许多DSL不仅处理整数, 浮点数或字符串, 也处理元组, 选项, 记录, 数组, 列表这样的复合数据类型. "
      "它们同样可以用tagless-final风格表示. 数组很直接: 我们只需要像OCaml的Array模块那样引入运算"
      (Code "make") ", " (Code "length") ", " (Code "get") "和" (Code "set")
      ". 代数数据类型更有趣: 我们不仅希望能构造它们, 还希望能解构它们, 即对它们进行模式匹配. "
      "带代数数据类型的编程语言通常有专门的模式匹配语法. 在嵌入式DSL中重现这种语法糖很困难"
      -- "但如果宿主语言表达力足够强, 也并非不可能. 本文给出这样一个例子, 引入一个带列表的eDSL, "
      "并用它进行标准的基于模式匹配的列表处理. 列表是代数数据类型的原型例子, "
      "涵盖了元组 (即积), 变体 (即和) 以及递归.")
   (P "作为tagless-final风格所提供的多重解释的一个说明, 我们给出列表的几种解释: 严格的, 非严格的和惰性的"
      "(记忆化的). 我们还定义了" (Q "操作计数") "解释器, 它们统计cons/闭包的构造与解构次数. "
      "然后我们研究用右折叠模拟左折叠能有多高效, 以回答左折叠是否多余的问题. "
      "答案是否取决于列表的严格性和求值策略" -- "按名调用, 按值调用还是按需调用? "
      "按需调用的分析尤其棘手, 所以任何确切的计数都是受欢迎的. 在下一篇文章中, 我们将扩展计数, "
      "使其不仅报告cons/闭包分配的总量, 还报告峰值/平均分配率: 即算法的空间复杂度. "
      "我们用扩展后的计数来验证不同策略下的融合, 并检验zip能否在时间和空间上都高效地用折叠表达.")
   (P "我们以十年前描述过的最简单的带函数和整数算术的EDSL为基础. 它嵌入在OCaml中, 由下面的签名定义. "
      "该EDSL原本是用来说明各种求值策略的: 按值调用, 按名调用和按需调用. 为了这种一般性, "
      "我们引入了DSL函数的抽象类型" (Code "('a,'b) arrow") " (通常, 宿主语言的箭头类型构造子就足够了)."
      (CodeB "module type EDSL = sig
  type 'a exp				(* representation of terms *)
  type ('a,'b) arrow			(* The arrow type *)

  val int : int -> int exp
  val (+) : int exp -> int exp -> int exp
  val (-) : int exp -> int exp -> int exp

  val lam : ('a exp -> 'b exp) -> ('a,'b) arrow exp
  val (/) : ('a,'b) arrow exp -> ('a exp -> 'b exp) (* application *)
end")
      "作为语法糖, 我们为嵌入语言引入let表达式 (不要与OCaml的" (Code "let")
      "混淆), 以及常见的两参数eDSL函数 (它应该让人想起" :zip_with "):"
      (CodeB "let (let-) : 'a exp -> ('a exp -> 'b exp) -> 'b exp = fun e body ->
  lam body / e

let lam2 : ('a exp -> 'b exp -> 'c exp) -> ('a,('b,'c)arrow)arrow exp =
  fun f -> lam @@ fun x -> lam @@ fun y -> f x y")
      "它们对" (Code "EDSL") "的任何实现都是通用地定义的. 有人可能会想, " :let-
      "是不是仅仅是反向应用: " (Code "fun e body -> body e") ". 并不完全是: 这取决于解释器/求值策略, "
      "我们后面会看到.")
   (P "现在我们扩展EDSL, 加入嵌入语言列表的类型" (Code "'a list") "以及熟悉的列表构造子" :nil "和" :cons ":"
      (CodeB "type +'a list                          (* List type of the EDLS *)

val nil  : 'a list exp
val cons : 'a exp -> 'a list exp -> 'a list exp")
      "也就是说, eDSL列表要么由" :nil "构造, 要么由" :cons "构造; 后者要求第二个参数是一个已经构造好的列表. "
      "然而, 这只是列表的标准归纳定义的一部分. 第二部分说, 列表" (Em "只能") "由" :nil "和" :cons
      "构造. (我们希望并假定是全函数的) 运算" :decon "构造性地表达了这一事实: 对任何列表" :l
      ", 它确切地告诉我们构造它时用的是哪个构造子, " :nil "还是" :cons "; 若是" :cons
      ", 我们还得到该构造子所用的参数."
      (CodeB "val decon : 'a list exp -> 'w exp -> ('a exp -> 'a list exp -> 'w exp) -> 'w exp")
      "它应满足方程"
      (CodeB "decon onnil oncons nil === onnil           decon onnil oncons (cons x l) === oncons x l")
      "{译注: 按照上面" :decon "的签名, 被解构的列表是第一个参数, 所以这两个方程应读作"
      (Code "decon nil onnil oncons === onnil") "和" (Code "decon (cons x l) onnil oncons === oncons x l")
      ".} 我们称这个解构子为" (Q "惰性的") ". 我们甚至可以把解构子定义为如下形式来强调惰性"
      (CodeB "val decon : 'a list exp -> (unit -> 'w exp) -> ('a exp -> 'a list exp -> 'w exp) -> 'w exp")
      "但这并不必要. 写解构子的另一种方式是依靠宿主语言的选项和元组 (如果有的话):"
      (CodeB "val decon : 'a list exp -> ('a exp * 'a list exp) option")
      "我们称它为严格的, 原因在后面讲到这个签名的实现时就会清楚. 它的定义方程是"
      (CodeB "decon nil === None                         decon (cons x l) === Some (x,l)"))
   (P "最后, 我们需要归纳原理: 如果我们能处理" :nil ", 并且在假定能处理" :l "的情况下能处理"
      (Code "cons x l") ", 那么我们就能处理任何列表. 一言以蔽之, 我们需要" (Code "fold")
      ". 我们并不把它作为eDSL的原语引入, 而是提供编写它的工具, 因为我们下面要研究不同的折叠. "
      "因此, 我们把递归作为原语引入" -- "它和" :decon "一起, 让我们能写出折叠以及所有其他的列表处理操作."
      (CodeB "val fix : (('a,'b)arrow exp -> ('a,'b)arrow exp) -> ('a,'b)arrow exp"))
   (P "EDSL就这样定义好了, 我们可以尝试编写列表处理函数. 第一个是" :map "; 提醒一下, 它在OCaml中可以定义为"
      (CodeB "let map : ('a -> 'b) -> 'a list -> 'b list = fun f lst ->
  let rec loop l = match l with
  | []   -> []
  | h::t -> f h :: loop t
  in loop lst")
      "在我们的EDSL中, 它写成这样 (使用惰性的" :decon "):"
      (CodeB "let map : ('a,'b)arrow exp -> 'a list exp -> 'b list exp = fun fexp lst ->
  let- f = fexp in
  let loop = fix @@ fun loop -> lam @@ fun l ->
    decon l
      nil
      (fun h t -> cons (f / h) (loop / t))
  in loop / lst")
      "用严格的" :decon ", 与OCaml的" :map "代码就更相似了:"
      (CodeB "let map : ('a,'b)arrow exp -> 'a list exp -> 'b list exp = fun fexp lst ->
  let- f = fexp in
  let loop = fix @@ fun loop -> lam @@ fun l ->
    match decon l with
    | None       -> nil
    | Some (h,t) -> cons (f / h) (loop / t)
  in loop / lst")
      "我们甚至可以使用模式匹配. 有人可能会注意到, 我们的EDSL " :map
      "实际上是一个带两个参数的OCaml函数: 也就是说, 对EDSL而言, 它是一个宏. " :map
      "的这种宏形式用起来更方便 (而且如有需要, 可以用" :lam2 "转换成EDSL函数). 不过, 我们必须意识到它的第一个参数"
      :fexp "是一个EDSL表达式, 会在循环中被使用很多次. 因此, 它最好用" :let-
      "共享 (如果EDSL的解释器支持共享的话: 有些解释器不支持, 我们会看到.)")
   (P "再举几个例子: " :append ", 左折叠和右折叠, 以及" :zip_with " (在OCaml中称为" (Code "map2") "):"
      (CodeB "let append : 'a list exp -> 'a list exp -> 'a list exp = fun l1 l2 ->
  let loop = fix @@ fun loop -> lam @@ fun l1 ->
    match decon l1 with
    | None       -> l2
    | Some (h,t) -> cons h (loop / t)
  in loop / l1

let fold_right : ('a,('z,'z)arrow)arrow exp -> 'z exp -> 'a list exp -> 'z exp = fun fexp z lst ->
    let- f = fexp in
    let loop = fix @@ fun self -> lam @@ fun lst ->
      match decon lst with
      | None -> z
      | Some (h,t) -> f / h / (self / t)
    in
    loop / lst

let fold_left : ('z,('a,'z)arrow)arrow exp -> 'z exp -> 'a list exp -> 'z exp = fun fexp z lst ->
    let- f = fexp in
    let loop = fix @@ fun self -> lam2 @@ fun z lst ->
      match decon lst with
      | None -> z
      | Some (h,t) -> self / (f / z / h) / t
    in
    loop / z / lst

let zip_with : ('a,('b,'c)arrow)arrow exp -> 'a list exp -> 'b list exp -> 'c list exp
    = fun fexp l1 l2 ->
      let- f = fexp in
      let loop = fix @@ fun loop -> lam2 @@ fun l1 l2 ->
        match decon l1 with
        | None -> nil
        | Some (h1,t1) -> match decon l2 with
          | None -> nil
          | Some (h2,t2) -> cons (f / h1 / h2) (loop / t1 / t2)
      in loop / l1 / l2")
      "总而言之, EDSL代码与我们用OCaml写出的代码相当接近. 附带的代码给出了更多定义和使用列表处理函数的例子.")
   (P "要运行这些例子, 我们需要EDSL的一个实现. 首先想到的是元循环实现: EDSL函数就是OCaml函数, "
      "EDSL列表就是普通的OCaml列表. 它确实很直接, 留作给读者的练习.")
   (P "我们主要关心按名调用, 按值调用和按需调用这一族解释器, 称为" (Code "CBName") ", " (Code "CBValue")
      "和" (Code "CBLazy") " (参见较早的那篇文章: "
      (Href "https://okmij.org/ftp/tagless-final/cookbook.html#call-by-any"
            "Parameterizing expressions by the evaluation order")
      "). 它们都共享EDSL表达式和函数的同一种表示:"
      (CodeB "type 'a exp       = unit -> 'a
type ('a,'b)arrow = (unit -> 'a) -> (unit ->'b)")
      "事实上, 不同策略之间唯一的区别是" :lam "的实现. 到列表的扩展同样几乎是一致的. 下面是非严格列表:"
      (CodeB "module ListName(S:EDSL with type 'a exp = unit -> 'a
                       and type ('a,'b)arrow = (unit -> 'a) -> (unit ->'b))
 = struct
  include S
  type 'a list = Nil | Cons of 'a exp * 'a list exp

  let nil  : 'a list exp = fun () -> Nil
  let cons : 'a exp -> 'a list exp -> 'a list exp = fun x l ->
    fun () -> Cons (x,l)

  let decon : 'a list exp -> ('a exp * 'a list exp) option = fun lst ->
    match lst () with
    | Nil        -> None
    | Cons (h,t) -> Some (h,t)

  let fix : (('a,'b)arrow exp -> ('a,'b)arrow exp) -> ('a,'b)arrow exp =
    fun f -> fun () ->
      let rec fp () = f fp () in fp ()
end")
      "确实, 这里" :cons "不对它的参数求值. " :decon "为什么被称为" (Q "严格的") "也应该清楚了.")
   (P "严格列表只在" :cons "的解释上有所不同: 现在它确实对参数求值."
      (CodeB "module ListValue(S:EDSL with type 'a exp = unit -> 'a
                       and type ('a,'b)arrow = (unit -> 'a) -> (unit ->'b))
 = struct
  include ListName(S)

  let cons : 'a exp -> 'a list exp -> 'a list exp = fun x l ->
    fun () -> let xv = x () and lv = l () in
              Cons ((fun () -> xv),(fun () -> lv))
end")
      "在惰性列表中, " :cons "的参数按需求值并被共享:"
      (CodeB "module ListLazy(S:EDSL with type 'a exp = unit -> 'a
                       and type ('a,'b)arrow = (unit -> 'a) -> (unit ->'b))
 = struct
  include ListName(S)

  let share : 'a exp -> 'a exp = fun e ->
    let r = ref e in
    fun () -> let v = !r () in r := (fun () -> v); v

  let cons : 'a exp -> 'a list exp -> 'a list exp = fun x l ->
    fun () -> Cons (share x, share l)
end")
      "我们可以用" (Code "ListName(CBName)") ", " (Code "ListValue(CBValue)") "和"
      (Code "ListLazy(CBLazy)") " (甚至" (Code "ListLazy(CBValue)") ") 解释器运行列表例子, "
      "确认它们都产生相同的结果.")
   (P "但效率大概不同. 我们怎么检验? 通过定义一个计数解释器 (实际上是一个变换器), 修改" :cons ", "
      :decon "和" :lam "的定义, 来统计cons构造, decon解构以及(选定的)闭包的构建和应用的次数. "
      "细节请参见附带的源代码 (函子" (Code "ListCnt") ").")
   (P "为了感受计数器如何工作, 考虑下面的程序."
      (CodeB "let- dummy = int 0 in
let- l = cons (int 0) (cons (int 1) nil) in
let- unused = append l l in
let- l2 = append l l in
fold_right (lam2 (+)) (int 0) l2")
      "带严格列表的按值调用解释器报告: 构造了6个cons, 解构了8个, 创建了9个闭包, 应用了12次. 确实, "
      :l "贡献了2次cons构造, " :unused "中的" :append "贡献了2次构造和2次解构, " :l2 "中的append贡献相同. "
      "最后, " :fold_right "遍历整个列表, 因此进行了4次解构. 总数与计数解释器的报告相符. "
      "至于闭包, 每个" :let- "贡献一次闭包构造和一次应用. " :lam2
      "贡献一次(外层)闭包构造, 它对两个参数的应用贡献1次闭包构造和2次应用. 同样, 总数与测量结果一致.")
   (P "对于带惰性列表的惰性解释器, 同一个程序得到构造4个cons, 解构6个; 闭包统计相同. 惰性解释器不对"
      :unused "求值, 因此" (Code "append l l") "的贡献 (2个cons和2次解构) 没有发生. "
      "对于带非严格列表的按名调用解释器, 我们得到构造和解构各6个cons, 创建和应用各12个闭包. "
      :unused "同样没有被求值; 然而, 由于缺乏共享, " :l "和" (Code "lam2 (+)") "的构造被重复执行.")
   (P "现在我们把计数框架应用到几年前考虑过的一个问题: 既然左折叠很容易用右折叠表达, 它是否还值得存在:"
      (CodeB "let fold_left_via_right : ('z,('a,'z)arrow)arrow exp -> 'z exp -> 'a list exp -> 'z exp
  = fun fexp z lst ->
    let- f = fexp in
    fold_right (lam2 @@ fun e a -> lam @@ fun z -> a / (f / z / e))
      (lam Fun.id) lst / z")
      "所有其他列表操作都可以用右折叠表达. 例如" :map ":"
      (CodeB "let map : ('a,'b)arrow exp -> 'a list exp -> 'b list exp = fun fexp lst ->
  let- f = fexp in
  fold_right (lam2 @@ fun e l -> cons (f / e) l) nil lst"))
   (P "我们做一个实验: 定义如下三个基准测试, 并分别应用于大小为4和16的两个列表."
      (CodeB "let tmr l  = fold_right (lam2 (Fun.flip (-))) (int 0) l
let tml l  = fold_left (lam2 (-)) (int 0) l
let tmlr l = fold_left_via_right (lam2 (-)) (int 0) l")
      "构造和解构的cons单元的数量是可预测的: 恰好是输入列表的大小" -- "与列表的严格性或解释器无关. "
      "左折叠和右折叠处理 (基准测试" (Code "tml") "和" (Code "tmr")
      ") 恰好具有相同的复杂度: 相同的cons和闭包使用量, 同样对所有解释器都如此. "
      "下表报告了不同解释器下的 (闭包创建, 闭包应用) 计数:"
      (CTable
       #:attr* '((border "1"))
       (Row "" "左折叠或右折叠" "经由右折叠的左折叠")
       (Row "Value, 大小4" "(5, 8)" "(22, 28)")
       (Row "Value, 大小16" "(17, 32)" "(70, 100)")
       (Row "Lazy, 大小4" "(5, 8)" "(22, 28)")
       (Row "Lazy, 大小16" "(17, 32)" "(70, 100)")
       (Row "Name, 大小4" "(8, 8)" "(28, 28)")
       (Row "Name, 大小16" "(32, 32)" "(100, 100)"))
      "由于不存在" (Q "死") "代码, 带严格列表的按值调用和带惰性列表的按需调用具有相同的复杂度. "
      "按名调用可以预见地更差: 由于缺乏共享, 闭包构造更多. 用右折叠表达左折叠大约差3倍, "
      "与求值策略无关. 我们最好把左折叠保留为原语.")
   (P (B "版本"))
   (P "当前版本为2022年8月.")
   (P (B "参考文献")
      (Ul (Li (Href "https://okmij.org/ftp/tagless-final/call_by_any.ml" "call_by_any.ml")
              -- "基本的EDSL {译注: 原文此处写作EDLS, 应为笔误.}, 出现于"
              (Href "https://okmij.org/ftp/tagless-final/cookbook.html#call-by-any"
                    "Parameterizing expressions by the evaluation order")
              ".")
          (Li (Href "https://okmij.org/ftp/tagless-final/lists.ml" "lists.ml")
              -- "本文的完整代码, 含更多例子.")
          (Li (Href "https://okmij.org/ftp/Haskell/AlgorithmsH1.html#foldl"
                    "Left fold vs. right fold: theory vs. practice")
              -- "一篇较早的文章, 分析了左折叠和右折叠.")))
   ))
