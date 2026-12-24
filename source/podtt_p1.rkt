#lang racket
(provide podtt_p1)
(require SMathML "podtt_defs.rkt")
(define-syntax-rule (define-code* (id str) ...)
  (begin
    (define id (Code str))
    ...))
(define-code*
  (:A "A")
  (:B "B")
  (:b "b")
  (:n "n")
  (:m "m")
  (:l "l")
  (:x "x")
  (:f "f")
  (:Nat "Nat")
  (:String "String")
  (:Token "Token")
  (:List "List")
  (:Vec "Vec")
  (:head "head")
  (:tail "tail")
  (:append "append")
  (:filter "filter")
  (:filterLen "filterLen")
  (:nary "nary")
  (:apply "apply")
  (:sprintf "sprintf")
  (:toks "toks")
  (:args "args")
  (:loop "loop")
  (:refl "refl")
  (:subst "subst")
  (:lemma "lemma")
  (:xs "xs")
  (:ls "ls"))
(define podtt_p1
  (list
   (H2. "引论" #:id "ch-1")
   (P "本书的其他五章从第一原理出发, 定义了一系列越来越复杂的依赖类型论, 说明其动机, 并加以分析. "
      "本章的目的则颇为不同: 从" (Em "用户") "的视角引入全谱依赖类型论的基本概念" -- 
      "类型依赖与项依赖, 定义相等, 以及命题相等. 毕竟, 如果对抽象概念可能如何应用毫无了解, "
      "那么是很难理解它们的.")
   (P "为此, 我们必须选定一个看待依赖类型论的视角. 不论好坏, 我们在本章中选择将其看作一种有类型的函数式编程语言, "
      "并使用Agda句法 " (Bib "Agda") ". 任何选择都可能会疏远一部分读者, "
      "但我们希望大多数读者至少能够部分地跟上叙述. 我们向你保证, 本书其余部分与本章颇为不同, "
      "而且相当自足, 尽管可能缺乏顶层的动机. 特别地, 本书其余部分并不假定读者熟悉编程.")
   (P (B "本章内容") " 在" (SecRef "1.1") "中, 我们通过带有长度索引的向量这个传统的例子来引入依赖类型. 在"
      (SecRef "1.2") "中, 我们把注意力转向全谱依赖以及定义相等的作用, 研究" :sprintf
      "的一个依赖类型实现. 最后, 在" (SecRef "1.3")
      "中我们发现, 即便是给简单的列表处理函数定型也可能需要归纳的等式推理, "
      "这促使我们引入" (Em "命题相等") "以及有类型函数式编程与形式逻辑之间的"
      (Em "命题即类型") "对应.")
   (P (B "本章目标") " 在本章结束时, 你将能够:")
   (Ul (Li "给出全谱依赖的例子.")
       (Li "解释定义相等在类型检查中的作用, 以及它如何并且为何不同于通常的闭项求值.")
       (Li "解释命题相等在类型检查中的作用."))
   ;1.1
   (H3. "均匀依赖: 以长度为索引的向量" #:id "sec-1.1")
   (P "说一个编程语言是有类型的, 这是什么意思? 在整本书中, 我们都将把一个语言的(静态)类型系统视为它的"
      (Em "文法") ", 而不是可以启用或禁用的众多静态分析中的一种. "
      "{原注: 后一种视角是成立的, 但我们希望明确地区分作为(结构性)文法的类型, "
      "和那些性质上可能是非局部的, 非结构性的或者在代换下不稳定的静态分析.} "
      "的确, 正如句法分析器可以把括号不匹配的程序当作无意义的东西拒绝, "
      "或者无类型语言的解释器可以把包含未绑定标识符的程序当作无意义的东西拒绝, 类型检查器也可以把程序"
      (Code "1 + \"hi\"") "当作无意义的东西拒绝, 理由是" -- "与前两个例子非常相似" -- 
      "没有办法成功地对它求值.")
   (P "类型系统将一个语言中括号匹配, 作用域良好的表达式划分为一集集合. " (Em "类型") :Nat
      (Em "的表达式") "是那些" (Q "显然") "会计算出自然数的表达式, 例如自然数字面量 (" (Code "0") ", "
      (Code "1") ", " (Code "120") "), 算术表达式 (" (Code "1 + 1") ") 以及返回自然数的被完全应用的函数 ("
      (Code "fact 5") ", " (Code "atoi \"120\"") "); 类型" :String "的表达式是那些显然会计算出字符串的表达式 ("
      (Code "\"hi\"") ", " (Code "itoa 5") "); 而对于任意的类型" :A "和" :B ", 类型" (Code "A → B")
      "的表达式是那些显然会计算出函数的表达式, 当传给这些函数一个类型为" :A
      "的输入时, 它们显然会计算出一个类型为" :B "的输出.")
   (P "我们所谓的" (Q "显然") "是什么意思? 人们通常坚持要求类型检查完全自动化, "
      "就像句法分析和标识符解析那样. 鉴于确定程序的结果一般而言是不可判定的, "
      "任何自动化的类型检查过程必然只会计算出那些得到(例如)自然数的程序的集合的一个保守的下近似. "
      "(同样, 语言也可能抱怨未绑定的标识符, 即便是在那些可以求值而不发生运行时错误的程序中!)")
   (P "因此, 类型系统的目标是尽可能多地排除不受欢迎的程序, 而又不排除太多受欢迎的程序. "
      "这两个概念都是主观的, 取决于人们想要排除哪些运行时错误, 以及想要支持哪些编程惯用法. "
      "语言设计者投身于一个永无止境的过程, 即不断改良他们的类型系统, 以排除更多的错误, 接受更多正确的代码. "
      "全谱依赖类型可以被看作这个设计空间中的一个极端点, 因为它们能够捕获函数式程序高度精致的不变量, "
      "我们马上就会看到这一点.")
   (P "每一份对依赖类型的介绍都从向量这个例子开始, 即带有指定长度的列表. 我们提前一步, "
      "先考虑带有指定元素类型的列表, 这个类型已经展现了一种基本形式的依赖.")
   (P (B "以类型为参数") " 函数式编程语言中最基本的数据结构之一是" (Em "列表")
      ", 它要么为空 (记作" (Code "[]") "), 要么由一个元素" :x "添加到一个列表" :xs
      "上构成 (记作" (Code "x :: xs") "). 有类型的语言通常要求列表的所有元素都具有相同的类型, "
      "以便追踪它们支持什么操作.")
   (P "记录这一信息的最简单方式是为每种元素类型都设置一个单独的列表类型: "
      (Code "ListOfNats") "要么为空, 要么是一个" :Nat "添加到一个" (Code "ListOfNats") "上; "
      (Code "ListOfStrings") "要么为空, 要么是一个" :String "添加到一个" (Code "ListOfStrings") "上; 等等. "
      "{原注: 就目前而言, 读者应该把下面代码中的" (Code "− : Set") "理解为意为" (Q "− 是一个类型") "的记号.}"
      (CodeB "data ListOfNats : Set where
  [] : ListOfNats
  _::_ : Nat → ListOfNats → ListOfNats

data ListOfStrings : Set where
  [] : ListOfStrings
  _::_ : String → ListOfStrings → ListOfStrings"))
   (P "这种策略显然会导致类型系统层面的重复, 但它也会造成代码重复, 因为对任意元素类型都均匀地工作的操作 "
      "(例如反转列表) 必须定义两次, 对于" (Code "ListOfNats") "和" (Code "ListOfStrings")
      "这两个看似无关的类型各一次.")
   (P "函数" -- "以项为索引的项" -- "允许程序员把一系列操作写一次, 然后在许多不同的输入上执行它们, "
      "从而促进代码复用; 以大致相同的方式, 我们可以通过允许类型和项以类型"
      "为参数, 并且是均匀的, 来同时解决上述两个问题. 例如, 我们可以把类型" (Code "ListOfNats") "和"
      (Code "ListOfStrings") "看作同一个类型族" :List "的两个实例 ("
      (Code "List Nat") "和" (Code "List String") "), 如下所示:"
      (CodeB "data List (A : Set) : Set where
  [] : List A
  _::_ : A → List A → List A")
      "而任何对于所有元素类型" :A "都工作的操作, 例如返回列表的第一个元素 (或者除第一个以外的所有元素), "
      "都可以写成一族操作:"
      (CodeB "head : (A : Set) → List A → A
head A [] = error \"List must be non-empty.\"
head A (x :: xs) = x

tail : (A : Set) → List A → List A
tail A [] = error \"List must be non-empty.\"
tail A (x :: xs) = xs"))
   (P "通过将" :head "部分应用于其类型参数, 我们看到" (Code "head Nat") "具有类型"
      (Code "List Nat → Nat") ", " (Code "head String") "具有类型" (Code "List String → String")
      ", 并且表达式" (Code "1 + (head Nat (1 :: []))") "具有类型" :Nat ", 而"
      (Code "1 + (head String (\"hi\" :: []))") "是不良类型的, 因为" (Code "+")
      "的第二个输入具有类型" :String ".")
   (P (B "以项作为类型的参数") " 追求完美的读者可能会觉得类型" (Code "List A")
      "不能令人满意, 因为它没有防止由于将" :head "和" :tail "应用于空列表" (Code "[]")
      "而引起的运行时错误. 我们不能仅仅扩充我们的类型以追踪哪些列表为空, 因为"
      (Code "2 :: 1 :: []") "和" (Code "1 :: []") "都非空, 但是对前者我们可以应用两次" (Code "tail Nat")
      "才会遇到错误, 而对后者只能应用一次.")
   (P "作为替代, 我们不仅以元素的类型, 而且也以列表的长度"  -- "一个类型为" :Nat "的" (Em "项")
       -- "作为列表类型的参数, 从而产生以下的类型族: "
      "{原注: 花括号" (Code "{n : Nat}") "表示由类型检查器自动推断的" (Em "隐式") "参数; 项" (Code "suc n")
      "构造自然数" (Code "n : Nat") "的后继" (Code "1 + n") ".}"
      (CodeB "data Vec (A : Set) : Nat → Set where
  [] : Vec A 0
  _::_ : {n : Nat} → A → Vec A n → Vec A (suc n)")
      "以项为参数的类型被称为" (Em "依赖类型") ".")
   (P "现在具体列表的类型提供了更多的信息" --  (Code "(2 :: 1 :: []) : Vec Int 2") "以及"
      (Code "(1 :: []) : Vec Int 1")  -- "但更重要的是, 我们可以赋予" :head "和" :tail
      "信息更丰富的类型, 以排除将它们应用于空列表的运行时错误. 我们的做法是把它们的输入类型修改为"
      (Code "Vec A (suc n)") ", 对于某个" (Code "n : Nat") ", 也就是说, 该向量的长度至少为一, 因而非空:"
      (CodeB "head : {A : Set} {n : Nat} → Vec A (suc n) → A
-- head [] is impossible
head (x :: xs) = x

tail : {A : Set} {n : Nat} → Vec A (suc n) → Vec A n
-- tail [] is impossible
tail (x :: xs) = xs"))
   (P "现在考虑连接两个向量的操作:"
      (CodeB "append : {A : Set} {n : Nat} {m : Nat} → Vec A n → Vec A m → Vec A (n + m)")
      "与我们之前的例子不同, 这个函数的输出类型的索引既不是变量" :A "或" :n ", 也不是常量" :Nat "或" (Code "0")
      ", 甚至不是构造子" (Code "suc −") ", 而是" (Em "表达式") (Code "n + m")
      ". 这引入了进一步的复杂情况, 即我们希望一旦知道了" :n "和" :m
      ", 这个表达式就能够化简. 例如, 如果我们将" :append "应用于两个长度为一的向量 (" (Code "n = m = 1")
      "), 那么结果将是一个长度为二的向量 (" (Code "n + m = 1 + 1 = 2")
      "), 我们希望类型系统能够意识到这一事实, 也就是对于类型为" (Code "Vec Nat 1") "的" :l "和" (Code "l'")
      ", 将表达式" (Code "head (tail (append l l'))") "作为良类型的表达式接受.")
   (P "因为只有当" :x "对于某个" (Code "n : Nat") "具有类型" (Code "Vec A (suc (suc n))") "时, "
      (Code "head (tail x)") "才是良类型的, 所以这个条件就相当于要求表达式" (Code "append l l'")
      "不仅具有由" :append "的类型所蕴涵的类型" (Code "Vec A ((suc 0) + (suc 0))")
      ", 而且也具有由其运行时行为所蕴涵的类型" (Code "Vec A (suc (suc 0))") ". 简而言之, 我们希望两个类型表达式"
      (Code "Vec A (1 + 1)") "和" (Code "Vec A 2") (Em "指称相同的类型") ", 而其理由在于" (Code "1 + 1") "和" (Code "2")
      (Em "指称相同的值") ". 在实践中, 我们通过允许类型检查器在" (Em "类型检查期间对类型中的表达式求值") "来做到这一点.")
   (P "事实上, 向量的长度可以是任何类型为" :Nat "的表达式. 考虑" :filter ", 它接受一个函数" (Code "f : A → Bool")
      "和一个列表, 并返回由那些使得" :f "返回" (Code "true") "的元素构成的子列表. 如果输入列表的长度为" :n
      ", 那么输出的长度是多少?"
      (CodeB "filter : {A : Set} {n : Nat} → (A → Bool) → Vec A n → Vec A ?")
      "稍加思考, 我们就会意识到这个长度根本不是" :n "的函数, 而是输入函数和列表的一个递归函数:"
      (CodeB "filter : {A : Set} {n : Nat} → (f : A → Bool) → (l : Vec A n) →
  Vec A (filterLen f l)

filterLen : {A : Set} {n : Nat} → (A → Bool) → Vec A n → Nat
filterLen f [] = 0
filterLen f (x :: xs) = if f(x) then suc (filterLen f xs) else filterLen f xs"))
   (P "和之前一样, 一旦知道了" :f "和" :l ", " (Code "filter f l : Vec A (filterLen f l)")
      "的类型就会通过对" (Code "filterLen f l") "求值而得到化简, 但是只要其中任何一个仍为变量, "
      "我们就无法通过计算了解到多少东西. 尽管如此, " :filterLen "具有许多有趣的性质: "
      (Code "filterLen f l") "至多为" :l "的长度, 无论" :l "是什么" (Code "filterLen (λ x → false) l")
      "总是" (Code "0") ", 等等. 我们将在" (SecRef "1.3") "中重新讨论这一点.")
   ((Remark #:id "e-1.1.1")
    "如果我们像类型论学者惯常做的那样, 把" :Nat "和" (Code "+")
    "看作用户定义的数据类型和其上的递归函数, 那么" :filter "使用" :filterLen "的类型与" :append "使用" (Code "+")
    "的类型完全类似. 我们希望强调, 尽管我们很容易想象自然数和加法是类型系统中享有特权的组成部分, 但是"
    :filter "表明类型索引可能需要包含任意的用户定义的递归函数.")
   (P (B "另一种方法?") " 如果我们唯一的目标是从" :head "和" :tail
      "中消除运行时错误, 我们大概有理由觉得依赖类型把情况过度复杂化了" -- "仅仅为了写出" :filter
      "的类型, 我们就需要引入一个新的函数! 的确, 有一些更简单的方法来追踪列表的长度, 如下所示.")
   (P "首先, 让我们注意到, 列表长度的下界就足以保证它非空, 因而足以保证" :head "或" :tail
      "的应用会成功; 这允许我们通过将类型索引限制为算术表达式, 以精确性换取简单性. 其次, 在上面的例子中, "
      "我们可以在两个分开的阶段中执行类型检查和" (Q "长度检查") ", 第一个阶段先将" (Code "Vec A n")
      "的每次出现都替换为" (Code "List A") ", 然后应用标准的非依赖类型检查算法. 这之所以可行, 是因为我们可以把"
      (Code "Vec A n") "中的依赖视为表达了非依赖列表类型的一个可计算的" (Em "精化")  -- "或者说子集" -- "即"
      (Code "{l : List A | length l = n}") ".")
   (P "结合这些洞察, 我们基本上可以将长度检查自动化, 方法是把" :Vec
      "的类型依赖重新表述为ML风格类型系统之上的算术不等式约束, 并且用SMT求解器和其他外部工具来检查这些约束. "
      "在非常高的层面上, 这就是Dependent ML " (Bib "Xi07") " 和Liquid Haskell " (Bib "Vaz+14")
      " 等系统所采取的方法. 例如, Dependent ML能够在以下类型上对" :filter "的通常定义进行类型检查, 而无需任何辅助的"
      :filterLen "定义:"
      (CodeB "filter : Vec A m → ({n : Nat | n ≤ m} × Vec A n)"))
   (P "像这样的精化类型系统在实践中已被证明非常有用, 并且仍在积极发展, 但是我们不会再进一步讨论它们, "
      "原因很简单: 尽管它们是" :head "/" :tail "以及许多其他例子的良好解决方案, 但它们无法处理下面讨论的全谱"
      "依赖.")
   ;1.2
   (H3. "非均匀依赖: 计算元数" #:id "sec-1.2")
   (P "到目前为止, 我们关于(以类型或项)参数化的类型的所有例子都是" (Em "均匀地") "参数化的, 即函数"
      (Code "List : Set → Set") "和" (Code "Vec A : Nat → Set")
      "并不检视它们的参数; 与此相对, 通常的项层面上以" :Nat "为定义域的函数, 例如" (Code "fact : Nat → Nat")
      ", 可以并且通常会对其输入进行分情况讨论. 特别地, 我们尚未考虑过这样的类型族, "
      "其头部的, 或者说最外层的类型构造子 (" (Code "→") ", " :Vec ", " :Nat ", 等等) 在不同索引处有所不同.")
   (P "如果一个类型论允许使用" (Em "非均匀的以项为索引的") "类型族, 例如下面这个以" :Nat "为索引的类型族, 那么我们就说它具有"
      "全谱依赖:"
      (CodeB "nary : Set → Nat → Set
nary A 0 = A
nary A (suc n) = A → nary A n")
      "尽管" (Code "Vec Nat") "和" (Code "nary Nat") "都是函数" (Code "Nat → Set")
      ", 但是后者的头部类型构造子随着索引而变化: " (Code "nary Nat 0 = Nat") "但" (Code "nary Nat 1 = Nat → Nat") ".")
   (P "使用" :nary "来计算" :n "元函数的类型, 我们现在不仅可以定义变参函数, 甚至还可以定义以变参函数作为输入的高阶函数, 例如"
      :apply ", 它将一个" :n "元函数应用于一个长度为" :n "的向量:"
      (CodeB "apply : {A : Set} {n : Nat} → nary A n → Vec A n → A
apply x [] = x
apply f (x :: xs) = apply (f x) xs")
      "当" (Code "A = Nat") "且" (Code "n = 1") "时, " :apply "将一个一元函数" (Code "Nat → Nat") "应用于"
      (Code "Vec Nat 1") "的头部元素; 当" (Code "A = Nat") "且" (Code "n = 3") "时, 它将一个三元函数"
      (Code "Nat → Nat → Nat → Nat") "应用于" (Code "Vec Nat 3") "的各个元素:"
      (CodeB "apply suc (1 :: []) : Nat
-- evaluates to 2

apply _+_ : Vec Nat 2 → Nat

apply _+_ (1 :: 2 :: []) : Nat
-- evaluates to 3

apply (λ x y z → x + y + z) (1 :: 2 :: 3 :: []) : Nat
-- evaluates to 6"))
   (P "尽管" :apply "并不是我们第一次见到类型涉及另一个递归函数的函数" -- "我们在" :filter
      "中已经见过了" -- "但这是我们第一个无法在ML风格的类型系统中直接定型的函数例子. 换一种说法, "
      (Code "nary A n → Vec A n → A") "并不是某个ML类型的精化, 因为" (Code "nary A n")
      "有时是函数类型, 但并不总是.")
   ((Remark #:id "e-1.2.1")
    "为了完整起见, 我们也可以考虑" (Em "非均匀的以类型为索引的") "类型族, 它们有各种各样的名字, 包括"
    "非参数多态, 内涵类型分析和typecase " (Bib "HM95")
    ". 它们常常充当均匀的以类型为索引的类型族的优化实现; 一个非类型论的经典例子是C++中用于动态大小数组的类型族"
    (Code "std::vector") ", 其" (Code "std::vector&lt;bool>") "实例可以用位域紧凑地实现.")
   (P "为了理解非均匀依赖的实际影响, 我们将把注意力转向一个更复杂的例子: " :sprintf "在Agda中的一个基本实现 ("
      (FigRef "1.1") "). 这个函数接受一个" :String "作为输入, 其中包含格式说明符, 例如" (Code "%u") " (表示一个" :Nat
      ") 或" (Code "%s") " (表示一个" :String "), 并且对于每个出现的格式说明符还接受一个相应类型的额外参数, "
      "然后返回一个" :String ", 其中每个格式说明符都被替换为相应的参数渲染成的" :String ".")
   (Fig "1.1" (Span :sprintf "的一个基本的Agda实现.")
        (CodeB "data Token : Set where
  char : Char → Token
  intTok : Token
  natTok : Token
  chrTok : Token
  strTok : Token

lex : List Char → List Token
lex [] = []
lex ('%' :: '%' :: cs) = char '%' :: lex cs
lex ('%' :: 'd' :: cs) = intTok :: lex cs
lex ('%' :: 'u' :: cs) = natTok :: lex cs
lex ('%' :: 'c' :: cs) = chrTok :: lex cs
lex ('%' :: 's' :: cs) = strTok :: lex cs
lex (c :: cs) = char c :: lex cs

args : List Token → Set
args [] = String
args (char _ :: toks) = args toks
args (intTok :: toks) = Int → args toks
args (natTok :: toks) = Nat → args toks
args (chrTok :: toks) = Char → args toks
args (strTok :: toks) = String → args toks

printfType : String → Set
printfType s = args (lex (toList s))

sprintf : (s : String) → printfType s
sprintf s = loop (lex (toList s)) \"\"
  where
  loop : (toks : List Token) → String → args toks
  loop [] acc = acc
  loop (char c :: toks) acc = loop toks (acc ++ fromList (c :: []))
  loop (intTok :: toks) acc = λ i → loop toks (acc ++ showInt i)
  loop (natTok :: toks) acc = λ n → loop toks (acc ++ showNat n)
  loop (chrTok :: toks) acc = λ c → loop toks (acc ++ fromList (c :: []))
  loop (strTok :: toks) acc = λ s → loop toks (acc ++ s)"))
   (P (CodeB "sprintf \"%s %u\" \"hi\" 2 : String
-- evaluates to \"hi 2\"

sprintf \"%s\" : String → String

sprintf \"nat %u then int %d then char %c\" : Nat → Int → Char → String

sprintf \"%u\" 5 : String
-- evaluates to \"5\"

sprintf \"%u%% of %s%c\" 3 \"GD\" 'P' : String
-- evaluates to \"3% of GDP\""))
   (P "我们的实现使用了从Agda标准库导入的各种类型和函数, 特别是" (Code "toList : String → List Char")
      ", 它把一个字符串转换为一个由字符 (长度为一的字符串" (Code "'x'") ") 构成的列表. 我们的实现由四个主要部分组成:")
   (Ul (Li "一个数据类型" :Token ", 它枚举了输入" :String "的所有相关成分, 即格式说明符 (例如代表" (Code "%u") "的"
           (Code "natTok : Token") "和代表" (Code "%s") "的" (Code "strTok : Token") ") 以及字面字符 ("
           (Code "char 'x' : Token") ");")
       (Li "一个函数" (Code "lex") ", 它将输入字符串 (表示为一个" (Code "List Char") ") 从左到右词法分析为一个"
           (Code "List Token") "以供进一步处理;")
       (Li "一个函数" :args ", 它将一个" (Code "List Token") "转换为一个函数类型, 其中包含" :sprintf
           "必须接受的额外参数; 以及")
       (Li :sprintf "函数本身."))
   (P "让我们首先说服自己, 我们的第一个例子能够通过类型检查:"
      (CodeB "sprintf \"%s %u\" \"hi\" 2 : String
-- evaluates to \"hi 2\"")
      "因为" (Code "sprintf : (s : String) → printfType s") ", 所以部分应用" (Code "sprintf \"%s %u\"")
      "具有类型" (Code "printfType \"%s %u\"") ". 通过求值, 类型检查器可以看到"
      (CodeB "printfType \"%s %u\" = args (strTok :: char ' ' :: natTok :: [])
                   = String → Nat → String")
      "因而" (Code "sprintf \"%s %u\" : String → Nat → String") "; 表达式的其余部分很容易通过类型检查.")
   (P "现在让我们考虑" :sprintf "的定义, 它使用了一个辅助函数" (Code "loop : (toks : List Token) → String → args toks")
      ", 其第一个参数存储着尚待处理的" :Token ", 而其第二个参数是打印已经处理过的" :Token "所累积得到的" :String
      ". 对" :loop "的定义进行类型检查需要什么? 我们可以检视一个有代表性的情况, 其中下一个" :Token "是"
      (Code "natTok") ":"
      (CodeB "loop (natTok :: toks) acc = λ n → loop toks (acc ++ showNat n)")
      "注意到" (Code "toks : List Token") "和" (Code "acc : String") "是(模式)变量, 而右侧应该具有类型"
      (Code "args (natTok :: toks)") ". 鉴于" (Code "_++_ : String → String → String") "是字符串连接, "
      "而" (Code "showNat : Nat → String") "打印一个自然数, 我们可以对右侧进行类型检查, 并且由" :loop
      "的类型观察到它具有类型" (Code "Nat → args toks") ".")
   (P "因此, 对这个子句进行类型检查要求我们将右侧的期望类型" (Code "args (natTok :: toks)") "与其实际类型"
      (Code "Nat → args toks") "协调一致. 尽管这些类型表达式颇不相似" -- "一个是函数类型, 另一个则不是" -- "但是"
      :args "的定义包含了一个有希望的子句:"
      (CodeB "args (natTok :: toks) = Nat → args toks")
      "正如我们先前" (Code "Vec A (1 + 1)") "和" (Code "Vec A 2") "的例子, 我们希望类型表达式"
      (Code "args (natTok :: toks)") "和" (Code "Nat → args toks") "指称相同的类型, 但与等式" (Code "1 + 1 = 2")
      "不同, 这里等式两侧都包含自由变量" :toks ", 所以我们不能诉诸求值, 求值是" (Em "闭") "项 (没有自由变量的项) 上的关系.")
   (P "尽管如此, 我们可以想象某种形式的" (Em "符号求值") "关系, 它将求值扩展到开"
      "项, 并且" (Em "能够") "将这两个表达式等同起来. 在这个特定的情况下, 这一步闭求值在句法上对" :toks
      "的值是不关心的, 因而即使" :toks "是变量也可以安全地应用. (同样, 重新审视先前的一个例子, 等式"
      (Code "filterLen f [] = 0") "即使对于变量" :f "也应该成立.)")
   (P "因此, 我们希望类型表达式" (Code "args (natTok :: toks)") "和" (Code "Nat → args toks")
      "指称相同的类型, 而其理由在于它们" (Em "符号求值到相同的符号值")
      ", 而为了促成这一点, 我们必须允许类型检查器在类型检查期间对类型中的表达式进行" (Em "符号求值")
      ". 由此在表达式上诱导的同余关系被称为" (Em "定义相等") ", 因为它包含像这个子句一样的定义性子句.")
   ((Remark #:id "e-1.2.2")
    "在语义上, 我们可以这样证成这个等式: 观察到将变量" :toks "替换为任何闭实例之后, "
    (Code "args (natTok :: toks)") "和" (Code "Nat → args toks")
    "都会求值到相同的类型表达式" -- "至少一旦我们定义了类型表达式的求值之后是如此" -- 
    "因而这个等式在运行时总是成立. 但是, 正如 (出于可判定性的原因) 条件" (Q "当这个表达式被应用于自然数时, 它求值为自然数")
    "是在" (Code "Nat → Nat") "处进行类型检查的必要而非充分条件, 我们并不想把这个语义条件当作定义相等的定义. "
    "不过, 假定类型系统对于给定的求值语义是可靠的, 那么它是一个必要条件. (见" (SecRef "3.4") ".)")
   (P "定义相等是全谱依赖类型论的核心概念, 因为它决定了哪些类型相等, 从而决定了哪些项具有哪些类型. "
      "在实践中, 它通常被定义为" $beta "式归约 (也称为" (: $beta $delta $zeta $iota) "-归约) 的同余闭包, 再加上某些类型处的" $eta
      "等价; 见" (ChRef "2") ".")
   ;1.3
   (H3. "证明类型等式" #:id "sec-1.3")
   (P "不幸的是, 鉴于" (ERef "1.2.2") ", 有许多类型等式的例子并不是通常的甚至符号的求值的直接后果. "
      "有时候, 这些等式是如此重要, 以至于研究者可能会尝试使它们成为定义性的" -- "也就是说, 把它们包含在定义相等关系中, "
      "并相应地调整类型检查算法 " (Bib "AMB13") ". 但是这样的项目往往是重大的研究工作, 甚至还有一些等式的例子, "
      "它们可以是定义性的, 但由于效率或可用性问题, 在实践中最好还是略去 " (Bib "Alt+01") ".")
   (P "让我们再次转向" (SecRef "1.1") "中" :filter "的例子."
      (CodeB "filter : {A : Set} {n : Nat} → (f : A → Bool) → (l : Vec A n) →
  Vec A (filterLen f l)

filterLen : {A : Set} {n : Nat} → (A → Bool) → Vec A n → Nat
filterLen f [] = 0
filterLen f (x :: xs) = if f(x) then suc (filterLen f xs) else filterLen f xs")
      "为了论证起见, 假设我们希望用恒假谓词过滤任意向量的操作返回一个" (Code "Vec A 0") ":"
      (CodeB "filterAll : {A : Set} {n : Nat} → Vec A n → Vec A 0
filterAll l = filter (λ x → false) l
-- does not type-check")
      "上面的右侧具有类型" (Code "Vec A (filterLen (λ x → false) l)") "而不是所期望的" (Code "Vec A 0")
      ", 而这里的表达式" (Code "filterLen (λ x → false) l") "无法通过(符号)求值来化简, 因为" :filterLen
      "通过对向量进行递归来计算, 而这里的向量是一个变量" :l ". 然而, 通过对" (Code "l : Vec A n")
      "可能的实例化进行归纳, 以下两者必居其一:")
   (Ul (Li (Code "l = []") ", 在这种情况下" (Code "filterLen (λ x → false) []") "定义相等于 (事实上, 求值为) "
           (Code "0") "; 或者")
       (Li (Code "l = x :: xs") ", 在这种情况下我们有定义相等"
           (CodeB "filterLen (λ x → false) (x :: xs)
= if false then suc (filterLen (λ x → false) xs) else filterLen (λ x → false) xs
= filterLen (λ x → false) xs")
           "对于任意的" :x "和" :xs ". 根据对" :xs "的归纳假设, " (Code "filterLen (λ x → false) xs = 0")
           ", 因而也有" (Code "filterLen (λ x → false) (x :: xs) = 0") "."))
   (P "通过向我们的语言添加一个" (Em "可证等式") "的类型" (Code "a ≡ b")
      ", 我们可以将这个归纳证明表示为一个计算" (Code "filterLen (λ x → false) l ≡ 0") "的递归函数:"
      (CodeB "_≡_ : {A : Set} → A → A → Set
refl : {A : Set} {x : A} → x ≡ x

lemma : {A : Set} {n : Nat} → (l : Vec A n) → filterLen (λ l → false) l ≡ 0
lemma [] = refl
lemma (x :: xs) = lemma xs")
      :lemma "的" (Code "[]") "子句应该具有类型" (Code "filterLen (λ l → false) [] ≡ 0") ", 它定义相等于类型"
      (Code "0 ≡ 0") ", 因而" :refl "能够通过类型检查. " (Code "(x :: xs)") "子句必须具有类型"
      (Code "filterLen (λ l → false) (x :: xs) ≡ 0") ", 它定义相等于" (Code "filterLen (λ l → false) xs ≡ 0")
      ", 即递归调用" (Code "lemma xs") "的期望类型.")
   (P "现在我们有了函数" :lemma ", 它为任意的" (Code "l : Vec A n") "构造一个" (Code "filterLen (λ l → false) l ≡ 0")
      "的证明, 于是我们可以证成从类型" (Code "Vec A (filterLen (λ l → false) l)") "到" (Code "Vec A 0")
      "的" (Em "强制转换") ". 在依赖类型 (这里是" (Code "Vec A : Nat → Set")
      ") 的可证相等的索引之间通行的依赖强制转换操作通常被称为" :subst ":"
      (CodeB "subst : {A : Set} {x y : A} → (P : A → Set) → x ≡ y → P(x) → P(y)

filterAll : {A : Set} {n : Nat} → Vec A n → Vec A 0
filterAll {A} l = subst (Vec A) (lemma l) (filter (λ x → false) l)"))
   ((Remark #:id "e-1.3.1")
    "上面的" :subst "操作是一个强得多的原理的特例, 该原理陈述的是每当" (Code "x ≡ y") "时, 两个类型" (Code "P(x)")
    "和" (Code "P(y)") "就是" (Em "同构") "的: 我们不仅可以进行强制转换" (Code "P(x) → P(y)")
    ", 而且根据相等的对称性也可以进行" (Code "P(y) → P(x)") ", 并且两个方向的往返都会抵消. 所以, 尽管一个证明"
    (Code "x ≡ y") "并不使类型" (Code "P(x)") "和" (Code "P(y)")
    "定义相等, 但它们在具有相同元素 (在同构意义下) 的意义上仍然是相等的.")
   (P "在依赖类型论中, " :subst "的使用非常常见; 因为依赖类型的函数既可以要求也可以确保复杂的不变量, "
      "所以我们必须频繁地证明某个函数的输出是另一个函数的有效输入. {原注: 我们的" :lemma
      "的一个更现实的变体可能会处理任何在给定列表的所有元素上返回" (Code "false")
      "的谓词, 而不仅仅是恒假谓词. 或者, 我们也可以证明对于任意的" (Code "s : String") ", " (Code "sprintf s")
      "的最终返回类型是" :String ".} 至关重要的是, 尽管" :subst "是一个弥补定义相等之不足的" (Q "逃生舱口")
      ", 但它不会导致运行时错误" -- "不同于大多数编程语言中的显式强制转换" -- "因为强制转换" (Code "P(x) → P(y)")
      "需要一个经过机器检查的" (Code "x ≡ y") "的证明.")
   (P "依赖类型" (Code "x ≡ y") "被称为" (Em "命题相等")
      ", 它或许是依赖类型论中第二重要的概念, 因为它是在理论内部可见的所有非定义性类型等式的来源. "
      "命题相等有许多表述; 它们都实现了" (Code "_≡_") ", " :refl "和" :subst
      ", 但在许多其他方面有所不同, 而且各有其独特的好处和缺点. 我们将在" (ChRef "4") "和" (ChRef "5") "中详细讨论命题相等.")
   (P "作为命题相等的设计空间的预示, 请考虑" :subst "算子本身可能也要遵守各种定义相等. 如果我们将" (Code "filterAll")
      "应用于一个闭向量" :ls ", 那么" (Code "lemma ls") "将求值为" :refl ", 所以" (Code "filterAll ls") "定义相等于"
      (Code "subst (Vec A) refl (filter (λ x → false) ls)") ". 此时, " (Code "filter (λ x → false) ls")
      "已经具有所期望的类型" (Code "Vec A 0") ", 因为" (Code "filterLen (λ x → false) ls") "求值为" (Code "0")
      ", 因而强制转换所涉及的两个类型现在是定义相等的. 理想情况下, " :subst "项在完成其工作之后现在应该消失, 而且的确, 定义相等"
      (Code "subst P refl x = x") "对于命题相等的许多版本是成立的.")
   (P (B "编程与证明") " 命题相等类型" (Code "a ≡ b") "与" :Nat ", " (Code "A → B") ", " (Code "Vec A n") ", "
      (Code "printfType s") "以及我们到目前为止见过的所有其他类型相比, 有着颇为不同的风味. "
      "这或许在我们对术语的选择上最为明显: 后面这些类型的项都表示数据或计算, 而类型" (Code "a ≡ b")
      "的项是经过机器检查的" (Em "证明") ", 其意图不是充当计算, 而是充当强制转换的证成理由.")
   (P "的确, 正如读者可能已经知道的那样, 依赖类型论不仅是一种有类型的函数式编程语言, 而且也是一种表达力丰富的高阶逻辑, "
      "它被实现在许多现代的证明助手之中, 例如Lean " (Bib "dMU21") " 和Rocq " (Bib "Rocq")
      ". 这在实践中当然很方便; 正如我们在" (Code "filterAll")
      "中所看到的, 证明定理很快就成为了依赖类型编程的重要成分.")
   (P "令人惊讶的并不是编程与证明是共生的, 而是它们事实上是同一枚硬币的两面" -- "项既是程序又是证明, "
      "类型既是程序规约又是逻辑命题" -- "这个非凡的事实有许多名字, 包括" (Em "命题即类型对应")
      ", " (Em "证明即程序对应") ", " (Em "Curry–Howard对应") "以及"
      (Em "Brouwer–Heyting–Kolmogorov解释") ".")
   (P "我们已经在" :lemma "中见证了证明即程序对应的作用, 在那里我们把一个对向量的归纳证明表现为一个递归函数"
      (CodeB "lemma : {A : Set} {n : Nat} → (l : Vec A n) → filterLen (λ l → false) l ≡ 0")
      "其中对函数子句的类型检查就相当于对归纳论证的证明检查. 我们可以更进一步: 如果" :lemma
      "是一个" (Em "依赖函数") ", 给定任意的输入" (Code "l : Vec A n") ", 它产生一个" (Code "filterLen (λ l → false) l ≡ 0")
      "的证明, 那么它也就是一个" (Em "证明") ", 所证的是" (Em "对于所有") (Code "l : Vec A n") ", "
      (Code "filterLen (λ l → false) l ≡ 0") ". 更一般地, 任何依赖函数" (Code "f : (x : A) → B(x)")
      "同时也是命题" (Fa (&: $x $A) (app $B $x)) "的证明.")
   (P "依赖函数类型只是众多暗中兼任逻辑联结词的类型之一. 作为第二个例子, 非依赖的函数类型" (Code "A → B")
      "在逻辑上对应于推出" (&==> $A $B) ", 如以下命题所示, 它断言对于所有" (Code "m, n : Nat") ", 如果"
      (Code "suc m ≡ suc n") ", 那么" (Code "m ≡ n") "."
      (CodeB "sucInjective : {m n : Nat} → (suc m ≡ suc n) → m ≡ n")
      "为什么? 知道前件" (Code "suc m ≡ suc n") "就是拥有一个证明" (Code "p : suc m ≡ suc n") ", 在这种情况下"
      (Code "sucInjective p : m ≡ n") "就是后件" (Code "m ≡ n") "的证明.")
   (P "随着我们熟悉更多的类型, 将会出现更多的例子, 但我们只再提供一个作为说明. 给定类型" :A "和" :B ", "
      "积类型" (Code "A × B") "的表达式是由" (Code "a : A") "和" (Code "b : B") "构成的序对" (Code "(a, b)")
      ". 在逻辑上, 积类型" (Code "A × B") "对应于合取" (&conj $A $B) ", 因为拥有合取" (&conj $A $B)
      "的证明就是拥有" $A "和" $B "两者的证明. 反过来, 第一和第二投影函数" (Code "fst : (A × B) → A") "和"
      (Code "snd : (A × B) → B") "证明了" (&conj $A $B) "推出" $A ", 以及分别地, 推出" $B ".")
   ((Remark #:id "e-1.3.2")
    "证明对应于程序而命题对应于类型, 这有好几种意义. 最直接但也最表面的对应是如下观察: 掌管(例如)逻辑推出的自然演绎规则, "
    "在形式上等同于掌管函数的定型规则 " (Bib "How80") ". 从哲学的视角来看, Martin-Löf的" (Em "意义解释") " " (Bib "Mar82")
    " 描述了为什么遵循直觉主义的信条, 编程和构造性证明可以被看作同一种活动. 最后, 从数学的视角来看, "
    "我们可以将类型论看作一种形式逻辑, 它允许以可计算函数进行解释 " (Bib "Hyl82") ". (关于后者的简要讨论见"
    (SecRef "3.4") ".)")
   (P "尽管许多类型作为程序规约和逻辑命题都有清晰的解释, 但我们注意到, 有些类型明显偏向于两种解读中的一种. 例如, " :Nat
      "作为数据具有清晰的意义, 但作为命题则没有, 而" (Code "a ≡ b")
      "作为命题具有清晰的意义, 但作为数据则没有 (不过请看" (ChRef "5") "!). 我们将在" (SecRef "2.7")
      "中重新讨论这个重要的问题; 就目前而言, 我们只是指出, 命题即类型对应在逻辑和编程语言两者的发展中都发挥了核心作用.")
   (H3 "延伸阅读")
   (P "我们的四类依赖" -- "类型/项依赖于类型/项" -- "令人想起广义类型系统的" (Em (Span $lambda "-立方")) ", 在其中, 我们可以用其余三种依赖形式的任意组合来扩充简单类型"
      $lambda "演算 (其函数展现了项对项的依赖) " (Bib "Bar91")
      "; 加入全部三种, 就得到了被称为构造演算的全谱依赖类型论 " (Bib "CH88")
      ". 然而, 这条工作路线的技术细节与我们在" (ChRef "2") "中的呈现有显著的不同.")
   (P "命题即类型对应以许多形式存在, 并且几十年来已被研究者扩展, 囊括了广泛的逻辑构造和编程构造. "
      "以书的篇幅进行的阐述包括" (I "Proofs and Types") " " (Bib "GLT89") " 和"
      (I "PROGRAM = PROOF") " " (Bib "Mim20") ". 尽管它对类型论很重要, 但我们只会再讨论它一次, 即在"
      (SecRef "2.7") "中.")
   (P "本章中的代码以Agda句法写成 " (Bib "Agda") ". 关于Agda中依赖类型编程的更多内容, 见"
      (I "Verified Functional Programming in Agda") " " (Bib "Stu16")
      "; 关于依赖类型的更偏向工程的视角, 见" (I "Type-Driven Development with Idris") " " (Bib "Bra17") ". "
      (SecRef "1.2") "中的" :sprintf "例子受到论文" (I "Cayenne &mdash; A Language with Dependent Types") " "
      (Bib "Aug99") " 的启发. 反过来, 要学习把Agda用作编程语言理论的证明助手, 见"
      (I "Programming Language Foundations in Agda") " " (Bib "WKS22") ".")))
