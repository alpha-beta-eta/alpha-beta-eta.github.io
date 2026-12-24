# RABBIT的复现

Steele的 *RABBIT: A Compiler for SCHEME* (AI-TR-474, 1978) 的两种复现. 译文是alpha-beta-eta.github.io仓库的`source/rabbit.rkt`.

## Racket实现 (Racket 9.3 CS)

| 文件 | 内容 |
|---|---|
| `prims.rkt` | 数据原语及其副作用表 |
| `core.rkt` | 核心语言; 引用, 赋值, 副作用, 平凡性在构造结点时算出 |
| `expand.rkt` | 宏展开与alpha转换 |
| `optimize.rkt` | 元求值: beta转换, 死代码消除, 嵌套`if`, 常量折叠 |
| `cps.rkt` | 转换为延续传递风格 |
| `closure.rkt` | 闭包分析: 不需要闭包 / 只需要环境 / 完整的闭包 |
| `codegen.rkt` | 寄存器代码 |
| `machine.rkt`, `runtime.rkt` | 计数的抽象机; 翻译为Racket的后端 |
| `reference.rkt` | 直接解释未优化程序的求值器, 供测试对照 |
| `main.rkt` | 入口: `compile-program`, `run`, `racket-run`, `evaluate-program` |
| `show.rkt` | 把各阶段的结果打印为易读的文本, 供`source/rabbit_explained.rkt`使用 |

```
racket test.rkt 1000 1        # 手写的例子, 以及1000个随机程序 (种子1)
racket bench.rkt              # 步数, 分配, 跳转的计数
racket its/compare.rkt        # 与原版RABBIT的输出对照
```

与原版不同之处:

- 结点不可变, 分析结果随构造得到, 因此不需要`REANALYZE`, `ERASE-NODES`和`METAP`. 
- 过程与延续共用一种结构; 闭包是扁平的向量, 不与外层环境共享.
- 求值次序规定为从左到右. 原版将平凡的参数和`LAMBDA`表达式推迟到最后.
- 被捕获并且被赋值的变量放在盒子里.
- 改正了原版优化器的两处错误, 见下.

## 原版 (`its/`)

RABBIT 571运行于模拟的PDP-10上的ITS:

- PDP-10/its, 提交`0d427d4ca324e2bf09886d068637b74fcd577784`, 其中有`src/scheme/rabbit.571`和`nschsy.99`.
- Open SIMH V4.1-0 (`4d383732`), MacLISP 2156, NCOMPLR 2000.
- 磁盘映像`simh.tgz` (198275100字节), 来自 http://hactrn.kostersitz.com/images/.
- 都在WSL Ubuntu的`~/rabbit-its`里, 不属于本仓库. `up.sh`启动模拟器, `x.sh`向控制台发送命令.

启动后: 输入`its`回车, `ESC g`, 等到`IN OPERATION`, 按Ctrl-Z, `:login rabbit`, 然后

```
:scheme;scheme
(schload "scheme; rabbit")        ; 解释执行的RABBIT
(comfile "scheme; rabbit")        ; 编译自身, 输出到SCHEME;RABBIT LISP
```

用`:complr`编译该输出之前要改两处, 都是因为后来的MacLISP变了: `(DECLARE (@DEFINE`改为`(COMMENT (@DEFINE`
(`@`成了宏字符), `(REPLACE)`改名 (`REPLACE`成了系统函数), 然后在SCHEME中`(defun schreplace () (replace))`.
仓库里被注释掉的RABBIT构建步骤, 很可能就是因此失败的.

结果 (模拟器上的时间):

| | 总时间 | 其中GC | 净时间 |
|---|---|---|---|
| 解释执行的RABBIT编译自身 | 287.6秒 | 84.4秒 | 203.2秒 |
| 编译后的RABBIT编译自身 | 8.4秒 | 4.4秒 | 4.0秒 |

两次输出的724个顶层形式, 除记录编译时间的那条注释之外全部相同 (不计宏所用的`GENSYM`名字).

原版优化器的两处错误, 已在这个环境中确认:

- 有副作用的参数会被移进`IF`的单个分支: `(LAMBDA (P) ((LAMBDA (X) (IF P X 0)) (PRINT 'A)))`编译后, `P`为`NIL`时不再打印.
- `(EFFDEF RPLACD (RPLACA) NONE)`应为`(RPLACD)`: `CDR`会被移到`RPLACD`之后, 例子的结果是`1`, 应为`2`.

`corpus.sexp`是试验用的15个函数, `show.out`和`run.out`是控制台记录, `original.sexp`由前者整理而成.
