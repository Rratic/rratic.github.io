+++
title = "无类型 λ 演算及其通用性"
date = 2025-03-22
updated = 2026-12-30

[extra]
math = true

[taxonomies]
categories = ["基石"]
+++

本文讨论 Alonzo Church 发明的**无类型 λ 演算**（λ-calculus）。这是一个类型论与计算理论的基础模型。

<!-- more -->

本站提供了一个[在线演绎器](/playground/lambda-calculus/)，其中使用 `@eval` 命令仅会使用 [β-归约](#evaluation-rules)按[正则次序](#evaluation-order)进行求值，使用 `@simp` 会额外尝试使用 [η-等价](#evaluation-rules)进行简化。输出使用 de Brujin 无名表示（`#i` 表示从里到外第 $i$ 层函数声明对应的参数）。

## 语法 {#grammar}
### λ-表达式 {#lambda-expression}
λ 演算的语法可以递归地给出。[^paper-invention]一个 λ-表达式是有限次使用以下规则得到的表达式。
* 变量名是 λ-表达式，如 $x$
* 函数声明是 λ-表达式，写作 $\lambda x.\ E$，其中 $x$ 是变量名，表示参数；$E$ 是 λ-表达式，表示函数体，理解为创建了一个匿名的函数，满足 $f(x) = E$
* 函数应用是 λ-表达式，写作 $E_1\ E_2$，其中 $E_1, E_2$ 都是 λ-表达式，理解为把 $E_1$ 作用于 $E_2$，即一般语境所说的 $E_1(E_2)$

写成形式文法即：
```c
E = x           // variables
  | λx. E       // function creation (abstraction)
  | E1 E2       // function application
```

一些简单的例子：
* 恒等函数 $\lambda x.\ x$
* 返回恒等函数的函数 $\lambda y.\ (\lambda x.\ x)$ 这里的 $y$ 参数被忽略了，引入参数而不使用它是被允许的
* 表示复合的函数 $\circ$，定义为 $\lambda g.\ \lambda f.\ \lambda x.\ g\ (f\ x)$

在书写时，常常省略括号。对此的惯例是：
* 函数声明时，函数体尽可能向右扩展
* 函数应用时，从左到右结合（即“左结合”）

例如，$\lambda x.\ x\ \lambda y.\ x\ y\ z$ 应被理解为 $\lambda x.\ (x\ \lambda y.\ ((x\ y)\ z))$.

### Currying
尽管在定义中，函数有且仅有一个参数，多个参数的函数仍然可以通过 currying 技术间接地表示。即，一般语境所说的 $f(x, y) = x + y$ 应被表达为：

$$f = \lambda x.\ (\lambda y.\ x + y)$$

对上述 $f$，你可以传入少于全部参数个数的参数。例如代入 $g = f\ 1$ 将得到 $g = \lambda y.\ 1 + y$，这也是一个可用的函数。

{% <note title="只有函数"> %}
实际上在 λ 演算中，如果不认为函数是恰有一个参数的，则没有办法说明一个 $f$ 有多少个参数。因为体系中所有的值（如果没有自由变量）都是函数，无论填入多少个参数都无法得到一个“最终”的结果。

我们之后会看到，上例中所谓 $+$ 在 λ 演算中也是用函数表达的。
{% </note> %}

## 求值 {#lambda-evaluation}
### 替换 {#substitution}
在 $\lambda x.\ M$ 中，$\lambda x$ 称为约束器，$M$ 是它的辖域。函数体 $M$ 中由这一层 $\lambda x$ 约束的 $x$ 称为约束出现；不受任何约束器约束的变量出现称为自由出现。例如在 $\lambda x.\ x\ y$ 中，$x$ 是约束出现的，而 $y$ 是自由出现的。

若变量 $x$ 在表达式 $M$ 中有自由出现，则称 $x$ 是 $M$ 的自由变量；若 $x$ 由 $M$ 中的某个函数声明引入，则称 $x$ 是 $M$ 的约束/哑变量（bound/dummy variable）。分别记二者的集合为 $\mathrm{FV}(M)$ 与 $\mathrm{BV}(M)$，递归地定义：

$$
\begin{aligned}
    \mathrm{FV}(x) &= \set{x}, \cr
    \mathrm{FV}(M\ N) &= \mathrm{FV}(M) \cup \mathrm{FV}(N), \cr
    \mathrm{FV}(\lambda x.\ M) &= \mathrm{FV}(M) \setminus \set{x}, \cr
    \mathrm{BV}(x) &= \varnothing, \cr
    \mathrm{BV}(M\ N) &= \mathrm{BV}(M) \cup \mathrm{BV}(N), \cr
    \mathrm{BV}(\lambda x.\ M) &= \mathrm{BV}(M) \cup \set{x}.
\end{aligned}
$$

记 $M[N/x]$ 为在 $M$ 中用 $N$ 替换 $x$ 的所有自由出现的结果。替换沿表达式的结构递归进行：

$$
\begin{aligned}
    x[N/x] &= N, \cr
    y[N/x] &= y && (y \neq x), \cr
    (M\ P)[N/x] &= M[N/x]\ P[N/x], \cr
    (\lambda x.\ M)[N/x] &= \lambda x.\ M, \cr
    (\lambda y.\ M)[N/x] &= \lambda y.\ M[N/x] && (y \neq x,\ y \notin \operatorname{FV}(N)).
\end{aligned}
$$

最后一种情形中，若 $y \in \mathrm{FV}(N)$，直接替换会使 $N$ 中自由出现的 $y$ 被 $\lambda y$ 捕获（capture）。此时先取一个在 $M, N$ 中均未出现且不同于 $x$ 的变量 $z$，将约束变量 $y$ 重命名为 $z$，再进行替换：

$$(\lambda y.\ M)[N/x] = \lambda z.\ M[z/y][N/x]$$

例如，若直接计算 $(\lambda y.\ x)[y/x]$，会错误地得到 $\lambda y.\ y$；正确做法是先重命名约束变量，从而得到 $(\lambda z.\ x)[y/x] = \lambda z.\ y$。这种不改变自由变量约束关系的替换称为捕获规避替换（capture-avoiding substitution）。

### 求值规则 {#evaluation-rules}
求值规则包括以下三者（也可以称为转换（conversion））：
* $\alpha$-重命名，在避免变量捕获的前提下改变约束变量名。例如 $\lambda x.\ x\ (\lambda x.\ x)$ 可重命名为 $\lambda x.\ x\ (\lambda y.\ y)$；一般地，若 $y \notin \operatorname{FV}(M)$，则 $\lambda x.\ M$ 与 $\lambda y.\ M[y/x]$ 是 $\alpha$-等价的
* $\beta$-归约（reduction），在应用时将实参代入函数体，即 $(\lambda x.\ M)\ N \to_\beta M[N/x]$，例如 $(\lambda x.\ x)\ (\lambda y.\ y)\to_\beta\lambda y.\ y$
* $\eta$-归约，若 $x \notin \operatorname{FV}(M)$，则 $\lambda x.\ M\ x \to_\eta M$；两者对任意参数具有相同的作用，因而也称 $\eta$-等价

### 组合子 {#combinator}
类似于 λ-演算但有所不同，组合子希望不使用变量来描述函数：

{% <definition title="SKI 组合子"> %}
$$
\begin{align*}
\mathrm I &= \lambda x.\ x \\\\
\mathrm K &= \lambda x.\ \lambda y.\ x \\\\
\mathrm S &= \lambda x.\ \lambda y.\ \lambda z.\ x\ z\ (y\ z)
\end{align*}
$$
{% </definition> %}

{% <note> %}
$$
\begin{split} \mathrm{S\ K\ K}
&= \lambda z.\ \mathrm K\ z\ (\mathrm K\ z) \\\\
&= \lambda z.\ z \\\\
&= \mathrm I
\end{split}
$$
{% </note> %}

使用这些组合子可以一般地表达 λ-表达式，因为：
- $\lambda x.\ x$ 可写为 $\mathrm I$
- $\lambda x.\ A$ 其中 $A$ 不含有 $x$ 可写为 $\mathrm K\ A$
- $\lambda x.\ A\ B$ 可写为 $\mathrm S\ (\lambda x.\ A)\ (\lambda x.\ B)$

{% <definition title="ι 组合子"> %}
$$\iota = \lambda f.\ ((f\ \mathrm S)\ \mathrm K)$$
{% </definition> %}

仅用 ι 组合子就可以一般地表达 λ-表达式，因为：

$$
\begin{align*}
\iota\ \iota &= \mathrm I \\\\
\iota\ (\iota\ I) &= \mathrm K \\\\
\iota\ \mathrm K &= \mathrm S
\end{align*}
$$

### 求值顺序 {#evaluation-order}
考虑表达式 $(\lambda y.\ (\lambda x.\ x)\ y)\ E$，它有多处可以进行 $\beta$-归约，既可以先化简函数体，也可以直接代入参数：

- 先求内层，得到 $(\lambda y.\ y)\ E$，然后得到 $E$
- 先求外层，得到 $(\lambda x.\ x)\ E$，然后得到 $E$

把 $\alpha$-等价的表达式视为相同，以 $\beta$-归约为一步重写，就得到了一个[重写系统](@/posts/rewriting_systems.md)。若一个表达式中已经找不到形如 $(\lambda x.\ M)\ N$ 的子表达式，就称它是 $\beta$-正规形式。

由 Church–Rosser 定理，从同一个表达式出发，若按两种顺序归约都得到了正规形式，则所得结果必然 $\alpha$-等价。至于两种顺序能否都得到结果，则是另外一个问题。

每次选取最左最外的可归约式，称为**正则次序**或标准次序（normal order）。只要表达式有正规形式，正则次序就一定能得到它。[^succeeds]若每次选取最左最内的可归约式，即采用**应用次序**（applicative order），就可能在求实参的值时陷入无限递归。

例如，记 $\Omega = (\lambda x.\ x\ x)\ (\lambda x.\ x\ x)$，它经一步归约又得到自己。计算 $(\lambda x.\ y)\ \Omega$ 时，按正则次序可以一步得到 $y$，按应用次序则会一直归约 $\Omega$ 而无法停止。

## 不动点 {#fixed-point}
### 不动点组合子 {#fixed-point-combinator}
事实上，对一般的函数 $f$，我们都可以找到不动点（即 $p = f\ p$），此不动点与该函数的结构无关（即存在固定的 $\mathrm Y$，使得 $p = \mathrm Y\ f$，也就是说 $\mathrm Y\ f = f\ (\mathrm Y\ f)$ 成立）。

可以参阅[启发式推导](https://zhuanlan.zhihu.com/p/547191928)。大意是，可以看出 $p = \mathrm Y\ f$ 展开后为形如无穷列 $f\ f\ f\ f\cdots$，不妨将该无穷列看成两段 $G\ G$，有 $G\ G = f\ (G\ G)$，可以看出一个构造 $G = \lambda x.\ f\ (x\ x)$.

从而我们找到了如下 Y 组合子：

$$\mathrm Y = \lambda f.\ (\lambda x.\ f\ (x\ x))\ (\lambda x.\ f\ (x\ x))$$

$$
\begin{split} \mathrm Y\ f
&= (λx.\ f\ (x\ x))\ (λx.\ f\ (x\ x)) \\\\
&= f\ ((λx.\ f\ (x\ x))\ (λx.\ f\ (x\ x))) \\\\
&= f\ (\mathrm Y\ f)
\end{split}
$$

### 递归 {#recursive-functions}
Y 组合子可以用于实现递归。

如果我们希望定义一个递归函数，伪代码：
$$f = \lambda \mathrm{fact}.\ \lambda n.\ \begin{cases} 1 & n < 2 \cr n\times \mathrm{fact}(n-1) & \text{otherwise} \end{cases}$$

那么，若使用正则次序，可得到正确的结果。
```txt
  Y f 2
= f (Y f) 2
= 2 × (Y f 1)
= 2 × (f (Y f) 1)
= 2 × 1
```

若按值调用，为了把 $Y\ f$ 作为参数传给 $f$，必须先求出 $Y\ f$ 的值，这就造成了无限递归。
```txt
  Y f 2
= f (Y f) 2
= f (f (Y f)) 2
= f (f (f (Y f))) 2
= ...
```

此时可改用 Z 组合子，把递归调用放在一层函数声明内，等到收到参数时再求值。

$$\mathrm Z = \lambda f.\ (\lambda x.\ f\ (\lambda y.\ (x\ x)\ y))\ (\lambda x.\ f\ (\lambda y.\ (x\ x)\ y))$$

按值调用时，函数声明本身已经是值，所以下式中的 $f$ 可以直接接收这个参数。

```txt
  Z f
= (λx. f (λy. (x x) y)) (λx. f (λy. (x x) y))
= f (λy. ((λx. f (λy. (x x) y)) (λx. f (λy. (x x) y))) y)
= f (λy. (Z f) y)
```

这样，只有在计算阶乘的递归分支时才会继续展开 $\mathrm Z\ f$，计算过程如下。

```txt
  Z f 2
= f (λy. (Z f) y) 2
= 2 × ((λy. (Z f) y) 1)
= 2 × (Z f 1)
= 2 × (f (λy. (Z f) y) 1)
= 2 × 1
```

## 类型模拟 {#simulate-types}
无类型 λ 演算中只有函数而没有纯粹的、实践中关心的数据类型，不过我们可以用函数来间接地表达它们。

### 布尔值 {#datatype-boolean}
布尔值支持二元逻辑运算，但其最重要的意义是实现条件判断。

我们可以简单地定义 `true` 为 $\lambda x.\ \lambda y.\ x$，`false` 为 $\lambda x.\ \lambda y.\ y$，这样一来，`if e then u else v` 就可被重写为 $e\ u\ v$.

### 自然数 {#datatype-number}
自然数可以被 Peano 公理所描述。其核心是，存在起点 $0$，并且每个自然数都有其后继。我们可以这样定义：

$$
\begin{align*}
\mathrm{iszero}\ n &= n\ (\lambda b.\ \mathrm{false})\ \mathrm{true} \\\\
0 &= \lambda f.\ \lambda s.\ s \\\\
1 &= \lambda f.\ \lambda s.\ f\ s \\\\
2 &= \lambda f.\ \lambda s.\ f\ (f\ s)
\end{align*}
$$

……诸如此类。自然数的信息被表现在 $f$ 的层叠数目上，对其计算只需用 $s$ 给出的接口添加层叠数即可。

$$
\begin{align*}
\mathrm{succ}\ n &= \lambda f.\ \lambda s.\ f\ (n\ f\ s) \\\\
\mathrm{add}\ n_1\ n_2 &= n_1\ \mathrm{succ}\ n_2 \\\\
\mathrm{mult}\ n_1\ n_2 &= n_1\ (\mathrm{add}\ n_2)\ 0
\end{align*}
$$

举个例子：
```txt
  add 0
= (λn₁. λn₂. n₁ succ n₂) 0
= λn₂. 0 succ n₂
= λn₂. n₂
= λx. x
```

又如：
```txt
  add 1 1
= 1 succ 1
= succ 1
= λf. λs. f (f s)
= 2
```

Church 进一步构造了判定自然数是否相等的函数，从而能够编码 Diophantus 方程。[^diophantus]

### 列表 {#datatype-list}
构造基于这一思想：将“如何遍历列表”的问题放到使用列表时。约定用 `nil` 表示空列表，`cons h t` 构造头为 `h`，尾为 `t` 的列表，可以写为：

$$
\begin{align*}
\mathrm{nil} &= λc.\ λn.\ n \\\\
\mathrm{cons} &= λh.\ λt.\ λc.\ λn.\ c\ h\ (t\ c\ n)
\end{align*}
$$

---

[^paper-invention]: Alonzo Church, *The Calculi of Lambda-Conversion* (Princeton, NJ: Princeton University Press, 1941).
[^succeeds]: 其证明超出了本文范围，可参考标准教材如 *The Lambda Calculus: Its Syntax and Semantics* 中的证明。
[^diophantus]: Alonzo Church, “An Unsolvable Problem of Elementary Number Theory,” *American Journal of Mathematics* 58 (1936): 345.
