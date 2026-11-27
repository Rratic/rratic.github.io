+++
title = "Lean 语言（一）：基础图景"
date = 2026-11-24
updates = 2026-11-28

[extra]
math = true

[taxonomies]
categories = ["知识"]
tags = ["计算机"]
+++

因为参与于形式化实习，故进行一些 Lean 的系统学习。

<!-- more -->

关于 Lean 4 的安装可以参见 <https://www.leanprover.cn/install/>（实际上直接让 AI 为你安装即可）。

## 类型论
如果读者较为熟悉[类型论](@/posts/type_theory_1.md)，我们先指出：Lean 4 使用的是一种 CIC 的变体。

首先，宇宙层级定义如下，且是非累积的：

$$
\text{Prop} \coloneqq \operatorname{Sort} 0, \quad \operatorname{Type} u \coloneqq \operatorname{Sort} u + 1 \\\\
\operatorname{Sort} u : \operatorname{Sort} u + 1
$$

依赖函数的宇宙规则是：

$$
\frac{
    \Gamma \vdash A: \operatorname{Sort} u
    \qquad \Gamma, x : A \vdash B(x) : \operatorname{Sort} v
}{
    \Gamma \vdash \Pi (x : A).B(x): \mathrm{Sort} (\mathrm{imax}(u, v))
}
$$

$$
\operatorname{imax}(u, v) = \begin{cases}
   0 & v = 0 \\\\
   \max(u, v) & v > 0
\end{cases}
$$

对于 $P: \mathrm{Prop}$ 及 $p, q: P$，有 $p \equiv q$ 是定义相等，在内核中就忽略其差异。

另外，[$\eta$-归约](@/posts/lambda_calculus.md) $f \equiv \lambda x.\ f\ x$ 及积的 $p \equiv (p.1, p.2)$ 也是定义性相等。命题外延性由公理 `propext` 给出：

$$(P \leftrightarrow Q) \to P = Q$$

内核支持归纳族和互归纳定义，并为其提供 recursor 及相应的 $\iota$ 计算规则。递归函数最终被 elaboration 成 recursor 的使用。`Prop` 中的归纳类型只有满足某种条件时才能消去到非 `Prop` 的 `Sort`.

函数外延性可以通过商类型得到。商类型 `Quot` 是一个原始类型，配备有如下规则：

$$\mathrm{Quot.lift}\ f\ h\ (\mathrm{Quot.mk}\ r\ a) \equiv f\ a$$

公理 `Quot.sound` 额外提供了：

$$r\ a\ b \to \mathrm{Quot.mk}\ r\ a = \mathrm{Quot.mk}\ r\ b$$

Lean 通常使用的额外原则除了上述两者外，还有选择公理（这和外延性可以推出排中律）：

```lean
Classical.choice : Nonempty α → α
```

## 套路
如果熟悉[形式化语言](@/posts/agda_1.md)的套路，易见以下含义：

```lean
def double : Nat → Nat
  | 0 => 0
  | n + 1 => double n + 2
```

以下例子展示了归纳法。这里 `ih` 是归纳假设；`show` 显示地指定当前目标的一个定义等价的形式，而后使用 `omega` 这个 tactic 自动完成整数的线性算术证明。

```lean
theorem double_eq (n : Nat) : double n = 2 * n := by
  induction n with
  | zero => rfl
  | succ k ih =>
    show double k + 2 = 2 * (k + 1)
    omega
```

## Tactic
日常 Lean 的使用风格不那么类型论，可以理解为维护一系列定义/假设和目标（goal）。`by` 或 `=>` 之后同一缩进（或使用 `;`）的一行行命令可以理解为依次变换目标。在同时有多个目标时，可以用 `. ` 缩进一层，聚焦于第一个未闭合目标。

为了作证明，重要的事情是记住有用的 tactic，可以参考 [Tactic Reference](https://lean-lang.org/doc/reference/latest/Tactic-Proofs/Tactic-Reference/)，这里列举一些。

### 基本使用
`rfl` 策略的用处是，当目标形如 `x = x` 时关闭目标。对于 `a = b`，其中 `a` 与 `b` [定义相等](@/posts/type_theory_1.md)这也成立。实际上 `rfl `也可用于其它的 `x ~ x`，只要相应的自反性引理被 `@[refl]` 标记。

`rw` 是常用的“使用规则重写”命令，与 `rewrite` 不同的是会在之后尝试通过廉价的 `rfl` 来关闭目标。典型的用法如 `rw [e]`，对 `e: a = b`，会将目标中所有 `a` 换成 `b`；更复杂的 `h: ∀ a b, a + b = b + a` 等也有效。使用 `rw [← e]` 会以相反方向重写（`b` 换成 `a`）。可以接受多个参数 `rw [e1, ..., en]`，会按顺序使用重写规则。可以用 `rw [...] at h` 指定在 `h` 上而不是目标上重写，`*` 表示在所有假设和目标上重写。

`simp` 使用规则简化。标注有 `@[simp]` 的引理会自动被使用，可以用 `simp only` 阻止此行为。`simp` 同样支持多参数和指定目标。

当 `h` 就是符合目标的东西时，使用 `exact h` 闭合目标。如果想自动找出假设 `h`，可以用 `assumption` 命令。

### 控制结构
`have h : T := ...` 会在上下文中添加一个定义/假设 `h : T`，但其值不透明（不可展开）。`let x := ...` 添加的定义/假设可以展开。

`rename_i h` 会将一个最近的假设重命名成 `h`，这可方便 `split` 等产生的假设名称不可获取的情况。

可以使用 `if t then tac1 else tac2`，这等价于：

```lean
by_cases t
· tac1
· tac2
```

`match` 的用法形如：

```lean
match n with
  | zero => rfl
  | succ i => simp
```

### 语法糖
这里指的是，类似于[自然演绎系统](@/posts/logic_2.md)比公理系统更易接受一样，有一些让证明变成更熟悉的范式的工具。

`intro h` 可以用于：对 `P → Q` 将目标中的条件转化为假设；或者对 `∀ x, P x` 引入一个任意的 `x`（此时注意，作双层归纳时不要一上来就全部展开，否则之后会没法用归纳假设）。支持多个参数（如 `intro h1 h2`）、可以用匿名 `_`、可以用模式匹配（如 `intro (a, b)`）。

`contradiction` 会在存在假设*显然*矛盾（如可判定的假命题、同时有 `p` 与 `¬ p` 等）时关闭目标。

与 `match` 相对应，`split` 会拆分 if-then-else 或匹配。可以用 `cases h with ...` 通过归纳类型的构造器拆分目标，用 `induction n with ...` 通过归纳类型的归纳原则证明。

### 目标管理
使用 `show h`，其中 `h` 是当前目标的等价形式，可以指定使用 `h` 这个形式。

`change a with b` 会将目标中出现的 `a` 转化成 `b`（假定它们定义相等）。

`apply h` 可以留洞，如在目标是 `a = c` 时 `apply Eq.trans` 留下两个目标 `a = ?middle` 与目标 `?middle = c`.

### 便捷处理
`trivial` 会尝试一些简单的策略来闭合目标。

`congr` 会将形如 `f as = f bs` 的目标展开成 `as = bs`，后面有一个可选的整数参数表示展开的层数。

`decide` 策略会尝试自动得到命题的真值。如 `2 + 2 ≠ 5` 可以自动完成。

我们已提过 `omega` 会自动完成整数的线性算术证明。在 `import Mathlib.Tactic.Ring` 之后还可以使用 `ring` 策略，可自动处理 $(x + y)^2 = x^2 + 2xy + y^2$ 等问题。

`bv_decide` 与 `grind` 分别尝试使用 SAT / SMT 求解器求解。
