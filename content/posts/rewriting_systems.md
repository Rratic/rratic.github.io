+++
title = "重写系统及 λ 演算的合流性"
date = 2025-03-23
updated = 2026-12-30

[extra]
math = true
tikzcd = true

[taxonomies]
categories = ["基石"]
+++

## 重写系统
### 定义
一般地，称集合 $E$ 连同其上的二元关系 $(\to) \subseteq E \times E$ 为一个**抽象重写系统**（abstract rewriting system）。当 $a \to b$ 时，称 $a$ 经一步归约得到 $b$，这里 $E$ 可能是字符串、算术表达式、程序等。

例如，考虑字符串，设由 $a, b$ 两个字母构成，记空串为 $\varepsilon$，假设删除操作有两条重写规则 $aa \to \varepsilon$ 与 $bb \to \varepsilon$，这里所谓重写，就是在串中找出规则左边的子串，把它换成右边的串。那么 $abbaab$ 出发，有以下两种删法：

$$
\begin{tikzcd}
abbaab \arrow[r] \arrow[d] & aaab \arrow[d] \\\\
abbb \arrow[r] & ab
\end{tikzcd}
$$

把每个字符串画成一个点，每种可能的删除操作画成一条有向边，就得到了一个有向图。为了讨论的方便，我们再定义 $\stackrel \ast \to$ 是 $\to$ 的自反传递闭包，即从 $a$ 出发，可经有限步归约得到 $b$（允许零步）；定义 $\stackrel \ast \leftrightarrow$ 是 $\to$ 生成的等价关系，即从 $a$ 出发，允许逆着箭头走，可经有限步得到 $b$，此时称 $a, b$ **可转换**（convertible）。

### 正规性
若不存在 $b$ 使得 $a \to b$，就称 $a$ 是**正规形式**（normal form）或既约形式。当 $a \stackrel \ast \to n$ 且 $n$ 是正规形式时，就称 $n$ 是 $a$ 的一个正规形式。

我们可以讨论 $a$ 是否有足够好的性质，即：
- 若 $a$ 有正规形式，称 $a$ 是**弱正规**的（weakly normalizing）
- 若从 $a$ 出发不存在无穷归约序列，称 $a$ 是**强正规**的（strongly normalizing）

若每个元素都具有相应的性质，就称整个系统是弱正规或强正规的，也称弱停机或强停机。强正规又称终止性。如之前例子中，删去一对字母使字符串的长度减少 $2$，因此是终止的。

### 合流性
我们往往还希望结果是唯一的。若对任意 $a \stackrel \ast \to b, c$，总存在 $d$ 使得 $b, c \stackrel \ast \to d$，就称重写系统是**合流**的（confluent）。这可以推出每个元素至多有一个正规形式。

$$
\begin{tikzcd}
a \arrow[r, "\ast"] \arrow[d, "\ast"'] & b \arrow[d, "\ast"] \\\\
c \arrow[r, "\ast"'] & d
\end{tikzcd}
$$

合流性等价于所谓 Church–Rosser 性质，即，对任意 $a \stackrel \ast \leftrightarrow b$，存在 $d$ 使得 $a, b \stackrel \ast \to d$；事实上，可以称有公共归约结果的两个元素**可汇合**，这个关系自反、对称，并且在合流的系统中是传递的。

## 合流性的判据
### 局部合流性
如果对于 $a \to b, c$，总有 $b, c$ 可汇合，称系统具有**局部合流性**（local confluence）。[^newman]

{% <theorem title="Newman 引理"> %}
若一个重写系统是终止的，则它合流当且仅当它局部合流。
{% </theorem> %}

只需证明充分性。由终止性，每个元素至少有一个正规形式，只需证明其唯一性。

对 $a$ 使用良基归纳法，即假设从 $a$ 出发走一步所能到达的每个元素都有唯一的正规形式。由终止性，沿箭头走不会产生无穷序列，这种归纳是可行的。

若 $a$ 本身是正规形式，结论显然。否则，设从 $a$ 出发有以下（第一行）两条通往正规形式的路径。

$$
\begin{tikzcd}
n_1 & \arrow[l, "\ast"'] b & \arrow[l] a \arrow[r] & c \arrow[r, "\ast"] & n_2 \\\\
    && \arrow[from=ul, dashed, "\ast"'] d \arrow[from=ur, dashed, "\ast"] \arrow[d, dashed, "\ast"] \\\\
    && \arrow[from=uull, equal] n \arrow[from=uurr, equal]
\end{tikzcd}
$$

由局部合流性，取 $d$ 为 $b, c$ 合流之处，再取 $d$ 的一个正规形式 $n$，那么 $n_1, n$ 都是 $b$ 的正规形式，它们相等，同理 $n_2, n$ 相等，即得所证。

{% <note> %}
如果去掉 Newman 引理中的终止性条件，那么有如下反例：

$$p \gets a \rightleftarrows b \to q$$
{% </note> %}

### 菱形性质
为了让系统具有合流性，另一种办法是限制汇合所用的步数。若对任意 $a \to b, c$，总存在 $d$ 使得 $b, c \to d$，就称关系 $\to$ 具有**菱形性质**（diamond property）。

此时，从局部到整体只需拼接有限个菱形。把从 $a$ 出发的 $n$ 步和 $m$ 步归约分别写在矩形的上边和左边。由左上角开始，逐个填满 $mn$ 个方格，右下角即所求的公共归约结果。

$$
\begin{tikzcd}
a \arrow[r] \arrow[d] & b_1 \arrow[r] \arrow[d] &
b_2 \arrow[r] \arrow[d] & \cdots \arrow[r] & b \arrow[d] \\\\
c_1 \arrow[r] \arrow[d] & d_{11} \arrow[r] \arrow[d] &
d_{12} \arrow[r] \arrow[d] & \cdots \arrow[r] & d_{1n} \arrow[d] \\\\
\vdots \arrow[d] & \vdots \arrow[d] & \vdots \arrow[d] && \vdots \arrow[d] \\\\
c \arrow[r] & d_{m1} \arrow[r] & d_{m2} \arrow[r] & \cdots \arrow[r] & d
\end{tikzcd}
$$

## λ 演算的合流性
考虑[无类型 λ 演算](@/posts/lambda_calculus.md)中，我们将 $\alpha$-等价的表达式视为相同，允许 $\beta$-归约在任意位置进行，适当作[捕获规避替换](@/posts/lambda_calculus.md#substitution)，得到一个重写系统。

我们希望证明以下结论，但无法达成 Newman 引理的条件：

{% <theorem title="Church–Rosser 定理"> %}
无类型 λ 演算的 $\beta$-归约是合流的。特别地，若两个表达式可以通过 $\beta$-归约及其逆操作互相转换，它们就有公共的 $\beta$-归约结果。
{% </theorem> %}

### 并行归约
考虑证明存在某种菱形性质，但一步 $\beta$-归约没有菱形性质。为此，归纳定义**并行归约**（parallel reduction）$\Rightarrow$ 如下：
- $x \Rightarrow x$
- 若 $M \Rightarrow M'$，则 $\lambda x.\ M \Rightarrow \lambda x.\ M'$
- 若 $M \Rightarrow M'$ 且 $N \Rightarrow N'$，则 $M\ N \Rightarrow M'\ N'$
- 若 $M \Rightarrow M'$ 且 $N \Rightarrow N'$，则 $(\lambda x.\ M)\ N \Rightarrow M'[N'/x]$

由前三条规则知 $M \Rightarrow M$ 成立，因而可以只选一处作 $\beta$-归约，其余部分都保持不变。反过来，每一步并行归约也可以拆成有限步 $\beta$-归约，最后一条规则只需先分别归约 $M, N$，再代入即可。于是有以下包含关系：

$$(\to_\beta) \subseteq (\Rightarrow) \subseteq (\to_\beta^\ast)$$

两边取自反传递闭包就得到 $(\Rightarrow^\ast) = (\to_\beta^\ast)$，现在只需证明并行归约具有菱形性质。

### 完全展开与三角性质
要使 $M \Rightarrow P$ 与 $M \Rightarrow Q$ 两个分支汇合，只需看起点 $M$。把 $M$ 中原有的可归约式全部归约一遍，所得的 $M^\star$ 称为 $M$ 的完全展开（complete development）[^takahashi]，递归定义如下（其中最后一行要求 $M$ 不是函数声明）：

$$
\begin{aligned}
x^\star &= x \\\\
(\lambda x.\ M)^\star &= \lambda x.\ M^\star \\\\
((\lambda x.\ M)\ N)^\star &= M^\star[N^\star/x] \\\\
(M\ N)^\star &= M^\star\ N^\star
\end{aligned}
$$

先证明并行归约与替换相容。无论 $x$ 在 $M$ 中自由出现多少次，代入的各份 $N$ 都可以同时归约到 $N'$。具体地，若 $M \Rightarrow M'$ 且 $N \Rightarrow N'$，则有以下归约：

$$M[N/x] \Rightarrow M'[N'/x]$$

对 $M \Rightarrow M'$ 的推导归纳。变量为 $x$ 时，结论即 $N \Rightarrow N'$，其余变量保持不变。函数声明与通常的函数应用直接用归纳假设。对于最后一条规则，设 $M = (\lambda y.\ A)\ B$，$M' = A'[B'/y]$，其中 $A \Rightarrow A'$ 且 $B \Rightarrow B'$。先重命名使 $y$ 不同于 $x$ 且在 $N, N'$ 中均不自由出现，由归纳假设及最后一条规则得到下式。

$$
\begin{aligned}
& ((\lambda y.\ A)\ B)[N/x] \\\\
= {} & (\lambda y.\ A[N/x])\ (B[N/x]) \\\\
\Rightarrow {} & A'[N'/x][B'[N'/x]/y] \\\\
= {} & A'[B'/y][N'/x]
\end{aligned}
$$

最后一个等号可对 $A'$ 的结构归纳验证。注意左边用来替换 $y$ 的是已经做过替换的 $B'[N'/x]$，而先代入的 $N'$ 中没有自由的 $y$，故它不会受第二次替换的影响。

现在证明三角性质（$M \Rightarrow P$，则 $P \Rightarrow M^\star$），这通过对 $M$ 的结构归纳完成。变量与函数声明的情形显然。若 $M = A\ B$ 且 $A$ 不是函数声明，则 $P = A'\ B'$，由归纳假设和第三条规则有 $A'\ B' \Rightarrow A^\star\ B^\star$，这对 $A'$ 是函数声明也适用。

剩下 $M = (\lambda x.\ A)\ B$ 的情形。设 $A \Rightarrow A'$ 且 $B \Rightarrow B'$，由归纳假设有 $A' \Rightarrow A^\star$ 与 $B' \Rightarrow B^\star$，此时有两种可能。若 $P = (\lambda x.\ A')\ B'$，由第四条规则得 $P \Rightarrow A^\star[B^\star/x]$；若 $P = A'[B'/x]$，由并行归约与替换的相容性同样得到 $P \Rightarrow A^\star[B^\star/x]$，两种情形的右端都是 $M^\star$，因此从 $M$ 出发作任意两次不同的单步并行归约，所得结果都能再经一步并行归约到 $M^\star$，这就证明了 $\Rightarrow$ 的菱形性质。

从而，$\Rightarrow$ 是合流的，由两个关系的自反传递闭包相同，$\beta$-归约也是合流的。[^other-proofs]

---

[^newman]: M. H. A. Newman, “On Theories with a Combinatorial Definition of ‘Equivalence’,” *Annals of Mathematics* 43, no. 2 (1942): 223–243.
[^takahashi]: Masako Takahashi, “Parallel Reductions in λ-Calculus,” *Information and Computation* 118, no. 1 (1995): 120–127, <https://doi.org/10.1006/inco.1995.1057>.
[^other-proofs]: Dexter Kozen 在 [Church–Rosser Made Easy](https://www.cs.cornell.edu/~kozen/Papers/ChurchRosser.pdf) 中提供了更多证法的综述，并讨论了加入 $\eta$-归约的情形。
