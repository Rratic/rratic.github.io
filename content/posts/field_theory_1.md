+++
title = "域论（一）：正规扩张"
draft = true

[extra]
math = true
tikzcd = true

[taxonomies]
categories = ["知识"]
tags = ["数学", "代数学"]
+++

## 基本概念
### 特征
域 $F$ 的**特征** $\operatorname{char} F$ 是使得 $n \cdot 1 = 0$ 成立的最小正整数 $n$，如果不存在，则称特征是 $0$. 对于前一情形来说，易见特征一定是素数，有子域 $\mathbb F_p$；对于后一情形，有子域 $\mathbb{Q}$.

不那么平凡但重要的例子如下：

{% <example title="p-进数域"> %}
对 $q=p^n \frac{a}{b}$，其中 $a$，$b$ 与 $p$ 互素，定义 $p$-进绝对值 $|q|_p = p^{-n}$. $\mathbb{Q}$ 由 $p$-进绝对值完备化为 $\mathbb{Q}_p$.
{% </example> %}

其特征为 $0$.

{% <example title="形式 Laurent 级数域"> %}
对域 $F$，$F(\\!(x)\\!)$ 是全体 $\sum_{n=k}^\infty a_nx^n, k\in\Z, a_n\in F$ 的域。
{% </example> %}

其特征与 $F$ 一致。

### 域扩张
对域 $E$，子域 $F\subseteq E$，称前者是后者的扩域，$E/F$ 是**域扩张**。对 $F \subseteq E \subseteq K$，常将它画成：

$$
\begin{tikzcd}
K \arrow[d, dash] \\\\ E \arrow[d, dash] \\\\ F
\end{tikzcd}
$$

对 $E/F$，有 $E$ 是 $F$ 上的线性空间，记域扩张的次数 $[E:F] = \dim_F E$ 为维数（允许 $\infty$）。通过取一组基 $\alpha_i\beta_j$ 可以说明 $[E:F] = [E:K][K:F]$.

$$
\begin{tikzcd}
\mathbb Q(\sqrt[6]{2}) \arrow[d, dash] \arrow[d, dash, bend left, "? = 3"] \arrow[dd, dash, bend right=45, "6"'] \\\\
\mathbb Q(\sqrt{2}) \arrow[d, dash] \arrow[d, dash, bend left, "2"] \\\\
\mathbb Q
\end{tikzcd}
$$

考虑域扩张的构造。容易想见对域同态 $\phi: F \to E$ 单，有 $E$ 是 $\phi(F)$ 的扩张。对 $p(x) \in F[x]$ 是 $n$ 次不可约多项式，$(p(x))$ 是 $F[x]$ 的素理想，从而是极大理想，故 $K \coloneqq F[x]/(p(x))$ 是域，给出 $F$ 的扩张，如果让 $\theta \coloneqq x \bmod (p(x))$，那么：

$$K = \set{a_0 + a_1 \theta + \cdots + a_{n-1} \theta^{n-1} | a_0, \dots, a_{n-1} \in F}$$

对于 $K/F$，若 $K = F(\alpha)$，称这是单扩张。若 $K = F(\alpha_1, \dots, \alpha_n)$，称为有限生成扩张。对于 $\alpha$ 有两种情况，若 $1, \alpha, \alpha^2, \cdots$ 线性无关，称 $\alpha$ 是 $F$ 上的超越元，反之称为代数元，存在 $\alpha$ 关于 $F$ 的极小多项式。

我们说 $K/F$ 是代数扩张，如果所有的 $\alpha \in K$ 都是代数元。定义 $F$ 在 $K$ 中的代数闭包是：

$$\bar F = \set{\alpha \in K | \alpha \text{ is algebraic over } F}$$

{% <theorem> %}
对 $K/E/F$ 有 $[E(\alpha):E] \leq [F(\alpha):F]$.
{% </theorem> %}

在 $E[x]$ 中，有 $m_{\alpha, E}(x) \mid m_{\alpha, F}(x)$，故 $\deg m_{\alpha, E} \leq \deg m_{\alpha, F}$，得证。

{% <theorem> %}
对 $K/F$，若中间域 $K_1, K_2$ 是 $F$ 的有穷扩张，则 $[K_1K_2:F] \leq [K_1:F] \cdot [K_2:F]$，其中复合 $K_1K_2$ 定义为包含它们的最小域。
{% </theorem> %}

设 $K_1 = F(\alpha_1, \dots, \alpha_n)$，恒有 $K_2(\alpha_1, \dots, \alpha_{k-1})(\alpha_k)/F(\alpha_1, \dots, \alpha_{k-1})(\alpha_k)$，对相邻两式用上一定理然后乘起来即可。

{% <theorem> %}
$K/F$ 是有穷扩张当且仅当它是有限生成扩张且是代数扩张。
{% </theorem> %}

左推右平凡。对于右推左，考虑 $F(\alpha_1, \dots, \alpha_n) = F(\alpha_1) \cdots F(\alpha_n)$ 即可。

其推论是对于有穷扩张，$[F(\alpha):F] \mid [K:F]$，故对素数次扩张，不在 $F$ 中的 $\alpha$ 必使得 $K = F(\alpha)$.

{% <theorem> %}
$L/K, K/F$ 是代数扩张，则 $L/F$ 是代数扩张。
{% </theorem> %}

对 $\alpha \in L$，设 $m_{\alpha, K}(x) = x^n + a_{n-1}x^{n-1} + \cdots + a_0$，而 $F(a_0, \dots, a_{n-1})(\alpha)/F$ 是有穷的，得证。

## 正规扩张
### 分裂域
{% <definition title="分裂域"> %}
给定域 $F$ 与度 $n$ 的多项式 $f(x) \in F[x]$，域扩张 $K/F$ 称为 $f(x)$ 在 $F$ 上的**分裂域**，若：
1. $f$ 在 $K[x]$ 上完全分裂，即可以写为一次式之积
2. $K = F(\alpha_1, \dots, \alpha_n)$，其中 $x - \alpha_i$ 是那些一次式
{% </definition> %}

易见，如果 $E$ 是 $K/F$ 的中间域，则 $K$ 也是 $f(x)$ 在 $E$ 上的分裂域。

{% <theorem> %}
给定域 $F$ 与度 $n$ 的多项式 $f(x) \in F[x]$，分裂域 $K$ 存在，且 $[K:F] \leq n!$.
{% </theorem> %}

对 $n$ 归纳。设 $p(x)$ 是 $f(x)$ 的不可约因子，则 $L \coloneqq F[x]/(p(x))$ 是一个分裂域，在其中 $p(x)$ 有零点，也就是说 $f(x)$ 可以拆出一个一次的因子，设 $f(x) = (x - \theta) g(x)$，从而 $[K:F] = [K:L][L:F] \leq (\deg g)! \cdot \deg p \leq n!$.

---

对于同构 $\eta: F \cong F'$ 及 $p(x) \in F[x]$ 不可约，有 $\eta$ 诱导的 $p'(x) \in F'[x]$ 不可约，且同构 $F[x]/(p(x)) \cong F'[x]/(p'(x))$ 是典范的。

考虑这个平凡的结论的应用。取 $\mathbb Q(\sqrt 2)$ 的自同构 $\eta(a + b\sqrt 2) = a - b\sqrt 2$，于是有同构 $\mathbb Q(\sqrt 2)[x]/(x^2 - 5 - \sqrt 2) \cong \mathbb Q(\sqrt 2)[x]/(x^2 - 5 + \sqrt 2)$，故，$\mathbb Q(\sqrt{5 + \sqrt 2}) \cong \mathbb Q(\sqrt{5 - \sqrt 2})$.

{% <theorem title="分裂域的唯一性"> %}
设同构 $\eta: F \cong F'$，$f(x) \in F[x]$ 及 $\eta$ 诱导的 $f'(x) \in F'[x]$，若 $E$ 是 $f(x)$ 在 $F$ 上的分裂域，$E'$ 是 $f(x)$ 在 $F'$ 上的分裂域，则存在同构 $\sigma: E \cong E'$ 使得 $\sigma|_E = \eta$.
{% </theorem> %}

考虑在证明分裂域存在时构造出的 $K$，我们将要说明存在以下图表：

$$
\begin{tikzcd}
E \arrow[d, phantom, "\bigcup"] &
K \arrow[d, phantom, "\bigcup"]
\arrow[l, phantom, "\cong"] \arrow[r, phantom, "\cong"] &
E' \arrow[d, phantom, "\bigcup"] \\\\
F \arrow[r, equal] & F \arrow[r, "\eta"] & F'
\end{tikzcd}
$$

不妨只考虑右侧同构的存在性。在归纳的每一步，我们考虑：

$$
\begin{tikzcd}
L = F[x]/(p(x)) \arrow[r, dashed, "??"] & E' \\\\
F \arrow[u, dash] \arrow[ur, hook, "\eta"]
\end{tikzcd}
$$

$\eta(p(x)) = p'(x)$ 在 $E'$ 中有一个零点，设为 $\alpha$，于是 $x + (p(x)) \mapsto \alpha$ 给出了 $??$ 同态。按照归纳最终得到 $K \to E'$ 同构。

{% <theorem> %}
考虑如下域扩张情形，若 $E, E'$ 都是某个 $f(x)$ 的分裂域，则 $E = E'$.

$$
\begin{tikzcd}
&K \arrow[dl, dash] \arrow[dr, dash] \\\\ E && E' \\\\ &F \arrow[ul, dash] \arrow[ur, dash]
\end{tikzcd}
$$
{% </theorem> %}

在 $K$ 中分裂知对应的集合 $\set{\alpha_1, \dots, \alpha_n}$ 相等。其推论是，考虑扩张 $K/E/F$，若 $E$ 是某个 $f(x)$ 的分裂域，对 $K$ 的自同构 $\sigma$ 满足 $\sigma|_F$ 是恒同，有 $\sigma(E) = E$.

### 正规扩张
{% <definition title="正规扩张"> %}
代数扩张 $K/F$ 称为**正规**的，如果任意不可约多项式 $f(x) \in F[x]$ 在 $K$ 中有零点，则在 $K$ 上完全分裂。
{% </definition> %}

{% <theorem> %}
一个有穷扩张 $K/F$ 是正规的当且仅当它是某个 $f(x) \in F[x]$ 的分裂域。
{% </theorem> %}

对有穷且正规的扩张，考虑 $K = F(\alpha_1, \dots, \alpha_n)$，取 $f(x) = m_{\alpha_1}(x) \cdots m_{\alpha_r}(x)$ 即可。

若 $K$ 是 $f(x)$ 的分裂域，对于不可约的 $p(x) \in F[x]$ 在 $K$ 中有零点 $\alpha$，令 $L$ 是 $p(x)$ 在 $K$ 上的分裂域。设 $p(x)$ 在 $L$ 中另一个零点 $\beta$，则存在同态 $\eta: F(\alpha) \cong F(\beta), \alpha \mapsto \beta$，这可以拓展到 $\sigma: L \cong L$，故 $\sigma(K) = K$，有 $\beta \in K$，由 $\beta$ 任意性，所有零点都在 $K$ 中。

其推论是，对有穷正规扩张 $K/F$，若有中间域 $E$，则 $K/E$ 也正规。实际上这里可以不需要有穷。

{% <definition title="正规闭包"> %}
对代数扩张 $K/F$，一个 $K$ 在 $F$ 上的**正规闭包**是正规扩张 $L/K$，满足它作为正规扩张是极小的（若中间域 $L'$ 使得 $L'/K$ 正规扩张，则 $L = L'$）。
{% </definition> %}

{% <theorem> %}
对有穷扩张 $K/F$，正规闭包存在且在某些同构意义下唯一。
{% </theorem> %}

假设 $K = F(\alpha_1, \dots, \alpha_r)$，令：

$$f(x) \coloneqq \prod_{i=1}^r m_{\alpha_i, F}(x) \in F[x]$$

$f(x)$ 在 $K$ 上分裂域即所求正规闭包。唯一性同之前定理的论述即得。

{% <example> %}
$x^n - 1$ 的分裂域是 $\mathbb Q(\zeta_n)$，称为 $n$ 次分圆域。实际上有 $[\mathbb Q(\zeta_n):\mathbb Q] = \varphi(n)$.
{% </example> %}

{% <example> %}
$x^p - t$ 在 $\mathbb F_p(t)$ 上的分裂域是 $\mathbb F_p(t^{1/p})$，此时分解是 $x^p - t = (x - t^{1/p})^p$.
{% </example> %}

### 完美域
对于特征 $p$ 的域，有 Frobenius 自同态：

$$\sigma(x) = x^p, \text{ since } (x + y)^p = x^p + y^p$$

称 $F$ 是**完美域**，如果它是特征零的，或者这个 $\sigma$ 是同构。易见有限域是完美域。$\mathbb F_p(t, t^{1/p}, t^{1/p^2}, \dots)$ 也是完美的，称为 $\mathbb F_p(t)$ 的完美化。

{% <theorem> %}
完美域的代数扩张仍是完美的。
{% </theorem> %}

设 $K/F$ 代数扩张，$F$ 是特征 $p$ 的完美域，只需证对任意 $\alpha$ 有 $E = F(\alpha)$ 是完美域。

$$
\begin{tikzcd}
&E \\\\ \sigma(E) & F \\\\ \sigma(F)
\arrow[from=2-1, to=1-2, dash] \arrow[from=1-2, to=2-2, dash]
\arrow[from=2-1, to=3-1, dash] \arrow[from=3-1, to=2-2, dash]
\end{tikzcd}
$$

由于有 $[E:F] = [\sigma(E):\sigma(F)]$，有 $[E:\sigma(E)] = [F:\sigma(F)] = 1$，知成立。
