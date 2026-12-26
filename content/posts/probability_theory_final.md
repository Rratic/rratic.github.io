+++
title = "《概率论》期末复习笔记"
date = 2026-12-19
updated = 2026-12-26

[extra]
math = true

[taxonomies]
categories = ["数学"]
tags = ["概率论"]
+++

## 数学期望
### 定义
随机变量 $X$ 的**期望**是指它在某种意义下的平均值，记为 $\mathbb EX$，可以进一步定义 $\mathbb EX^k$ 为 $X$ 的 $k$ 阶矩，$\mathbb E(X - \mathbb EX)^k$ 为 $X$ 的 $k$ 阶中心矩。对于 $X \geq 0$，定义期望是：

$$\mathbb EX = \int X \mathrm dP$$

对于一般的情形，我们让 $x^+ = \max\set{x, 0}$ 正部，$x^- = \max\set{-x, 0}$ 负部，当 $\mathbb EX^+$ 与 $\mathbb EX^-$ 之一有限时，可以让：

$$\mathbb EX = \mathbb EX^+ - \mathbb EX^-$$

设尾分布函数 $G$，不妨 $X$ 非负，则可以用 $G$ 计算期望：

$$\mathbb EX = \int_0^\infty G(t) \mathrm dt$$

对于连续型随机变量 $X$ 与分段可微的函数 $f$，有：

$$\mathbb Ef(X) = \int_{-\infty}^\infty f(x) \cdot p_X(x) \mathrm dx$$

易见期望具有线性性；对于 $X, Y$ 独立且 $\mathbb EX, \mathbb EY$ 存在，有：

$$\mathbb E(XY) = (\mathbb EX) (\mathbb EY)$$

{% <theorem title="Markov 不等式"> %}
非负随机变量 $X$，有：

$$P(X \geq \varepsilon) \leq \frac{\mathbb EX}{\varepsilon} \quad (\varepsilon > 0)$$
{% </theorem> %}

其推论是，若 $\mathbb EX$ 存在且有限，$r > 0$，$\mathbb E|X - \mathbb EX|^r$ 存在，则：

$$P(|X - \mathbb EX| \geq \varepsilon) \leq \frac{\mathbb E|X - \mathbb EX|^r}{\varepsilon^r} \quad (\varepsilon > 0)$$

{% <theorem title="Jensen 不等式"> %}
设 $n$ 维随机向量 $\vec X$，凸函数 $f: \R^n \to \R$，$\mathbb E\vec X$ 与 $\mathbb E f(\vec X)$ 存在且有限，则：

$$f(\mathbb E\vec X) \leq \mathbb Ef(\vec X)$$
{% </theorem> %}

### 条件期望
条件期望记作 $\mathbb E(Y|X)$ 或 $\mathbb E_X(Y)$，对于离散型或连续型随机变量 $(X, Y)$，按如下定义的 $\varphi$ 给出的 $\varphi(X)$，为随机变量：

$$
\begin{align*}
\varphi(x_i) &\coloneqq \mathbb E(Y | X=x_i) = \sum_j y_j P(Y=y_j | X=x_i) \\\\
\varphi(x_i) &\coloneqq \int_{-\infty}^{\infty} y p_{Y|X}(y|x) \mathrm dy
\end{align*}
$$

条件期望的性质有：
- 线性性
- $X, Y$ 独立时 $\mathbb E(Y|X) = \mathbb EY \text{ a.s.}$
- $\mathbb E(f(X) \cdot Y|X) = f(X) \cdot \mathbb E(Y|X)$
- 重期望公式 $\mathbb EY = \mathbb E\mathbb E(Y|X)$

### 方差
**方差**即二阶中心矩，记作 $\mathrm{Var}(X)$，其平方根记作 $\sigma_X$，称为**标准差**。我们有：

$$\mathrm{Var}(X) = \mathbb EX^2 - (\mathbb EX)^2$$

| 分布 | 期望 | 方差 |
| :--: | :--: | :--: |
| $B(n, p)$ | $np$ | $np(1 - p)$ |
| $P(\lambda)$ | $\lambda$ | $\lambda$ |
| $G(p)$ | $1/p$ | $(1 - p)/p^2$ |
| $U(a, b)$ | $(b + a) / 2$ | $(b - a)^2 / 12$ |
| $\mathrm{Exp}(\lambda)$ | $1/\lambda$ | $1/\lambda^2$ |
| $N(\mu, \sigma^2)$ | $\mu$ | $\sigma^2$ |
| $\Gamma(\alpha, \lambda)$ | $\alpha/\lambda$ | $\alpha/\lambda^2$ |

设有 $n$ 个事件 $A_1, \dots, A_n$，$X_i = \mathbf 1_{A_i}$，$X = X_1 + \cdots + X_n$，设 $p_i = P(A_i)$，$p_{ij} = P(A_i A_j)$，则有：

$$\mathrm{Var}(X) = \sum_{i=1}^n p_i(1 - p_i) + \sum_{i \neq j} (p_{ij} - p_ip_j)$$

{% <example title="随机图三角形数目的方差"> %}
考虑 Erdős–Rényi 随机图模型，即有 $n$ 个顶点，每对顶点独立地以概率 $p$ 连边，设三角形数目 $X$，则可以令 $A_i$ 是包含第 $i$ 个三角形，得到 $\mathrm{Var}(X)$ 是 $C_n^3 p^3(1 - p^3) + C_n^3 3(n - 3)p^5(1 - p)$.
{% </example> %}

{% <theorem title="Chebyshev 不等式"> %}
设 $\mathbb EX^2$ 有限，对 $\varepsilon > 0$ 有：

$$P(|X - \mathbb EX| \geq \varepsilon) \leq \frac{\mathrm{Var}(X)}{\varepsilon^2}$$
{% </theorem> %}

即 Markov 不等式的推论。其单边的形式是：

$$P(X - \mathbb EX \geq \varepsilon) \leq \frac{\mathrm{Var}(X)}{\mathrm{Var}(X) + \varepsilon^2}$$

### 协方差
{% <theorem title="Cauchy-Schwarz 不等式"> %}
对于 $\mathbb EX^2, \mathbb EY^2$ 存在且有限，

$$(\mathbb EXY)^2 \leq (\mathbb EX^2) \cdot (\mathbb EY^2)$$
{% </theorem> %}

不妨设 $\mathbb EX^2, \mathbb EY^2 > 0$，令 $f(t) = \mathbb E(tX - Y)^2$ 为二次函数，其最小值 $((\mathbb EX^2) \cdot (\mathbb EY^2) - (\mathbb EXY)^2) / \mathbb EX^2$，这对应于某个 $\mathbb E(cX - Y)^2$，大于等于零。

{% <theorem title="Hölder 不等式"> %}
$p, q \geq 1$ 且 $1/p + 1/q = 1$，$\mathbb E|X|^p, \mathbb E|Y|^p$ 存在且有限，

$$|\mathbb EXY| \leq (\mathbb E|X|^p)^{1/p} (\mathbb E|Y|^q)^{1/q}$$
{% </theorem> %}

在 $a^{1/p} b^{1/q} \leq a/p + b/q$ 中分别代入下式，然后取期望：

$$a = \frac{|X|^p}{\mathbb E|X|^p}, \quad b = \frac{|Y|^q}{\mathbb E|Y|^q}$$

由 Cauchy-Schwarz，对于 $\mathbb EX^2, \mathbb EY^2$ 存在且有限，则如下 $X, Y$ 的**协方差**（也记作 $\sigma_{XY}$）存在且有限：

$$
\begin{split} \mathrm{Cov}(X, Y)
&\coloneqq \mathbb E(X - \mathbb EX)(Y - \mathbb EY) \\\\
&= \mathbb E(XY) - (\mathbb EX)(\mathbb EY) \\\\
&= \mathrm{Var}(X + Y) - \mathrm{Var}(X) - \mathrm{Var}(Y)
\end{split}
$$

协方差为零时，称 $X, Y$ **不相关**；大于等于零时称正相关，反之称负相关。不相关不蕴含独立，取 $X \sim N(0, 1)$ 与 $Y = X^2$ 即为反例。

对 $n$ 个随机变量，还可以如下定义协方差矩阵 $\Sigma$，它是半正定的：

$$(\sigma_{ij}) = \mathrm{Cov}(X_i, X_j)$$

若 $X, Y$ 的方差非零且有限，定义它们的相关系数是：

$$\rho_{XY} \coloneqq \frac{\mathrm{Cov}(X, Y)}{\sqrt{\mathrm{Var}(X) \cdot \mathrm{Var}(Y)}}$$

可以考虑几何的看法，让 $L^2 \coloneqq \set{X | \mathbb EX^2 < \infty}$，赋予内积 $\braket{X, Y} \coloneqq \mathbb EXY$，就有距离是 $\sqrt{\mathbb E(X - Y)^2}$，期望为 $0$ 的随机变量内积即其协方差。

{% <theorem title="Fortuin-Kasteleyn-Ginibre 不等式"> %}
设 $X_1, \dots, X_n$ 独立，$f, g: \R^n \to \R^n$，单调不减，若 $f(X_1, \dots, X_n)$ 与 $g(X_1, \dots, X_n)$ 属于 $L^2$，则它们正相关。
{% </theorem> %}

对一元情形，取 $Y$ 与 $X$ 独立同分布，则 $Z \coloneqq (f(X) - f(Y))(g(X) - g(Y)) \geq 0$，故 $\mathbb EZ \geq 0$，同时，

$$
\begin{split} \mathbb EZ
&= \mathbb E(f(X)g(X) + f(Y)g(Y) - f(X)g(Y) - f(Y)g(X)) \\\\
&= 2\mathbb Ef(X)g(X) - 2(\mathbb Ef(X))(\mathbb Eg(X)) \\\\
&= 2\mathrm{Cov}(f(X), g(X))
\end{split}
$$

## 特征函数
### 母函数
对于分布列 $P(X = k) = p_k$，记 $X$ 的**母函数**如下（总是考虑 $|s| \leq 1$）：

$$g_X(s) \coloneqq \sum_{k=0}^{\infty} p_k s^k$$

| 分布 | 母函数 |
| :-: | :----: |
| $B(n, p)$ | $[(1 - p) + ps]^n$ |
| $G(p)$ | $ps / [1 - (1 - p)s]$ |
| $P(\lambda)$ | $e^{\lambda(s - 1)}$ |
| $NB(r, p)$ | $(p / (1 - (1 - p)s))^r$ |

{% <theorem> %}
$X, Y$ 是取值非负整数的随机变量，则以下三个条件等价：
1. $X, Y$ 同分布
2. 对任意 $s \in [-1, 1]$ 有 $g_X(s) = g_Y(s)$
3. 存在 $0 < \delta < 1$，在 $[0, \delta]$ 有 $g_X(s) = g_Y(s)$
{% </theorem> %}

只需考虑 3 推 1，可以在 $(-1, 1)$ 上求导得到：

$$
\begin{align*}
g_X^{(n)}(s) &= \sum_{k=n}^\infty p_k k(k - 1) \cdots (k - n + 1)s^{k-n} \\\\
g_X^{(n)}(0) &= n! \cdot P(X = n)
\end{align*}
$$

我们还可以推出以下性质：
- 对独立的 $X, Y$ 有 $g_{X+Y}(s) = g_X(s) g_Y(s)$
- 设 $P(A) = p$，$\mathbf I_A$ 与 $X, Y$ 独立，$Z = \mathbf I_A \cdot X + \mathbf I_{A^\complement} \cdot Y$，则对 $s \in [-1, 1]$ 有 $g_Z(s) = p \cdot g_X(s) + (1 - p) \cdot g_Y(s)$
- $X, Y_1, Y_2, \dots$ 相互独立，且 $Y_i$ 同分布，令 $Z = Y_1 + \cdots + Y_X$，有 $g_Z(x) = g_X(g_{Y_1}(s))$
- 右式收敛时，$\lim_{s \to 1^-} g_X^{(n)}(s) = \mathbb EX(X - 1) \cdots (X - n + 1)$

对于随机向量，可以类似定义母函数是下式，在 $X_i$ 独立时即 $g_{X_i}(s_i)$ 之积：

$$g_{\vec X}(\vec s) \coloneqq \mathbb Es_1^{X_1} \cdots s_n^{X_n}$$

### 特征函数
对于复值随机变量，定义其**特征函数**是：

$$f_X(t) \coloneqq \mathbb Ee^{\mathrm itX} = \mathbb E \cos(tX) + \mathrm i\mathbb E \sin(tX)$$

| 分布 | 特征函数 |
| :-: | :----: |
| $P(\lambda)$ | $e^{\lambda(e^{\mathrm it} - 1)}$ |
| $\mathrm{Exp}(1)$ | $(1 + \mathrm it) / (1 + t^2)$ |
| $N(0, 1)$ | $e^{-t^2 / 2}$ |

{% <theorem title="逆转公式"> %}
设特征函数 $f$，对 $a < b$ 有：

$$\lim_{T \to \infty} \frac 1 {2\pi} \int_{-T}^T \frac{e^{-\mathrm ita} - e^{-\mathrm itb}}{\mathrm it} f(t) \mathrm dt = P(a < X < b) + \frac 1 2 P(X = b) + \frac 1 2 P(X = a)$$
{% </theorem> %}

其推论是，若在 $\R$ 上 $f_X(t) \equiv f_Y(t)$，则 $X, Y$ 同分布。

特征函数满足：$f(0) = 1$，$\lVert f(t) \rVert \leq 1$；一致连续；半正定。Bochner-Khinchin 定理指出 $f: \R \to \Complex$ 连续且满足前述性质（不要求一致连续）时，它是某个随机变量的特征函数。

对分布函数 $F_1, F_2, \cdots$，若存在单调不降、右连续的 $F$，使得在每一点 $x \in C(F)$ 有 $\lim_{n \to \infty} F_n(x) = F(x)$，则称 $F_n$ **弱收敛**于 $F$，记作 $F_n \xrightarrow{w} F$；由此定义分布的弱收敛。我们有连续性定理：$F_n$ 弱收敛于 $F$ 当且仅当特征函数 $f_n$ 逐点收敛于 $f$.

### 多维正态分布
对于 $n \times n$ 的正定矩阵 $\Sigma$，定义 $n$ 维正态分布 $N(\vec \mu, \Sigma)$ 是：

$$p_{\vec X}(\vec x) = \frac 1 {\sqrt{(2\pi)^n \det \Sigma}} \exp \left[-\frac 1 2 (\vec x - \vec \mu)^\top \Sigma^{-1} (\vec x - \vec \mu)\right]$$

如果只要求 $\Sigma$ 半正定，称为 Gauss 分布；$N(0, I_n)$ 称为 $n$ 维标准正态分布，易见此时 $X_1, \dots, X_n$ 独立同分布于 $N(0, 1)$.

{% <theorem title="Gauss 分布的线性变换"> %}
对于 $\vec Z \sim N(0, I_n)$ 与非退化矩阵 $\mathbf A$，有 $\mathbf A\vec Z + \vec \mu \sim N(\vec \mu, \mathbf{AA}^\top)$.
{% </theorem> %}

特别地，对于正交矩阵 $\mathbf O$，$\mathbf O\vec Z$ 仍然是标准正态分布。更一般地，对 $\vec X \sim N(\vec \mu, \Sigma)$，有 $\mathbf A\vec X + \vec b \sim N(\mathbf A\vec \mu + \vec b, \mathbf A\Sigma\mathbf A^\top)$.

{% <theorem title="Gauss 分布的边缘分布"> %}
若 $\vec X = (X_1, \dots, X_n)^\top$ 服从于 $N(\vec \mu, \Sigma)$，约定 $\mu^{(1)} = (\mu_1, \dots, \mu_m)^\top$，$\Sigma_{11} = (\sigma _ {ij}) _ {1 \leq i, j \leq m}$，则 $\vec V = (X_1, \dots, X_m)^\top$ 同分布于 $N(\mu^{(1)}, \Sigma_{11})$.
{% </theorem> %}

向量 $\vec v = (v_1, \dots, v_m)^\top$，$\vec t = (v_1, \dots, v_m, 0, \dots, 0)^\top$，则由下式知：

$$f_{\vec V}(\vec v) = \mathbb Ee^{\mathrm i\vec v \cdot \vec V} \mathbb Ee^{\mathrm i\vec t \cdot \vec X} = f_{\vec X}(\vec t) = e^{\mathrm i\vec t \cdot \vec \mu - \vec t^\top \Sigma \vec t / 2}$$

{% <theorem title="Gauss 分布的结构"> %}
设 $\Sigma$ 半正定，$\vec X \sim N(\vec \mu, \Sigma)$，则存在 $\vec Z$ 服从标准正态分布，使得：

$$\vec X = \mathbf A\vec Z + \vec \mu \text{ a.s.}$$
{% </theorem> %}

若 $\Sigma$ 非退化，取 $\mathbf A^{-1}(\vec X - \vec \mu)$ 即可。退化情形的证明略去。

{% <theorem title="Gauss 分布的条件分布"> %}
在 $\vec V = \vec v$ 的条件下，$\vec W = (X_{m+1}, \dots, X_n)$ 的分布是 $N(\vec \theta, \hat \Sigma_{22})$，其中：

$$
\begin{align*}
\vec \theta &= \mu^{(2)} + \Sigma_{12}\Sigma_{11}^{-1}(\vec v - \mu^{(1)}) \\\\
\hat \Sigma_{22} &= \Sigma_{22} - \Sigma_{21} \Sigma_{11}^{-1} \Sigma_{12}
\end{align*}
$$
{% </theorem> %}

## 极限定理
### 弱大数定律
{% <definition title="依概率收敛"> %}
称 $X_n$ **依概率收敛**于 $X$，记作 $X_n \xrightarrow{P} X$，如果对任意 $\varepsilon > 0$，

$$\lim_{n \to \infty} P(|X_n - X| > \varepsilon) = 0$$
{% </definition> %}

易见，对于 $\lim_{n \to \infty} a_n = a$，有 $X_n + a_n \xrightarrow{P} X + a$ 与 $X, a = 1$ 时 $a_nX_n \xrightarrow{P} 1$.

当存在数列使得 $a_n + b_nS_n \xrightarrow{P} 0$ 时，称 $X_1, \dots$ 满足大数定律。

{% <theorem title="Chebyshev 大数定律"> %}
若 $X_1, \dots$ 两两不相关，方差小于 $C$，则 $(S_n - \mathbb ES_n) / n \xrightarrow{P} 0$.
{% </theorem> %}

$$
\begin{split} P((S_n - \mathbb ES_n) / n > \varepsilon)
&= P(|S_n - \mathbb ES_n| > n\varepsilon) \\\\
&\leq \frac{\mathrm{Var}(S_n)}{(n\varepsilon)^2} \\\\
&\leq \frac C {n\varepsilon^2}
\end{split}
$$

条件可以放宽到 $\mathrm{Var}(S_n) = o(n^2)$，此时得到 Markov 大数定律。

{% <theorem title="弱大数定律"> %}
设 $X_i \stackrel {\text{iid}} \sim X$，$\lim_{x \to \infty} xP(|X| > x) = 0$，则：

$$\frac 1 n S_n - \mathbb E(X \cdot \mathbf 1_{\\{|X| \leq n\\}}) \xrightarrow{P} 0$$
{% </theorem> %}

记 $T_n = X_1 \cdot \mathbf 1_{\\{|X_1| \leq n\\}} + \cdots + X_n \cdot \mathbf 1_{\\{|X_n| \leq n\\}}$，则：

$$P(S_n \neq T_n) \leq P\left(\bigcup_{i=1}^n \\{|X_i| > n\\}\right) \leq nP(|X| > n) = o(1)$$

$$
\begin{split} \mathrm{Var}(T_n)
&= n\mathrm{Var}(X \cdot \mathbf 1_{\\{|X| \leq n\\}}) \\\\
&\leq n\mathbb E(X \cdot \mathbf 1_{\\{|X| \leq n\\}})^2 \\\\
&= n\mathbb E(X^2 \cdot \mathbf 1_{\\{|X| \leq n\\}}) \\\\
&\leq n\int_0^n 2xP(|X| > x) \mathrm dx \\\\
&= o(n)
\end{split}
$$

$$P\left(\left|\frac 1 n S_n - \mu_n\right| > \varepsilon\right) \leq P\left(\left|\frac 1 n T_n - \mu_n\right| > \varepsilon\right) + P(S_n \neq T_n) = o(1)$$

### 强大数定律
{% <definition title="几乎必然收敛"> %}
称 $X_n$ **几乎必然收敛**或以概率 $1$ 收敛于 $X$，记作 $X_n \xrightarrow{\text{a.s.}} X$，如果：

$$P(\lim_{n \to \infty} X_n = X) = 1$$
{% </definition> %}

使用之后的 Borel-Cantelli 引理可以说明一个引理，若对任意 $\varepsilon > 0$ 都有下式成立，则 $X_n$ 几乎必然收敛到 $X$：

$$\sum_{n=1}^\infty P(|X_n - X| > \varepsilon) < \infty$$

当存在数列满足 $a_n + b_nS_n \xrightarrow{\text{a.s.}} 0$ 时，称 $X_1, \dots$ 满足强大数定律。

{% <theorem title="四阶矩条件强大数定律"> %}
$X_1, X_2, \dots$ 相互独立，期望存在且有限，若存在 $M$ 使得 $\mathbb E(X_n - \mathbb EX_n)^4 < M$，则：

$$\frac 1 n (S_n - \mathbb ES_n) \xrightarrow{\text{a.s.}} 0$$
{% </theorem> %}

不妨设 $\mathbb EX_n = 0$，往证 $S_n / n \xrightarrow{\text{a.s.}} 0$，使用 Markov 不等式的推论有：

$$P\left(\left|\frac{S_n} n\right| > \varepsilon\right) \leq \frac{\mathbb ES_n^4}{(n\varepsilon)^4} \quad (\varepsilon > 0)$$

$S_n^4$ 中求和所涉及的单项式包括以下五种：

$$X_r^4, \quad X_r^2 X_s^2, \quad X_r^3 X_s, \quad X_r^2 X_s X_t, \quad X_r X_s X_t X_u$$

后三种的期望均为零，第一种、第二种期望均 $\leq M$，各有 $n$ 个与 $6C_n^2$ 个，故 $\mathbb ES_n^4 \leq 3n^2M$，对下式使用引理即可：

$$\sum_{n=1}^\infty P\left(\left|\frac{S_n} n\right| > \varepsilon\right) \leq \sum_{n=1}^\infty \frac{3M}{\varepsilon^4 n^2} < \infty$$

{% <theorem title="二阶矩条件强大数定律"> %}
$X_1, X_2, \dots$ 独立同分布，$\mathbb EX_1^2$ 存在且有限，则：

$$\frac 1 n S_n \xrightarrow{\text{a.s.}} \mathbb EX_1$$
{% </theorem> %}

考虑 $X$ 非退化，不妨设 $\mathbb EX = 0$，$\mathbb EX^2 = 1$，我们抽取子列：

$$
\begin{align*}
Y_m &\coloneqq S_{m^2} \\\\
T_m &\coloneqq \max_{1 \leq k \leq 2m} |S_{m^2+k} - S_{m^2}|
\end{align*}
$$

$$\sum_{m=1}^\infty P\left(\left|\frac{Y_m}{m^2}\right| > \varepsilon\right) \leq \sum_{m=1}^\infty \frac 1 {m^2 \varepsilon^2} < \infty$$

$$
\begin{split} P\left(\left|\frac{T_m}{m^2}\right| > \varepsilon\right)
&\leq \sum_{k=1}^{2m} P\left(\left|\frac{S_{m^2+k} - S_{m^2}}{m^2}\right| > \varepsilon\right) \\\\
&= \sum_{k=1}^{2m} P\left(\left|\frac{S_k}{m^2}\right| > \varepsilon\right) \\\\
&\leq \sum_{k=1}^{2m} \frac{\mathbb ES_k^2}{m^4 \varepsilon^2} \\\\
&\leq \frac 4 {m^2 \varepsilon^2}
\end{split}
$$

取 $\Omega_1$ 上 $Y_m(\omega) / m^2 \to 0$，$\Omega_2$ 上 $T_m(\omega) / m^2 \to 0$，则在 $P(\Omega_1 \cap \Omega_2) = 1$ 上，

$$\frac{|S_n(\omega)|} n \leq \frac{|Y_{m(n)}(\omega)| + T_{m(n)}(\omega)}{m(n)^2} \to 0$$

{% <theorem title="Kolmogorov 强大数定律"> %}
$X_1, X_2, \dots$ 独立同分布，期望存在，则 $S_n /n \xrightarrow{\text{a.s.}} \mathbb EX_1$.
{% </theorem> %}

证明较长，这里略去。

{% <theorem title="更新定理"> %}
$X_1, X_2, \dots$ 为独立同分布的非负随机变量，$\mathbb EX_1 > 0$，令 $N_t \coloneqq \inf \set{n \geq 1 | S_n > t}$，则：

$$\frac{N_t} t \xrightarrow{\text{a.s.}} \frac 1 {\mathbb EX_1}$$
{% </theorem> %}

令 $\Omega_1 = \bigcap_{i=1}^\infty \set{X_n \geq 0}$，则 $P(\Omega_1) = 1$，记：

$$A_M \coloneqq \set{\omega \in \Omega_1 | \lim_{t \to \infty} N_t(\omega) \leq M}$$

$P(A_M) \leq P(N_t \leq M) \leq P(S_M > t)$，让 $t \to \infty$ 则有 $P(A_M) = 0$，并记 $\Omega_2 = \Omega_1 \setminus (\bigcup_{M=1}^\infty A_M)$，则对任意 $\omega \in \Omega_2$ 有 $\lim_{t \to \infty} N_t(\omega) = \infty$.

由 Kolmogorov 强大数定律，存在 $P(\Omega_3) = 1$ 使得 $S_n(\omega) / n \to \mathbb EX_1$，则在 $\Omega_2 \cap \Omega_3$ 上有 $t/N_t(\omega) \to \mathbb EX_1$ 成立，故得证。

### 中心极限定理
{% <definition title="依分布收敛"> %}
称 $X_n$ **依分布收敛**于 $X$，记作 $X_n \xrightarrow{d} X$，如果 $X_n$ 的分布函数弱收敛到 $X$ 的分布函数，也就是特征函数 $f_n$ 逐点收敛到特征函数 $f$.
{% </definition> %}

当 $(S_n - \mathbb ES_n) / \sqrt{\mathrm{Var}(S_n)} \xrightarrow{d} Z \sim N(0, 1)$ 时，称中心极限定理成立。

{% <theorem title="中心极限定理"> %}
$X_1, \dots$ 独立同分布，期望与方差存在且有限，方差非零，则中心极限定理成立。
{% </theorem> %}

不妨设 $\mu = 0, \sigma^2 = 1$，记 $X$ 的特征函数 $f$，$S_n / \sqrt n$ 的特征函数 $f_n$ 为：

$$f_n(t) = \mathbb Ee^{\mathrm itS_n/\sqrt n} = f\left(\frac t {\sqrt n}\right)^n$$

我们希望证明 $\lim_{n \to \infty} f_n(t) = e^{-t^2/2}$，对 $s$ 令 $\varphi(s) \coloneqq f(s) - 1 + s^2/2$ 与 $\delta(s) \coloneqq |\varphi(s)| / (1 - s^2/2)$，则有 $\delta(s) \to 0$.

我们令 $s = t/\sqrt n$，$g_n(t) = (1 - t^2/2n)^n$，则：

$$
\begin{split} \ln \left|\frac{f_n(t)}{g_n(t)}\right|
&= n \ln \left|\frac{f(s)}{1 - s^2/2}\right| \\\\
&\leq n \ln (1 + \delta(s)) \\\\
&= n \cdot \frac{|\varphi(s)|}{1 - s^2/2} \cdot \frac{\ln (1 + \delta(s))}{\delta(s)} \\\\
&= t^2 \cdot \frac 1 {1 - s^2/2} \cdot \frac{|\varphi(s)|}{s^2} \cdot \frac{\ln (1 + \delta(s))}{\delta(s)} \\\\
&\to 0
\end{split}
$$

## 收敛性
### 依概率收敛
{% <theorem title="有界收敛定理"> %}
若 $X_n \xrightarrow{P} X$，且对任意 $n$，$|X_n| \leq M \text{ a.s.}$，则 $\lim_{n \to \infty} \mathbb EX_n = \mathbb EX$.
{% </theorem> %}

有 $P(|X| > M + \varepsilon) \leq P(|X - X_n| \geq \varepsilon)$，令 $n \to \infty$ 知 $P(|X| \leq M + \varepsilon) = 1$，再令 $\varepsilon \to 0$ 有 $P(|X| \leq M) = 1$，故涉及的期望都存在且在 $[-M, M]$ 中。

$$
\begin{split} \mathbb E|X_n - X|
&= \mathbb E|X_n - X| \cdot \mathbf 1_{\set{|X_n - X| > \varepsilon}} + \mathbb E|X_n - X| \cdot \mathbf 1_{\set{|X_n - X| \leq \varepsilon}} \\\\
&\leq 2M \cdot P(|X_n - X| > \varepsilon) + \varepsilon \\\\
&\to 0
\end{split}
$$

### 几乎必然收敛
一列事件的上极限 $\\{A_n \text{ i.o.}\\}$（i.o. 即 infinitely often）是指：

$$\limsup_{n \to \infty} A_n \coloneqq \bigcap_{N=1}^\infty \bigcup_{n=N}^\infty A_n$$

{% <theorem title="Borel-Cantelli 引理"> %}
1. 若 $\sum_{n=1}^\infty P(A_n) < \infty$，则 $P(A_n \text{ i.o.}) = 0$
2. 若 $\sum_{n=1}^\infty P(A_n) = \infty$ 且 $A_1, \dots$ 相互独立，则 $P(A_n \text{ i.o.}) = 1$
{% </theorem> %}

设 $A \coloneqq \set{A_n \text{ i.o.}}$，有 $N \to +\infty$ 时 $\bigcup_{n=N}^\infty A_n \downarrow A$，故 $P(A) = \lim_{N \to \infty} P(\bigcup_{n=N}^\infty A_n)$，故对于第一条，

$$P\left(\bigcup_{n=N}^\infty A_n\right) \leq \sum_{n=N}^\infty P(A_n) \to 0$$

对于第二条，使用相互独立性及 $x \geq 0$ 时 $1 - x \leq e^{-x}$ 有：

$$
\begin{split} P\left(\bigcap_{n=N}^M A_n^\complement\right)
&= \prod_{n=N}^M (1 - P(A_n)) \\\\
&\leq \prod_{n=N}^M e^{-P(A_n)} \\\\
&= e^{-\sum_{n=N}^M P(A_n)}
\end{split}
$$

{% <theorem title="几乎必然收敛的验证"> %}
记 $A_{n, \varepsilon} \coloneqq \set{\lvert X_n - X \rvert > \varepsilon}$，则 $X_n \xrightarrow{\text{a.s.}} X$ 当且仅当对任意 $\varepsilon > 0$ 有 $P(A_{n, \varepsilon} \text{ i.o.}) = 0$.
{% </theorem> %}

分析即可。

### 依分布收敛
{% <theorem> %}
$X_n \xrightarrow{d} X$ 的充要条件是对任意有界、连续的函数 $f$，

$$\lim_{n \to \infty} \mathbb Ef(X_n) = \mathbb Ef(X)$$
{% </theorem> %}

证明较长，这里略去。

### 平均收敛
{% <definition title="平均收敛"> %}
设 $\mathbb EX^r, \mathbb EX_n^r$ 存在且有限，若 $\lim_{n \to \infty} \mathbb E|X_n - X|^r = 0$，则称 $X_n$ 依 $r$ 阶**平均收敛**或依 $L^r$ 收敛到 $X$，其中 $r = 2$ 时称为均方收敛。
{% </definition> %}

### 收敛的强弱关系
四种收敛性的强弱关系如下图：

$$
\begin{align*}
    X_n \xrightarrow{\text{a.s.}} X &\implies \\\\
    X_n \xrightarrow{L^r} X &\implies
\end{align*} X_n \xrightarrow{P} X \implies X_n \xrightarrow{d} X
$$

先证 $\xrightarrow{\text{a.s.}}$ 能推出 $\xrightarrow{P}$：回忆之前的 $A_{n, \varepsilon}$ 定义，然后用 $P(A_{n, \varepsilon}) \leq P(\bigcup_{n=N}^\infty A_{n, \varepsilon})$ 即可。其逆命题的反例是，令 $U \sim U(0, 1)$，令 $Y_{m, k} = \mathbf 1_{(k-1)/m < U \leq k/m}$，排成一列后甚至有 $P(\lim_{n \to \infty} X_n = 0)$ 为零。另一方面，对 $\xrightarrow{P}$ 可以找到子列是几乎必然收敛的。

然后 $\xrightarrow{L^r}$ 能推出 $\xrightarrow{P}$ 可由 Markov 的推论给出。

再证 $\xrightarrow{P}$ 能推出 $\xrightarrow{d}$：对 $F_X$ 的连续点 $x$，考虑 $P(X_n \leq x) \leq P(X \leq x + \varepsilon) + P(|X_n - X| > \varepsilon)$，先令 $n \to \infty$ 再令 $\varepsilon \to 0$，就有 $\limsup_{n \to \infty} F_{X_n}(x) \leq \lim_{\varepsilon \to 0} P(X \leq x + \varepsilon) = F_X(x)$，另一边同理。逆命题的反例是让 $P(X = 1) = P(X = -1) = 1/2$，$X_n = (-1)^n X$；另一方面，$\xrightarrow{d}$ 及 $X$ 退化可以推出依概率收敛。

### 收敛的四则运算
对于几乎必然收敛，易见 $X_n + Y_n \to XY$ 与 $X_nY_n \to XY$ 成立，且在 $P(Y \neq 0) = 1$ 时 $1/Y_n \to 1/Y$ 也成立。

对于依概率收敛，先推出 $(X_n, Y_n) \xrightarrow{P} (X, Y)$，再使用下文连续映射定理知在同样的条件下也成立。或者，也可以通过 $X_n \xrightarrow{P} X$ 当且仅当任意子列存在子列几乎必然收敛来证明。

{% <theorem title="Slutsky 定理"> %}
若 $X_n \xrightarrow{d} X$，$Y_n \xrightarrow{P} c$，则：
1. $X_n + Y_n \xrightarrow{d} X + c$
2. $X_n Y_n \xrightarrow{d} cX$
{% </theorem> %}

对 $F$ 的连续点讨论即可。

{% <theorem title="连续映射定理"> %}
设 $g: \R^m \to \R^k$ Borel 可测，几乎处处连续，则如果 $X_n$ 几乎必然收敛/依概率/依分布收敛到 $X$，那么 $g(X_n)$ 几乎必然收敛/依概率/依分布收敛到 $g(X)$.
{% </theorem> %}

对于几乎必然收敛，使用普通连续性即可。通过子列说明依概率收敛。依分布收敛用到 Portmanteau 定理的闭集形式。
