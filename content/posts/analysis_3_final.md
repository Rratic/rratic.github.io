+++
title = "数学分析Ⅲ期末复习笔记"
draft = true

[extra]
math = true

[taxonomies]
categories = ["知识", "课程"]
tags = ["数学", "分析学"]
+++

数分课程的最后一个学期，主要是处理掉一些剩下的琐碎东西。

<!-- more -->

## 含参变量积分
### 含参变量常义积分
若 $f(x, y)$ 在 $[a, b] \times [c, d]$ 中有定义，且对 $x \in [a, b]$，积分 $\int_c^d f(x, y) \mathrm dy$ 存在，则称此积分 $I(x)$ 为含参变量的定积分。

结合以下两个定理即可得到，若对每个 $y$ 有 $f(\cdot, y)$ 在 $x_0$ 连续，则 $I(x)$ 在 $x_0$ 连续。

{% <theorem title="Heine 定理"> %}
$\lim_{x \to x_0} f(x) = A$ 当且仅当对任意 $x_n \to x_0, x_n \neq x_0$ 有 $\lim_{n \to \infty} f(x_n) = A$.
{% </theorem> %}

{% <theorem title="Arzelà 有界收敛定理"> %}
在 $[a, b]$ 上，设 $f_n(x)$ 逐点收敛到 $f(x)$，且 $f_n(x)$ 与 $f(x)$ 均可积，若 $f_n(x)$ 一致有界，则：

$$\lim_{n \to +\infty} \int_a^b f_n(x) \mathrm{d}x = \int_a^b f(x) \mathrm{d}x$$
{% </theorem> %}

这个连续性也就是说，我们有：

$$\lim_{x \to x_0} \int_c^d f(x, y) \mathrm dy = \int_c^d \lim_{x \to x_0} f(x, y) \mathrm dy$$

如果 $f, f_x'$ 连续，且 $\varphi(x), \psi(x)$ 在 $[a, b]$ 可微，则我们还有：

$$\left(\int_{\varphi(x)}^{\psi(x)} f(x, t) \mathrm dt\right)' = \int_{\varphi(x)^{\psi(x)}} f_x'(x, t) \mathrm dt + f(x, \psi(x))\psi'(x) - f(x, \varphi(x)\varphi'(x))$$

对 $f$ 在 $[a, b] \times [c, d]$ 有界，$f(x, \cdot)$ 与 $f(\cdot, y)$ 可积且以下积分存在，则它们相等：

$$\int_c^d \mathrm dy \int_a^b f(x, y) \mathrm dx = \int_a^b \mathrm dx \int_c^d f(x, y) \mathrm dy$$

### 含参变量广义积分
考虑 $\int_c^{+\infty} f(x, y) \mathrm dy$ 等广义积分，易定义其一致收敛。对应有 Cauchy 原理、Weierstrass 判别法、Dirichlet 判别法、Abel 判别法。

一致收敛及 $[a, b] \times [c, +\infty)$ 上的连续性可以使得：

$$\int_a^b \mathrm dx \int_c^{+\infty} f(x, y) \mathrm dy = \int_c^{+\infty} \mathrm dy \int_a^b f(x, y) \mathrm dx$$

故在 $f_x'$ 连续时，求导与积分可交换（并且有类似 Dini 定理的结论）：

$$\frac{\mathrm d}{\mathrm dx} \int_c^{+\infty} f(x, y) \mathrm dy = \int_c^{+\infty} f_x'(x, y) \mathrm dy$$

若 $f$ 在 $[a, +\infty) \times [c, +\infty)$ 上连续，$I(x)$ 关于 $x$，$J(y)$ 关于 $y$ 内闭一致收敛，且下式有一侧的绝对值版本存在，则它们相等：

$$\int_c^{+\infty} \left[\int_a^{+\infty} f(x, y) \mathrm dx\right] \mathrm dy = \int_a^{+\infty} \left[\int_c^{+\infty} f(x, y) \mathrm dy\right] \mathrm dx$$

### Euler 积分
定义 Gamma 函数是（积分对 $s > 0$ 有意义）：

$$\Gamma(s) \coloneqq \int_0^{+\infty} x^{s-1}e^{-x} \mathrm dx$$

有 $\Gamma(s + 1) = s\Gamma(s)$，且 $\Gamma$ 在 $(0, +\infty)$ 光滑、严格凸（$\ln \Gamma$ 也严格凸）。

定义 Beta 函数是（对于 $p, q > 0$）：

$$B(p, q) \coloneqq x^{p-1} (1-x)^{q-1} \mathrm dx$$

Beta 函数与 Gamma 函数的关系是：

$$B(p, q) = \frac{\Gamma(p) \Gamma(q)}{\Gamma(p + q)}$$

特别地，有 $\Gamma(p) \Gamma(1 - p) = B(p, 1 - p) = \pi / \sin (p \pi)$，故有 $\Gamma(1/2) = \sqrt \pi$.

有许多积分可以转化成 Gamma 函数或 Beta 函数的形式，注意凑即可。

## Fourier 级数
### 三角级数
三角函数系是指 $\\{1, \cos nx, \sin nx\\}_{n=1}^\infty$，考虑以下内积易见它是一个正交的函数系。

$$\braket{f, g} = \int_{-\pi}^\pi f(x) g(x) \mathrm dx$$

三角级数是指形如下式的函数项级数：

$$\frac {a_0} 2 + \sum_{n=1}^\infty (a_n \cos nx + b_n \sin nx)$$

当它在 $[-\pi, \pi]$ 上一致收敛时，记和函数 $f(x)$，则有 $f$ 在 $\R$ 上连续，且：

$$
a_n = \frac 1 {\pi} \int_{-\pi}^\pi f(x) \cos nx \mathrm dx \\\\
b_n = \frac 1 {\pi} \int_{-\pi}^\pi f(x) \sin nx \mathrm dx
$$

Fourier 级数也可以对 $2l$ 周期的函数考虑。对定义域 $[-l, l]$ 的函数可以假想成 $2l$ 周期的函数的一段。对于 $[0, l]$ 的函数，可以作偶延拓/奇延拓，此时称为展开成余弦/正弦级数。

### Fourier 级数的收敛性
对于周期 $2\pi$ 的 Riemann 可积或广义绝对可积的 $f(x)$，有：

$$
\begin{split} S_n(x)
&= \frac 1 \pi \int_{-\pi}^\pi f(u) \left[\frac 1 2 + \sum_{k=1}^n (\cos ku \cos kx + \sin ku \sin kx)\right] \mathrm du \\\\
&= \frac 1 \pi \int_{-\pi}^\pi f(u) \left[\frac 1 2 + \sum_{k=1}^n \cos k(u - x)\right] \mathrm du \\\\
&= \frac 1 \pi \int_{-\pi}^\pi f(u) \frac{\sin (n + \frac 1 2)(u - x)}{2 \sin \frac{u - x} 2} \mathrm du \\\\
&= \frac 1 \pi \int_{-\pi}^\pi f(x + t) \frac{\sin (n + \frac 1 2) t}{2 \sin \frac t 2} \mathrm dt \\\\
&= \frac 1 \pi \int_0^\pi [f(x + t) + f(x - t)] \underbrace{\frac{\sin (n + \frac 1 2) t}{2 \sin \frac t 2}}_{D_n(x)} \mathrm dt
\end{split}
$$

其中记 $D_n(x)$ 称为 Dirichlet 核函数，其满足 $\int_0^\pi D_n(t) \mathrm dt = 1/2$.

{% <theorem title="Riemann 局部化定理"> %}
设 $2\pi$ 周期函数 $f(x)$ 在 $[-\pi, \pi]$ Riemann 可积或广义绝对可积，则任取 $\delta > 0$，对应 Fourier 级数在 $x \in [-\pi, \pi]$ 处的收敛性只与 $f$ 在 $(x - \delta, x + \delta)$ 的值有关。
{% </theorem> %}

对常数 $A$，使用 [Riemann-Lebesgue 引理](@/posts/analysis_2_midterm.md)的推广得到下式：

$$\lim_{n \to +\infty} \frac 1 \pi \int_\delta^\pi (f(x + t) + f(x - t) - 2A) \frac{\sin (n + \frac 1 2)t}{2\sin \frac t 2} \mathrm dt = 0$$

这使得 $f$ 对应 Fourier 级数在 $x \in [-\pi, \pi]$ 处收敛于 $\eta$ 当且仅当存在 $\delta > 0$ 使得：

$$\lim_{n \to \infty} \int_0^\delta \frac{f(x + t) + f(x - t) - 2\eta} t \sin(n + \frac 1 2)t \mathrm dt = 0$$

{% <theorem title="Dirichlet-1"> %}
前述条件下，对任意非瑕点 $x$，若存在 $\delta > 0$ 使 $f$ 在 $(x - \delta, x)$ 与 $(x, x + \delta)$ 分别单调，则对应 Fourier 级数在 $x$ 收敛于 $f(x)$.
{% </theorem> %}

使用 Riemann-Lebesgue 引理。

{% <theorem title="Dirichlet-2"> %}
前述条件下，若存在 $\delta > 0$ 使 $f$ 在 $(x - \delta, x + \delta)$ 上有界变差，则对应 Fourier 级数在 $x$ 收敛于 $(f(x_-) + f(x_+)) / 2$.
{% </theorem> %}

回忆 Lipschitz 连续则有界变差；闭区间上分段可微则 Lipschitz 可见其应用。

{% <theorem title="Dini"> %}
前述条件下，对 $x$，若存在 $\delta > 0$ 及 $\eta$ 满足下式，则对应 Fourier 级数在 $x$ 收敛于 $\eta$：

$$\lim_{n \to \infty} \int_0^\delta \left|\frac{f(x + t) + f(x - t) - 2\eta} t\right| \mathrm dt < +\infty$$
{% </theorem> %}

{% <theorem title="Lipschitz"> %}
前述条件下，若 $x$ 处满足 $\alpha$ 阶 Hölder 连续性，则对应 Fourier 级数在 $x$ 收敛于 $f(x)$.
{% </theorem> %}

注意要求 $\alpha \in (0, 1]$. 由上一 Dini 条件得到。

---

转而考虑 Cesáro 求和，有：

$$\sigma_n(x) \coloneqq \frac 1 {n+1} \sum_{k=0}^n S_k(x) = \frac 1 \pi \int_{-\pi}^\pi f(x + t) \underbrace{\frac 1 {2(n + 1)} \left(\frac{\sin \frac{n + 1} 2 t}{\sin \frac t 2}\right)^2}_{\Phi_n(t)} \mathrm dt$$

其中 $\Phi_n(t)$ 称为 Fejér 核，在 $-\pi$ 到 $\pi$ 积分为 $\pi$.

{% <theorem> %}
设 $2\pi$ 周期函数 $f(x)$ 在 $[-\pi, \pi]$ Riemann 可积或广义绝对可积，$x \in [-\pi, \pi]$ 是 $f(x)$ 的连续点或第一类间断点，如果对应 Fourier 级数在 $x$ 收敛，则一定收敛到 $(f(x_-) + f(x_+)) / 2$.
{% </theorem> %}

令 $g(t) = f(x + t) + f(x - t) - f(x_+) - f(x_-)$，$\omega(r) = \sup_{0 < t \leq r} g(t)$，则有：

$$
\begin{split} \left|\sigma_n(x) - \frac{f(x_-) + f(x_+)} 2\right|
&= \frac 1 {2(n+1)\pi} \left|\int_0^\pi g(t) \left(\frac{\sin \frac{n + 1} 2 t}{\sin \frac t 2}\right)^2 \mathrm dt\right| \\\\
&\leq \frac 1 {2(n+1)\pi} \int_\delta^\pi \frac{|g(t)|}{\sin^2 \frac t 2} \mathrm dt \\\\
&+ \frac{\omega(\delta)}{2(n+1)\pi} \int_0^\delta \left(\frac{\sin \frac{n + 1} 2 t}{\sin \frac t 2}\right)^2 \mathrm dt \\\\
&\leq \frac 1 {2(n+1)\pi} \int_\delta^\pi \frac{|g(t)|}{\sin^2 \frac t 2} \mathrm dt + \omega(\delta)
\end{split}
$$

令 $\delta \to 0^+$ 即有 $\sigma_n(x)$ 的收敛结果。

### Fourier 级数的一致收敛性
{% <theorem title="Weierstrass 第二逼近定理"> %}
设 $2\pi$ 周期函数 $f(x)$ 在 $\R$ 上连续，则存在三角序列 $T_n(x)$ 一致收敛于 $f(x)$.
{% </theorem> %}

证明略。

{% <theorem title="一致 Riemann-Lebesgue 引理"> %}
设 $f(x)$ 在 $[A, B]$ 上 Riemann 可积或广义绝对可积，则对任意 $[a, b] \subseteq [A, B]$ 有：

$$\int_a^b f(x) \sin px \mathrm dx, \int_a^b f(x) \cos px \mathrm dx \rightrightarrows 0$$
{% </theorem> %}

证明略。其推论是，对 $f$ 周期 $2\pi$ 且 Hölder 连续，则有 $f$ 的 Fourier 级数一致收敛到 $f$.
