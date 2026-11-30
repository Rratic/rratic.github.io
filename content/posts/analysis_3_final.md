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
