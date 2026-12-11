+++
title = "TikZcd-KaTeX：在 KaTeX 中添加交换图表"
date = 2026-11-18
updated = 2026-12-11

[extra]
math = true
tikzcd = true

[taxonomies]
categories = ["计算机"]
+++

项目仓库见于 [TikZcd-KaTeX](https://github.com/Rratic/tikzcd-katex)，使用示例如下：

```tex
\begin{tikzcd}
	X \arrow[r, "f"] \arrow[d, two heads] & Y \\
	\mathrm{coim}(f) \arrow[r, dashed] & \mathrm{im}(f) \arrow[u, hook]
\end{tikzcd}
```

$$
\begin{tikzcd}
	X \arrow[r, "f"] \arrow[d, two heads] & Y \\\\
	\mathrm{coim}(f) \arrow[r, dashed] & \mathrm{im}(f) \arrow[u, hook]
\end{tikzcd}
$$

```tex
\begin{tikzcd}
	A \arrow[r] \arrow[d] \arrow[dr, phantom, "\ulcorner", very near start]
	& B \arrow[d] \\
	C \arrow[r] & D
\end{tikzcd}
```

$$
\begin{tikzcd}
	A \arrow[r] \arrow[d] \arrow[dr, phantom, "\ulcorner", very near start]
	& B \arrow[d] \\\\
	C \arrow[r] & D
\end{tikzcd}
$$

```tex
\begin{tikzcd}
  T
  \arrow[drr, bend left, "x"]
  \arrow[ddr, bend right, "y"]
  \arrow[dr, dashed, "{(x,y)}" description] & & \\
    & X \times_Z Y \arrow[r, "p"] \arrow[d, "q"]
      & X \arrow[d, "f"] \\
    & Y \arrow[r, "g"]
      & Z
\end{tikzcd}
```

$$
\begin{tikzcd}
  T
  \arrow[drr, bend left, "x"]
  \arrow[ddr, bend right, "y"]
  \arrow[dr, dashed, "{(x,y)}" description] & & \\\\
    & X \times_Z Y \arrow[r, "p"] \arrow[d, "q"]
      & X \arrow[d, "f"] \\\\
    & Y \arrow[r, "g"]
      & Z
\end{tikzcd}
$$

```tex
\begin{tikzcd}
	& \pi_1(U_1) \arrow[dr] \arrow[drr, "j_1", bend left=20] && \\
	\pi_1(U_1\cap U_2) \arrow[ur, "i_1"] \arrow[dr, "i_2"'] &&
	\pi_1(U_1) \ast_{\pi_1(U_1\cap U_2)} \pi_1(U_2)
	\arrow[r, dashed, "\simeq"] & \pi_1(X) \\
	& \pi_1(U_2) \arrow[ur] \arrow[urr, "j_2"', bend right=20]
\end{tikzcd}
```

$$
\begin{tikzcd}
	& \pi_1(U_1) \arrow[dr] \arrow[drr, "j_1", bend left=20] && \\\\
	\pi_1(U_1\cap U_2) \arrow[ur, "i_1"] \arrow[dr, "i_2"'] &&
	\pi_1(U_1) \ast_{\pi_1(U_1\cap U_2)} \pi_1(U_2)
	\arrow[r, dashed, "\simeq"] & \pi_1(X) \\\\
	& \pi_1(U_2) \arrow[ur] \arrow[urr, "j_2"', bend right=20]
\end{tikzcd}
$$

```tex
\begin{tikzcd}[row sep=scriptsize, column sep=scriptsize]
  & f^* E_V \arrow[dl] \arrow[rr] \arrow[dd] && E_V \arrow[dl] \arrow[dd] \\
  f^* E \arrow[rr, crossing over] \arrow[dd] && E \\
  & U \arrow[dl] \arrow[rr] && V \arrow[dl] \\
  M \arrow[rr] & & N \arrow[from=uu, crossing over]
\end{tikzcd}
```

$$\begin{tikzcd}[row sep=scriptsize, column sep=scriptsize]
  & f^* E_V \arrow[dl] \arrow[rr] \arrow[dd] && E_V \arrow[dl] \arrow[dd] \\\\
  f^* E \arrow[rr, crossing over] \arrow[dd] && E \\\\
  & U \arrow[dl] \arrow[rr] && V \arrow[dl] \\\\
  M \arrow[rr] & & N \arrow[from=uu, crossing over]
\end{tikzcd}$$

<style>
#tikzcd-editor { position: relative; margin: 16px 0; }
#source { display: block; box-sizing: border-box; width: 100%; min-height: 180px; padding: 12px 56px 12px 12px; border: 1px solid #ccc; font: 16px/1.6 monospace; }
#render { position: absolute; top: 8px; right: 8px; display: grid; place-items: center; width: 36px; height: 36px; margin: 0; padding: 0; border: 0; border-radius: 4px; background: rgba(192, 192, 192, 0.15); color: inherit; cursor: pointer; }
#render:hover { background: rgba(127, 127, 127, 0.15); }
#render:focus-visible { outline: 2px solid currentColor; outline-offset: 2px; }
#result { min-height: 96px; padding: 24px; overflow-x: auto; border: 1px solid #ccc; }
</style>

<div id="tikzcd-editor">
<textarea id="source" spellcheck="false">% 在这里测试
\begin{tikzcd}
	\text{TikZ-cd} \arrow[r, dashed] & \KaTeX
\end{tikzcd}</textarea>
<button id="render" type="button">
    <svg width="18" height="18" viewBox="0 0 24 24" fill="currentColor" aria-hidden="true" focusable="false"><path d="M8 5v14l11-7z" /></svg>
</button>
</div>
<div id="result"></div>
<script>
document.getElementById("render").addEventListener("click", function () {
  const source = document.getElementById("source");
  const result = document.getElementById("result");
  const error = document.getElementById("error");
	katex.render(source.value, result, {
	  displayMode: true,
		throwOnError: false,
	});
});
</script>
