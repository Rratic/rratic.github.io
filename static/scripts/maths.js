const macros = {
    "\\abs": "\\left\\lvert #1 \\right\\rvert",
    "\\norm": "\\left\\lVert #1 \\right\\rVert",
    "\\Q": "\\mathbb{Q}", // 有理数域 Q
    "\\ee": "\\mathrm{e}", // 常数 e
    "\\ii": "\\mathrm{i}", // 虚数单位 i
    "\\dd": "\\mathop{}\\!\\mathrm{d}", // 微分算子 d
    "\\Prob": "\\operatorname{P}", // 概率函数 P
    "\\Exp": "\\operatorname{E}", // 期望函数 E
    "\\im": "\\operatorname{im}", // 像，与 \ker 对应
};

function readPageMacros() {
    const configuredMacros = window.zolaPageMacros;
    if (!configuredMacros || typeof configuredMacros !== "object" || Array.isArray(configuredMacros)) {
        return {};
    }

    return Object.fromEntries(
        Object.entries(configuredMacros).filter(([, body]) => typeof body === "string"),
    );
}

window.zolaTheme.katex.init = function () {
    const pageMacros = readPageMacros();
    if (window.TikzcdKaTeX) {
        window.TikzcdKaTeX.installTikzcd(katex);
    }

    window.renderMathInElement(document.body, {
        delimiters: [
            { left: "$$", right: "$$", display: true },
            { left: "$", right: "$", display: false },
        ],
        macros: { ...macros, ...pageMacros },
        throwOnError: false,
    })
}
