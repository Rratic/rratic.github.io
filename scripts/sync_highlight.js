(() => {
    const light = document.querySelector('link[rel="stylesheet"][href*="giallo-light.css"]');
    const dark = document.querySelector('link[rel="stylesheet"][href*="giallo-dark.css"]');
    if (!light || !dark) return;

    const syncCodeHighlight = () => {
        const isDark = document.documentElement.classList.contains("dark");
        light.media = isDark ? "not all" : "all";
        dark.media = isDark ? "all" : "not all";
    };

    syncCodeHighlight();
    new MutationObserver(syncCodeHighlight).observe(document.documentElement, {
        attributes: true,
        attributeFilter: ["class"],
    });
})();