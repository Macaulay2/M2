// light/dark theme support for the html documentation
// bundled into doc.min.js, which is loaded synchronously in <head> so the
// theme is applied before first paint

import moonIcon from 'bootstrap-icons/icons/moon-fill.svg';
import sunIcon from 'bootstrap-icons/icons/sun-fill.svg';
import 'prismjs-macaulay2/themes/prism-macaulay2.css';
// overrides the light theme when enabled
import darkCodeTheme from 'prismjs-macaulay2/themes/prism-macaulay2-dark.css?lazy';

const storageKey = "M2-doc-theme";
const darkQuery = window.matchMedia("(prefers-color-scheme: dark)");
let darkCodeThemeActive = false;

function getStoredTheme() {
    try {
	const theme = localStorage.getItem(storageKey);
	if (theme === "light" || theme === "dark") return theme;
    } catch (e) {}
    return null;
}

function setStoredTheme(theme) {
    try {
	localStorage.setItem(storageKey, theme);
    } catch (e) {}
}

function getTheme() {
    return getStoredTheme() || (darkQuery.matches ? "dark" : "light");
}

function updateButton(theme) {
    const button = document.getElementById("theme-toggle");
    if (!button) return;
    // show the icon for the theme we would switch to
    const label = theme === "dark" ? "Switch to light mode" : "Switch to dark mode";
    button.innerHTML = theme === "dark" ? sunIcon : moonIcon;
    button.setAttribute("aria-label", label);
    button.setAttribute("title", label);
}

function applyTheme(theme) {
    document.documentElement.dataset.theme = theme;
    // use() and unuse() are reference counted, so only call them on changes
    if ((theme === "dark") !== darkCodeThemeActive) {
	if (darkCodeThemeActive) darkCodeTheme.unuse();
	else darkCodeTheme.use();
	darkCodeThemeActive = !darkCodeThemeActive;
    }
    updateButton(theme);
}

applyTheme(getTheme());

// follow changes to the system preference unless the user has chosen
darkQuery.addEventListener("change", function () {
    if (!getStoredTheme()) applyTheme(getTheme());
});

document.addEventListener("DOMContentLoaded", function () {
    const container = document.getElementById("theme-toggle-container");
    if (!container) return;
    const button = document.createElement("button");
    button.setAttribute("id", "theme-toggle");
    button.setAttribute("type", "button");
    button.addEventListener("click", function () {
	const theme = getTheme() === "dark" ? "light" : "dark";
	setStoredTheme(theme);
	applyTheme(theme);
    });
    container.appendChild(button);
    updateButton(getTheme());
});
