// The inline script in the <head> picks the theme before the first paint, this
// only handles the buttons in the navbar.
function toggle() {
	const root = document.documentElement;
	const theme = root.getAttribute("data-theme") === "dark" ? "light" : "dark";

	root.setAttribute("data-theme", theme);
	window.localStorage.setItem("theme", theme);
}

for (const button of document.querySelectorAll(".theme-toggle")) {
	button.addEventListener("click", toggle);
}
