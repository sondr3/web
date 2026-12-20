local statisk = require("statisk")

return {
	site = {
		url = "https://www.eons.io",
		title = "Eons :: IO ()",
	},
	author = { name = "Sondre Aasemoen" },
	outputs = {
		statisk.copy("public/**"),
		statisk.template("index.html"),
		statisk.template("404.html"),
		statisk.template("sitemap.xsl"),
		statisk.template("sitemap.xml"):filter(function(page)
			return page.kind ~= "XML" and page.out_path ~= "404.html"
		end),
	},
}
