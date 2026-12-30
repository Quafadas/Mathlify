import viz.{ChartLibrary, PlotTargets, UnitTarget}

/** Opens a Mermaid diagram in the browser, showing `$$...$$` as maths. dedav4s 0.11.2 doesn't load the plugin for that, so this can go once it does. */
object MathsBrowser extends UnitTarget:
  def show(spec: ujson.Value, library: ChartLibrary): Unit =
    require(library == ChartLibrary.Mermaid, "This only shows Mermaid diagrams")
    val html = s"""<!DOCTYPE html>
      |<meta charset="utf-8">
      |<title>Mermaid</title>
      |<div id="vis"></div>
      |<script src="https://cdn.jsdelivr.net/npm/mermaid@13.0.0/dist/mermaid.min.js"></script>
      |<script type="module">
      |  const vis = document.getElementById("vis");
      |  try {
      |    const { math } = await import("https://cdn.jsdelivr.net/npm/@mermaid-js/plugin-math@13.0.0/+esm");
      |    await mermaid.registerPlugins([math]);
      |    mermaid.initialize({ startOnLoad: false, flowchart: { wrappingWidth: 600 } });
      |    vis.innerHTML = (await mermaid.render("diagram", ${ujson.write(spec).replace("<", "\\u003c")})).svg;
      |  } catch (e) {
      |    vis.textContent = e.message;
      |  }
      |</script>""".stripMargin
    PlotTargets.openBrowserWindow(os.temp(html, prefix = "network-", suffix = ".html", deleteOnExit = false).toNIO.toUri)
  end show
end MathsBrowser
