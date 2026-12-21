// Hide the previous setting during Shiny's input delay, including text
// edits made by the sliders. The same stale marker is used by editing.js.
document.addEventListener("DOMContentLoaded", () => {
  const panel = document.getElementById("network_artifacts")
  if (!panel) return
  const mark = event => {
    const field = event.target
    if (!field.closest("#network_view,.controls,#custom,#mode")) return
    if (field.matches("button,#show_network,#active_node,#active_node-selectized,#range_template")) return
    if (!document.getElementById("show_network").checked) return
    panel.classList.add("stale")
  }
  document.addEventListener("input", mark)
  // Text and range controls already emitted input. A late change on blur
  // can otherwise hide an already current image without a server event.
  document.addEventListener("change", event => {
    if (event.target.matches("select, input[type=checkbox], input[type=radio]")) mark(event)
  })
  $(document).on("shiny:value", event => {
    if (event.name === "network_readout" || event.name === "network_plot")
      panel.classList.remove("stale")
  })
})

// Keep the previous counts, graphic and downloads out of view during a switch.
document.addEventListener("DOMContentLoaded", () => {
  const box = document.getElementById("overview_box")
  if (!box) return
  const body = document.getElementById("overview_results")
  const message = document.getElementById("overview_progress")
  const summary = document.getElementById("overview_summary")
  const rule = document.getElementById("overview_rule")
  const design = document.getElementById("overview_design")
  const sync = () => {
    const current = summary.querySelector("[data-rule][data-design]")
    const pending = !current || current.dataset.rule !== rule.value ||
      current.dataset.design !== design.value
    body.classList.toggle("overview-waiting", pending)
    body.toggleAttribute("inert", pending)
    body.setAttribute("aria-busy", String(pending))
    message.hidden = !pending
  }
  for (const select of [rule, design]) {
    select.addEventListener("input", sync)
    select.addEventListener("change", sync)
  }
  new MutationObserver(sync).observe(summary, {childList:true, subtree:true})
  sync()
})
