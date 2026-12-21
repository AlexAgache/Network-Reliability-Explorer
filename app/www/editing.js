// Bulk rows are the single source of entered overrides. A shared item has
// no row, or an explicit "shared" marker in a pasted template. Never decide
// whether a row is inherited by comparing it to the shared numbers.
document.addEventListener("DOMContentLoaded", () => {
  const by = id => document.getElementById(id)
  const bulk = by("overrides"), lo = by("item_lower"), hi = by("item_upper")
  const fixed = by("item_fixed"), mode = by("item_mode"), item = by("active_node")
  const template = by("range_template"), apply = by("apply")
  let writing = false, previous = "", waiting
  const lines = () => bulk.value.split("\n")
  const parsed = () => lines().map((line, i) => {
    const values = line.split("#", 1)[0].trim().split(/\s+/)
    return {id: values[0], row: i, pair: values.slice(1),
            shared: values.length === 2 && values[1] === "shared"}
  })
  const shared = id => {
    const group = by("dataset").value === "bfi5" && ["N1","N2"].includes(id) ? "first_" : ""
    return [by(group + "lo").value, by(group + "hi").value]
  }
  const number = s => Number(s.trim().replace(",", "."))
  const equal = pair => pair.length === 2 && pair.every(s => s.trim() && Number.isFinite(number(s))) &&
    number(pair[0]) === number(pair[1])
  function showFields() {
    by("fixed_control").hidden = mode.value !== "fixed"
    by("range_controls").hidden = mode.value !== "range"
    by("shared_values").hidden = mode.value !== "shared"
    by("inherit").hidden = mode.value === "shared"
    for (const field of [lo, hi, fixed]) {
      const raw = field.value.trim().replace(",", ".")
      const slider = document.querySelector('[data-number="' + field.id + '"]')
      const valid = raw !== "" && +raw > 0 && +raw <= 1
      slider.classList.toggle("outside", !valid)
      if (valid) slider.value = raw
      slider.setAttribute("aria-valuetext", raw || "Enter a value")
    }
  }
  function updateTemplate() {
    const rows = new Map(parsed().map(p => [p.id, p]))
    const options = item.selectize ? Object.values(item.selectize.options) : Array.from(item.options)
    template.value = options.map(option => {
      const id = option.value, row = rows.get(id)
      const inherited = !row || row.shared
      const label = (option.text || id).replace(/\s+/g," ").trim()
      const wording = label.startsWith(id + " ") ? label.slice(id.length + 1) : label === id ? "" : label
      const comment = [inherited ? shared(id).join(" ") : "", wording].filter(Boolean).join(" · ")
      const setting = inherited ? "shared" : row.pair.join(" ")
      return id + " " + setting + (comment ? "  # " + comment : "")
    }).join("\n")
    by("copy_note").textContent = ""
    // Use textContent and textarea.value even for imported names and labels.
    const id = item.value
    by("bulk_example").textContent = id ? "Example     " + id + " .70 .70" : ""
  }
  function display() {
    if (writing) return
    updateTemplate()
    const id = item.value
    if (!id) return
    const row = parsed().find(p => p.id === id)
    const inherited = !row || row.shared
    const pair = inherited ? shared(id) : row.pair
    mode.value = inherited ? "shared" : equal(pair) ? "fixed" : "range"
    if (document.activeElement !== lo || previous !== id) lo.value = pair[0] ?? ""
    if (document.activeElement !== hi || previous !== id) hi.value = pair[1] ?? ""
    if (document.activeElement !== fixed || previous !== id) fixed.value = lo.value
    previous = id
    if (inherited) by("shared_values").textContent = equal(pair)
      ? "Shared fixed value    " + pair[0] : "Shared range    " + pair[0] + " to " + pair[1]
    showFields()
    for (const id of ["left","right","vary"]) {
      const field = by(id)
      field.title = field.selectedOptions[0]?.textContent || ""
    }
  }
  function commit() {
    if (writing || !item.value) return
    const id = item.value, existing = parsed().find(p => p.id === id), list = lines()
    const drop = mode.value === "shared"
    const pair = mode.value === "fixed" ? [fixed.value, fixed.value] : [lo.value, hi.value]
    const value = id + " " + pair.map(s => s.trim()).join(" ")
    if (existing) {
      // Notes do not take part in the calculations. Keep them on explicit rows.
      const keep = existing.shared ? "" : list[existing.row].match(/\s*#.*$/)?.[0] || ""
      list.splice(existing.row, 1, ...(drop ? [] : [value + keep]))
    } else if (!drop) {
      if (!list[list.length - 1].trim()) list[list.length - 1] = value
      else list.push(value)
    }
    writing = true
    try {
      bulk.value = list.join("\n")
      bulk.dispatchEvent(new Event("input", {bubbles:true}))
      window.Shiny?.setInputValue("overrides", bulk.value, {priority:"event"})
    } finally { writing = false }
    if (drop) display()
    else { updateTemplate(); showFields() }
  }
  mode.addEventListener("change", () => {
    // Switching to an individual setting starts from the values on screen.
    if (mode.value === "fixed") fixed.value = lo.value
    if (mode.value === "range" && !by("fixed_control").hidden) lo.value = hi.value = fixed.value
    commit()
  })
  by("inherit").addEventListener("click", () => { mode.value = "shared"; commit() })
  for (const input of [lo, hi, fixed]) input.addEventListener("input", commit)
  by("copy_template").addEventListener("click", async () => {
    try {
      await navigator.clipboard.writeText(template.value)
      by("copy_note").textContent = "Template copied"
    } catch {
      template.focus()
      template.select()
      by("copy_note").textContent = "Copy the selected text"
    }
  })

  const bounds = ["lo","hi","first_lo","first_hi","overrides"]
  const pointOnly = ["target","base","memory","reading","vocabulary","extra","shared"]
  const focus = ["vary","left","right"]
  const settings = ["budget","search","accuracy","tau","multiple","vector","band"]
  const checkApply = () => {
    apply.disabled = !by("range_summary").querySelector(".compat-ok") ||
      by("range_summary").classList.contains("stale")
  }
  new MutationObserver(checkApply).observe(by("range_summary"), {childList:true})
  const invalidate = el => {
    if (!el.closest(".controls, #mode, #custom") || el.closest(".mapping")) return
    const id = el.id || el.name
    if (!id || el.tagName === "BUTTON" || (el.tagName === "INPUT" && el.type === "range")) return
    if (!["dataset","mode",...pointOnly,...focus,...bounds,...settings].includes(id)) return
    if (el.tagName === "SELECT") el.title = el.selectedOptions[0]?.textContent || ""
    const ranges = document.querySelector("#mode input:checked")?.value === "bounds"
    if (ranges && (focus.includes(id) || pointOnly.includes(id))) return
    if (!ranges && bounds.includes(id)) return
    // Hide stale output now, even while the server is completing a long search.
    by("results").classList.add("stale")
    if (!settings.includes(id)) {
      for (const field of ["one_limit","common_limit","shared_limit","item_limit","range_summary"])
        by(field).classList.add("stale")
      checkApply()
    }
    if (bounds.includes(id) && !writing) display()
  }
  document.addEventListener("input", e => invalidate(e.target))
  document.addEventListener("change", e => {
    if (e.target.matches("select, input[type=checkbox], input[type=radio]")) invalidate(e.target)
  })
  $(document).on("change", "#active_node", display)
  $(document).on("shiny:updateinput", e => {
    if ([...bounds, "active_node"].includes(e.target.id)) setTimeout(display, 0)
  })
  $(document).on("shiny:value", e => {
    if (["results","one_limit","common_limit","range_summary","shared_limit","item_limit"].includes(e.name))
      by(e.name).classList.remove("stale")
    if (e.name === "range_summary") setTimeout(checkApply, 0)
  })
  // Restore identical results when an edit only changed formatting.
  $(document).on("shiny:idle", () => {
    if (waiting) clearTimeout(waiting)
    waiting = setTimeout(() => {
      if (!document.documentElement.classList.contains("shiny-busy")) {
        document.querySelectorAll(".stale").forEach(el => el.classList.remove("stale"))
        checkApply()
      }
    }, 450)
    document.querySelector(".response").classList.remove("in-search")
  })
  apply.addEventListener("click", () => document.querySelector(".response").classList.add("in-search"))
  display()
  checkApply()
})
