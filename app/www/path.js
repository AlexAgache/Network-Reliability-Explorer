document.addEventListener("click", event => {
  const button = event.target.closest("[data-at]")
  if (button) {
    const field = document.getElementById("path_at")
    field.value = button.dataset.at
    field.dispatchEvent(new Event("input", {bubbles:true}))
  }
  if (event.target.closest("#path_run") && window.Shiny?.setInputValue) {
    for (const id of ["path_start","path_base","path_end","path_tau","path_at"])
      Shiny.setInputValue(id,document.getElementById(id).value,{priority:"event"})
  }
},true)
document.addEventListener("input", event => {
  if (event.target.closest("#path_controls") || event.target.id === "dataset")
    document.getElementById("path_results").classList.add("stale")
})
$(document).on("shiny:value", event => {
  if (event.name === "path_note") document.getElementById("path_results").classList.remove("stale")
})
document.addEventListener("DOMContentLoaded", () => {
  Shiny.addCustomMessageHandler("path-label", text => {
    document.querySelector('label[for="path_end"]').textContent = text
  })
})
