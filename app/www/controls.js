// Typed values retain their precision. Only a deliberate slider action rounds.
document.documentElement.translate = false
document.addEventListener("DOMContentLoaded", function () {
  const field = id => document.getElementById(id)
  function write(id, text) {
    const input=field(id)
    input.value=text
    input.dispatchEvent(new Event('input',{bubbles:true}))
    if(window.Shiny?.setInputValue) Shiny.setInputValue(id,text,{priority:"event"})
  }
  function sync() {
    document.querySelectorAll("input[data-number]").forEach(slider => {
      const input=field(slider.dataset.number)
      const raw=input.value.trim().replace(",",".")
      const valid=raw!=="" && Number.isFinite(Number(raw)) && Number(raw)>=0 && Number(raw)<=1
      slider.classList.toggle("outside",!valid)
      if (valid) slider.value=raw
      slider.setAttribute("aria-valuetext",raw || "Enter a value")
      input.setAttribute("inputmode","decimal")
    })
    field("held").textContent=field("extra").value ? "Also fixed at " +
      field("extra").value.split("\n").map(line=>{
        const i=line.indexOf(" ")
        return line.slice(0,i)+" ρ = "+line.slice(i+1).replace(/^0\./,".")
      }).join(", ") : ""
    field('clearheld').hidden=!field("extra").value
    document.querySelectorAll('.shortcuts button').forEach(button=>{
      button.setAttribute('aria-pressed', Number(button.dataset.tau)===Number(field('tau').value.replace(",",".")))
    })
  }
  let previous=field("vary").value, dataset=field("dataset").value
  // Capture before the Shiny selection event. Commit the previous item's value
  // and restore the new item's own value in the same input batch.
  document.addEventListener("change",event=>{
    const current=event.target
    if(current.id==="dataset" && dataset!==current.value) {
      dataset=current.value
      previous={figure:"Vocabulary",bfi25:"A4",bfi5:"N3",spi:"q_"}[dataset]
      return
    }
    if(current.id!=="vary" || previous===current.value) return
    const next=current.value, value=field("target").value
    if(!next || ![...current.options].some(o=>o.value===previous)) {previous=next; return}
    if(dataset==="figure") {
      const fixed=field(next.toLowerCase()).value
      write(previous.toLowerCase(),value)
      write("target",fixed)
    } else {
      const other=new Map(field("extra").value.split("\n").filter(Boolean).map(s=>s.split(" ")))
      const base=field("base").value
      if(Number(value.replace(",","."))!==Number(base.replace(",","."))) other.set(previous,value)
      else other.delete(previous)
      const fixed=other.has(next)?other.get(next):base
      other.delete(next)
      write("extra",[...other].map(([name,v])=>name+" "+v.replace(",",".")).join("\n"))
      write("target",fixed)
    }
    previous=next
  },true)
  document.addEventListener("input",event=>{
    const slider=event.target
    if(slider.dataset.number) write(slider.dataset.number,Number(slider.value).toFixed(3))
    sync()
  })
  document.addEventListener("click",async event=>{
    const el=event.target
    if(el.id==="clearheld") write("extra","")
    if(el.classList.contains("copy")) {
      const source=el.parentElement.querySelector("code")
      try { await navigator.clipboard.writeText(source.textContent); el.textContent="Copied" }
      catch { const sel=getSelection();sel.removeAllRanges();sel.selectAllChildren(source);el.textContent="Copy selected code" }
    }
    if(el.dataset.tau) {
      if(field("multiple").checked) field("multiple").click()
      write("tau",el.dataset.tau)
    }
  })
  $(document).on("shiny:updateinput",event=>setTimeout(()=>{
    if(event.target.id==="vary") previous=field("vary").value
    sync()
  },0))
  function vectorMode() {
    const bounds=document.querySelector('#mode input:checked').value==="bounds"
    document.querySelector('label[for="vary"]').textContent=bounds?"Item for the path plot":"Vary one item"
    const toggled=field("multiple").checked && document.querySelector('#mode input:checked').value==="bounds"
    field("tau").closest(".coupled").hidden=toggled
  }
  document.addEventListener("click",event=>{
    if(event.target.id!=="apply" || !window.Shiny?.setInputValue) return
    for(const id of ["tau","vector","first_lo","first_hi","lo","hi","overrides"])
      Shiny.setInputValue(id,field(id).value,{priority:"event"})
    Shiny.setInputValue("multiple",field("multiple").checked,{priority:"event"})
  },true)
  document.addEventListener("change",vectorMode)
  vectorMode()
  sync()
})
