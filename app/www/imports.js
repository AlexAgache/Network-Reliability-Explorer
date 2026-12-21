// Send column IDs and explicit choices only. User text is always a text node.
document.addEventListener("DOMContentLoaded",() => {
  const by=id=>document.getElementById(id)
  const send=(id,value)=>Shiny.setInputValue(id,value,{priority:"event"})
  const box=by("checklist"), find=by("find_column"), columns=by("columns_list"), order=by("node_order")
  const make=(tag,cls,...text)=>{
    const node=document.createElement(tag)
    node.className=cls
    node.append(...text)
    return node
  }
  let keys=[], ids=[], names=new Map(), serial=0
  const label=k=>k.original || "(blank header)"
  function notify(){
    send("node_selection",{serial:serial,ids:ids.slice(),display:ids.map(id=>names.get(id)||"")})
  }
  function change(){
    const excluded=by("allow_exclusion")
    excluded.checked=false
    send("allow_exclusion",false)
    notify()
  }
  function drawOrder(focusID,focusOp){
    order.replaceChildren()
    by("selected_count").textContent=String(ids.length)
    if(!ids.length)order.append(make("p","hint empty","The first score you select will appear first."))
    ids.forEach((id,i)=>{
      const k=keys.find(k=>k.id===id)
      const title=label(k)
      const row=make("div","chosen")
      const field=make("input","form-control")
      field.type="text"
      field.id="display_"+id
      field.maxLength=160
      field.placeholder=title
      field.value=names.get(id)||""
      field.setAttribute("aria-label","Display name for "+id+" "+title)
      field.title=title
      field.autocomplete="off"
      field.addEventListener("input",()=>{names.set(id,field.value);notify()})
      const head=make("div","row-head",make("span","",String(i+1)+". "+id))
      function action(symbol,op,offset){
        const button=make("button","plain",symbol)
        button.type="button";button.id=op+"_"+id
        button.title=op+" "+id
        button.setAttribute("aria-label",button.title)
        button.disabled=offset!==null && (i+offset<0||i+offset>=ids.length)
        button.onclick=()=>{
          ids.splice(i,1)
          if(offset!==null)ids.splice(i+offset,0,id)
          else { const pick=by("select_"+id); if(pick)pick.checked=false }
          drawOrder(offset===null?ids[Math.min(i,ids.length-1)]:id,op)
          change()
        }
        head.append(button)
      }
      action("↑","Up",-1);action("↓","Down",1);action("×","Remove",null)
      row.append(head,field)
      order.append(row)
    })
    if(focusID){
      const target=by(focusOp+"_"+focusID)
      if(target && !target.disabled)target.focus()
      else by("display_"+focusID)?.focus()
    }
  }
  function filter(){
    const query=find.value.toLocaleLowerCase().trim()
    let count=0
    for (const [i,k] of keys.entries()){
      const match=[k.id,k.original,k.label].join(" ").toLocaleLowerCase().includes(query)
      columns.children[i].hidden=!match
      if(match)count++
    }
    by("column_count").textContent=String(count)
  }
  function populate(payload) {
    keys=payload.keys||[]; serial=payload.serial
    ids=[]; names.clear();find.value=""
    columns.replaceChildren()
    box.hidden=!keys.length
    by("preview_control").open=false
    by("exclude_decision").hidden=true
    for (const k of keys) {
      const field=make("input","")
      field.type="checkbox";field.id="select_"+k.id
      field.disabled=!k.numeric
      field.onchange=()=>{
        if(field.checked)ids.push(k.id)
        else ids=ids.filter(id=>id!==k.id)
        drawOrder()
        change()
      }
      const text=make("span","column-name",make("b","",k.id+" "),label(k))
      if(k.label && k.label!==k.original)text.append(make("small","long-label",k.label))
      text.append(make("small","",k.type+" · "+k.missing+" missing"))
      if(k.identifier)text.append(make("small","flag","Possible identifier"))
      if(!k.numeric)text.append(make("small","flag","Numeric scores only"))
      const choice=make("label","column",field,text)
      choice.title=[k.id,label(k),k.label].filter(Boolean).join(" ")
      columns.append(choice)
    }
    drawOrder()
    filter()
    if(keys.length) change()
  }
  find.addEventListener("input",filter)
  by("preview_control").addEventListener("toggle",e=>send("show_preview",e.target.open))
  new MutationObserver(()=>{
    const count=by("sample_counts").querySelector("[data-drop]")?.dataset.drop
    by("exclude_decision").hidden=!(+count>0)
  }).observe(by("sample_counts"),{childList:true,subtree:true})
  const clear=()=>{
    box.hidden=true
    columns.replaceChildren();order.replaceChildren(); find.value=""
    keys=[]; ids=[]; names.clear()
    by("preview_control").open=false
    for(const id of ["results","preview","data_key","range_summary","sample_counts","sample_info","item_limit","one_limit","common_limit","shared_limit"])
      by(id).replaceChildren()
  }
  document.addEventListener("change",e=>{
    if(e.target.id==="upload" && e.target.files.length){
      clear()
      send("upload_start",Date.now())
    } else if(e.target.id==="dataset")clear()
  },true)
  by("reset_upload").addEventListener("click",clear)
  const init=()=>{
    Shiny.addCustomMessageHandler("columns",populate)
    Shiny.addCustomMessageHandler("reviewSelection",payload=>setTimeout(()=>find.focus(),80))
    Shiny.addCustomMessageHandler("preparedNetwork",payload=>{
      by("preview_control").open=false
      by("preview").replaceChildren()
      setTimeout(()=>by("left").focus({preventScroll:true}),180)
    })
  }
  if(window.Shiny)init()
  else $(document).one("shiny:connected",init)
})
