// The report reuses package rows in the running Explorer and offline ZIP.
// Filtering and navigation change the display only, never the study denominator.
;(() => {
  const num = n => n !== null && n !== "" && Number.isFinite(+n)
  const half = x => Math.abs(x) <= 8*Number.EPSILON ? 0 : x
  const fmt = (x,k=3) => !num(x) ? "Unavailable" : half(+x).toFixed(k).replace(/^(-?)0\./,"$1.").replace("-","−")
  function weight(x) {
    if(!num(x))return "Unavailable"
    const value=+x
    const printed=value && Math.abs(value)<.0005 ? value.toExponential(2).replace("-","−") : fmt(value,3)
    return (value>0?"+":"")+printed
  }
  const signNames = {positive:"Positive",negative:"Negative",both_signs:"Both signs",zero_contact:"Zero contact",
    identically_zero:"Identically zero",unresolved:"Unresolved",uncertified:"Uncertified",numerical_uncertainty:"Numerically uncertain"}
  function status(row) {
    if(row.budget_exhausted===true) return "The split limit prevented a decision. Try a larger split budget in Advanced settings."
    return ({
      numerical_uncertainty:"Numerical precision limits the decision. Check the original correlations and the unrounded bounds in R.",
      inconclusive_bounds:"The bounds leave the decision unresolved. Split one varying range at its midpoint and assess both adjoining ranges separately. Keep every other range fixed. A conclusion for the whole region must hold in both parts.",
      zero_contact:"The weight can reach zero. Report zero contact separately from a reversal.",
      identically_zero:"The weight is zero throughout the ranges. Report the exact zero separately."
    })[row.stop_reason]||row.next_step||row.interpretation
  }

  const words = s => (s || "").replaceAll("_"," ")
  const tau = t => +t===Number(Number(t).toFixed(2)) ? fmt(t,2) : String(t).replace(/^0\./,".")
  const pct = x => num(x)?Number(x).toFixed(1)+"%":"Unavailable"
  const span = (n,N,p) => n+"/"+N+" ("+pct(p)+")"
  const modelNames = {direct:"Direct inversion",retuned:"Retuned EBICglasso",fixed:"Fixed penalty"}
  const measureNames = {pearson:"Pearson r vs. reference",mean_abs_change:"Mean absolute change",n_opposite:"Opposite sign",n_reached:"Reach τ",n_up:"Move up to τ",n_down:"Fall below τ"}
  const el = (name,cls,...contents) => {
    const node=document.createElement(name)
    if(cls) node.className=cls
    node.append(...contents.filter(x=>x!=null))
    return node
  }
  const div=(cls,...content)=>el("div",cls,...content)
  const symbol=letter=>el("em","",letter)
  const withW=text=>el("span","",...text.split(/\b(w)\b/g).map(x=>x==="w"?symbol(x):x))
  const measureLabel=id=>id==="pearson"?el("span","","Pearson ",symbol("r")," vs. reference"):measureNames[id]
  const note=(...content)=>el("p","reading",...content)
  const button=(text,action,active=false,cls="")=>{
    const b=el("button",cls,text)
    b.type="button";b.onclick=action
    if(active!==null) b.setAttribute("aria-pressed",active)
    return b
  }
  const select=(title,choices,current,action,cls)=>{
    const field=el("select",cls)
    for(const [code,label] of choices) {
      const o=el("option","",label)
      o.value=code;o.selected=String(code)===String(current)
      field.append(o)
    }
    field.onchange=()=>action(field.value)
    return el("label","option",title,field)
  }
  const grid=(headers,rows,cls="")=>{
    const head=el("thead","",el("tr","",...headers.map(x=>el("th","",x))))
    const body=el("tbody","",...rows.map(row=>el("tr","",...row.map((x,j)=>el(j===0?"th":"td","",x)))))
    const wrap=div("tab-wrap",el("table",cls,head,body))
    wrap.tabIndex=0
    return wrap
  }
  const details=(title,...body)=>el("details","",el("summary","",title),...body)
  const pager=(total,index,n,update)=>{
    const back=button("Previous",()=>update(index-1),null)
    const next=button("Next",()=>update(index+1),null)
    back.disabled=index<=0
    next.disabled=(index+1)*n>=total
    return div("pager",back,total?(index*n+1)+"–"+Math.min((index+1)*n,total)+" of "+total:"No matching pairs",next)
  }
  // Keep the live report in this page only. The server issues a new key
  // after each change of data, reliability plan or scientific settings.
  let current=null
  if(window.jQuery) window.jQuery(document).on("shiny:value",event=>{
    if(event.name!=="results" || !current) return
    const host=document.getElementById("results")
    current.y=window.scrollY
    current.open=["focus","region","syntax"].filter(name=>host?.querySelector("details."+name)?.open)
    if(!event.value?.html?.includes('data-key="'+current.key+'"')) current=null
  })
  function mount(node) {
    if(node.dataset.active) return
    const key=node.dataset.key
    if(key && current?.key===key) {
      node.dataset.active="true"
      const {panel,refocus,y,open}=current
      node.replaceChildren(panel)
      refocus(node.dataset.left,node.dataset.right)
      for(const name of open||[]) {
        const detail=document.querySelector("#results details."+name)
        if(detail) detail.open=true
      }
      if(Number.isFinite(y)) window.scrollTo(window.scrollX,y)
      return
    }
    const raw=node.querySelector(".payload")
    if(!raw) return
    const data=JSON.parse(raw.value)
    const name = id => data.labels?.[id] ? id+" "+data.labels[id] : id
    const edge = x => name(x.node1)+" – "+name(x.node2)
    node.dataset.active="true"
    const panel=node.querySelector(".report")
    const levels=[...new Set(data.summary.map(x=>x.effect_threshold))]
    const classes=data.summary.filter(x=>x.effect_threshold===levels[0])
    let t=levels[0], tab="Network", view="Table", model="direct", group="", order="imbalance", direction="", sign="", query="", page=0, ppage=0, pquery="", fixedPage=0
    const focal=x=>(x.node1===data.left && x.node2===data.right)||(x.node1===data.right && x.node2===data.left)
    const at=(rows,level=t)=>rows.filter(r=>r.effect_threshold===level)
    const subset=rows=>at(rows).filter(r=>r.estimator===model)
    const nav=div("switches")
    const area=div("screen")
    for (const [name,color] of Object.entries(data.colors)) panel.style.setProperty("--"+name,color)
    const ids=[...new Set(data.edges.flatMap(r=>[r.node1,r.node2]))]
    // IDs have precedence. Never combine two items with the same wording.
    const aliases=new Map()
    for(const id of ids) for(const text of [data.labels?.[id],data.wording?.[id],name(id)]) {
      if(!text || text===id) continue
      const alias=text.trim().toLowerCase()
      aliases.set(alias,aliases.has(alias)&&aliases.get(alias)!==id?null:id)
    }
    const resolve=q=>ids.includes(q)?q:aliases.get(q.toLowerCase())
    function selection(q) {
      q=q.trim()
      if(!q) return []
      const single=resolve(q)
      if(single) return [single]
      if(single===null) return null
      let parts=q.split(/\s*(?:--|–|—|,|\/)\s*/)
      if(parts.length===1) parts=q.split(/\s+/)
      const pair=parts.map(x=>resolve(x.trim()))
      return pair.length===2 && pair.every(Boolean) && pair[0]!==pair[1]?pair:null
    }
    function publish() {
      if(!key || !window.Shiny?.setInputValue)return
      const selected=selection(query)
      const exclusive=direction.endsWith("_only")
      Shiny.setInputValue("range_filters",{key,tab,view,effect_threshold:String(t),
        class:group,sign,direction:exclusive?direction.slice(0,-5):"",reaches:exclusive?"":direction,
        item:selected?.length===1?selected[0]:"",pair:selected?.length===2?selected:[],
        valid:selected!==null,sort_by:order,page:page+1})
    }
    const pairCount=data.edges[0].total
    const sample=data.sampleSize?el("span","sample",data.sampleRole==="n"?"Network subsample · ":"",
      symbol(data.sampleRole)," = "+data.sampleSize):null
    panel.append(div("network-count",el("strong","",+pairCount===1?"One pair has been assessed.":"All "+pairCount+" pairs have been assessed."),sample),nav,area)
    if(data.scenario_edges) panel.append(note("The EBICglasso comparison is exploratory and uses saved BFI fits. The continuous ranges use unregularized partial correlations."))
    if(!data.scenario_edges) panel.append(note("The 500 matched reliability profiles and EBICglasso comparison require the original BFI 25 sample, its .83 to .95 plan and the verified saved fits."))
    if(key) current={key,panel,refocus(left,right){
      const changed=data.left!==left || data.right!==right
      data.left=left
      data.right=right
      if(changed && tab==="Evaluated profiles")route(tab)
    }}
    function route(next) {
      tab=next
      nav.replaceChildren(...["Network","Pairs",...(data.scenario_edges?["Evaluated profiles"]:[])].map(v=>button(v,()=>route(v),v===tab)))
      if(levels.length>1) nav.append(select("τ", levels.map(x=>[x,tau(x)]),t,v=>{t=v;page=ppage=fixedPage=0;route(tab)},"tau-choice"))
      area.replaceChildren()
      if(tab==="Network") data.fixed?fixedOverview():overview()
      if(tab==="Pairs") pairs()
      if(tab==="Evaluated profiles") scenarios()
      if(tab!=="Pairs")publish()
    }
    function signed(value) {
      const element=el("span","signed",weight(value))
      element.title=num(value)?String(value):"Unavailable"
      element.style.color="var(--"+(Math.abs(+value)<=1e-8?"zero":+value<0?"negative":"positive")+")"
      return element
    }
    function fixedRows(rows,asPlot) {
      const table=grid(["Pair",withW("Reference w"),withW("Profile w"),"Reaches "+tau(t)+"?"],
        rows.map(r=>[edge(r),signed(r.unadjusted),details(signed(r.weight),note("Full precision: "+r.weight)),r.reached===true?"Yes":r.reached===false?"No":"Open"]),"fixed-table")
      if(!asPlot) return table
      const list=div("single-setting")
      list.append(div("range-row axis",el("strong","","Pair"),div("axis-scale",...["−1","0","+1"].map(l=>el("span","",l))),withW("Profile w")))
      for(const r of rows) {
        const dot=div("dot"+(r.reached?" hit":""))
        dot.style.left=(50+50*Number(r.weight))+"%"
        const band=div("threshold-zone")
        band.style.left=(50-50*t)+"%"
        band.style.width=(100*t)+"%"
        const track=div("track",band,div("mid"),dot)
        dot.style.color=signed(r.weight).style.color
        track.title=r.reached?"Reaches "+tau(t):"Below "+tau(t)
        list.append(div("range-row",el("strong","",edge(r)),track,signed(r.weight)))
      }
      list.append(note("Filled points reach the threshold. Open points fall below it."))
      return list
    }
    function fixedOverview() {
      const rows=at(data.edges)
      area.append(el("h2","","Unregularized partial correlations at one fixed setting"),
        note(withW(rows.filter(r=>r.reached===true).length+" of "+rows.length+" pairs reach |w| ≥ "+tau(t)+". All reliabilities are fixed. This setting gives no comparison across assumptions.")),
        div("switches compact",...["Table","Plot"].map(v=>button(v,()=>{view=v;route(tab)},v===view))),
        fixedRows(rows.slice(fixedPage*10,fixedPage*10+10),view==="Plot"))
      if(rows.length>10)area.append(pager(rows.length,fixedPage,10,n=>{fixedPage=n;route(tab)}))
    }
    function overview(){
      const s=Array.isArray(data.signs)?data.signs[0]:data.signs
      const rows=at(data.summary)
      const m=at(data.magnitude)[0]
      const assessed=at(data.edges)
      const blocked=assessed.filter(x=>x.budget_exhausted===true).length
      const extra=[["zero_contact","Zero contact"],["identically_zero","Identically zero"],["open","Unresolved sign"]]
        .filter(([k])=>+s[k]>0).map(([k,label])=>label+" "+s[k]+". ").join("")
      area.append(el("h2","", "Signs over the specified ranges"),
        note((+s.positive + +s.negative)+" of "+s.total+" pairs have a fixed sign ("+s.positive+" positive, "+s.negative+" negative). "+
          s.both_signs+" can change sign. "+extra+"The magnitude threshold is τ = "+tau(t)+"."),
        note(withW("The counts refer to pairs across the full ranges. The threshold is reached when |w| ≥ "+tau(t)+".")),
        div("switches compact",...["Table","Plot"].map(v=>button(v,()=>{view=v;route(tab)},v===view))))
      const inspect=r=>button(r.position,()=>{group=r.class;direction=sign=query="";page=0;t=r.effect_threshold;route("Pairs")},null,"rowlink")
      if(view==="Table") {
        area.append(grid(["Sign","At τ = "+tau(t),"Pairs","% of pairs","Interpretation"],
          rows.map(r=>[r.sign,inspect(r),r.n+"/"+r.total,pct(r.percent),r.interpretation]),"overview"))
      } else {
        const chart=div("class-plot")
        for (const r of rows) {
          const fill=div("fill "+r.class)
          fill.style.width=r.percent+"%"
          const row=div("class-row",el("span","",r.sign),inspect(r),div("bar-base",fill),el("strong","",span(r.n,r.total,r.percent)))
          row.title=r.interpretation
          chart.append(row)
        }
        area.append(chart)
      }
      const one=rows.find(r=>r.class==="switch_one")
      if(+one.n) area.append(note("Among pairs reaching τ in one direction, "+one.positive_only+" reach +"+tau(t)+" only and "+one.negative_only+" reach −"+tau(t)+" only."))
      area.append(note(el("strong","","Magnitude alone. "),m.always+" always reach "+tau(t)+", "+m.sometimes+" sometimes reach it ("+m.stable_sometimes+" keep their sign) and "+m.never+" stay below it."+(+m.open?" "+m.open+" open.":"")))
      if(blocked) area.append(note("The split limit prevented a decision for "+blocked+" of "+s.total+" pairs. A higher limit may settle some of them."))
      const uncertain=assessed.filter(r=>r.class==="open" && !r.budget_exhausted && !["zero_contact","identically_zero"].includes(r.sign_status)).length
      if(uncertain) area.append(note(uncertain+(uncertain===1?" joint classification remains unresolved. ":" joint classifications remain unresolved. ")+"The Pairs view gives the reason for each."))
      if(levels.length>1) {
        area.append(div("comparison",el("h3","","Pairs at each threshold"),
          grid(["Sign","Magnitude",...levels.map(x=>"τ = "+tau(x))],
            classes.map(r=>[r.sign,r.position,...levels.map(value=>{
              const item=at(data.summary,value).find(x=>x.class===r.class)
              return span(item.n,item.total,item.percent)
            })]),"multilevel")))
      }
    }
    function pairs() {
      const rows=at(data.edges)
      const listing=div("listing")
      const filter=el("input","pair-search")
      filter.type="search";filter.placeholder="Exact ID or full name";filter.value=query
      filter.title="Use one item ID or two IDs separated by a space. Separate two full names with a comma."
      filter.oninput=()=>{query=filter.value;page=0;refresh()}
      const reset=()=>{group=direction=sign=query="";order="imbalance";page=0;route(tab)}
      const signs=[["","All signs"],["positive","Positive"],["negative","Negative"],
        ...data.fixed?[]:[["stable","Fixed sign"],["changes","Both signs"],["zero_contact","Zero contact"]],
        ["identically_zero",data.fixed?"Zero":"Identically zero"],["open","Open sign"]]
      const filters=div("filters",
        select("Class",[["","All classes"],...classes.map(r=>[r.class,r.sign+" / "+r.position])],group,v=>{group=v;page=0;refresh()},"pair-group"),
        select("Sign",signs,sign,v=>{sign=v;page=0;refresh()},"pair-sign"),
        select("Reaches",[["","All directions"],["positive","+τ (includes both)"],["negative","−τ (includes both)"],
          ["positive_only","+τ only"],["negative_only","−τ only"],["both","Both directions"],
          ["neither","Neither direction"],["open","Open direction"]],direction,v=>{direction=v;page=0;refresh()},"pair-reach"),
        select("Order",[["imbalance","Directional imbalance"],["width","Signed width"],["name","Pair name"]],order,v=>{order=v;page=0;refresh()},"pair-order"),
        el("label","option","Item or pair",filter),
        button("Show all",reset,null,"reset"))
      area.append(el("h2","",data.fixed?"Signed weights ":"Signed intervals for ",symbol("w")," at τ = "+tau(t)),filters,
        note("Enter an exact item ID, two IDs separated by a space or a full item name. Use a comma between two names."),listing)
      function refresh() {
        const reach=r=>direction==="positive"?r.positive_reached===true:direction==="negative"?r.negative_reached===true:
          !direction || r.reached_direction===direction.replace(/_only$/,"")
        const signedAs=r=>!sign || r.sign_status===sign ||
          (sign==="stable" && ["positive","negative"].includes(r.sign_status)) ||
          (sign==="changes" && r.sign_status==="both_signs") ||
          (sign==="open" && ["unresolved","numerical_uncertainty","inadmissible"].includes(r.sign_status))
        const selected=selection(query)
        const hits=rows.filter(r=>(!group||r.class===group)&&signedAs(r)&&reach(r)&&matches(r,selected))
        hits.sort((a,b)=>a["rank_"+order]-b["rank_"+order])
        const seen=hits.slice(page*10,page*10+10)
        const total=note("Showing "+hits.length+" of "+rows.length+" pairs."+
          (selected===null?" Check the full name or use exact item IDs to distinguish duplicate names.":
            data.fixed?"":" Shading marks −"+tau(t)+" to +"+tau(t)+"."))
        const pages=hits.length>10?pager(hits.length,page,10,n=>{page=n;refresh()}):""
        publish()
        if(data.fixed) {
          listing.replaceChildren(total,fixedRows(seen,false),pages)
          return
        }
        const list=div("intervals")
        const limit=Math.min(1,Math.max(.15,...seen.flatMap(x=>[Math.abs(x.signed_min_lower)||0,Math.abs(x.signed_max_upper)||0]),+t)*1.1)
        const px=n=>50+50*Number(n)/limit
        const bar=(kind,a,b)=>{
          const line=div(kind)
          line.style.left=px(a)+"%"
          line.style.width=(px(b)-px(a))+"%"
          return line
        }
        list.append(div("range-row axis",el("strong","","Pair"),div("axis-scale",...["−"+fmt(limit),"0","+"+fmt(limit)].map(l=>el("span","",l))),el("strong","","Reference ",symbol("w"))))
        for(const row of seen) {
          const track=div("track",bar("threshold-zone",-t,t))
          const min=row.signed_min_lower,max=row.signed_max_upper
          if(num(min)&&num(max)) track.append(bar("outer",min,max))
          const a=row.witness_min,b=row.witness_max
          if(num(a)&&num(b)) {
            if(+a<0) track.append(bar("inner neg",a,Math.min(+b,0)))
            if(+b>0) track.append(bar("inner pos",Math.max(+a,0),b))
            track.append(bar("mark",a,a),bar("mark",b,b))
          }
          track.append(bar("mid",0,0))
          const rounding=[a,b].filter(v=>num(v)&&Math.abs(+v).toFixed(3)===Number(t).toFixed(3)).map(v=>" |w| "+(Math.abs(+v)>=+t?"≥ ":"< ")+tau(t)+" at "+weight(v)+".").join("")
          const desc="Outer bounds "+bound(min,-1)+" to "+bound(max,1)+". Attained values "+weight(a)+" and "+weight(b)+"."+rounding
          track.setAttribute("role","img");track.setAttribute("aria-label",desc)
          track.title=desc
          const box=el("details","edge-info",el("summary","range-row",el("strong","",edge(row)),track,signed(row.unadjusted)))
          box.dataset.edge=row.edge
          box.firstElementChild.title=edge(row)
          box.firstElementChild.setAttribute("aria-label",edge(row)+". "+desc)
          if(data.labels) box.append(note(edge(row)))
          if(data.wording)box.append(note(data.wording[row.node1]+" – "+data.wording[row.node2]))
          box.append(note(el("strong","",signNames[row.sign_status]||"Unresolved")," over the specified ranges. "+status(row)),
            note("Magnitude alone. "+({always:"Always reaches",sometimes:"Sometimes reaches",never:"Stays below",open:"Unresolved at"})[row.magnitude]+" "+tau(t)+"."),
            note(desc),
            details("Full precision",note("Reference weight "+row.unadjusted+". Attained weights "+[a,b].join(", ")+". Bounds on the minimum ["+[row.signed_min_lower,row.signed_min_upper].join(", ")+"], maximum ["+[row.signed_max_lower,row.signed_max_upper].join(", ")+"].")),
            row.class==="open"?note("Stop reason: "+words(row.stop_reason)):"",
            note("Signed minimum between "+bound(row.signed_min_lower,-1)+" and "+bound(row.signed_min_upper,1)+". Signed maximum between "+bound(row.signed_max_lower,-1)+" and "+bound(row.signed_max_upper,1)+"."))
          const all=(data.witnesses||[]).filter(w=>w.edge===row.edge)
          const profile=[]
          for(const role of new Set(all.map(w=>w.role))){
            const z=all.filter(w=>w.role===role)
            const values=z[0].assumptions
            if(!profile.some(v=>v[2]===values)) profile.push([words(role),signed(z[0].weight),values])
          }
          if(profile.length)box.append(details("Show attained profiles",grid(["Profile",withW("Weight (w)"),"Assumed reliabilities (ρ)"],profile,"witness")))
          list.append(box)
        }
        listing.replaceChildren(
          total,list,pages,
          note("The thick line joins attained values. The thin line shows outer bounds. The reference network uses the observed correlations. Each row gives the reliability profiles."),
          hits.length>1?note("Class first, then "+({imbalance:"directional imbalance",width:"upper bound on signed width",name:"name"}[order])+". Ordering can change as bounds narrow."):"")
      }
      refresh()
    }
    function bound(v,side) {
      if(!num(v))return "unavailable"
      return weight((side<0?Math.floor(+v*1e3):Math.ceil(+v*1e3))/1e3)
    }
    function matches(r,selected) {
      return selected!==null && selected.every(id=>id===r.node1 || id===r.node2)
    }
    function scenarios() {
      const rows=subset(data.scenario_edges)
      const m=subset(data.scenario_summary)
      const s=m[0]
      const e=rows.find(focal)
      const pen=model!=="direct"
      const zero=pen?"Unselected":"Zero"
      const labels=["w ≥ +"+tau(t),"0 < |w| < "+tau(t),zero,"w ≤ −"+tau(t)]
      const keys=["pos_hit","small","zero","neg_hit"]
      area.append(el("h2","","Evaluated profiles at τ = "+tau(t)),
        div("switches",...Object.entries(modelNames).map(([k,label])=>button(label,()=>{model=k;route(tab)},k===model))),
        note(s.usable+"/"+s.attempted+" matched reliability profiles, "+s.excluded+" excluded. Uniformly sampled reliabilities from .83 to .95, seed 2026. "+(s.exclusions||"")),
        note(s.pairs_sometimes+" of "+s.eligible+" pairs sometimes reach "+tau(t)+" and "+s.pairs_both+" show both signs in these profiles. Frequencies describe only these draws."))
      if(pen)area.append(note((model==="retuned"?"EBIC selects the penalty for each profile. ":"The penalty estimated from the observed correlations applies to every profile. ")+"EBIC selection after adjustment is heuristic. Unselected edges have zero weight."))
      const list=div("share-list")
      const filter=el("input","profile-search")
      filter.type="search";filter.placeholder="Item or pair";filter.value=pquery
      filter.oninput=()=>{pquery=filter.value;ppage=0;refresh()}
      area.append(el("h3","","Shares across all usable profiles"),div("share-keys",...labels.map((x,i)=>el("span","key"+i,withW(x)))),
        el("label","option","Find a pair",filter),list)
      function refresh() {
        const selected=selection(pquery)
        const hits=rows.filter(r=>matches(r,selected))
        hits.sort((a,b)=>Number(focal(b))-Number(focal(a))||a.edge.localeCompare(b.edge))
        const bars=div("shares")
        for(const r of hits.slice(ppage*8,ppage*8+8)) {
          const describe=keys.map((k,i)=>labels[i]+"  "+span(r["n_"+k],r.usable,r["pct_"+k]))
          const graph=div("stack",...keys.map((k,i)=>{
            const seg=div("key"+i);seg.style.width=r["pct_"+k]+"%";seg.title=describe[i];return seg
          }))
          const group=el("details","edge-info",el("summary","range-row",el("strong","",edge(r)),graph,
            el("span","",r.n_reached+"/"+r.usable)))
          group.firstElementChild.setAttribute("aria-label",edge(r)+". "+describe.join(". "))
          group.append(note(describe.join(" / ")),note("Minimum and maximum across the evaluated profiles "+weight(r.minimum)+" and "+weight(r.maximum)+". "+
            (pen?("Reached among selected profiles "+(Number(r.conditional_n)>0?span(r.n_reached,r.conditional_n,r.pct_reached_conditional):"unavailable")+"."):"")))
          group.firstElementChild.append(el("span","bin-values",describe.join(" / ")))
          bars.append(group)
        }
        list.replaceChildren(note(withW("The right column counts profiles with |w| ≥ "+tau(t)+".")),bars,
          pager(hits.length,ppage,8,n=>{ppage=n;refresh()}))
      }
      refresh()
      if(pen) {
        const cross=subset(data.selection_effect)
        area.append(details("Class conditional on selection",
          note("Columns show how often a pair was selected. Each class uses only selected estimates."),
          grid(["Class","Always","Sometimes","Never"],[...new Set(cross.map(x=>x.class))].map(id=>[
            words(id),...["always","sometimes","never"].map(k=>cross.find(x=>x.selection===k&&x.class===id).n)]),"conditional")))
      }
      const counts=m.find(x=>x.measure==="n_reached")
      const spread=div("distribution")
      for(const x of m) {
        const strip=div("box")
        const difference=+x.maximum - +x.minimum
        const at=v=>difference?100*(v-x.minimum)/difference:50
        const box=div("quartiles");box.style.left=at(x.q1)+"%";box.style.width=(at(x.q3)-at(x.q1))+"%"
        const line=div("median");line.style.left=at(x.median)+"%"
        strip.append(box,line)
        spread.append(div("dist-row",el("span","",measureLabel(x.measure)),strip))
      }
      area.append(details("Network measures across profiles",
        note(counts.minimum+" to "+counts.maximum+" of "+s.eligible+" pairs reach "+tau(t)+" per profile. Median "+counts.median+"."),
        grid(["Measure","Min","Q1","Median","Q3","Max","Valid profiles"],m.map(x=>[
          measureLabel(x.measure),...["minimum","q1","median","q3","maximum"].map(k=>x.measure.startsWith("n_")?x[k]:fmt(x[k],4)),x.n_valid]),"distribution-table"),
        spread,note("Each line spans its own minimum to maximum. Boxes show quartiles and the median. Pearson ",symbol("r")," compares signed estimates with the network estimated from the observed correlations. A correlation requires variation in both sets of weights.")))
      if(e) {
        const comparisons=at(data.scenario_correlations).filter(focal)
        area.append(details("Across-estimator correlations for "+edge(e),
          note("Pearson correlation across matched profiles for this pair only."),
          grid(["Models",el("span","","Pearson ",symbol("r")),"Matched profiles"],comparisons.map(x=>[modelNames[x.estimator]+" vs. "+modelNames[x.other_estimator],fmt(x.pearson),x.n_valid])),
          note("A constant series gives no correlation.")))
      }
    }
    route(tab)
  }
  const start=()=>document.querySelectorAll(".study:not([data-active])").forEach(mount)
  new MutationObserver(start).observe(document.documentElement,{subtree:true,childList:true})
  start()
})()
