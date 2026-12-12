// Simulate mouse events on the app's actual panel-drag code with synthetic SVG geometry.
const assert = require('node:assert/strict')
const source = require('node:fs').readFileSync('Lysis_Curve_App_v28.R','utf8')
function section(a,b) { return source.slice(source.indexOf('function '+a+'('),source.indexOf('function '+b+'(')) }
const script = section('kcRects','kcSetPos') + section('kcMovingLegend','kcLegDrag')
for (const [analysis,unequal] of [[false,false],[true,false],[false,true]]) {
  const handles=[], events={}, messages=[]
  const node=()=>({style:{}, classList:{add(){},remove(){}},removeAttribute(){},setAttribute(){},
    addEventListener(k,v){this[k]=v},appendChild(){},cloneNode:()=>node(),querySelectorAll:()=>[]})
  const rect=(x,y,width,height)=>({closest(){},getAttribute:k=>String(({x,y,width,height})[k])})
  const boxes=[],texts=[],panels=[]
  for(let i=0;i<(analysis?1:2);i++){
    const x=i*200
    panels.push({name:'p'+i,pos:'right'})
    const wide = unequal && !i
    boxes.push(rect(x,0,unequal && i ? 160 : 198,148),rect(x+20,20,100,100),rect(x+132,60,wide?64:50,20))
    texts.push({...node(),getBBox:()=>({x:x+(wide?170:150),y:65,width:wide?22:25,height:10})})
  }
  const size={left:0,top:0,width:panels.length*200,height:150}
  const svg={...node(),viewBox:{baseVal:{x:0,y:0,...size}},getBoundingClientRect:()=>size,
    getAttribute:()=> '100 100',querySelectorAll:()=>boxes}
  const host={querySelector:q=>q==='svg'?svg:{textContent:JSON.stringify({panels})},
    getBoundingClientRect:()=>size,querySelectorAll:q=>q.startsWith('svg text')?texts:[],
    appendChild(el){if(el.className==='kc-leg-drag')handles.push(el)}}
  const document={getElementById:()=>host,createElement:node,body:node(),removeEventListener(){},
    addEventListener(k,v){events[k]=v}}
  const Shiny={setInputValue:(key,msg)=>messages.push({key,msg})}
  const drag=new Function('document','window','Shiny','kcVal','kcLegGrip','setTimeout',
    script+';return kcPanelLegDrag')(document,{Shiny},Shiny,()=> 'transparent',()=>{},()=>{})
  drag(analysis?'analysis_plot_svg':'od_plot_svg')
  assert.equal(handles.length,panels.length)
  if(unequal) assert.equal(handles[0].style.left,"132px")
  handles.at(-1).mousedown({button:0,clientX:157,clientY:70})
  events.mousemove({clientX:70,clientY:70})
  events.mouseup({})
  assert.equal(messages[0].key,analysis?'kc_afig_legend_drop':'kc_panel_legend_drop')
  assert.equal(messages[0].msg.panel,panels.at(-1).name)
  assert.equal(messages[0].msg.fx,0.5)
  assert.equal(messages[0].msg.fy,0.5)
}
console.log('PASS panel and analysis pointer coordinates')

// A hidden main figure must not steal an analysis popover, and the same
// sample name in panel one must not capture edits intended for panel two.
{
 const kcCur={kind:'sample',id:'A',host:'analysis_plot_svg',panel:'second',axis:null}
 const targets=['first','second'].map(panel=>({
   getAttribute:k=>({'data-kc-panel':panel,'data-kc':'sample','data-kc-id':'A'}[k]??null),
   getBoundingClientRect:()=>({width:20})
 }))
 const hits=[]
 const restore=new Function('kcCur','kcPop','document','kcPlace','kcClose',
    section('kcRestoreEditor','kcAfterRender')+';return kcRestoreEditor')(
    kcCur,{}, {querySelectorAll:()=>targets},t=>hits.push(t),()=>hits.push(null))
 restore('od_plot_svg')
 assert.equal(hits.length,0)
 restore('analysis_plot_svg')
 assert.equal(hits[0],targets[1])
 console.log('PASS editor stays on the selected graph and panel')
}
