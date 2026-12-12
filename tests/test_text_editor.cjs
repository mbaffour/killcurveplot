// With jsdom installed, run node tests/test_text_editor.cjs path/to/rendered-app.html
const {JSDOM}=require('jsdom'),assert=require('node:assert/strict');
let w=new JSDOM(require('fs').readFileSync(process.argv[2],'utf8'),{runScripts:'outside-only'}).window,d=w.document;
for(let s of d.scripts)if(s.textContent.includes('window.kcEditText')||s.textContent.includes('window.kcMarkup =')) w.eval(s.textContent);
w.HTMLDialogElement.prototype.showModal=function(){this.open=true};
w.HTMLDialogElement.prototype.close=function(){this.onclose()};
const by=id=>d.getElementById(id), q=s=>d.querySelector('dialog '+s);
d.body.insertAdjacentHTML('beforeend','<details class="kc-panel-cfg"><summary>A</summary><input type="text" id="panelcfg_A_title"></details><div class="kc-qe-row" data-sample="S"><input id="qe_name_S"></div>');
function edit(kind='main'){w.kcEditText(kind);return Array.from(d.querySelectorAll('dialog input'))}
let f=edit();
let old=by('plot_title').value;
f[0].value='XYZ';f[0].setSelectionRange(0,2);q('.kc-format button').click();assert.equal(f[0].value,'_{XY}Z');
q('.kc-actions button').click();assert.equal(by('plot_title').value,old);
f=edit();f[0].value='New';f.at(-1).value='Sample';f.at(-2).value='Panel';q('.btn-primary').click();
assert.equal(by('panelcfg_A_title').value,'Panel');assert.equal(by('qe_name_S').value,'Sample');assert.equal(by('plot_title').value,'New');
f=edit();f[0].value='Draft';by('plot_title').value='Other';q('.btn-primary').click();assert.equal(by('plot_title').value,'Other');assert(q('.text-danger').textContent);q('.kc-actions button').click();
by('analysis_type').outerHTML='<input id="analysis_type" value="test">';
d.body.insertAdjacentHTML('beforeend','<input id="afig_test__xlab"><input id="afig_test__ylab">');
let host=by('analysis_plot_svg')||d.body.appendChild(d.createElement('div'));host.id='analysis_plot_svg';
for(let flipped of [true,false]){
host.innerHTML='<span id="kc_afig_data">'+JSON.stringify({type:'test',flipped})+'</span>';
f=edit('analysis');f[0].value='X'+flipped;q('.btn-primary').click();assert.equal(by('afig_test__'+(flipped?'y':'x')+'lab').value,'X'+flipped);
}
console.log('PASS');
