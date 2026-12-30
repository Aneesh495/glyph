"use strict";
const $=id=>document.getElementById(id);
let data,active,activeCoverage;
function button(text,key,handler){const b=document.createElement("button");b.type="button";b.textContent=text;b.dataset.key=key;b.setAttribute("aria-pressed","false");b.onclick=handler;return b;}
function showLevel(level){const v=active.levels.find(x=>x.level===level);for(const b of $("levels").querySelectorAll("button"))b.setAttribute("aria-pressed",String(Number(b.dataset.key)===level));$("bytes").textContent=String(v.bytecode_bytes);$("output").textContent=v.output;$("hash").textContent="Bytecode SHA-256: "+v.bytecode_sha256;$("disassembly").textContent=v.disassembly;}
function showProgram(key){active=data.programs.find(x=>x.key===key);for(const b of $("programs").querySelectorAll("button"))b.setAttribute("aria-pressed",String(b.dataset.key===key));$("source").textContent=active.source;$("ast").textContent=active.ast;$("types").textContent=active.typecheck;$("coverage").textContent=active.coverage;showLevel(0);}
function showCoverageCell(index) {
 const cell=activeCoverage.representatives[index];
 for(const b of $("partition-cells").querySelectorAll("button"))b.setAttribute("aria-pressed",String(Number(b.dataset.key)===index));
 $("selected-cell").textContent=cell.representative+" · "+(cell.uncovered?"Unconditionally uncovered":"Covered");
 $("integer-results").replaceChildren();
 for(const level of cell.levels){
  const card=document.createElement("div");card.className="runtime-card";
  const name=document.createElement("span");name.textContent="O"+level.level;
  const result=document.createElement("strong");result.dataset.level=String(level.level);
  result.dataset.status=level.status;result.textContent=level.status==="matched"?level.output:"Match failure";
  card.append(name,result);$("integer-results").append(card);
 }
}
function showCoverageCase(key){
 activeCoverage=data.integer_coverage.find(x=>x.key===key);
 for(const b of $("integer-cases").querySelectorAll("button"))b.setAttribute("aria-pressed",String(b.dataset.key===key));
 $("integer-total").textContent=String(activeCoverage.cells);$("integer-missing").textContent=String(activeCoverage.uncovered);
 $("integer-witness").textContent=activeCoverage.witness??"None";
 $("integer-source").textContent=activeCoverage.source;$("integer-report").textContent=activeCoverage.report;
 $("integer-budget").textContent=activeCoverage.budget_report;$("integer-default").textContent=activeCoverage.default_report;
 $("partition-cells").replaceChildren();
 for(const [index,cell] of activeCoverage.representatives.entries()){
  const b=button("",String(index),()=>showCoverageCell(index));b.className="cell";
  const label=document.createElement("span");label.textContent=cell.representative;
  const badge=document.createElement("small");badge.className="badge "+(cell.uncovered?"missing":"covered");
  badge.textContent=cell.uncovered?"Missing":"Covered";b.append(label,badge);$("partition-cells").append(b);
 }
 const index=activeCoverage.representatives.findIndex(cell=>cell.representative===activeCoverage.witness);
 showCoverageCell(Math.max(index,0));
}
function validateCapture(value){
 if(!value||!Array.isArray(value.programs)||!value.programs.length||!Array.isArray(value.integer_coverage)||value.integer_coverage.length!==3)throw Error("Invalid capture");
 if(new Set(value.integer_coverage.map(c=>c.key)).size!==3)throw Error("Duplicate coverage capture");
 for(const d of value.integer_coverage){
  if(!Array.isArray(d.representatives)||d.cells!==d.representatives.length||d.uncovered!==d.representatives.filter(v=>v.uncovered).length)throw Error("Invalid coverage capture");
  if((d.uncovered===0&&d.witness!==null)||(d.uncovered>0&&!d.representatives.some(v=>v.uncovered&&v.representative===d.witness)))throw Error("Invalid coverage witness");
  for(const v of d.representatives)if(!Array.isArray(v.levels)||v.levels.length!==3||v.levels.some((x,i)=>x.level!==i||x.status!==(v.uncovered?"match failure":"matched")))throw Error("Invalid runtime capture");
 }
}
async function start(){try{const r=await fetch("./capture.json");if(!r.ok)throw Error("Native capture unavailable");data=await r.json();validateCapture(data);for(const p of data.programs)$("programs").append(button(p.name,p.key,()=>showProgram(p.key)));for(let i=0;i<3;i++)$("levels").append(button("O"+i,String(i),()=>showLevel(i)));$("negative-source").textContent=data.negative.source;$("negative-diagnostic").textContent=data.negative.diagnostic;$("commit").textContent="Glyph "+data.compiler_version+" · Source "+data.source_commit;showProgram(data.programs[0].key);for(const c of data.integer_coverage)$("integer-cases").append(button(c.title,c.key,()=>showCoverageCase(c.key)));showCoverageCase(data.integer_coverage[0].key);$("integer-reset").onclick=()=>showCoverageCase(data.integer_coverage[0].key);$("integer-reset").disabled=false;$("loading").hidden=true;$("workbench").setAttribute("aria-busy","false");}catch(e){$("loading").hidden=true;$("workbench").setAttribute("aria-busy","false");$("error").hidden=false;$("error").textContent="Native capture unavailable; no substitute compilation results are displayed.";}}
start();