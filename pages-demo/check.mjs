import { chromium } from "playwright";
import { readFile } from "node:fs/promises";
import assert from "node:assert/strict";
const [file,url]=process.argv.slice(2), raw=await readFile(file,"utf8"),capture=JSON.parse(raw);
const browser=await chromium.launch({headless:true});
try{for(const width of [1280,375]){
 const page=await browser.newPage({viewport:{width,height:800}});const errors=[];page.on("pageerror",e=>errors.push(String(e)));await page.goto(url);
 for(const program of capture.programs){
  await page.locator('#programs button[data-key="'+program.key+'"]').click();
  for(const [id,value] of [["source",program.source],["ast",program.ast],["types",program.typecheck],["coverage",program.coverage]])assert.equal(await page.locator("#"+id).textContent(),value);
  for(const level of program.levels){
   await page.locator('#levels button[data-key="'+level.level+'"]').click();
   assert.equal(await page.locator("#bytes").textContent(),String(level.bytecode_bytes));
   assert.equal(await page.locator("#output").textContent(),level.output);
   assert.equal(await page.locator("#disassembly").textContent(),level.disassembly);
  }
 }
 assert.equal(await page.locator("#workbench").getAttribute("aria-busy"),"false");
 assert.equal(capture.integer_coverage.length,3);
 let inspected=0;
 for(const item of capture.integer_coverage){
  await page.locator('#integer-cases button[data-key="'+item.key+'"]').click();
  assert.equal(await page.locator("#integer-total").textContent(),String(item.cells));
  assert.equal(await page.locator("#integer-missing").textContent(),String(item.uncovered));
  assert.equal(await page.locator("#integer-witness").textContent(),item.witness??"None");
  for(const [id,expected] of [["integer-source",item.source],["integer-report",item.report],["integer-budget",item.budget_report],["integer-default",item.default_report]]) assert.equal(await page.locator("#"+id).textContent(),expected);
  assert.equal(await page.locator("#partition-cells button").count(),item.cells);
  for(const [index,cell] of item.representatives.entries()){
   const button=page.locator('#partition-cells button[data-key="'+index+'"]');
   assert.equal(await button.locator("span").textContent(),cell.representative);
   assert.equal(await button.locator(".badge").textContent(),cell.uncovered?"Missing":"Covered");
   await button.click();assert.equal(await button.getAttribute("aria-pressed"),"true");
   assert.equal(await page.locator("#selected-cell").textContent(),cell.representative+" · "+(cell.uncovered?"Unconditionally uncovered":"Covered"));
   for(const level of cell.levels){
    const result=page.locator('#integer-results strong[data-level="'+level.level+'"]');
    assert.equal(await result.getAttribute("data-status"),level.status);
    assert.equal(await result.textContent(),level.status==="matched"?level.output:"Match failure");
   }
   inspected++;
  }
 }
 assert.equal(inspected,45);
 await page.locator("#integer-reset").click();
 const first=capture.integer_coverage[0];
 assert.equal(await page.locator("#integer-total").textContent(),String(first.cells));
 assert.equal(await page.locator("#integer-cases button[aria-pressed=true]").getAttribute("data-key"),first.key);
 const firstRepresentative=first.representatives.find(x=>x.representative===first.witness)??first.representatives[0];
 assert.ok((await page.locator("#selected-cell").textContent()).startsWith(firstRepresentative.representative));
 assert.equal(await page.locator("#negative-source").textContent(),capture.negative.source);
 assert.equal(await page.locator("#negative-diagnostic").textContent(),capture.negative.diagnostic);
 assert.ok((await page.locator("#commit").textContent()).includes(capture.source_commit));
 assert.equal(await page.evaluate(()=>document.documentElement.scrollWidth<=innerWidth),true);
 const response=await page.request.get(new URL("capture.json",url).href);assert.equal(await response.text(),raw);
 assert.deepEqual(errors,[]);await page.close();
}const failed=await browser.newPage({viewport:{width:375,height:800}});
 await failed.route("**/capture.json",route=>route.abort()); await failed.goto(url);
 await failed.locator("#error").waitFor({state:"visible"});
 assert.equal(await failed.locator("#integer-cases button").count(),0);
 assert.equal(await failed.locator("#programs button").count(),0);assert.equal(await failed.locator("#integer-reset").isDisabled(),true);await failed.close();
const stale=await browser.newPage({viewport:{width:375,height:800}});
const {integer_coverage: oldIntegerCoverage,...oldCapture}=capture;
await stale.route("**/capture.json",route=>route.fulfill({contentType:"application/json",body:JSON.stringify(oldCapture)}));await stale.goto(url);
await stale.locator("#error").waitFor({state:"visible"});assert.equal(await stale.locator("#integer-cases button").count(),0);assert.equal(await stale.locator("#programs button").count(),0);await stale.close();
console.log("Native AST, coverage, O0/O1/O2 bytecode and VM output; 90 field-local cells and 270 optimizer results on two viewports; exact receipt, mobile and negative diagnostic verified.");}finally{await browser.close();}