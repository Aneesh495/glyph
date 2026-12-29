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
 assert.equal(await page.locator("#negative-source").textContent(),capture.negative.source);
 assert.equal(await page.locator("#negative-diagnostic").textContent(),capture.negative.diagnostic);
 assert.ok((await page.locator("#commit").textContent()).includes(capture.source_commit));
 assert.equal(await page.evaluate(()=>document.documentElement.scrollWidth<=innerWidth),true);
 const response=await page.request.get(new URL("capture.json",url).href);assert.equal(await response.text(),raw);
 assert.deepEqual(errors,[]);await page.close();
}console.log("Native parsed AST, typecheck, coverage, O0/O1/O2 bytecode disassembly and exact VM outputs, negative diagnostic, mobile and download verified.");}finally{await browser.close();}