// Браузерная проверка поставляемого HTML. Данные и генератор берём из репозитория.
const {test,before,after,beforeEach,afterEach}=require('node:test');
const assert=require('node:assert/strict');
const {execFileSync}=require('node:child_process');
const {mkdtempSync,unlinkSync,rmdirSync,existsSync}=require('node:fs');
const {join}=require('node:path');
const {pathToFileURL}=require('node:url');
const {tmpdir}=require('node:os');
const {chromium}=require('playwright-core');

let browser,page,scene,box;
const dir=mkdtempSync(join(tmpdir(),'LiraViewer-')),file=join(dir,'report.html');
before(async()=>{
 execFileSync(process.env.LIRA24_CLI||join(__dirname,'../bin/lira.exe'),['report','-ResultsDir',
    join(__dirname,'Lira.Tests/Fixtures/Hinged'),'-OutFile',file],{windowsHide:true,cwd:dir});
 browser=await chromium.launch({channel:'msedge',headless:true});
});
after(async()=>{
 await browser?.close();
 if(existsSync(file))unlinkSync(file);
 rmdirSync(dir);
});
beforeEach(async()=>{
 page=await browser.newPage({viewport:{width:1360,height:940}});
 await page.goto(pathToFileURL(file).href);
 await page.selectOption('#projection','3D');
 await page.uncheck('#deformed');
 scene=page.locator('#scene');
 await scene.scrollIntoViewIfNeeded();
 box=await scene.boundingBox();
});
afterEach(async()=>page?.close());

const angles=()=>page.evaluate(()=>['az','tilt'].map(id=>document.getElementById(id).valueAsNumber));
const node=id=>page.evaluate(id=>screens.get(id).slice(0,2),id);
const selected=()=>page.innerText('#itemTitle');
async function drag(button,dx,dy,x=220,y=145){
 await page.mouse.move(box.x+x,box.y+y);
 await page.mouse.down({button});
 await page.mouse.move(box.x+x+dx,box.y+y+dy,{steps:5});
 await page.mouse.up({button});
}
// Допускаем субпиксельное округление координат указателя браузером.
function samePoint(actual,expected){
 assert.ok(Math.hypot(actual[0]-expected[0],actual[1]-expected[1])<1,actual+' вместо '+expected);
}

test('Правая кнопка меняет обе оси без смещения центра и смены выбора',async()=>{
 const center=async()=>{const p=await node(1),q=await node(4);return p.map((v,i)=>(v+q[i])/2)};
 const start=await center(),choice=await selected(),[az,tilt]=await angles();
 await drag('right',65,40);
 const [a,t]=await angles();
 assert.ok(a<az && t>tilt);
 samePoint(await center(),start);
 assert.equal(await selected(),choice);
});

test('Поворот вокруг вертикали сохраняет размер стойки и увеличение деформаций',async()=>{
 await page.check('#deformed');
 const height=async()=>(await node(1))[1]-(await node(2))[1];
 const before=await height(),description=await page.innerText('#explain');
 await drag('right',90,0);
 assert.ok((await angles())[0]<34);
 assert.ok(Math.abs((await height())-before)<0.01);
 assert.equal(await page.innerText('#explain'),description);
});

test('Колесо переносит вид на величину движения, двойной щелчок вписывает схему',async()=>{
 const p=await node(1),a=await angles(),choice=await selected();
 await drag('middle',70,-30);
 samePoint(await node(1),[p[0]+70,p[1]-30]);
 assert.deepEqual(await angles(),a);
 assert.equal(await selected(),choice);
 await page.mouse.dblclick(box.x+155,box.y+120,{button:'middle'});
 samePoint(await node(1),p);
});

test('После поворота и переноса левая кнопка выбирает узел по новой проекции',async()=>{
 await drag('right',40,20);
 await drag('middle',20,8);
 const [x,y]=await node(3);
 await page.mouse.click(box.x+x,box.y+y);
 assert.equal(await selected(),'Узел 3');
 await page.selectOption('#kind','f');
 const p=await node(1),q=await node(2);
 await page.mouse.click(box.x+(p[0]+q[0])/2,box.y+(p[1]+q[1])/2);
 assert.equal(await selected(),'Стержень 1');
});

test('Правая кнопка и колесо на схеме не вызывают меню, автопрокрутку или выбор',async()=>{
 const choice=await selected();
 await page.evaluate(()=>{
   window.prevented=[];
   for(const kind of ['contextmenu','auxclick'])document.addEventListener(kind,e=>{
     if(e.defaultPrevented)window.prevented.push(kind);
   });
 });
 const [x,y]=await node(3);
 for(const button of ['right','middle'])await page.mouse.click(box.x+x,box.y+y,{button});
 const events=await page.evaluate(()=>window.prevented);
 assert.ok(events.includes('contextmenu'));
 assert.ok(events.includes('auxclick'));
 assert.equal(await selected(),choice);
});

test('Отпускание вне схемы завершает жест и не меняет следующий вид',async()=>{
 await drag('right',box.width,15);
 const a=await angles();
 assert.notEqual(a[0],34);
 await page.mouse.move(box.x+110,box.y+45);
 assert.deepEqual(await angles(),a);
});

test('Alt с правой кнопкой удерживает выбранный центр вращения в узле',async()=>{
 const p=await node(2),a=await angles(),choice=await selected();
 await page.keyboard.down('Alt');
 await drag('right',75,25,...p);
 await page.keyboard.up('Alt');
 assert.notDeepEqual(await angles(),a);
 samePoint(await node(2),p);
 assert.equal(await selected(),choice);
});

test('Shift с правой кнопкой переносит вид, Ctrl приближает к исходной точке',async()=>{
 const p=await node(3),a=await angles();
 await page.keyboard.down('Shift');
 await drag('right',24,18);
 await page.keyboard.up('Shift');
 const q=await node(3);
 samePoint(q,[p[0]+24,p[1]+18]);
 const before=Math.hypot(...(await node(1)).map((v,i)=>v-q[i]));
 await page.keyboard.down('Control');
 await drag('right',0,-35,...q);
 await page.keyboard.up('Control');
 assert.deepEqual(await angles(),a);
 samePoint(await node(3),q);
 assert.ok(Math.hypot(...(await node(1)).map((v,i)=>v-q[i]))>before);
});

test('Вращение из XZ переходит в 3D с текущего ракурса',async()=>{
 await page.selectOption('#projection','XZ');
 assert.deepEqual(await angles(),[0,0]);
 await drag('right',25,-50);
 assert.equal(await page.inputValue('#projection'),'3D');
 assert.deepEqual(await angles(),[-10,-20]);
});

test('При прокрутке координаты узла под курсором не сдвигаются',async()=>{
 const p=await node(3),q=await node(2);
 await page.mouse.move(box.x+p[0],box.y+p[1]);
 await page.mouse.wheel(0,-120);
 await page.waitForFunction(x=>Math.abs(screens.get(2)[0]-x)>1,q[0],{timeout:2000});
 samePoint(await node(3),p);
});
