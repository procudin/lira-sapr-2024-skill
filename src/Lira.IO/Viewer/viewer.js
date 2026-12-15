'use strict';
const $=id=>document.getElementById(id), D=JSON.parse($('payload').textContent);
const nodes=new Map(D.nodes.map(r=>[r[0],r])), bars=new Map(D.bars.map(r=>[r[0],r]));
const plate=D.label===3,meta=2+D.F.length;
const un=D.units, pageSize=30, modes={case:'Загружения',rsn:'РСН',rsu:'РСУ'};
const metricNames={FX:'Fx',FY:'Fy',FZ:'Fz',MX:'Mx',MY:'My',MZ:'Mz',MXY:'Mxy',QX:'Qx',QY:'Qy',QZ:'Qz',UX:'Ux',UY:'Uy',UZ:'Uz'};
const name=k=>metricNames[k]||k;
const sign=x=>x>0?'pos':x<0?'neg':'';
const num=(x,plus=false)=>x==null?'—':(plus&&x>0?'+':'')+String(x).replace('.',',').replace(/^-/,'−');
const unit=k=>isR?(k[0]==='M'?'кН·м':'кН'):['X','Y','Z'].includes(k)?un.d:plate&&['MX','MY','MXY'].includes(k)?un.pm:
  plate&&['QX','QY'].includes(k)?un.pq:plate?'ед. CSV':['N','QY','QZ'].includes(k)?un.f:
  ['MX','MY','MZ'].includes(k)?un.m:'ед. CSV';
const text=(id,x)=>$(id).textContent=x;
function tag(t,s,cls){
 const el=document.createElement(t);if(s!=null)el.textContent=s;if(cls)el.className=cls;return el;
}
function options(id,values,preferred){
 const el=$(id);
 el.replaceChildren(...values.map(([id,n])=>{const op=tag('option',n);op.value=id;return op}));
 if(values.some(([v])=>String(v)===String(preferred)))el.value=preferred;
}
function number(id){return $(id).value===''?null:Number($(id).value)}
function distinct(rows,k){return [...new Set(rows.map(r=>r[k]))].sort()}
function scope(g){return (g.mode==='rsu'?'Все строки РСУ':g.id+(g.name?' · '+g.name:''))}
let group, sets, isU, isR, keys, base, idx, key, values, subset=[], picked, page=0, disps, allById;
let peaks=[], colored, maxAbs=0, camera={zoom:1,x:0,y:0}, screens, screenBars;
const canvas=$('scene'),ctx=canvas.getContext('2d');
// Центр вращения и автоматический масштаб перемещений не зависят от ракурса.
const extents=[1,2,3].map(i=>{
 let min=Infinity,max=-Infinity;
 for(const p of D.nodes){min=Math.min(min,p[i]);max=Math.max(max,p[i])}
 return {center:(min+max)/2,size:max-min};
});
const pivot=extents.map(e=>e.center),span3D=Math.max(...extents.map(e=>e.size))||1;
const inset=w=>w<430?45:55;
const screenCenter=w=>(w+inset(w))/2;
const mean=pts=>[0,1,2].map(j=>pts.reduce((x,p)=>x+p[j],0)/pts.length);
let regions=[];
const cells=plate?D.bars.map(([no,t,...ids])=>{
 const ctr=mean(ids.map(k=>nodes.get(k).slice(1)));
 const angle=k=>Math.atan2(nodes.get(k)[2]-ctr[1],nodes.get(k)[1]-ctr[0]);
 return [no,ids.sort((a,b)=>angle(a)-angle(b))];
}):[];
const at=r=>r[idx];
function caption(r){
 return isU?'Узел '+r[0]:'Эл. '+r[0]+(plate?' · центр':' · сеч. '+r[1])+(group.mode==='rsu'?' · № '+r[meta]:'');
}
function renderBalance(){
 $('balance').hidden=!isR;
 if(!isR)return;
 const review=D.reaction!=='ok';
 const source=group.reactionSource==='superposition_6'
   ?'Реакции пересчитаны по загружениям таблицы 6 после сверки с таблицей 58. Исходные невязки сохранены в reactions.json.'
   :'По данным reactions.json.';
 text('rState',(review?'Требуется ручная проверка результатов. ':'')+source);
 $('rState').className=review?'strong neg':'small';
 const head=tag('tr');head.append(tag('th','Суммы относительно начала координат'));
 D.R.forEach(k=>head.append(tag('th',name(k)+' · '+unit(k))));
 $('bhead').replaceChildren(head);$('brows').replaceChildren();
 const titles=['Внешние воздействия','Опоры','Невязка','Допуск'];
 group.balance.forEach((v,i)=>{
   const row=tag('tr');row.append(tag('td',titles[i]));
   v.forEach((n,j)=>{
      const value=n==null?'—':num(+n.toPrecision(8),i!==3);
      const cell=tag('td',value);
      if(i===2&&group.balance[3][j]!=null&&Math.abs(n)>group.balance[3][j])cell.className='neg strong';
      row.append(cell);
   });
   $('brows').append(row);
 });
}
function goToLoad(gid,kind,no){
 $('mode').value='case';newMode();$('variant').value=gid;newVariant();
 const target=group[kind].filter(r=>r[0]===no);
 if(!target.length)return;
 $('kind').value=kind;newKind();
 const first=target.reduce((r,q)=>Math.abs(at(q)??0)>Math.abs(at(r)??0)?q:r);
 choose(first);$('home').onclick();$('fig').scrollIntoView?.({block:'start'});
}
let loadPage=0;
function showLoads(){
 if(!D.loads.length)return;
 const filter=+$('loadSelect').value;
 const all=filter?D.loads.filter(r=>r[1]===filter):D.loads;
 const count=Math.ceil(all.length/pageSize);
 loadPage=Math.max(0,Math.min(loadPage,count-1));
 $('loadRows').replaceChildren();
 const round=n=>num(+n.toPrecision(8),true);
 for(const [id,gid,obj,no,code,kind,sys,dir,start,end,u,ref] of all.slice(loadPage*pageSize,(loadPage+1)*pageSize)){
   const row=tag('tr'),target=tag('td'),tab=code===0?'u':'f';
   const g=D.groups.find(a=>a.mode==='case'&&a.id===gid);
   const b=tag('button',obj+' '+no);
   b.disabled=!g||!g[tab].some(r=>r[0]===no);
   b.onclick=()=>goToLoad(gid,tab,no);target.append(b);
   const exact=num(start,true)+(end===null?'':' → '+num(end,true));
   const value=tag('td',round(start)+(end===null?'':' → '+round(end)),'strong');
   value.title=exact;
   row.append(tag('td',id),tag('td',gid),target,tag('td',kind),tag('td',sys),tag('td',dir),value,tag('td',u),tag('td',ref),tag('td',code));
   $('loadRows').append(row);
 }
 text('loadInfo',all.length?'Строк '+all.length+' · Страница '+(loadPage+1)+' из '+count:'В этом загружении нет отображаемых записей.');
 $('loadPrev').disabled=loadPage===0;$('loadNext').disabled=loadPage+1>=count;
 $('loadScroll').scrollTop=0;
}
function setupLoads(){
 if(!D.loads.length)return;
 $('loads').hidden=false;$('loadsLink').hidden=false;
 text('loadsLink','Нагрузки · '+D.loads.length);
 $('loadsLink').onclick=()=>$('loads').scrollIntoView?.({block:'start'});
 const list=D.groups.filter(g=>g.mode==='case').sort((a,b)=>a.id-b.id);
 options('loadSelect',[[0,'Все загружения'],...list.map(g=>[g.id,scope(g)])]);
 $('loadSelect').onchange=()=>{loadPage=0;showLoads()};
 $('loadPrev').onclick=()=>{loadPage--;showLoads()};
 $('loadNext').onclick=()=>{loadPage++;showLoads()};
}
function newMode(){
 sets=D.groups.filter(g=>g.mode===$('mode').value).sort((a,b)=>a.id-b.id);
 options('variant',sets.map(g=>[g.id,scope(g)]));$('variant').disabled=sets.length===1;
 newVariant();
}
function newVariant(){
 group=sets.find(g=>g.id===+$('variant').value);
 disps=new Map(group.u.map(r=>[r[0],r]));
 const available=[];
 if(group.u.length)available.push(['u','Перемещения']);
 if(group.f.length)available.push(['f','Усилия']);
 if(group.r?.length)available.push(['r','Реакции опор']);
 if(D.loads.length){$('loadSelect').value=group.mode==='case'?group.id:0;loadPage=0;showLoads()}
 options('kind',available,$('kind').value);$('kind').disabled=available.length===1;
 const info=group.factors?'Коэффициенты РСН по номерам загружений · '+
    group.factors.map((x,i)=>(i+1)+' → '+num(x)).join('  ·  '):
    group.mode==='rsu'?'Для РСУ показаны усилия и состав загружений каждой строки. Единой деформированной схемы для РСУ нет.':'';
 $('subtitle').hidden=!info;text('subtitle',info);
 newKind();
}
function newKind(){
 isR=$('kind').value==='r';isU=isR||$('kind').value==='u';
 keys=isR?D.R:isU?D.U:D.F;base=isU?1:2;values=isR?group.r:isU?group.u:group.f;
 renderBalance();
 allById=new Map();
 for(const r of values){if(!allById.has(r[0]))allById.set(r[0],[]);allById.get(r[0]).push(r)}
 const list=keys.filter((k,i)=>values.some(r=>r[base+i]!=null));
 const prev=$('component').value,def=isR?'FZ':isU?'Z':'MY';
 options('component',list.map(k=>[k,name(k)+' · '+unit(k)]),list.includes(prev)?prev:def);
 $('secLabel').hidden=isU||plate;$('groupLabel').hidden=group.mode!=='rsu';
 options('rsuGroup',[['','Все'],...(group.mode==='rsu'?distinct(values,meta+2).filter(Boolean).map(s=>[s,s]):[])]);
 text('searchLabel',isU?'Узел №':'Элемент №');
 text('tableTitle',isR?'Реакции опор в глобальных осях':isU?'Перемещения узлов':(group.mode==='rsu'?'Расчётные сочетания усилий':plate?'Усилия в центрах пластин':'Усилия по сечениям'));
 resetFilters();picked=null;newComponent();
}
function resetFilters(){
 for(const id of ['find','sec','threshold','sign','rsuGroup'])$(id).value='';
 $('order').value='id';
}
function newComponent(){
 key=$('component').value;idx=base+keys.indexOf(key);
 text('peakTitle',name(key)+' · '+unit(key));
 renderHead();filter();
}
function filter(){
 const id=number('find'),sec=number('sec'),s=$('sign').value,th=number('threshold'),gr=$('rsuGroup').value;
 subset=values.filter(r=>{
    const v=at(r);
    return (id===null||r[0]===id)&&(isU||sec===null||sec===r[1])&&(!gr||r[meta+2]===gr)
      &&(th===null||v!=null&&Math.abs(v)>=th)&&(!s||v!=null&&(s==='pos'?v>0:s==='neg'?v<0:v!==0))
 });
 const ord=$('order').value;
 if(ord!=='id')subset.sort((a,b)=>{
    const x=at(a),y=at(b);
    if(x===null||y===null)return (x===null)-(y===null);
    return ord==='a'?Math.abs(y)-Math.abs(x):ord==='d'?y-x:x-y;
 });
 let min,max,abs;
 colored=new Map();
 for(const r of subset){
    const v=at(r);if(v==null)continue;
    if(!min||v<at(min))min=r;
    if(!max||v>at(max))max=r;
    if(!abs||Math.abs(v)>Math.abs(at(abs)))abs=r;
    if(!colored.has(r[0])||Math.abs(v)>Math.abs(colored.get(r[0])))colored.set(r[0],v);
 }
 peaks=[min,max,abs];maxAbs=abs?Math.abs(at(abs)):0;
 if(!subset.includes(picked))picked=abs||subset[0]||null;
 page=0;$('rows').scrollTop=0;
 text('peakCount','Строк в выборке · '+subset.length);
 text('stats',subset.length+' из '+values.length+' строк');
 $('extrema').replaceChildren();
 ['Минимум','Максимум','По модулю'].forEach((label,i)=>{
   const r=peaks[i],b=tag('button');
   b.append(tag('small',label),tag('strong',r?num(at(r),true):'—',r?sign(at(r)):''),tag('small',r?caption(r):'Нет данных'));
   b.disabled=!r;b.onclick=()=>choose(r);$('extrema').append(b);
 });
 update();
}
function choose(r,move=true){
 if(!r)return;
 if(!subset.includes(r)){resetFilters();filter()}
 picked=r;
 if(move)page=Math.max(0,Math.floor(subset.indexOf(r)/pageSize));
 update();
 if(move){
    const active=$('dataRows').children[subset.indexOf(r)%pageSize];
    if(active)$('rows').scrollTop=Math.max(0,active.offsetTop-$('head').offsetHeight-24);
 }
}
function update(){renderRows();inspect();draw()}
function inspect(){
 $('chart').replaceChildren();$('isolate').disabled=!picked;
 if(!picked){
    text('itemTitle','Нет подходящих строк');text('selectedVal','');text('loc','Измените номер или фильтры.');
    text('chartTitle','');text('chartNote','');return;
 }
 const no=picked[0],isRsu=group.mode==='rsu';
 text('itemTitle',isR?'Опора '+no:isU?'Узел '+no:(plate?'Пластина ':'Стержень ')+no);
 text('selectedVal',name(key)+' = '+num(at(picked),true)+' '+unit(key));
 let chart=[];
 if(isU){
    const p=nodes.get(no).slice(1),restr=D.fixed[no];
    const rowsKey=isR?'r':'u',other=sets.filter(g=>g[rowsKey]?.length);
    text('loc','X, Y, Z · '+p.map(v=>num(v)).join(' / ')+' '+un.g+(restr?' · Связи '+restr.join(', '):''));
    for(const g of other){
      const r=g[rowsKey].find(v=>v[0]===no);if(!r||at(r)==null)continue;
      chart.push({label:(g.mode==='rsn'?'РСН ':'ЗГ ')+g.id,x:at(r),title:g.name,r,g});
    }
    text('chartTitle',name(key)+' по '+(group.mode==='case'?'загружениям':'сочетаниям')+' · '+unit(key));
    text('chartNote','Строка переключает вариант для этого узла.');
 }else{
    const [,t,a,b]=bars.get(no),A=nodes.get(a),B=nodes.get(b);
    const length=Math.hypot(A[1]-B[1],A[2]-B[2],A[3]-B[3]);
    const stiff=D.assigned[no],ends=D.releases[no]||[],angle=D.angles[no];
    const loc=plate?'КЭ 11 · Узлы '+bars.get(no).slice(2).join(', ')+' · Центр C':
        'КЭ '+t+' · Узлы '+a+' → '+b+' · '+num(+length.toPrecision(7))+' '+un.g;
    const rel=ends.length?(ends.length===1?' · Шарнир My в узле ':' · Шарниры My в узлах ')+ends.map(end=>end===1?a:b).join(', '):'';
    const extra=(angle?' · Поворот '+num(angle,true)+'°':'')+(D.counts[no]?' · Сечений '+D.counts[no]:'');
    text('loc',loc+extra+rel+
      (stiff?' · Жёсткость № '+stiff:'')+(isRsu?' · Загружения '+picked[meta+1]:''));
    if(stiff&&D.sections[stiff]){
       const more=tag('details');more.append(tag('summary','Параметры жёсткости'),tag('small',D.sections[stiff]));$('loc').append(more);
    }
    if(plate&&!isRsu){
      for(const g of sets){
       const r=g.f.find(v=>v[0]===no);if(!r||at(r)==null)continue;
       chart.push({label:(g.mode==='rsn'?'РСН ':'ЗГ ')+g.id,x:at(r),title:g.name,r,g});
      }
    }else for(const r of allById.get(no)){
       if(at(r)==null)continue;
       chart.push({label:(plate?'Центр':'Сеч. '+r[1])+(isRsu?' · № '+r[meta]:''),x:at(r),title:isRsu?'Загружения '+r[meta+1]:'',r,g:group});
    }
    text('chartTitle',name(key)+(plate?' · Центр пластины · ':' · Все сечения · ')+unit(key));
    text('chartNote',plate?'В центре каждой пластины показано табличное значение без сглаживания.':'Отдельные значения по номерам сечений. Расстояния вдоль стержня в CSV не заданы. Выбор скрытой строки снимает фильтры.');
 }
 const largest=chart.reduce((v,r)=>Math.max(v,Math.abs(r.x)),0)||1;
 for(const {label,x,title,r,g} of chart){
    const b=tag('button',null,r===picked?'active':''),track=tag('span',null,'track'),bar=tag('span',null,'bar '+sign(x));
    const pct=50*x/largest;
    bar.style.width=Math.abs(pct)+'%';bar.style.left=(50+Math.min(pct,0))+'%';track.append(bar);
    b.title=title;b.append(tag('span',label),track,tag('strong',num(x,true),sign(x)));
    b.onclick=()=>{if(group!==g){$('variant').value=g.id;newVariant()}choose(r)};
    $('chart').append(b);
 }
}
function renderHead(){
 const tr=tag('tr');
 const names=isU?['Узел']:['Элемент',plate?'Точка':'Сеч.'];
 for(const label of names)tr.append(tag('th',label));
 keys.forEach((k,i)=>{
   const th=tag('th',null,k===key?'focus':''),b=tag('button',name(k));b.title='Показать '+name(k);
   b.disabled=!values.some(r=>r[base+i]!=null);
   b.onclick=()=>{$('component').value=k;newComponent()};
   th.append(b,tag('small',unit(k)));tr.append(th);
 });
 if(group.mode==='rsu')for(const title of ['Строка','Загружения','Группа','КРТ','СТ','КС'])tr.append(tag('th',title));
 $('head').replaceChildren(tr);
}
function renderRows(){
 const cnt=Math.ceil(subset.length/pageSize),tbody=$('dataRows');tbody.replaceChildren();
 page=Math.max(0,Math.min(page,cnt-1));
 for(const r of subset.slice(page*pageSize,(page+1)*pageSize)){
   const tr=tag('tr',null,'click'+(picked===r?' active':''));tr.tabIndex=0;
   r.forEach((v,i)=>{
      const isValue=i>=base&&i<base+keys.length;
      tr.append(tag('td',isValue?num(v,true):v,i===idx?'focus '+sign(v):''));
   });
   tr.onclick=()=>choose(r,false);
   tr.onkeydown=e=>{if(e.key==='Enter'||e.key===' '){e.preventDefault();choose(r,false)}};
   tbody.append(tr);
 }
 text('pager',cnt?'Страница '+(page+1)+' из '+cnt:'Нет данных для этих фильтров');
 $('prev').disabled=!page;$('next').disabled=page+1>=cnt;
}
function draw(){
 const w=canvas.clientWidth,h=canvas.clientHeight;if(!w||!h)return;
 const d=Math.min(3,window.devicePixelRatio||1);
 const width=Math.round(w*d),height=Math.round(h*d);
 if(canvas.width!==width||canvas.height!==height){canvas.width=width;canvas.height=height}
 ctx.setTransform(d,0,0,d,0,0);ctx.clearRect(0,0,w,h);
 const view=$('projection').value,az=+$('az').value*Math.PI/180,tilt=+$('tilt').value*Math.PI/180;
 const c=Math.cos(az),s=Math.sin(az),st=Math.sin(tilt),ct=Math.cos(tilt);
 function project(x,y,z){
    if(view==='XZ')return [x,-z,y];
    if(view==='YZ')return [y,-z,-x];
    if(view==='XY')return [x,-y,-z];
    const v=-s*x+c*y;
    return [c*x+s*y,-ct*z-st*v,ct*v-st*z];
 }
 const orig=new Map(),deltas=new Map(),bounds=[Infinity,-Infinity,Infinity,-Infinity];
 function add([x,y]){bounds[0]=Math.min(bounds[0],x);bounds[1]=Math.max(bounds[1],x);
    bounds[2]=Math.min(bounds[2],y);bounds[3]=Math.max(bounds[3],y)}
 let maxMove=0;
 for(const [id,x,y,z] of D.nodes){
    const p=project(x,y,z);orig.set(id,p);add(p);
    const r=disps.get(id);
    if(!r||!un.ratio||r.slice(1,4).some(v=>v==null))continue;
    const dx=r[1]*un.ratio,dy=r[2]*un.ratio,dz=r[3]*un.ratio;
    deltas.set(id,project(dx,dy,dz));maxMove=Math.max(maxMove,Math.hypot(dx,dy,dz));
 }
 const can=deltas.size===nodes.size,show=can&&$('deformed').checked;
 $('deformed').disabled=!can;$('scale').disabled=$('auto').disabled=!show;
 const span=view==='3D'?span3D:Math.max(bounds[1]-bounds[0],bounds[3]-bounds[2])||1;
 const auto=maxMove?+(0.075*span/maxMove).toPrecision(3):1;
 const manual=number('scale'),mult=manual>0&&manual<=1e100?manual:auto;
 $('scale').placeholder='Авто';
 const moved=new Map();
 if(show)for(const [id,p] of orig){const q=p.map((v,i)=>v+deltas.get(id)[i]*mult);add(q);moved.set(id,q)}
 const [ox,oy]=project(...pivot);
 // Вписываем один раз. При вращении меняется проекция, но не число пикселей на метр.
 const frame=camera.frame;
 const scale=show?(manual||'auto'):0;
 if(!frame||frame.w!==w||frame.h!==h||frame.group!==group||frame.scale!==scale){
   const bx=2*Math.max(ox-bounds[0],bounds[1]-ox),by=2*Math.max(oy-bounds[2],bounds[3]-oy);
   const fit=Math.min(Math.max(1,w-85-inset(w))/bx,Math.max(1,h-84)/by);
   camera.frame={w,h,group,scale,fit:Number.isFinite(fit)?fit:Math.min(w,h)/span3D};
 }
 const fit=camera.frame.fit*camera.zoom;
 function point(p){return [screenCenter(w)+(p[0]-ox)*fit+camera.x,h/2+(p[1]-oy)*fit+camera.y,p[2]]}
 const positions=show?moved:orig,anchor=drag?.anchor;
 if(anchor){
   const [x,y]=point(positions.get(anchor.id));
   camera.x+=anchor.x-x;camera.y+=anchor.y-y;
 }
 screens=new Map();for(const [id,p] of positions)screens.set(id,point(p));
 const byDepth=[...D.bars].sort((a,b)=>screens.get(b[2])[2]+screens.get(b[3])[2]-screens.get(a[2])[2]-screens.get(a[3])[2]);
 function line(a,b,color,width){ctx.beginPath();ctx.moveTo(a[0],a[1]);ctx.lineTo(b[0],b[1]);ctx.strokeStyle=color;ctx.lineWidth=width;ctx.stroke()}
 function dot(p,r,color,outline){
    ctx.beginPath();ctx.arc(p[0],p[1],r,0,Math.PI*2);ctx.fillStyle=color;ctx.fill();
    if(outline){ctx.strokeStyle=outline;ctx.lineWidth=1.6;ctx.stroke()}
 }
 function shade(id){
    if(!colored.has(id))return '#cad4dd';
    const v=colored.get(id);
    if(v===0)return '#71869b';
    return v>0?'rgba(0,115,106,'+(.5+.5*Math.abs(v)/maxAbs)+')':'rgba(185,65,28,'+(.5+.5*Math.abs(v)/maxAbs)+')';
 }
 function label(x,y,t,col){
    ctx.textAlign='center';ctx.textBaseline='middle';ctx.font='600 12px Segoe UI, sans-serif';
    ctx.strokeStyle='#fbfcfe';ctx.lineWidth=4;ctx.strokeText(t,x,y);ctx.fillStyle=col;ctx.fillText(t,x,y);
 }
 ctx.lineCap='round';
 const thin=D.bars.length>500&&camera.zoom<2,selected=picked&&picked[0],marked=$('labels').checked;
 regions=[];
 if(plate){
   const outline=(points,color,width,fill)=>{
     ctx.beginPath();for(const [x,y] of points)ctx.lineTo(x,y);ctx.closePath();
     if(fill){ctx.fillStyle=fill;ctx.fill()}
     if(width){ctx.strokeStyle=color;ctx.lineWidth=width;ctx.stroke()}
   };
   const mosaic=(points,id)=>{
     const v=colored.get(id);
     const alpha=maxAbs?Math.abs(v)/maxAbs:0;
     ctx.globalAlpha=v==null?1:v===0?.85:.22+.78*Math.sqrt(alpha);
     outline(points,'',0,v==null?'#f0f3f6':v===0?'#d7e1eb':v>0?'#00756a':'#c44c2d');
     ctx.globalAlpha=1;
     regions.push([id,points]);
   };
   let selection;
   const projected=cells.map(([id,ids])=>{
      const pts=ids.map(k=>screens.get(k));return [id,ids,pts,mean(pts)]
   }).sort((a,b)=>b[3][2]-a[3][2]);
   for(const [id,ids,pts,center] of projected){
     if(isU){
       for(let i=0;i<4;i++)mosaic([pts[i],mean([pts[i],pts[(i+1)%4]]),center,mean([pts[i],pts[(i+3)%4]])],ids[i]);
     }else{
       mosaic(pts,id);
       if(id===selected)selection=pts;
     }
     outline(pts,'#4e6378',thin?.65:1.2);
   }
   if(show&&view!=='XY'){
     ctx.setLineDash([5,4]);
     for(const [,ids] of cells)outline(ids.map(k=>point(orig.get(k))),'#70859c',1);
     ctx.setLineDash([]);
   }
   if(selection){outline(selection,'white',5);outline(selection,'#1460bf',3)}
   if(isU){
     for(const [id,p] of screens){
       if(D.fixed[id]){
         ctx.fillStyle='#fff';ctx.fillRect(p[0]-6,p[1]-6,12,12);
         ctx.strokeStyle='#40586a';ctx.lineWidth=1.5;ctx.strokeRect(p[0]-6,p[1]-6,12,12);
       }
       if(id===selected)dot(p,9,'#1460bf');
       dot(p,thin?2:4,shade(id),'white');
       if(marked||id===selected)label(p[0]+10,p[1]-11,id,id===selected?'#114da0':'#29465f');
     }
   }else{
     for(const [id,,,p] of projected){
       if(marked||id===selected)label(p[0],p[1],id,id===selected?'#114da0':'#29465f');
     }
   }
 }else{
 if(show){
    ctx.setLineDash([6,5]);
    for(const [,type,a,b] of byDepth)line(point(orig.get(a)),point(orig.get(b)),'#7c8fa6',1.8);
    ctx.setLineDash([]);
 }
 screenBars=[];

 for(const [id,type,a,b] of byDepth){
    const p=screens.get(a),q=screens.get(b);
    screenBars.push([id,p,q]);
    line(p,q,isU?'#617993':shade(id),thin?1.7:isU?3:5);
 }
   if(!isU&&selected){
    const [,t,a,b]=bars.get(selected),p=screens.get(a),q=screens.get(b);
    line(p,q,'#1460bf',10);line(p,q,'white',7);line(p,q,shade(selected),4.5);
 }
 for(const [k,ends] of Object.entries(D.releases)){
   const [,t,a,b]=bars.get(+k),p=screens.get(a),q=screens.get(b);
   const length=Math.hypot(p[0]-q[0],p[1]-q[1]);
   if(length<20)continue;
   for(const end of ends){
     const t=Math.min(.25,14/length),f=end===1?t:1-t;
     dot([p[0]+(q[0]-p[0])*f,p[1]+(q[1]-p[1])*f],4.6,'#fff','#152d46');
   }
 }
 const ordered=[...screens].sort((a,b)=>b[1][2]-a[1][2]);
 for(const [id,p] of ordered){
    if(D.fixed[id]){
       ctx.fillStyle='#fbfcfe';ctx.fillRect(p[0]-7,p[1]-7,14,14);
       ctx.strokeStyle='#40586a';ctx.lineWidth=1.8;ctx.strokeRect(p[0]-7,p[1]-7,14,14);
    }
    dot(p,thin?2:isU?5:3,isU?shade(id):'#425d75',thin?null:'#fff');
 }
 if(isU&&selected){
    const p=screens.get(selected);dot(p,10,'#1460bf');dot(p,6,shade(selected),'white');
 }
 if(isU){
    for(const [id,p] of ordered)if(marked||id===selected)label(p[0]+11,p[1]-14,id,id===selected?'#114da0':'#29465f');
 }else{
    for(const [id,p,q] of screenBars)if(marked||id===selected)label((p[0]+q[0])/2+7,(p[1]+q[1])/2-11,id,id===selected?'#114da0':'#29465f');
 }
 }
 if(anchor){
   ctx.fillStyle='#141b20';ctx.fillRect(anchor.x-4,anchor.y-4,8,8);
   ctx.strokeStyle='#fff';ctx.lineWidth=1;ctx.strokeRect(anchor.x-4,anchor.y-4,8,8);
 }
 const origin=[42,h-41];
 for(const [axis,x,y,z,color] of [['X',1,0,0,'#ac4528'],['Y',0,1,0,'#007366'],['Z',0,0,1,'#305db2']]){
    const [dx,dy]=project(x,y,z);if(Math.hypot(dx,dy)<.1)continue;
    line(origin,[origin[0]+22*dx,origin[1]+22*dy],color,2);
    label(origin[0]+33*dx,origin[1]+33*dy,axis,color);
 }
 text('legend',(isU?'Цвет узла · ':plate?'Цвет пластины · ':'Цвет стержня · ')+name(key));
 if(plate){
   const desc=isU?'Цвет четверти ячейки соответствует ближайшему узлу. ':'Цвет ячейки соответствует её центру C. ';
   text('explain',desc+(show?'Перемещения ×'+num(mult)+'. ':'Исходная сетка. ')+
       (view==='XY'?'Для показа смещений по Z выберите 3D.':show?'Пунктиром показана исходная сетка.':''));
 }else text('explain',show?'Перемещения ×'+num(mult)+'. Пунктиром показана исходная геометрия. Прямые соединяют смещённые узлы и не описывают изгиб между ними.':
   !can?'Исходная геометрия. Для смещённой схемы нужны полные X, Y, Z и известные единицы перемещений и координат.':'Исходная геометрия без смещений.');
}
function nearestNode(x,y,available){
 let best,dist=14;
 for(const [id,p] of screens){
   const n=Math.hypot(x-p[0],y-p[1]);
   if(n<=dist&&(!available||available.has(id))){best={id,x:p[0],y:p[1]};dist=n}
 }
 return best;
}
function hit(x,y){
 let id,dist=14;
 if(plate){
   for(const [k,poly] of regions){
     if(!allById.has(k))continue;
     let inside=false;
     for(let i=0,j=poly.length-1;i<poly.length;j=i++){
       const [a,b]=poly[i],[c,d]=poly[j];
       if((b>y)!==(d>y)&&x<(c-a)*(y-b)/(d-b)+a)inside=!inside;
     }
     if(inside)id=k;
   }
 }
 if(isU){
   id=nearestNode(x,y,allById)?.id??id;
 }else if(!plate){
   for(const [k,p,q] of screenBars){
     const dx=q[0]-p[0],dy=q[1]-p[1];
     const t=Math.max(0,Math.min(1,((x-p[0])*dx+(y-p[1])*dy)/(dx*dx+dy*dy||1)));
     const n=Math.hypot(x-p[0]-t*dx,y-p[1]-t*dy);
     if(n<=dist&&allById.has(k)){id=k;dist=n}
   }
 }
 if(id){
   const rows=subset.filter(r=>r[0]===id);
   const options=rows.length?rows:allById.get(id);
   choose(options.reduce((a,b)=>Math.abs(at(b)??0)>Math.abs(at(a)??0)?b:a));
 }
}
const projection=$('projection'),azimuth=$('az'),elevation=$('tilt');
const presets={XZ:[0,0],YZ:[90,0],XY:[0,90]};
const angles=()=>[+azimuth.value,+elevation.value];
let orbit=angles();
function orient(az,tilt){
 azimuth.value=az;elevation.value=tilt;
}
function rotate(){
 projection.value='3D';orbit=angles();draw();
}
function home(){camera={zoom:1,x:0,y:0};draw()}
function zoom(factor,x=0,y=0){
 const z=Math.min(80,Math.max(.25,camera.zoom*factor)),t=z/camera.zoom;
 camera.x=x+(camera.x-x)*t;camera.y=y+(camera.y-y)*t;camera.zoom=z;
 draw();
}
let drag=null,middleClick=null;
// Отключаем меню и автопрокрутку браузера только внутри схемы.
canvas.oncontextmenu=canvas.onauxclick=e=>e.preventDefault();
canvas.onmousedown=e=>{if(e.button!==0)e.preventDefault()};
canvas.onpointerdown=e=>{
 if(drag||e.button<0||e.button>2)return;
 if(e.button!==0)e.preventDefault();
 canvas.setPointerCapture(e.pointerId);
 const action=e.button===2&&!e.shiftKey?(e.ctrlKey?'zoom':'orbit'):'pan';
 const [az,tilt]=angles();
 const anchor=action==='orbit'&&e.altKey?nearestNode(e.offsetX,e.offsetY):null;
 drag={id:e.pointerId,button:e.button,action,anchor,x:e.clientX,y:e.clientY,az,tilt,
       left:camera.x,top:camera.y,zoom:camera.zoom,moved:false};
 if(anchor)draw();
};
canvas.onpointermove=e=>{
 if(!drag||drag.id!==e.pointerId)return;
 const dx=e.clientX-drag.x,dy=e.clientY-drag.y;
 if(!drag.moved&&Math.hypot(dx,dy)<3)return;
 drag.moved=true;middleClick=null;
 if(drag.action==='orbit'){
   const az=drag.az-dx*.4;
   orient(az-360*Math.floor((az+180)/360),Math.max(-90,Math.min(90,drag.tilt+dy*.4)));
   rotate();
 }else if(drag.action==='zoom'){
   const box=canvas.getBoundingClientRect();
   zoom(drag.zoom/camera.zoom*Math.exp(-dy*.01),drag.x-box.left-screenCenter(box.width),drag.y-box.top-box.height/2);
 }else{
   camera.x=drag.left+dx;camera.y=drag.top+dy;draw();
 }
};
function stopDrag(){
 const anchored=drag?.anchor;drag=null;
 if(anchored)draw();
}
canvas.onpointercancel=canvas.onlostpointercapture=e=>{
 if(drag?.id===e.pointerId)stopDrag();
};
canvas.onpointerup=e=>{
 if(!drag||drag.id!==e.pointerId)return;
 const {button,moved}=drag;stopDrag();
 if(moved||button!==e.button)return;
 const x=e.clientX,y=e.clientY;
 if(button===1){
   if(middleClick&&e.timeStamp-middleClick.time<500&&Math.hypot(x-middleClick.x,y-middleClick.y)<5){
     middleClick=null;home();
   }else middleClick={x,y,time:e.timeStamp};
 }else{
   middleClick=null;
   if(button===0){
     const box=canvas.getBoundingClientRect();
     hit(x-box.left,y-box.top);
   }
 }
};
canvas.onwheel=e=>{
 e.preventDefault();
 if(!e.deltaY||drag)return;
 const step=e.shiftKey?1.05:1.2;
 zoom(e.deltaY<0?step:1/step,e.offsetX-screenCenter(canvas.clientWidth),e.offsetY-canvas.clientHeight/2);
};
$('plus').onclick=()=>zoom(1.3);$('minus').onclick=()=>zoom(1/1.3);
$('home').onclick=home;
if(plate)options('projection',[['XY','XY'],['3D','3D']]);
projection.value=D.label===5?'3D':plate?'XY':'XZ';
orient(...(presets[projection.value]||orbit));
projection.onchange=()=>{orient(...(presets[projection.value]||orbit));home()};
azimuth.oninput=elevation.oninput=rotate;
$('labels').checked=D.nodes.length<=80;
for(const id of ['scale','deformed','labels'])$(id).oninput=draw;
$('auto').onclick=()=>{$('scale').value='';$('deformed').checked=true;draw()};
$('mode').onchange=newMode;$('variant').onchange=newVariant;$('kind').onchange=newKind;
$('component').onchange=newComponent;
for(const id of ['find','sec','threshold','sign','order','rsuGroup'])$(id).oninput=filter;
$('reset').onclick=()=>{resetFilters();filter()};
$('isolate').onclick=()=>{if(picked){const n=picked[0];resetFilters();$('find').value=n;filter()}};
for(const [id,delta] of [['prev',-1],['next',1]])$(id).onclick=()=>{page+=delta;renderRows();$('rows').scrollTop=0};
text('title',D.title);document.title=D.title+' · ЛИРА-САПР 2024';
text('meta','Схема '+D.label+'  /  Узлы '+nodes.size+(plate?'  /  Пластины ':'  /  Стержни ')+bars.size+'  /  Загружения '+D.groups.filter(g=>g.mode==='case').length);
if(D.warnings.length){$('warn').hidden=false;text('warn',D.warnings.join(' '))}
text('unitNote','Координаты — '+un.g+', линейные перемещения — '+un.d+(plate?', Qx и Qy — '+un.pq+', моменты пластин — '+un.pm:', силы — '+un.f+', моменты — '+un.m)+'. Единицы по model.json на момент выгрузки.');
text('check',D.check?'Проверка из check.json — '+D.check.status+'. Расхождения РСН / РСУ — '+num(D.check.delta)+' / '+num(D.check.deltaRsu)+'.':'Файл check.json отсутствует.');
options('mode',Object.entries(modes).filter(([k])=>D.groups.some(g=>g.mode===k)));
$('hingeLegend').hidden=!Object.keys(D.releases).length;
setupLoads();newMode();new ResizeObserver(draw).observe(canvas);
