import assert from 'node:assert/strict';
import {test} from 'node:test';
import {createMetadataCache} from '../../assets/dist/cache.mjs';
import {createWorkspace} from '../../assets/dist/workspace.mjs';
import {createCommandMenu} from '../../assets/dist/command-menu.mjs';
import {renderMetadata,renderBreadcrumbs} from '../../assets/dist/presentation.mjs';
import {createTabs} from '../../assets/dist/tabs.mjs';
class Node {
 constructor(doc,tag='div'){this.ownerDocument=doc;this.tagName=tag;this.attrs={};this.listeners=new Map();this.children=[];this.value='';this.open=false;this.hidden=false;this.id='';}
 setAttribute(k,v){this.attrs[k]=String(v);if(k==='id')this.id=String(v);}
 getAttribute(k){return this.attrs[k]??null;}
 removeAttribute(k){delete this.attrs[k];}
 addEventListener(k,f){if(!this.listeners.has(k))this.listeners.set(k,new Set());this.listeners.get(k).add(f);}
 removeEventListener(k,f){this.listeners.get(k)?.delete(f);}
 emit(k,event={}){const e={key:'',defaultPrevented:false,preventDefault(){this.defaultPrevented=true;},...event};for(const f of [...(this.listeners.get(k)||[])])f(e);}
 append(...nodes){for(const node of nodes)node.parentNode=this;this.children.push(...nodes);}
 replaceChildren(...nodes){this.children=[];this.append(...nodes);}
 closest(selector){const key=selector.slice(1,-1);return this.getAttribute(key)!==null?this:this.parentNode?.closest(selector)||null;}
 focus(){this.ownerDocument.activeElement=this;}
 showModal(){this.open=true;}
 close(){this.open=false;}
 scrollIntoView(){}
 querySelector(s){return this.querySelectorAll(s)[0]||null;}
 querySelectorAll(s){const all=this.children.flatMap(n=>[n,...n.querySelectorAll('*')]);if(s==='*')return all;if(s.startsWith('#'))return all.filter(n=>n.id===s.slice(1));const match=s.match(/^\[([^=\]]+)(?:=([^\]]+))?\]$/);if(!match)return [];return all.filter(n=>match[2]?n.getAttribute(match[1])===match[2]:n.getAttribute(match[1])!==null);}
}
function document(){const doc=new Node(null,'document');doc.ownerDocument=doc;doc.activeElement=null;doc.createElement=tag=>new Node(doc,tag);return doc;}
function storage(){const map=new Map();return {getItem:k=>map.get(k)??null,setItem:(k,v)=>map.set(k,v),removeItem:k=>map.delete(k),map};}
test('metadata cache validates schema, version and freshness without storing bodies itself',()=>{
 const localStorage=storage();let now=1000;
 const options={window:{localStorage},key:'test:one',version:1,maxAge:100,now:()=>now,validate:v=>Array.isArray(v?.notes)};
 const cache=createMetadataCache(options);assert.ok(!cache.read());assert.strictEqual(cache.write({bad:true}),false);
 assert.strictEqual(cache.write({notes:[]}),true);assert.deepStrictEqual(cache.read(),{value:{notes:[]},saved:1000,stale:false});
 now=1101;assert.strictEqual(cache.read().stale,true);assert.ok(!createMetadataCache({...options,version:2}).read());
 localStorage.setItem('test:one',JSON.stringify({version:1,saved:now+1,value:{notes:[]}}));assert.ok(!cache.read());localStorage.setItem('test:one',JSON.stringify({version:1,saved:-1,value:{notes:[]}}));assert.ok(!cache.read());localStorage.setItem('test:one','not json');assert.ok(!cache.read());assert.strictEqual(cache.clear(),true);
 const bad=createMetadataCache({...options,window:{get localStorage(){throw Error('unavailable')}}});assert.ok(!bad.read());assert.strictEqual(bad.write({notes:[]}),false);assert.strictEqual(bad.clear(),false);
});
test('workspace distinguishes media defaults, explicit preferences and navigation causes',()=>{
 const doc=document(),root=new Node(doc),button=new Node(doc),target=new Node(doc);const media=new Node(doc);media.matches=false;
 const localStorage=storage(),workspace=createWorkspace({window:{localStorage,matchMedia:()=>media},root,panes:[{name:'left',button,attribute:'data-left',storageKey:'pane:left'}]});
 assert.strictEqual(root.getAttribute('data-left'),'false');media.matches=true;media.emit('change',{matches:true});assert.strictEqual(root.getAttribute('data-left'),'true');
 button.emit('click');assert.strictEqual(button.getAttribute('aria-expanded'),'true');assert.strictEqual(localStorage.getItem('pane:left'),'false');
 workspace.afterNavigate('refresh',target);assert.strictEqual(root.getAttribute('data-left'),'false');assert.strictEqual(doc.activeElement,null);
 workspace.afterNavigate('selection',target);assert.strictEqual(root.getAttribute('data-left'),'true');assert.strictEqual(doc.activeElement,target);assert.strictEqual(localStorage.getItem('pane:left'),'false');
 workspace.setCollapsed('left',false);media.emit('change',{matches:true});assert.strictEqual(root.getAttribute('data-left'),'false');workspace.destroy();button.emit('click');assert.strictEqual(root.getAttribute('data-left'),'false');
});
test('command menu owns keyboard selection, active descendant, focus and cleanup',()=>{
 const doc=document(),dialog=new Node(doc),input=new Node(doc,'input'),results=new Node(doc),trigger=new Node(doc,'button'),closeButton=new Node(doc,'button');results.id='search-results';let selected;const heading=new Node(doc,'h1');
 const records=[{title:'Alpha'},{title:'Beta'}];const menu=createCommandMenu({document:doc,dialog,input,results,trigger,closeButton,items:()=>records,search:(r,q)=>r.title.toLowerCase().includes(q),renderItem:r=>{const n=new Node(doc,'button');n.textContent=r.title;return n;},onSelect:r=>{selected=r;heading.focus();}});
 trigger.focus();doc.emit('keydown',{ctrlKey:true,key:'k'});assert.strictEqual(dialog.open,true);assert.strictEqual(doc.activeElement,input);assert.strictEqual(input.getAttribute('aria-expanded'),'true');
 input.emit('keydown',{key:'ArrowDown'});assert.strictEqual(input.getAttribute('aria-activedescendant'),'search-results-option-1');input.emit('keydown',{key:'Enter'});assert.strictEqual(selected,records[1]);assert.strictEqual(dialog.open,false);assert.strictEqual(doc.activeElement,heading);
 menu.open();input.value='missing';input.emit('input');assert.strictEqual(input.getAttribute('aria-activedescendant'),null);assert.strictEqual(results.children[0].textContent,'No matching items.');dialog.emit('cancel');assert.strictEqual(dialog.open,false);
 menu.destroy();trigger.emit('click');assert.strictEqual(dialog.open,false);
});
test('presentation renders semantic text fields and modifier-safe breadcrumbs',()=>{
 const doc=document();const metadata=renderMetadata(doc,[['title','<not html>'],['empty','—']],{className:'meta',summary:'Fields',open:false});assert.strictEqual(metadata.open,false);assert.strictEqual(metadata.children[1].children[1].textContent,'<not html>');const scalar=renderMetadata(doc,[['zero',0],['false',false],['null',null],['missing',undefined]]);assert.deepStrictEqual(scalar.children[1].children.filter((_,i)=>i%2).map(n=>n.textContent),['0','false','null','—']);
 let navigations=0;const nav=renderBreadcrumbs(doc,[{label:'Library',href:'/notes',onActivate:()=>navigations++},{label:'Current',current:true}],{label:'Ancestors'});
 assert.strictEqual(nav.getAttribute('aria-label'),'Ancestors');assert.strictEqual(nav.children[2].getAttribute('aria-current'),'page');nav.children[0].emit('click',{altKey:true});assert.strictEqual(navigations,0);nav.children[0].emit('click');assert.strictEqual(navigations,1);
});
test('tabs stays scoped and supports CSS-driven persistent reading panels',()=>{
 const doc=document(),root=new Node(doc),a=new Node(doc),b=new Node(doc),pa=new Node(doc),pb=new Node(doc);a.setAttribute('data-webx-tab','one');b.setAttribute('data-webx-tab','two');pa.setAttribute('data-webx-panel','one');pb.setAttribute('data-webx-panel','two');root.append(a,b,pa,pb);let last;
 const tabs=createTabs({root,onActivate:id=>last=id});a.emit('click');assert.strictEqual(last,'one');assert.strictEqual(pa.hidden,false);assert.strictEqual(pb.hidden,true);tabs.activate('two');assert.strictEqual(a.getAttribute('aria-current'),null);assert.strictEqual(b.getAttribute('aria-current'),'page');tabs.destroy();a.emit('click');assert.strictEqual(last,'one');
 const persistent=createTabs({root,keepPanelsVisible:true});persistent.activate('one');assert.strictEqual(pb.hidden,false);persistent.destroy();
});

test('semantic roots infer child wiring and keep independent workspace state',()=>{
 const doc=document(),localStorage=storage(),media=new Node(doc);media.matches=false;doc.defaultView={localStorage,matchMedia:()=>media};
 const one=new Node(doc),two=new Node(doc);one.id='one';two.id='two';
 for(const root of [one,two]){const toggle=new Node(doc,'button');toggle.id=root.id+'-toggle-navigation';root.append(toggle);}
 const first=createWorkspace({root:one}),second=createWorkspace({root:two});one.children[0].emit('click');
 assert.strictEqual(one.getAttribute('data-navigation-collapsed'),'true');assert.strictEqual(two.getAttribute('data-navigation-collapsed'),'false');
 assert.strictEqual(localStorage.getItem('webx-workspace:one:navigation'),'true');assert.strictEqual(localStorage.getItem('webx-workspace:two:navigation'),null);first.destroy();second.destroy();
 const dialog=new Node(doc,'dialog');dialog.id='commands';const input=new Node(doc,'input'),results=new Node(doc),close=new Node(doc,'button');input.setAttribute('role','combobox');results.setAttribute('role','listbox');results.id='commands-results';close.id='commands-close';dialog.append(input,results,close);
 const menu=createCommandMenu({root:dialog,items:()=>[],search:()=>true,renderItem:()=>new Node(doc),onSelect(){}});menu.open();assert.strictEqual(dialog.open,true);close.emit('click');assert.strictEqual(dialog.open,false);menu.destroy();
});

test('zero-age cache and independent cache keys retain exact caller policy',()=>{
 const localStorage=storage();let now=500;const options={window:{localStorage},key:'first',maxAge:0,now:()=>now};
 const first=createMetadataCache(options),second=createMetadataCache({...options,key:'second'});
 first.write('one');second.write('two');assert.strictEqual(first.read().stale,false);now++;assert.strictEqual(first.read().stale,true);first.clear();assert.strictEqual(second.read().value,'two');
});
test('command menu updates preview inset on open, navigation, and empty state',()=>{
 const doc=document(),dialog=new Node(doc),input=new Node(doc,'input'),results=new Node(doc),preview=new Node(doc,'aside');results.id='cmd-results';preview.id='cmd-preview';
 let opened=0;const records=[{title:'One',detail:'First detail'},{title:'Two',detail:'Second detail'}];
 const menu=createCommandMenu({
  document:doc,dialog,input,results,preview,
  onOpen:()=>{opened++;},
  items:()=>records,
  search:(r,q)=>r.title.toLowerCase().includes(q),
  renderItem:r=>{const n=new Node(doc,'button');n.textContent=r.title;return n;},
  renderPreview:(r,el)=>{el.textContent=r?r.detail:'empty';},
  onSelect:()=>{}
 });
 menu.open();assert.strictEqual(opened,1);assert.strictEqual(preview.textContent,'First detail');
 input.emit('keydown',{key:'ArrowDown'});assert.strictEqual(preview.textContent,'Second detail');
 input.value='nope';input.emit('input');assert.strictEqual(preview.textContent,'empty');
 menu.destroy();
});

test('command menus respect shortcut ownership, IME and destruction',()=>{
 const doc=document();let selections=0;const make=(extra={})=>{const dialog=new Node(doc,'dialog'),input=new Node(doc,'input'),results=new Node(doc),trigger=new Node(doc,'button');results.id='results-'+Math.random();return {dialog,input,results,trigger,api:createCommandMenu({document:doc,dialog,input,results,trigger,items:()=>['one'],search:()=>true,renderItem:()=>new Node(doc,'button'),onSelect:()=>selections++,...extra})};};
 const one=make(),two=make();doc.emit('keydown',{ctrlKey:true,key:'k',isComposing:true});assert.strictEqual(one.dialog.open,false);
 doc.emit('keydown',{ctrlKey:true,key:'k'});assert.strictEqual(one.dialog.open,true);assert.strictEqual(two.dialog.open,false);
 one.input.emit('keydown',{key:'Enter',isComposing:true});assert.strictEqual(selections,0);const oldOption=one.results.children[0];one.api.destroy();assert.deepStrictEqual(one.results.children,[]);oldOption.emit('click');assert.strictEqual(selections,0);two.api.destroy();
 const none=make({shortcut:false});doc.emit('keydown',{ctrlKey:true,key:'k'});assert.strictEqual(none.dialog.open,false);none.api.open();assert.strictEqual(none.dialog.open,true);none.api.destroy();
 const conditional=make({shouldHandleShortcut:()=>false});doc.emit('keydown',{ctrlKey:true,key:'k'});assert.strictEqual(conditional.dialog.open,false);conditional.api.destroy();
});
test('nested tab groups retain their own active panel and callbacks',()=>{
 const doc=document(),outer=new Node(doc),inner=new Node(doc),outerButton=new Node(doc),innerButton=new Node(doc),outerPanel=new Node(doc),innerPanel=new Node(doc);
 outerButton.setAttribute('data-webx-tab','outer');innerButton.setAttribute('data-webx-tab','inner');outerPanel.setAttribute('data-webx-panel','outer');innerPanel.setAttribute('data-webx-panel','inner');inner.append(innerButton,innerPanel);outer.append(outerButton,outerPanel,inner);let outerClicks=0,innerClicks=0;
 const a=createTabs({root:outer,onActivate:()=>outerClicks++}),b=createTabs({root:inner,onActivate:()=>innerClicks++});b.activate('inner');a.activate('outer');assert.strictEqual(innerPanel.hidden,false);assert.strictEqual(innerButton.getAttribute('aria-current'),'page');innerButton.emit('click');assert.strictEqual(outerClicks,0);assert.strictEqual(innerClicks,1);a.destroy();b.destroy();
});
