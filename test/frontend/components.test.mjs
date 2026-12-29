import {test,expect} from 'bun:test';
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
 const cache=createMetadataCache(options);expect(cache.read()).toBeFalsy();expect(cache.write({bad:true})).toBe(false);
 expect(cache.write({notes:[]})).toBe(true);expect(cache.read()).toEqual({value:{notes:[]},saved:1000,stale:false});
 now=1101;expect(cache.read().stale).toBe(true);expect(createMetadataCache({...options,version:2}).read()).toBeFalsy();
 localStorage.setItem('test:one',JSON.stringify({version:1,saved:now+1,value:{notes:[]}}));expect(cache.read()).toBeFalsy();localStorage.setItem('test:one',JSON.stringify({version:1,saved:-1,value:{notes:[]}}));expect(cache.read()).toBeFalsy();localStorage.setItem('test:one','not json');expect(cache.read()).toBeFalsy();expect(cache.clear()).toBe(true);
 const bad=createMetadataCache({...options,window:{get localStorage(){throw Error('unavailable')}}});expect(bad.read()).toBeFalsy();expect(bad.write({notes:[]})).toBe(false);expect(bad.clear()).toBe(false);
});
test('workspace distinguishes media defaults, explicit preferences and navigation causes',()=>{
 const doc=document(),root=new Node(doc),button=new Node(doc),target=new Node(doc);const media=new Node(doc);media.matches=false;
 const localStorage=storage(),workspace=createWorkspace({window:{localStorage,matchMedia:()=>media},root,panes:[{name:'left',button,attribute:'data-left',storageKey:'pane:left'}]});
 expect(root.getAttribute('data-left')).toBe('false');media.matches=true;media.emit('change',{matches:true});expect(root.getAttribute('data-left')).toBe('true');
 button.emit('click');expect(button.getAttribute('aria-expanded')).toBe('true');expect(localStorage.getItem('pane:left')).toBe('false');
 workspace.afterNavigate('refresh',target);expect(root.getAttribute('data-left')).toBe('false');expect(doc.activeElement).toBe(null);
 workspace.afterNavigate('selection',target);expect(root.getAttribute('data-left')).toBe('true');expect(doc.activeElement).toBe(target);expect(localStorage.getItem('pane:left')).toBe('false');
 workspace.setCollapsed('left',false);media.emit('change',{matches:true});expect(root.getAttribute('data-left')).toBe('false');workspace.destroy();button.emit('click');expect(root.getAttribute('data-left')).toBe('false');
});
test('command menu owns keyboard selection, active descendant, focus and cleanup',()=>{
 const doc=document(),dialog=new Node(doc),input=new Node(doc,'input'),results=new Node(doc),trigger=new Node(doc,'button'),closeButton=new Node(doc,'button');results.id='search-results';let selected;const heading=new Node(doc,'h1');
 const records=[{title:'Alpha'},{title:'Beta'}];const menu=createCommandMenu({document:doc,dialog,input,results,trigger,closeButton,items:()=>records,search:(r,q)=>r.title.toLowerCase().includes(q),renderItem:r=>{const n=new Node(doc,'button');n.textContent=r.title;return n;},onSelect:r=>{selected=r;heading.focus();}});
 trigger.focus();doc.emit('keydown',{ctrlKey:true,key:'k'});expect(dialog.open).toBe(true);expect(doc.activeElement).toBe(input);expect(input.getAttribute('aria-expanded')).toBe('true');
 input.emit('keydown',{key:'ArrowDown'});expect(input.getAttribute('aria-activedescendant')).toBe('search-results-option-1');input.emit('keydown',{key:'Enter'});expect(selected).toBe(records[1]);expect(dialog.open).toBe(false);expect(doc.activeElement).toBe(heading);
 menu.open();input.value='missing';input.emit('input');expect(input.getAttribute('aria-activedescendant')).toBe(null);expect(results.children[0].textContent).toBe('No matching items.');dialog.emit('cancel');expect(dialog.open).toBe(false);
 menu.destroy();trigger.emit('click');expect(dialog.open).toBe(false);
});
test('presentation renders semantic text fields and modifier-safe breadcrumbs',()=>{
 const doc=document();const metadata=renderMetadata(doc,[['title','<not html>'],['empty','—']],{className:'meta',summary:'Fields',open:false});expect(metadata.open).toBe(false);expect(metadata.children[1].children[1].textContent).toBe('<not html>');const scalar=renderMetadata(doc,[['zero',0],['false',false],['null',null],['missing',undefined]]);expect(scalar.children[1].children.filter((_,i)=>i%2).map(n=>n.textContent)).toEqual(['0','false','null','—']);
 let navigations=0;const nav=renderBreadcrumbs(doc,[{label:'Library',href:'/notes',onActivate:()=>navigations++},{label:'Current',current:true}],{label:'Ancestors'});
 expect(nav.getAttribute('aria-label')).toBe('Ancestors');expect(nav.children[2].getAttribute('aria-current')).toBe('page');nav.children[0].emit('click',{altKey:true});expect(navigations).toBe(0);nav.children[0].emit('click');expect(navigations).toBe(1);
});
test('tabs stays scoped and supports CSS-driven persistent reading panels',()=>{
 const doc=document(),root=new Node(doc),a=new Node(doc),b=new Node(doc),pa=new Node(doc),pb=new Node(doc);a.setAttribute('data-webx-tab','one');b.setAttribute('data-webx-tab','two');pa.setAttribute('data-webx-panel','one');pb.setAttribute('data-webx-panel','two');root.append(a,b,pa,pb);let last;
 const tabs=createTabs({root,onActivate:id=>last=id});a.emit('click');expect(last).toBe('one');expect(pa.hidden).toBe(false);expect(pb.hidden).toBe(true);tabs.activate('two');expect(a.getAttribute('aria-current')).toBe(null);expect(b.getAttribute('aria-current')).toBe('page');tabs.destroy();a.emit('click');expect(last).toBe('one');
 const persistent=createTabs({root,keepPanelsVisible:true});persistent.activate('one');expect(pb.hidden).toBe(false);persistent.destroy();
});

test('semantic roots infer child wiring and keep independent workspace state',()=>{
 const doc=document(),localStorage=storage(),media=new Node(doc);media.matches=false;doc.defaultView={localStorage,matchMedia:()=>media};
 const one=new Node(doc),two=new Node(doc);one.id='one';two.id='two';
 for(const root of [one,two]){const toggle=new Node(doc,'button');toggle.id=root.id+'-toggle-navigation';root.append(toggle);}
 const first=createWorkspace({root:one}),second=createWorkspace({root:two});one.children[0].emit('click');
 expect(one.getAttribute('data-navigation-collapsed')).toBe('true');expect(two.getAttribute('data-navigation-collapsed')).toBe('false');
 expect(localStorage.getItem('webx-workspace:one:navigation')).toBe('true');expect(localStorage.getItem('webx-workspace:two:navigation')).toBe(null);first.destroy();second.destroy();
 const dialog=new Node(doc,'dialog');dialog.id='commands';const input=new Node(doc,'input'),results=new Node(doc),close=new Node(doc,'button');input.setAttribute('role','combobox');results.setAttribute('role','listbox');results.id='commands-results';close.id='commands-close';dialog.append(input,results,close);
 const menu=createCommandMenu({root:dialog,items:()=>[],search:()=>true,renderItem:()=>new Node(doc),onSelect(){}});menu.open();expect(dialog.open).toBe(true);close.emit('click');expect(dialog.open).toBe(false);menu.destroy();
});

test('zero-age cache and independent cache keys retain exact caller policy',()=>{
 const localStorage=storage();let now=500;const options={window:{localStorage},key:'first',maxAge:0,now:()=>now};
 const first=createMetadataCache(options),second=createMetadataCache({...options,key:'second'});
 first.write('one');second.write('two');expect(first.read().stale).toBe(false);now++;expect(first.read().stale).toBe(true);first.clear();expect(second.read().value).toBe('two');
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
 menu.open();expect(opened).toBe(1);expect(preview.textContent).toBe('First detail');
 input.emit('keydown',{key:'ArrowDown'});expect(preview.textContent).toBe('Second detail');
 input.value='nope';input.emit('input');expect(preview.textContent).toBe('empty');
 menu.destroy();
});

test('command menus respect shortcut ownership, IME and destruction',()=>{
 const doc=document();let selections=0;const make=(extra={})=>{const dialog=new Node(doc,'dialog'),input=new Node(doc,'input'),results=new Node(doc),trigger=new Node(doc,'button');results.id='results-'+Math.random();return {dialog,input,results,trigger,api:createCommandMenu({document:doc,dialog,input,results,trigger,items:()=>['one'],search:()=>true,renderItem:()=>new Node(doc,'button'),onSelect:()=>selections++,...extra})};};
 const one=make(),two=make();doc.emit('keydown',{ctrlKey:true,key:'k',isComposing:true});expect(one.dialog.open).toBe(false);
 doc.emit('keydown',{ctrlKey:true,key:'k'});expect(one.dialog.open).toBe(true);expect(two.dialog.open).toBe(false);
 one.input.emit('keydown',{key:'Enter',isComposing:true});expect(selections).toBe(0);const oldOption=one.results.children[0];one.api.destroy();expect(one.results.children).toEqual([]);oldOption.emit('click');expect(selections).toBe(0);two.api.destroy();
 const none=make({shortcut:false});doc.emit('keydown',{ctrlKey:true,key:'k'});expect(none.dialog.open).toBe(false);none.api.open();expect(none.dialog.open).toBe(true);none.api.destroy();
 const conditional=make({shouldHandleShortcut:()=>false});doc.emit('keydown',{ctrlKey:true,key:'k'});expect(conditional.dialog.open).toBe(false);conditional.api.destroy();
});
test('nested tab groups retain their own active panel and callbacks',()=>{
 const doc=document(),outer=new Node(doc),inner=new Node(doc),outerButton=new Node(doc),innerButton=new Node(doc),outerPanel=new Node(doc),innerPanel=new Node(doc);
 outerButton.setAttribute('data-webx-tab','outer');innerButton.setAttribute('data-webx-tab','inner');outerPanel.setAttribute('data-webx-panel','outer');innerPanel.setAttribute('data-webx-panel','inner');inner.append(innerButton,innerPanel);outer.append(outerButton,outerPanel,inner);let outerClicks=0,innerClicks=0;
 const a=createTabs({root:outer,onActivate:()=>outerClicks++}),b=createTabs({root:inner,onActivate:()=>innerClicks++});b.activate('inner');a.activate('outer');expect(innerPanel.hidden).toBe(false);expect(innerButton.getAttribute('aria-current')).toBe('page');innerButton.emit('click');expect(outerClicks).toBe(0);expect(innerClicks).toBe(1);a.destroy();b.destroy();
});
