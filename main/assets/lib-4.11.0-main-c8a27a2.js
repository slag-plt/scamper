const __vite__mapDeps=(i,m=__vite__mapDeps,d=(m.f||(m.f=["assets/fs-43.11.0-main-c8a27a2.js","assets/fs-42.11.0-main-c8a27a2.js","assets/opfs-writer-4.11.0-main-c8a27a2.js","assets/fs-4.11.0-main-c8a27a2.js","assets/preload-helper-4.11.0-main-c8a27a2.js","assets/policy-4.11.0-main-c8a27a2.js"])))=>i.map(i=>d[i]);
import{i as e,n as t,t as n}from"./rolldown-runtime-4.11.0-main-c8a27a2.js";import{$ as r,$a as i,$n as a,$r as o,$t as s,A as c,Aa as l,An as u,Ao as d,Ar as f,At as p,B as m,Ba as h,Bi as g,Bn as _,Br as v,Bt as y,C as b,Ca as x,Ci as ee,Cn as te,Co as S,Cr as ne,Ct as C,D as re,Da as ie,Dn as ae,Do as w,Dr as T,Dt as oe,E,Ea as D,Ei as se,En as ce,Eo as le,Er as ue,Et as O,F as de,Fa as fe,Fn as pe,Fo as me,Ft as he,G as ge,Ga as _e,Gn as ve,Gr as ye,Gt as be,H as xe,Ha as Se,Hn as Ce,Hr as we,Ht as Te,I as Ee,Ia as De,In as Oe,It as ke,J as Ae,Ja as je,Ji as Me,Jn as Ne,Jr as Pe,Jt as Fe,K as Ie,Ka as Le,Ki as Re,Kn as ze,Kr as Be,Kt as Ve,L as He,La as Ue,Ln as We,Lt as Ge,M as Ke,Ma as qe,Mn as Je,Mo as Ye,Mr as Xe,Mt as Ze,N as Qe,Na as $e,Nn as et,Nt as tt,O as nt,Oa as rt,On as it,Oo as at,Or as ot,Ot as st,P as ct,Pa as lt,Pi as ut,Pn as dt,Po as ft,Pr as k,Pt as pt,Q as mt,Qa as ht,Qn as gt,Qr as _t,Qt as vt,R as yt,Ra as bt,Rn as xt,Rr as St,Rt as Ct,S as wt,Si as Tt,Sn as Et,So as A,Sr as Dt,St as Ot,T as kt,Ta as At,Tn as jt,To as Mt,Tr as Nt,Tt as Pt,U as Ft,Ua as It,Ui as j,Un as Lt,Ut as Rt,V as zt,Va as Bt,Vi as Vt,Vn as Ht,Vt as Ut,W as Wt,Wa as Gt,Wn as Kt,Wt as qt,X as Jt,Xa as Yt,Xi as M,Xn as Xt,Xt as Zt,Y as Qt,Ya as $t,Yi as en,Yn as tn,Yr as nn,Yt as rn,Z as an,Za as on,Zi as sn,Zn as cn,Zt as ln,_i as un,_n as dn,_o as fn,_r as pn,_t as mn,aa as hn,ai as gn,an as _n,ao as vn,ar as yn,at as bn,b as xn,ba as Sn,bi as Cn,bn as wn,bo as N,br as Tn,bt as En,ci as P,cn as Dn,co as On,cr as kn,ct as An,d as jn,di as F,dn as Mn,dr as Nn,dt as Pn,ei as I,en as Fn,eo as In,er as Ln,et as Rn,f as zn,fi as L,fn as Bn,fo as Vn,fr as Hn,ft as Un,g as Wn,ga as Gn,gi as Kn,gn as qn,go as Jn,gr as Yn,gt as Xn,h as Zn,ha as Qn,hi as $n,hn as er,ho as tr,hr as nr,ht as rr,i as ir,ia as ar,ii as or,in as sr,io as cr,ir as lr,it as ur,j as dr,ja as fr,jn as pr,jt as mr,k as hr,ka as gr,ki as _r,kn as vr,ko as yr,kr as br,kt as xr,li as R,ln as Sr,lr as Cr,lt as wr,m as Tr,ma as Er,mi as Dr,mn as Or,mo as kr,mr as Ar,mt as jr,n as Mr,ni as Nr,nn as Pr,no as Fr,nr as Ir,nt as Lr,oi as Rr,on as zr,oo as Br,or as Vr,ot as Hr,p as Ur,pa as z,pi as B,pn as Wr,pr as Gr,pt as Kr,q as qr,qa as Jr,qi as Yr,qn as Xr,qr as Zr,qt as Qr,r as $r,ri as ei,rn as ti,ro as ni,rr as ri,rt as ii,s as ai,sa as oi,si,sn as ci,sr as li,st as ui,t as di,ta as fi,ti as pi,tn as mi,to as hi,tr as gi,tt as _i,ua as vi,ui as yi,un as bi,ur as xi,ut as Si,vi as Ci,vn as wi,vo as Ti,vr as Ei,vt as Di,w as Oi,wa as ki,wi as Ai,wn as ji,wr as Mi,wt as Ni,x as Pi,xa as Fi,xi as Ii,xn as Li,xo as Ri,xr as zi,xt as Bi,y as Vi,yi as Hi,yn as Ui,yo as V,yr as Wi,yt as Gi,z as Ki,za as qi,zn as Ji,zr as Yi,zt as Xi}from"./json-4.11.0-main-c8a27a2.js";import{h as Zi,s as Qi}from"./fs-4.11.0-main-c8a27a2.js";import{a as $i,c as ea,i as ta,n as na,r as ra,s as ia,t as aa}from"./dist-4.11.0-main-c8a27a2.js";import{t as oa}from"./preload-helper-4.11.0-main-c8a27a2.js";var sa=class extends Error{range;constructor(e,t){super(e),this.range=t}};function H(e,t){return new sa(e,t)}function ca(e){let t=e.split(`@`,2);return t.length===2&&t[0]===``&&/^\w/.test(t[1])}var la=new Map;function ua(e,t){for(;e.length>0;){let n=e.shift();if(n===void 0)throw new A(`Docstring.parseAllTags`,`Atomicity violation: doc lines changed while parsing?`);let{line:r,range:i}=n;if(!ca(r))throw H(`Expected only tags at the end of docstring, but encountered a non-tag: ${r}`,i);let[a,...o]=r.split(` `);t.push(fa(a,o.join(` `),i))}}function da(e,t){la.set(e,t)}function fa(e,t,n){let r=la.get(e);if(r===void 0)throw H(`Unknown doc tag: ${e}`,n);return r(t,n)}function pa(e){return Array.isArray(e.contents)&&e.contents.every(e=>typeof e==`string`)}da(`@category`,(e,t)=>{let n=e.split(`,`).map(e=>e.trim()).filter(e=>e.length>0);if(n.length===0)throw H(`Error in @category tag: expected at least one category`,t);return{tag:`@category`,contents:n,range:t}});function ma(e){return e.signature.function.head.name}function ha(e){return e.tags.filter(pa).flatMap(e=>e.contents)}function ga(e){return ye(e)}function _a(e){let t=e.tag===`id`?e.name:e.head.name;return t.endsWith(`?`)?t.slice(0,-1):t}function va(e){let t=ma(e),n=ga(e.signature.predicate);if(e.signature.isConstant)return`${t}: ${n}`;if(e.params.length===0&&e.optParams.length===0&&!e.restParam)return`(${t}) -> ${n}`;let r=[...e.params.map(e=>e.name),...e.optParams.map(e=>`[${e.name}]`),...e.restParam?[`& ${e.restParam.name}`]:[]].join(` `),i=e=>`  ${e.name}: ${ga(e.predicate)}${e.description?`\n    ${e.description}`:``}`;return`(${t} ${r}) -> ${n}\n${[...e.params.map(i),...e.optParams.map(i),...e.restParam?[i(e.restParam)]:[]].join(`
`)}`}var ya=(e,t)=>{let n=t.loadModule(e.name,e.kind,e.alias);return n.tag===`trace`&&t.advanceStmt(),n},ba=(e,t)=>(t.addExports(e.names,e.range),t.advanceStmt(),U),xa=(e,t)=>{if(!t.isProcessingBlk)return t.beginProcessingBlk(e.expr),U;if(t.hasFramesRemaining())return t.stepFrame();if(z(t.lastResult)&&(t.lastResult.name===void 0||t.lastResult.name===`##anonymous##`)){t.lastResult.name=e.name;let n=t.lastResult.contractTarget;z(n)&&(n.name===void 0||n.name===`##anonymous##`)&&(n.name=e.name)}let n=t.lastResult;return t.topLevelEnv=t.topLevelEnv.extendWithTopLevel([e.name,n]),t.advanceStmt(),Er(n)?U:no},Sa=(e,t)=>t.isProcessingBlk?t.hasFramesRemaining()?t.stepFrame():(t.advanceStmt(),to):(t.beginProcessingBlk(e.expr),U),Ca=(e,t)=>t.isProcessingBlk?t.hasFramesRemaining()?t.stepFrame():(t.advanceStmt(),U):(t.beginProcessingBlk(e.expr),U),wa=class{name;env;values;cursors;lastCursor;opIdx=0;callRange;call;caller;origin;home;hidden;modName;probed;constructor(e,t,n,r=d,i=`user`,a,o){this.name=e,this.env=t,this.values=[],this.cursors=[],this.pushBlk(n),this.callRange=r,this.origin=i,this.home=a,this.modName=o,this.hidden=i!==`user`}isFinished(){return this.cursors.length===0}canTailCall(){return this.cursors.every(e=>{for(let t=e.pc;t<e.blk.length;t++)if(e.blk[t].tag!==`pop-scope`)return!1;return!0})}pushBlk(e){e.length>0&&this.cursors.push({blk:e,pc:0,idx:0})}popInstr(){let e=this.cursors.at(-1);if(e===void 0)throw new A(`Frame.popInstr`,`Attempted to pop operation off frame ${this.name} when none remain`);let t=e.blk[e.pc];return this.opIdx=e.idx,this.lastCursor=e,e.pc++,e.idx=0,e.pc===e.blk.length&&this.cursors.pop(),t}reenter(e){let t=this.lastCursor;if(t===void 0)throw new A(`Frame.reenter`,`no op has been popped to reenter`);t.pc===t.blk.length&&this.cursors.push(t),t.pc--,t.idx=e}remainingOps(){let e=[];for(let t of this.cursors){for(let n=t.blk.length-1;n>t.pc;n--)e.push(t.blk[n]);e.push(Ta(t.blk[t.pc],t.idx))}return e}};function Ta(e,t){if(t===0)return e;switch(e.tag){case`let`:return qi(e.bindings,e.body,e.range,t,e.provenance);case`match`:return Bt(e.branches,e.range,t);default:throw new A(`Frame.remainingOps`,`a ${e.tag} op has no cursor`)}}var Ea=60,Da=200;function Oa(e){if(!z(e)&&!Qn(e))return M.renderUpTo(Ea,e);if(e.name&&!e.name.startsWith(`##`))return e.name;if(!z(e))return;let t=e.restParam===void 0?[]:[`&`,e.restParam];return`(lambda (${[...e.params,...t].join(` `)}) ...)`}function ka({fn:e,args:t}){let n=Oa(e),r=n===`error`&&(!z(e)||e.origin===`builtin`)&&t.length===1&&typeof t[0]==`string`;if(n===void 0||r)return;let i=`(${[n,...t.map(e=>Oa(e)??`...`)].join(` `)})`;return i.length>Da?`${i.slice(0,Da)}…`:i}function Aa(e,t,n){if(e instanceof Mt)e.call??=n;else if(e instanceof S&&e.calls===void 0){let r=(t.origin===`builtin`?[t.call,t.caller]:[n,t.call]).map(e=>e&&ka(e)).filter(e=>e!==void 0);r.length>0&&(e.calls=`in ${r.join(`, called in `)}`)}}function ja(e,t){if(typeof e==`string`){let n=t(e);return n===void 0?void 0:e=>{let t=n(e);if(typeof t!=`boolean`)throw TypeError(`not a boolean`);return t}}if(`or`in e){let n=e.or.map(e=>ja(e,t));return n.every(e=>e!==void 0)?e=>n.some(t=>t(e)):void 0}let n=ja(e.listOf,t);if(n!==void 0)return e=>{if(!Gn(e))return!1;for(let t=e;t!==null;t=t.tail)if(!n(t.head))return!1;return!0}}function Ma(e,t){let n=e.params.map(e=>ja(e,t)),r=e.optParams.map(e=>ja(e,t)),i=e.restParam===void 0?void 0:ja(e.restParam,t);if(!n.every(e=>e!==void 0)||!r.every(e=>e!==void 0)||e.restParam!==void 0&&i===void 0)return;let a=n.length,o=a+r.length;return e=>{if(!(e.length<a||i===void 0&&e.length>o)){try{for(let t=0;t<e.length;t++){let s=e[t];if(!(t<a?n[t](s):t<o?s===void 0||r[t-a](s):i(s)))return}}catch{return}return e.length>=o?e:[...e,...Array(o-e.length).fill(void 0)]}}}function Na(e,t){let n=e.lookup(t);if(!n.found||n.slot===tr||n.local)return;let r=z(n.slot)&&n.slot.contractTarget!==void 0?n.slot.contractTarget:n.slot;return Qn(r)?r:void 0}var Pa=(e,t)=>(t.values.push(e.value),W),Fa=(e,t)=>{let n=t.env,{depth:r,index:i}=e,a,o;if(r===void 0||i===void 0){let t=n.lookup(e.name);a=t.found?t.slot:Ti,o=t.found&&t.local}else r<0?(a=n.lookupFree(e.name),o=!1):(a=n.localAt(r,i,e.name),o=!0);if(a===Ti)throw new S(`Runtime`,`Variable not found: ${e.name}`,t.modName,t.origin===`builtin`?t.callRange:e.range);if(a===tr)throw new S(`Runtime`,`Variable "${e.name}" is referenced before it is defined`,t.modName,t.origin===`builtin`?t.callRange:e.range);let s=a;return t.origin===`builtin`&&!o&&z(s)&&s.contractTarget!==void 0?(t.values.push(s.contractTarget),W):(t.values.push(s),W)},Ia=(e,t)=>(t.values.push(fr(e.params,e.body,t.env.scope,()=>{throw new A(`Fiber.ClsHandler`,`Closure.call was deprecated!`)},e.name,e.restParam,t.origin,t.home,t.origin===`builtin`?void 0:t.modName,e.provenance)),W),La=e=>e!==void 0&&!e.startsWith(`##`)?e:void 0;function Ra(e,t){let n=e.home;if(e.contract!==void 0&&n!==void 0&&e.origin===`builtin`)return e.nativeCheck===void 0&&(e.nativeCheck=Ma(e.contract,e=>Na(n.topLevelEnv,e))??null),e.nativeCheck?.(t)}function za(e,t,n,r,i,a,o){try{return n.values.push(e(...t)),U}catch(t){if(t instanceof Ri)return t.change(r),n.values.push(void 0),U;throw t instanceof Mt?(t.range??=i,t.modName??=a,t):t instanceof S?(t.range??=i,t.modName??=a,t.source??=o??La(e.name),t):new S(`Runtime`,`Unexpected error in Javascript function call: ${t instanceof Error?t.toString():String(t)}`,a,i,void 0)}}function Ba(e,t,n,r,i){let a={fn:e,args:t};try{return Va(e,t,n,r,i,a)}catch(e){throw Aa(e,n,a),e}}function Va(e,t,n,r,i,a){let o=n.origin===`builtin`?n.callRange:i,s=n.modName;if(Qn(e))return za(e,t,n,r,o,s,n.origin===`builtin`?La(n.name):void 0);if(z(e)){let c=Ra(e,t);if(r.unfold!==void 0&&(c!==void 0||e.contract===void 0)&&!r.isHidden()){let a=r.unfold(e,c??t,i);if(a!==void 0)return n.pushBlk(a.blk),a.shown?U:W}if(c!==void 0){let t=e.contractTarget;return Qn(t)?za(t,c,n,r,o,s,La(e.name)):Va(t,c,n,r,i,a)}if(t.length<e.params.length||!e.restParam&&t.length!==e.params.length)throw new S(`Runtime`,w(e.restParam?`at least`:`exactly`,e.params.length,t.length),s,o,La(e.name));let l=e.restParam===void 0?new fn(e.params,t,e.scope):new fn([...e.params,e.restParam],[...t.slice(0,e.params.length),On(t.slice(e.params.length))],e.scope),u=new wa(e.name??`##anonymous##`,(e.home??r).topLevelEnv.withScope(l),e.code,o,e.origin??`user`,e.home,e.origin===`builtin`?s:e.modName);return e.origin===`builtin`?n.origin===`builtin`?(u.call=n.call,u.caller=n.caller):(u.call=a,u.caller=n.call):u.call=a,n.canTailCall()?r.replaceFrame(u):r.pushFrame(u),U}throw new S(`Runtime`,`Not a function or closure: ${M.render(e)}`,s,o,void 0)}var Ha=(e,t,n)=>{if(t.values.length<e.numArgs+1)throw new A(`Fiber.ApHandler`,`Not enough values for application: expected ${(e.numArgs+1).toString()}, currently have ${t.values.length.toString()}`);let r=t.values,i=r.slice(r.length-e.numArgs);for(let t=0;t<e.numArgs;t++)r.pop();return Ba(r.pop(),i,t,n,e.range)},Ua=(e,t,n)=>{if(t.values.length<2)throw new A(`Fiber.ApSpreadHandler`,`Not enough values for ap-spread: expected 2, currently have ${t.values.length.toString()}`);let[r,i]=t.values.splice(-2);if(!Gn(i))throw new S(`Runtime`,`expected a list, received ${M.render(i)}`,t.modName,e.range,`apply`);return Ba(r,D(i),t,n,e.range)},Wa=(e,t)=>{if(t.values.length===0)throw new A(`Fiber.MatchHandler`,`Match requires at least one value`);let n=t.values.pop(),r=t.opIdx,i=e.branches.at(r);if(!i)throw new S(`Runtime`,`Inexhaustive pattern match failure`,t.modName,t.origin===`builtin`?t.callRange:e.range,void 0);let[a,o]=i,s=Fr(n,a);return s?(t.env=t.env.pushScope(s),t.pushBlk(o)):(t.reenter(r+1),t.values.push(n)),U},Ga=(e,t)=>{let n=t.opIdx;if(n===0)t.env=t.env.declareScope(At(e));else{if(t.values.length===0)throw new A(`Fiber.LetHandler`,`let binding value missing from the stack`);let r=t.values.pop(),i=e.bindings[n-1];if(i.pat.tag===`pvar`)return t.env.assign(i.pat.name,r),Ka(e,n,t);let a=Fr(r,i.pat);if(!a)throw new S(`Runtime`,i.failMsg??`let: value did not match its pattern`,t.modName,t.origin===`builtin`?t.callRange:i.pat.range,void 0);for(let[e,n]of a)t.env.assign(e,n)}return Ka(e,n,t)};function Ka(e,t,n){return t<e.bindings.length?(n.reenter(t+1),n.pushBlk(e.bindings[t].value)):n.pushBlk(e.body),U}var qa=(e,t)=>e===void 0||t?`if`:e===`cond-else`?`cond`:e,Ja=(e,t)=>{if(t.values.length===0)throw new A(`Fiber.IfHandler`,`if requires a guard value`);let n=t.values.pop();if(n===!0)t.pushBlk(e.thenB);else if(n===!1)t.pushBlk(e.elseB);else{let r=t.origin===`builtin`;throw new S(`Runtime`,`${qa(e.provenance,r)}: expected a boolean guard, received ${M.render(n)}`,t.modName,r?t.callRange:e.range)}return U},Ya=(e,t)=>{throw new S(`Runtime`,`Hole encountered in program!`,t.modName,t.origin===`builtin`?t.callRange:e.range)},Xa=(e,t)=>(t.env=t.env.popScope(),W),Za=(e,t,n)=>{if(t.values.length<2)throw new A(`Fiber.PushHandlerHandler`,`Expected a handler and a guarded function on the stack`);return n.handlerStack.push({frameDepth:n.frames.length,baseDepth:t.values.length-2,handler:t.values[t.values.length-2]}),W},Qa=(e,t,n)=>{if(t.values.length<2)throw new A(`Fiber.PopHandlerHandler`,`Expected a handler and a result on the stack`);let r=cr(t.values,`the frame's value stack`);return t.values.pop(),t.values.push(r),n.handlerStack.pop(),W},$a=(e,t,n)=>{let r=t.hidden;return e.fn(t,n),r&&!t.hidden?U:W},eo=new Map,to={tag:`display`},U={tag:`trace`},no={tag:`trace`,stmtValue:!0},ro={tag:`trace`},W={tag:`minor`};function io(e,t,n,r){return{tag:`block-on`,action:e,range:t,modName:n,call:r}}var ao=class{topLevelEnv;frames=[];lastResult=null;handlerStack=[];unfold;prog;currStmtIdx=0;_isProcessingBlk=!1;_maxCallStackDepth=Vn();_ownCallStackDepth=!1;exports=new Map;closureOrigin;modName;constructor(e,t=kr.empty,n=`user`,r){this.prog=e,this.topLevelEnv=t,this.closureOrigin=n,this.modName=r}step(){if(this._isProcessingBlk&&this.frames.length>0)return this.stepFrame();let e=this.prog.at(this.currStmtIdx);if(!e)throw new A(`Fiber.step`,`Attempted to step but no statements remain!`);switch(e.tag){case`import`:return ya(e,this);case`define`:return xa(e,this);case`export`:return ba(e,this);case`disp`:return Sa(e,this);case`stmtexp`:return Ca(e,this)}}addExports(e,t){e.forEach(e=>this.exports.set(e,t))}getModule(){let e=new Jn;for(let[t,n]of this.exports){let r=this.topLevelEnv.lookupFree(t);if(r===Ti)throw new S(`Runtime`,`Cannot export "${t}": it is not defined`,this.modName,n);e.registerValue(t,r)}return e.allBindings=new Map(this.topLevelEnv.getTopLevel()),e.renderers=this.topLevelEnv.renderers,e}advanceStmt(){this.frames=[],this.currStmtIdx++,this._isProcessingBlk=!1}get isProcessingBlk(){return this._isProcessingBlk}isDone(){return this.currStmtIdx>=this.prog.length}get stmtIndex(){return this.currStmtIdx}get statementCount(){return this.prog.length}statementAt(e){return this.prog.at(e)}get lastStatement(){let e=this.prog.at(this.currStmtIdx-1);if(!e)throw new A(`Fiber.lastStatement`,`Attempted to get the last completed statement in fiber when none exist at index ${(this.currStmtIdx-1).toString()}`);return e}beginProcessingBlk(e){this._isProcessingBlk=!0,this.pushFrame(new wa(`##stmt-${this.currStmtIdx.toString()}##`,this.topLevelEnv,e,void 0,this.closureOrigin,this.closureOrigin===`user`?void 0:this,this.modName))}get currentFrame(){return this.frames.at(-1)}isHidden(){return this.frames.some(e=>e.hidden)}get maxCallStackDepth(){return this._maxCallStackDepth}get hasOwnCallStackDepth(){return this._ownCallStackDepth}setMaxCallStackDepth(e){this._maxCallStackDepth=e,this._ownCallStackDepth=!0}pushFrame(e){if(this.frames.length>=this._maxCallStackDepth)throw new S(`Runtime`,`Max call stack depth ${this._maxCallStackDepth.toString()} exceeded!`);this.frames.push(e)}popFrame(){this.frames.pop()}replaceFrame(e){e.hidden||=this.currentFrame?.hidden??!1,e.probed=this.currentFrame?.probed,this.popFrame(),this.pushFrame(e)}hasFramesRemaining(){return this.frames.length>0}completeCurrentFrame(){let e=this.currentFrame;if(!e)throw new A(`Fiber.completeCurrentFrame`,`Attempted to complete a frame when none remain`);if(e.values.length!==1)throw new A(`Fiber.stepFrame`,`Frame must finish with exactly one value on the stack, finished with ${e.values.length.toString()} instead`);let t=e.values.pop();this.popFrame(),this.hasFramesRemaining()?this.currentFrame.values.push(t):this.lastResult=t}handleError(e){let t=this.handlerStack.pop();if(t===void 0)return!1;this.frames.length=t.frameDepth;let n=this.currentFrame;if(n===void 0)throw new A(`Fiber.handleError`,`Handler unwound past the bottom of the frame stack`);let r=0,i=n.popInstr();for(;i.tag!==`pop-handler`||r>0;)i.tag===`push-handler`?r++:i.tag===`pop-handler`&&r--,i=n.popInstr();return n.values.length=t.baseDepth,n.values.push(t.handler,e.message),n.pushBlk([rt(1)]),!0}resumeWithValue(e){let t=this.currentFrame;if(t===void 0)throw new A(`Fiber.resumeWithValue`,`Attempted to resume a fiber with no current frame`);return t.values.push(e),t.isFinished()?(this.completeCurrentFrame(),ro):U}stepFrame(){let e=this.currentFrame;if(!e)throw new S(`Runtime`,`Attempted to step stack frame when none exist!`);let t=e.popInstr(),n;switch(t.tag){case`lit`:n=Pa(t,e,this);break;case`var`:n=Fa(t,e,this);break;case`cls`:n=Ia(t,e,this);break;case`ap`:n=Ha(t,e,this);break;case`match`:n=Wa(t,e,this);break;case`let`:n=Ga(t,e,this);break;case`if`:n=Ja(t,e,this);break;case`hole`:n=Ya(t,e,this);break;case`pop-scope`:n=Xa(t,e,this);break;case`ap-spread`:n=Ua(t,e,this);break;case`push-handler`:n=Za(t,e,this);break;case`pop-handler`:n=Qa(t,e,this);break;case`probe`:n=$a(t,e,this)}return this.currentFrame.isFinished()&&(this.completeCurrentFrame(),n.tag===`minor`&&(n=ro)),n}imports(){return this.prog.filter(e=>e.tag===`import`)}get hasStarted(){return this.isDone()||this.currStmtIdx>0||this.hasFramesRemaining()}loadModule(e,t,n){let r=t===`builtin`?eo.get(e):this.topLevelEnv.files.get(e);if(r===void 0)throw t===`builtin`?new S(`Runtime`,`No such built-in library: ${e}`):new A(`Fiber.loadModule`,`"${e}" was not loaded before the program ran`);return this.topLevelEnv=n===void 0?this.topLevelEnv.extendWithImport(r):this.topLevelEnv.extendWithQualifiedImport(n,r),U}},oo=1e3,so=2e3,co=1e4,lo=new WeakSet,uo=class e{program;theme;usesLeft=co;msLeft=so;places=new Map;constructor(e,t=``){this.program=e,this.theme=t}restart(t=this.theme){return new e(this.program,t)}forAnother(){return new e({...this.program,given:new Map},this.theme)}show(e,t){if(this.usesLeft<=0||this.msLeft<=0)return;let n=`${t} ${this.theme}`,r=this.program.given.get(n)??new Map,i=r.get(e)??[],a=this.places.get(i)??0,o=i.at(a)??this.run(e,t);if(o!==void 0)return i[a]=o,this.places.set(i,a+1),this.program.given.set(n,r.set(e,i)),(`text`in o||o.value!==e)&&this.usesLeft--,o}run(e,t){try{return this.apply(e,this.program.env.renderers.filter(e=>e.category===t&&!lo.has(e)))}catch(e){return{value:e instanceof Error?e:new S(`Runtime`,String(e))}}}apply(e,t){if(ki(e))return;let n=t.find(t=>this.call(t,t.accepts,e)!==!1);if(n===void 0)return;let r=this.call(n,n.render,e);return Fi(r)?{text:r}:r===e?{value:e}:this.apply(r,t.filter(e=>e!==n))??{value:r}}call(e,t,n){let{env:r,maxDepth:i,run:a}=this.program,o=new ao([Yt([h(t),h(n),rt(1)])],r);i!==void 0&&o.setMaxCallStackDepth(i);let s=performance.now();try{Re(a,()=>{for(;!o.isDone();){if(performance.now()-s>oo)throw lo.add(e),new S(`Runtime`,`a renderer took too long to show this value, so it is not used again`);fo(o)}})}finally{this.msLeft-=performance.now()-s}return o.lastResult}};function fo(e){try{e.step()}catch(t){let n=t instanceof Mt?po(t):t;if(!(n instanceof S))throw n;if(e.handleError(n))return;throw e.currentFrame&&Aa(n,e.currentFrame),n}}function po({modName:e,range:t}){return new S(`Runtime`,`a renderer cannot wait for something else, such as a file being read`,e,t)}function mo(e){let t=e.topLevelEnv;if(t.renderers.length!==0)return new uo({env:t,maxDepth:e.hasOwnCallStackDepth?e.maxCallStackDepth:void 0,run:j(),given:new Map})}function ho(e){switch(e.tag){case`pwild`:return Le(e.range);case`id`:return Gt(e.name,e.range);case`plit`:return It(e.value,e.range);case`pctor`:return Se(e.name.name,e.args.map(ho),e.range);case`pvec`:return _e(e.args.map(ho),e.range);case`unknown`:throw new A(`lowerPat`,`A program that does not parse was compiled`)}}function G(e){let t=go(e);if(e.probes===void 0)return t;let{before:n,after:r}=e.probes;return[...n.map(t=>$t(t,e.range)),...t,...r.map(t=>$t(t,e.range))]}function go(e){switch(e.tag){case`lit`:return[h(e.value,e.range,e.provenance)];case`id`:return[ht(e.name,e.range)];case`hole`:return[De(e.range)];case`app`:return e.head.tag===`id`&&e.head.name===`##ap-spread##`?[...G(e.args[0]),...G(e.args[1]),gr(e.range)]:[...G(e.head),...e.args.flatMap(G),rt(e.args.length,e.range,e.provenance)];case`lam`:return[qe(e.params.map(e=>e.name),G(e.body),`##anonymous##`,e.range,e.restParam?.name,e.provenance)];case`let`:{let t=e.bindings.map(e=>({pat:ho(e.pat),value:G(e.value),failMsg:`let: value did not match pattern ${se(e.pat)}`}));return[qi(t,G(e.body),e.range,0,e.provenance),je(e.range)]}case`if`:return[...G(e.guard),Ue(G(e.ifB),G(e.elseB),e.range,e.provenance)];case`match`:return[...G(e.scrutinee),Bt(e.branches.map(({pat:e,body:t})=>[ho(e),G(t)]),e.range),je(e.range)];default:throw new A(`lowerForm`,`Non-core expression encountered: ${e.tag}`)}}function _o(e,t=!0){switch(e.tag){case`import`:return bt(e.module,e.kind,e.range,e.alias);case`export`:return fe(e.names.map(e=>e.name),e.range);case`define`:return $e(e.name.name,G(e.value),e.range);case`display`:return lt(G(e.value),e.range);case`stmtexp`:return t?lt(G(e.expr),e.range):Yt(G(e.expr),e.range);default:throw new A(`lowerStmt`,`Unknown expected statement type: ${e.tag}`)}}function vo(e,t=!0){return Vt(e.map(e=>_o(e,t)))}function yo(e,...t){return t.some(e=>e.begin.idx<0||e.end.idx<0)?e:ft(...t)}function bo(e,t){return we(e,xo(e,t))}function xo(e,t){let n=e=>bo(e,t);switch(e.tag){case`lit`:case`hole`:return e;case`id`:return e.name===`%&`?(t.hasRest=!0,e):e.name===`%`?(t.maxNum=Math.max(t.maxNum,1),P(`%1`,e.range)):(/^%[1-9][0-9]*$/.test(e.name)&&(t.maxNum=Math.max(t.maxNum,parseInt(e.name.slice(1),10))),e);case`app`:return I(n(e.head),e.args.map(n),e.range,e.provenance);case`lam`:return F(e.params,n(e.body),e.range,e.restParam,e.provenance);case`let`:return L(e.bindings.map(e=>({pat:e.pat,value:n(e.value)})),n(e.body),e.range,e.provenance);case`if`:return R(n(e.guard),n(e.ifB),n(e.elseB),e.range,e.provenance);case`match`:return Dr(n(e.scrutinee),e.branches.map(e=>({pat:e.pat,body:n(e.body)})),e.range);case`unknown`:return ee(e.text,e.parts.map(n),e.range);default:throw new A(`collectAndNormalizePercent`,`Unexpected form: ${e.tag}`)}}function K(e){return we(e,So(e))}function So(e){switch(e.tag){case`id`:return e;case`lit`:return e;case`hole`:return e;case`app`:return I(K(e.head),e.args.map(K),e.range);case`lam`:return F(e.params,K(e.body),e.range,e.restParam);case`let`:return L(e.bindings.map(e=>({pat:e.pat,value:K(e.value)})),K(e.body),e.range);case`if`:return R(K(e.guard),K(e.ifB),K(e.elseB),e.range);case`match`:return Dr(K(e.scrutinee),e.branches.map(e=>({pat:e.pat,body:K(e.body)})),e.range);case`unknown`:return ee(e.text,e.parts.map(K),e.range);case`begin`:{let t=e.exps.map(K),n=t[t.length-1];for(let r=t.length-2;r>=0;r--)n=L([{pat:Cn(e.range),value:t[r]}],n,e.range,`begin`);return n}case`and`:{let t=e.exps.map(K),n=B(!0,e.range,`and`);for(let r=t.length-1;r>=0;r--)n=R(t[r],n,B(!1,e.range,`and`),yo(e.range,e.exps[r].range),`and`);return n}case`or`:{let t=e.exps.map(K),n=B(!1,e.range,`or`);for(let r=t.length-1;r>=0;r--)n=R(t[r],B(!0,e.range,`or`),n,yo(e.range,e.exps[r].range),`or`);return n}case`cond`:{let t=e.branches.map(t=>({test:K(t.test),body:K(t.body),blame:yo(e.range,t.test.range,t.body.range)})),n=e.elseBody,r=n!==void 0,i=r?K(n):I(P(`##error##`,e.range),[B(`No matching clause in cond`,e.range)],e.range,`cond`);for(let e=t.length-1;e>=0;e--)i=R(t[e].test,t[e].body,i,t[e].blame,r&&e===t.length-1?`cond-else`:`cond`);return i}case`anonfn`:{let t={maxNum:0,hasRest:!1},n=bo(K(e.body),t),r=[];for(let n=1;n<=t.maxNum;n++)r.push(P(`%${String(n)}`,e.range));let i=t.hasRest?P(`%&`,e.range):void 0;return F(r,n,e.range,i,`anon-fn`)}case`vec`:return I(P(`##mkVec##`,e.range),e.exps.map(K),e.range,`vector-lit`);case`obj`:return I(P(`##mkObj##`,e.range),e.pairs.flatMap(({key:e,value:t})=>[K(e),K(t)]),e.range,`obj-lit`)}}function Co(e){switch(e.tag){case`import`:return[e];case`define`:return[ei(e.name,K(e.value),e.range,e.docComments)];case`export`:return[e];case`defexport`:return[ei(e.name,K(e.value),e.range,e.docComments,`define-export`),Rr([e.name],e.range,`define-export`)];case`display`:return[gn(K(e.value),e.range)];case`struct`:return[ei(e.name,I(P(`##mkCtorFn##`),[B(e.name.name),B(e.fields.map(e=>e.name))],e.range),e.range),ei(P(`${e.name.name}?`,e.range),I(P(`##mkPredFn##`),[B(e.name.name)],e.range),e.range),...e.fields.map(t=>ei(P(`${e.name.name}-${t.name}`,e.range),I(P(`##mkGetFn##`),[B(e.name.name),B(t.name)]),e.range))];case`stmtexp`:return[Ii(K(e.expr),e.range)]}}function wo(e){return e.flatMap(Co)}function To(e){return e.modName===void 0&&e.range!==void 0&&e.range.begin.idx>=0}function q(e,t,n,r,i){return{phase:e,severity:t,message:n,range:r,modName:i}}function Eo(e){let t=e.phase===`Docstring`?`Docstring`:`Parser`;return new S(t,e.message,e.modName,e.range,e.source)}var Do=class e{constructor(e,t,n,r,i,a,o,s,c,l=0,u){this.p=e,this.stack=t,this.state=n,this.reducePos=r,this.pos=i,this.score=a,this.buffer=o,this.bufferBase=s,this.curContext=c,this.lookAhead=l,this.parent=u}toString(){return`[${this.stack.filter((e,t)=>t%3==0).concat(this.state)}]@${this.pos}${this.score?`!`+this.score:``}`}static start(t,n,r=0){let i=t.parser.context;return new e(t,[],n,r,r,0,[],0,i?new Oo(i,i.start):null,0,null)}get context(){return this.curContext?this.curContext.context:null}pushState(e,t){this.stack.push(this.state,t,this.bufferBase+this.buffer.length),this.state=e}reduce(e){let t=e>>19,n=e&65535,{parser:r}=this.p,i=this.reducePos<this.pos-25&&this.setLookAhead(this.pos),a=r.dynamicPrecedence(n);if(a&&(this.score+=a),t==0){n<r.minRepeatTerm&&this.reducePos<this.pos&&(this.reducePos=this.pos),this.pushState(r.getGoto(this.state,n,!0),this.reducePos),n<r.minRepeatTerm&&this.storeNode(n,this.reducePos,this.reducePos,i?8:4,!0),this.reduceContext(n,this.reducePos);return}let o=this.stack.length-(t-1)*3-(e&262144?6:0),s=o?this.stack[o-2]:this.p.ranges[0].from;n<r.minRepeatTerm&&s==this.reducePos&&this.reducePos<this.pos&&(this.reducePos=this.pos);let c=this.reducePos-s;c>=2e3&&!this.p.parser.nodeSet.types[n]?.isAnonymous&&(s==this.p.lastBigReductionStart?(this.p.bigReductionCount++,this.p.lastBigReductionSize=c):this.p.lastBigReductionSize<c&&(this.p.bigReductionCount=1,this.p.lastBigReductionStart=s,this.p.lastBigReductionSize=c));let l=o?this.stack[o-1]:0,u=this.bufferBase+this.buffer.length-l;if(n<r.minRepeatTerm||e&131072){let e=r.stateFlag(this.state,1)?this.pos:this.reducePos;this.storeNode(n,s,e,u+4,!0)}if(e&262144)this.state=this.stack[o];else{let e=this.stack[o-3];this.state=r.getGoto(e,n,!0)}for(;this.stack.length>o;)this.stack.pop();this.reduceContext(n,s)}storeNode(e,t,n,r=4,i=!1){if(e==0&&(!this.stack.length||this.stack[this.stack.length-1]<this.buffer.length+this.bufferBase)){let e=this.buffer.length;if(e>0&&this.buffer[e-4]==0&&this.buffer[e-1]>-1){if(t==n)return;if(this.buffer[e-2]>=t){this.buffer[e-2]=n;return}}}if(!i||this.pos==n)this.buffer.push(e,t,n,r);else{let i=this.buffer.length;if(i>0&&(this.buffer[i-4]!=0||this.buffer[i-1]<0)){let e=!1;for(let t=i;t>0&&this.buffer[t-2]>n;t-=4)if(this.buffer[t-1]>=0){e=!0;break}if(e)for(;i>0&&this.buffer[i-2]>n;)this.buffer[i]=this.buffer[i-4],this.buffer[i+1]=this.buffer[i-3],this.buffer[i+2]=this.buffer[i-2],this.buffer[i+3]=this.buffer[i-1],i-=4,r>4&&(r-=4)}this.buffer[i]=e,this.buffer[i+1]=t,this.buffer[i+2]=n,this.buffer[i+3]=r}}shift(e,t,n,r){if(e&131072)this.pushState(e&65535,this.pos);else if(e&262144)this.pos=r,this.shiftContext(t,n),t<=this.p.parser.maxNode&&this.buffer.push(t,n,r,4);else{let i=e,{parser:a}=this.p;this.pos=r;let o=a.stateFlag(i,1);!o&&(r>n||t<=a.maxNode)&&(this.reducePos=r),this.pushState(i,o?n:Math.min(n,this.reducePos)),this.shiftContext(t,n),t<=a.maxNode&&this.buffer.push(t,n,r,4)}}apply(e,t,n,r){e&65536?this.reduce(e):this.shift(e,t,n,r)}useNode(e,t){let n=this.p.reused.length-1;(n<0||this.p.reused[n]!=e)&&(this.p.reused.push(e),n++);let r=this.pos;this.reducePos=this.pos=r+e.length,this.pushState(t,r),this.buffer.push(n,r,this.reducePos,-1),this.curContext&&this.updateContext(this.curContext.tracker.reuse(this.curContext.context,e,this,this.p.stream.reset(this.pos-e.length)))}split(){let t=this,n=t.buffer.length;for(n&&t.buffer[n-4]==0&&(n-=4);n>0&&t.buffer[n-2]>t.reducePos;)n-=4;let r=t.buffer.slice(n),i=t.bufferBase+n;for(;t&&i==t.bufferBase;)t=t.parent;return new e(this.p,this.stack.slice(),this.state,this.reducePos,this.pos,this.score,r,i,this.curContext,this.lookAhead,t)}recoverByDelete(e,t){let n=e<=this.p.parser.maxNode;n&&this.storeNode(e,this.pos,t,4),this.storeNode(0,this.pos,t,n?8:4),this.pos=this.reducePos=t,this.score-=190}canShift(e){for(let t=new ko(this);;){let n=this.p.parser.stateSlot(t.state,4)||this.p.parser.hasAction(t.state,e);if(n==0)return!1;if(!(n&65536))return!0;t.reduce(n)}}recoverByInsert(e){if(this.stack.length>=300)return[];let t=this.p.parser.nextStates(this.state);if(t.length>8||this.stack.length>=120){let n=[];for(let r=0,i;r<t.length;r+=2)(i=t[r+1])!=this.state&&this.p.parser.hasAction(i,e)&&n.push(t[r],i);if(this.stack.length<120)for(let e=0;n.length<8&&e<t.length;e+=2){let r=t[e+1];n.some((e,t)=>t&1&&e==r)||n.push(t[e],r)}t=n}let n=[];for(let e=0;e<t.length&&n.length<4;e+=2){let r=t[e+1];if(r==this.state)continue;let i=this.split();i.pushState(r,this.pos),i.storeNode(0,i.pos,i.pos,4,!0),i.shiftContext(t[e],this.pos),i.reducePos=this.pos,i.score-=200,n.push(i)}return n}forceReduce(){let{parser:e}=this.p,t=e.stateSlot(this.state,5);if(!(t&65536))return!1;if(!e.validAction(this.state,t)){let n=t>>19,r=t&65535,i=this.stack.length-n*3;if(i<0||e.getGoto(this.stack[i],r,!1)<0){let e=this.findForcedReduction();if(e==null)return!1;t=e}this.storeNode(0,this.pos,this.pos,4,!0),this.score-=100}return this.reducePos=this.pos,this.reduce(t),!0}findForcedReduction(){let{parser:e}=this.p,t=[],n=(r,i)=>{if(!t.includes(r))return t.push(r),e.allActions(r,t=>{if(!(t&393216)){if(t&65536){let n=(t>>19)-i;if(n>1){let r=t&65535,i=this.stack.length-n*3;if(i>=0&&e.getGoto(this.stack[i],r,!1)>=0)return n<<19|65536|r}}else{let e=n(t,i+1);if(e!=null)return e}}})};return n(this.state,0)}forceAll(){for(;!this.p.parser.stateFlag(this.state,2);)if(!this.forceReduce()){this.storeNode(0,this.pos,this.pos,4,!0);break}return this}get deadEnd(){if(this.stack.length!=3)return!1;let{parser:e}=this.p;return e.data[e.stateSlot(this.state,1)]==65535&&!e.stateSlot(this.state,4)}restart(){this.storeNode(0,this.pos,this.pos,4,!0),this.state=this.stack[0],this.stack.length=0}sameState(e){if(this.state!=e.state||this.stack.length!=e.stack.length)return!1;for(let t=0;t<this.stack.length;t+=3)if(this.stack[t]!=e.stack[t])return!1;return!0}get parser(){return this.p.parser}dialectEnabled(e){return this.p.parser.dialect.flags[e]}shiftContext(e,t){this.curContext&&this.updateContext(this.curContext.tracker.shift(this.curContext.context,e,this,this.p.stream.reset(t)))}reduceContext(e,t){this.curContext&&this.updateContext(this.curContext.tracker.reduce(this.curContext.context,e,this,this.p.stream.reset(t)))}emitContext(){let e=this.buffer.length-1;(e<0||this.buffer[e]!=-3)&&this.buffer.push(this.curContext.hash,this.pos,this.pos,-3)}emitLookAhead(){let e=this.buffer.length-1;(e<0||this.buffer[e]!=-4)&&this.buffer.push(this.lookAhead,this.pos,this.pos,-4)}updateContext(e){if(e!=this.curContext.context){let t=new Oo(this.curContext.tracker,e);t.hash!=this.curContext.hash&&this.emitContext(),this.curContext=t}}setLookAhead(e){return e<=this.lookAhead?!1:(this.emitLookAhead(),this.lookAhead=e,!0)}close(){this.curContext&&this.curContext.tracker.strict&&this.emitContext(),this.lookAhead>0&&this.emitLookAhead()}},Oo=class{constructor(e,t){this.tracker=e,this.context=t,this.hash=e.strict?e.hash(t):0}},ko=class{constructor(e){this.start=e,this.state=e.state,this.stack=e.stack,this.base=this.stack.length}reduce(e){let t=e&65535,n=e>>19;n==0?(this.stack==this.start.stack&&(this.stack=this.stack.slice()),this.stack.push(this.state,0,0),this.base+=3):this.base-=(n-1)*3;let r=this.start.p.parser.getGoto(this.stack[this.base-3],t,!0);this.state=r}},Ao=class e{constructor(e,t,n){this.stack=e,this.pos=t,this.index=n,this.buffer=e.buffer,this.index==0&&this.maybeNext()}static create(t,n=t.bufferBase+t.buffer.length){return new e(t,n,n-t.bufferBase)}maybeNext(){let e=this.stack.parent;e!=null&&(this.index=this.stack.bufferBase-e.bufferBase,this.stack=e,this.buffer=e.buffer)}get id(){return this.buffer[this.index-4]}get start(){return this.buffer[this.index-3]}get end(){return this.buffer[this.index-2]}get size(){return this.buffer[this.index-1]}next(){this.index-=4,this.pos-=4,this.index==0&&this.maybeNext()}fork(){return new e(this.stack,this.pos,this.index)}};function jo(e,t=Uint16Array){if(typeof e!=`string`)return e;let n=null;for(let r=0,i=0;r<e.length;){let a=0;for(;;){let t=e.charCodeAt(r++),n=!1;if(t==126){a=65535;break}t>=92&&t--,t>=34&&t--;let i=t-32;if(i>=46&&(i-=46,n=!0),a+=i,n)break;a*=46}n?n[i++]=a:n=new t(a)}return n}var Mo=class{constructor(){this.start=-1,this.value=-1,this.end=-1,this.extended=-1,this.lookAhead=0,this.mask=0,this.context=0}},No=new Mo,Po=class{constructor(e,t){this.input=e,this.ranges=t,this.chunk=``,this.chunkOff=0,this.chunk2=``,this.chunk2Pos=0,this.next=-1,this.token=No,this.rangeIndex=0,this.pos=this.chunkPos=t[0].from,this.range=t[0],this.end=t[t.length-1].to,this.readNext()}resolveOffset(e,t){let n=this.range,r=this.rangeIndex,i=this.pos+e;for(;i<n.from;){if(!r)return null;let e=this.ranges[--r];i-=n.from-e.to,n=e}for(;t<0?i>n.to:i>=n.to;){if(r==this.ranges.length-1)return null;let e=this.ranges[++r];i+=e.from-n.to,n=e}return i}clipPos(e){if(e>=this.range.from&&e<this.range.to)return e;for(let t of this.ranges)if(t.to>e)return Math.max(e,t.from);return this.end}peek(e){let t=this.chunkOff+e,n,r;if(t>=0&&t<this.chunk.length)n=this.pos+e,r=this.chunk.charCodeAt(t);else{let t=this.resolveOffset(e,1);if(t==null)return-1;if(n=t,n>=this.chunk2Pos&&n<this.chunk2Pos+this.chunk2.length)r=this.chunk2.charCodeAt(n-this.chunk2Pos);else{let e=this.rangeIndex,t=this.range;for(;t.to<=n;)t=this.ranges[++e];this.chunk2=this.input.chunk(this.chunk2Pos=n),n+this.chunk2.length>t.to&&(this.chunk2=this.chunk2.slice(0,t.to-n)),r=this.chunk2.charCodeAt(0)}}return n>=this.token.lookAhead&&(this.token.lookAhead=n+1),r}acceptToken(e,t=0){let n=t?this.resolveOffset(t,-1):this.pos;if(n==null||n<this.token.start)throw RangeError(`Token end out of bounds`);this.token.value=e,this.token.end=n}acceptTokenTo(e,t){this.token.value=e,this.token.end=t}getChunk(){if(this.pos>=this.chunk2Pos&&this.pos<this.chunk2Pos+this.chunk2.length){let{chunk:e,chunkPos:t}=this;this.chunk=this.chunk2,this.chunkPos=this.chunk2Pos,this.chunk2=e,this.chunk2Pos=t,this.chunkOff=this.pos-this.chunkPos}else{this.chunk2=this.chunk,this.chunk2Pos=this.chunkPos;let e=this.input.chunk(this.pos),t=this.pos+e.length;this.chunk=t>this.range.to?e.slice(0,this.range.to-this.pos):e,this.chunkPos=this.pos,this.chunkOff=0}}readNext(){return this.next=this.chunkOff>=this.chunk.length&&(this.getChunk(),this.chunkOff==this.chunk.length)?-1:this.chunk.charCodeAt(this.chunkOff)}advance(e=1){for(this.chunkOff+=e;this.pos+e>=this.range.to;){if(this.rangeIndex==this.ranges.length-1)return this.setDone();e-=this.range.to-this.pos,this.range=this.ranges[++this.rangeIndex],this.pos=this.range.from}return this.pos+=e,this.pos>=this.token.lookAhead&&(this.token.lookAhead=this.pos+1),this.readNext()}setDone(){return this.pos=this.chunkPos=this.end,this.range=this.ranges[this.rangeIndex=this.ranges.length-1],this.chunk=``,this.next=-1}reset(e,t){if(t?(this.token=t,t.start=e,t.lookAhead=e+1,t.value=t.extended=-1):this.token=No,this.pos!=e){if(this.pos=e,e==this.end)return this.setDone(),this;for(;e<this.range.from;)this.range=this.ranges[--this.rangeIndex];for(;e>=this.range.to;)this.range=this.ranges[++this.rangeIndex];e>=this.chunkPos&&e<this.chunkPos+this.chunk.length?this.chunkOff=e-this.chunkPos:(this.chunk=``,this.chunkOff=0),this.readNext()}return this}read(e,t){if(e>=this.chunkPos&&t<=this.chunkPos+this.chunk.length)return this.chunk.slice(e-this.chunkPos,t-this.chunkPos);if(e>=this.chunk2Pos&&t<=this.chunk2Pos+this.chunk2.length)return this.chunk2.slice(e-this.chunk2Pos,t-this.chunk2Pos);if(e>=this.range.from&&t<=this.range.to)return this.input.read(e,t);let n=``;for(let r of this.ranges){if(r.from>=t)break;r.to>e&&(n+=this.input.read(Math.max(r.from,e),Math.min(r.to,t)))}return n}},Fo=class{constructor(e,t){this.data=e,this.id=t}token(e,t){let{parser:n}=t.p;Ro(this.data,e,t,this.id,n.data,n.tokenPrecTable)}};Fo.prototype.contextual=Fo.prototype.fallback=Fo.prototype.extend=!1;var Io=class{constructor(e,t,n){this.precTable=t,this.elseToken=n,this.data=typeof e==`string`?jo(e):e}token(e,t){let n=e.pos,r=0;for(;;){let n=e.next<0,i=e.resolveOffset(1,1);if(Ro(this.data,e,t,0,this.data,this.precTable),e.token.value>-1)break;if(this.elseToken==null)return;if(n||r++,i==null)break;e.reset(i,e.token)}r&&(e.reset(n,e.token),e.acceptToken(this.elseToken,r))}};Io.prototype.contextual=Fo.prototype.fallback=Fo.prototype.extend=!1;var Lo=class{constructor(e,t={}){this.token=e,this.contextual=!!t.contextual,this.fallback=!!t.fallback,this.extend=!!t.extend}};function Ro(e,t,n,r,i,a){let o=0,s=1<<r,{dialect:c}=n.p.parser;scan:for(;(s&e[o])!=0;){let n=e[o+1];for(let r=o+3;r<n;r+=2)if((e[r+1]&s)>0){let n=e[r];if(c.allows(n)&&(t.token.value==-1||t.token.value==n||Bo(n,t.token.value,i,a))){t.acceptToken(n);break}}let r=t.next,l=0,u=e[o+2];if(t.next<0&&u>l&&e[n+u*3-3]==65535){o=e[n+u*3-1];continue scan}for(;l<u;){let i=l+u>>1,a=n+i+(i<<1),s=e[a],c=e[a+1]||65536;if(r<s)u=i;else if(r>=c)l=i+1;else{o=e[a+2],t.advance();continue scan}}break}}function zo(e,t,n){for(let r=t,i;(i=e[r])!=65535;r++)if(i==n)return r-t;return-1}function Bo(e,t,n,r){let i=zo(n,r,t);return i<0||zo(n,r,e)<i}var J=typeof process<`u`&&/\bparse\b/.test({}.LOG),Vo=null;function Ho(e,t,n){let r=e.cursor(na.IncludeAnonymous);for(r.moveTo(t);;)if(!(n<0?r.childBefore(t):r.childAfter(t)))for(;;){if((n<0?r.to<t:r.from>t)&&!r.type.isError)return n<0?Math.max(0,Math.min(r.to-1,t-25)):Math.min(e.length,Math.max(r.from+1,t+25));if(n<0?r.prevSibling():r.nextSibling())break;if(!r.parent())return n<0?0:e.length}}var Uo=class{constructor(e,t){this.fragments=e,this.nodeSet=t,this.i=0,this.fragment=null,this.safeFrom=-1,this.safeTo=-1,this.trees=[],this.start=[],this.index=[],this.nextFragment()}nextFragment(){let e=this.fragment=this.i==this.fragments.length?null:this.fragments[this.i++];if(e){for(this.safeFrom=e.openStart?Ho(e.tree,e.from+e.offset,1)-e.offset:e.from,this.safeTo=e.openEnd?Ho(e.tree,e.to+e.offset,-1)-e.offset:e.to;this.trees.length;)this.trees.pop(),this.start.pop(),this.index.pop();this.trees.push(e.tree),this.start.push(-e.offset),this.index.push(0),this.nextStart=this.safeFrom}else this.nextStart=1e9}nodeAt(e){if(e<this.nextStart)return null;for(;this.fragment&&this.safeTo<=e;)this.nextFragment();if(!this.fragment)return null;for(;;){let t=this.trees.length-1;if(t<0)return this.nextFragment(),null;let n=this.trees[t],r=this.index[t];if(r==n.children.length){this.trees.pop(),this.start.pop(),this.index.pop();continue}let i=n.children[r],a=this.start[t]+n.positions[r];if(a>e)return this.nextStart=a,null;if(i instanceof ea){if(a==e){if(a<this.safeFrom)return null;let e=a+i.length;if(e<=this.safeTo){let t=i.prop(ra.lookAhead);if(!t||e+t<this.fragment.to)return i}}this.index[t]++,a+i.length>=Math.max(this.safeFrom,e)&&(this.trees.push(i),this.start.push(a),this.index.push(0))}else this.index[t]++,this.nextStart=a+i.length}}},Wo=class{constructor(e,t){this.stream=t,this.tokens=[],this.mainToken=null,this.actions=[],this.tokens=e.tokenizers.map(e=>new Mo)}getActions(e){let t=0,n=null,{parser:r}=e.p,{tokenizers:i}=r,a=r.stateSlot(e.state,3),o=e.curContext?e.curContext.hash:0,s=0;for(let r=0;r<i.length;r++){if(!(1<<r&a))continue;let c=i[r],l=this.tokens[r];if((!n||c.fallback)&&((c.contextual||l.start!=e.pos||l.mask!=a||l.context!=o)&&(this.updateCachedToken(l,c,e),l.mask=a,l.context=o),l.lookAhead>l.end+25&&(s=Math.max(l.lookAhead,s)),l.value!=0)){let r=t;if(l.extended>-1&&(t=this.addActions(e,l.extended,l.end,t)),t=this.addActions(e,l.value,l.end,t),!c.extend&&(n=l,t>r))break}}for(;this.actions.length>t;)this.actions.pop();return s&&e.setLookAhead(s),!n&&e.pos==this.stream.end&&(n=new Mo,n.value=e.p.parser.eofTerm,n.start=n.end=e.pos,t=this.addActions(e,n.value,n.end,t)),this.mainToken=n,this.actions}getMainToken(e){if(this.mainToken)return this.mainToken;let t=new Mo,{pos:n,p:r}=e;return t.start=n,t.end=Math.min(n+1,r.stream.end),t.value=n==r.stream.end?r.parser.eofTerm:0,t}updateCachedToken(e,t,n){let r=this.stream.clipPos(n.pos);if(t.token(this.stream.reset(r,e),n),e.value>-1){let{parser:t}=n.p;for(let r=0;r<t.specialized.length;r++)if(t.specialized[r]==e.value){let i=t.specializers[r](this.stream.read(e.start,e.end),n);if(i>=0&&n.p.parser.dialect.allows(i>>1)){i&1?e.extended=i>>1:e.value=i>>1;break}}}else e.value=0,e.end=this.stream.clipPos(r+1)}putAction(e,t,n,r){for(let t=0;t<r;t+=3)if(this.actions[t]==e)return r;return this.actions[r++]=e,this.actions[r++]=t,this.actions[r++]=n,r}addActions(e,t,n,r){let{state:i}=e,{parser:a}=e.p,{data:o}=a;for(let e=0;e<2;e++)for(let s=a.stateSlot(i,e?2:1);;s+=3){if(o[s]==65535){if(o[s+1]==1)s=Zo(o,s+2);else{r==0&&o[s+1]==2&&(r=this.putAction(Zo(o,s+2),t,n,r));break}}o[s]==t&&(r=this.putAction(Zo(o,s+1),t,n,r))}return r}},Go=class{constructor(e,t,n,r){this.parser=e,this.input=t,this.ranges=r,this.recovering=0,this.nextStackID=9812,this.minStackPos=0,this.reused=[],this.stoppedAt=null,this.lastBigReductionStart=-1,this.lastBigReductionSize=0,this.bigReductionCount=0,this.stream=new Po(t,r),this.tokens=new Wo(e,this.stream),this.topTerm=e.top[1];let{from:i}=r[0];this.stacks=[Do.start(this,e.top[0],i)],this.fragments=n.length&&this.stream.end-i>e.bufferLength*4?new Uo(n,e.nodeSet):null}get parsedPos(){return this.minStackPos}advance(){let e=this.stacks,t=this.minStackPos,n=this.stacks=[],r,i;if(this.bigReductionCount>300&&e.length==1){let[t]=e;for(;t.forceReduce()&&t.stack.length&&t.stack[t.stack.length-2]>=this.lastBigReductionStart;);this.bigReductionCount=this.lastBigReductionSize=0}for(let a=0;a<e.length;a++){let o=e[a];for(;;){if(this.tokens.mainToken=null,o.pos>t)n.push(o);else if(this.advanceStack(o,n,e))continue;else{r||(r=[],i=[]),r.push(o);let e=this.tokens.getMainToken(o);i.push(e.value,e.end)}break}}if(!n.length){let e=r&&Qo(r);if(e)return J&&console.log(`Finish with `+this.stackID(e)),this.stackToTree(e);if(this.parser.strict)throw J&&r&&console.log(`Stuck with token `+(this.tokens.mainToken?this.parser.getName(this.tokens.mainToken.value):`none`)),SyntaxError(`No parse at `+t);this.recovering||=5}if(this.recovering&&r){let e=this.stoppedAt!=null&&r[0].pos>this.stoppedAt?r[0]:this.runRecovery(r,i,n);if(e)return J&&console.log(`Force-finish `+this.stackID(e)),this.stackToTree(e.forceAll())}if(this.recovering){let e=this.recovering==1?1:this.recovering*3;if(n.length>e)for(n.sort((e,t)=>t.score-e.score);n.length>e;)n.pop();n.some(e=>e.reducePos>t)&&this.recovering--}else if(n.length>1){outer:for(let e=0;e<n.length-1;e++){let t=n[e];for(let r=e+1;r<n.length;r++){let i=n[r];if(t.sameState(i)||t.buffer.length>500&&i.buffer.length>500){if((t.score-i.score||t.buffer.length-i.buffer.length)>0)n.splice(r--,1);else{n.splice(e--,1);continue outer}}}}n.length>12&&(n.sort((e,t)=>t.score-e.score),n.splice(12,n.length-12))}this.minStackPos=n[0].pos;for(let e=1;e<n.length;e++)n[e].pos<this.minStackPos&&(this.minStackPos=n[e].pos);return null}stopAt(e){if(this.stoppedAt!=null&&this.stoppedAt<e)throw RangeError(`Can't move stoppedAt forward`);this.stoppedAt=e}advanceStack(e,t,n){let r=e.pos,{parser:i}=this,a=J?this.stackID(e)+` -> `:``;if(this.stoppedAt!=null&&r>this.stoppedAt)return e.forceReduce()?e:null;if(this.fragments){let t=e.curContext&&e.curContext.tracker.strict,n=t?e.curContext.hash:0;for(let o=this.fragments.nodeAt(r);o;){let r=this.parser.nodeSet.types[o.type.id]==o.type?i.getGoto(e.state,o.type.id):-1;if(r>-1&&o.length&&(!t||(o.prop(ra.contextHash)||0)==n))return e.useNode(o,r),J&&console.log(a+this.stackID(e)+` (via reuse of ${i.getName(o.type.id)})`),!0;if(!(o instanceof ea)||o.children.length==0||o.positions[0]>0)break;let s=o.children[0];if(s instanceof ea&&o.positions[0]==0)o=s;else break}}let o=i.stateSlot(e.state,4);if(o>0)return e.reduce(o),J&&console.log(a+this.stackID(e)+` (via always-reduce ${i.getName(o&65535)})`),!0;if(e.stack.length>=8400)for(;e.stack.length>6e3&&e.forceReduce(););let s=this.tokens.getActions(e);for(let o=0;o<s.length;){let c=s[o++],l=s[o++],u=s[o++],d=o==s.length||!n,f=d?e:e.split(),p=this.tokens.mainToken;if(f.apply(c,l,p?p.start:f.pos,u),J&&console.log(a+this.stackID(f)+` (via ${c&65536?`reduce of ${i.getName(c&65535)}`:`shift`} for ${i.getName(l)} @ ${r}${f==e?``:`, split`})`),d)return!0;f.pos>r?t.push(f):n.push(f)}return!1}advanceFully(e,t){let n=e.pos;for(;;){if(!this.advanceStack(e,null,null))return!1;if(e.pos>n)return Ko(e,t),!0}}runRecovery(e,t,n){let r=null,i=!1;for(let a=0;a<e.length;a++){let o=e[a],s=t[a<<1],c=t[(a<<1)+1],l=J?this.stackID(o)+` -> `:``;if(o.deadEnd&&(i||(i=!0,o.restart(),J&&console.log(l+this.stackID(o)+` (restarted)`),this.advanceFully(o,n))))continue;let u=o.split(),d=l;for(let e=0;e<10&&u.forceReduce()&&(J&&console.log(d+this.stackID(u)+` (via force-reduce)`),!this.advanceFully(u,n));e++)J&&(d=this.stackID(u)+` -> `);for(let e of o.recoverByInsert(s))J&&console.log(l+this.stackID(e)+` (via recover-insert)`),this.advanceFully(e,n);this.stream.end>o.pos?(c==o.pos&&(c++,s=0),o.recoverByDelete(s,c),J&&console.log(l+this.stackID(o)+` (via recover-delete ${this.parser.getName(s)})`),Ko(o,n)):(!r||r.score<u.score)&&(r=u)}return r}stackToTree(e){return e.close(),ea.build({buffer:Ao.create(e),nodeSet:this.parser.nodeSet,topID:this.topTerm,maxBufferLength:this.parser.bufferLength,reused:this.reused,start:this.ranges[0].from,length:e.pos-this.ranges[0].from,minRepeatType:this.parser.minRepeatTerm})}stackID(e){let t=(Vo||=new WeakMap).get(e);return t||Vo.set(e,t=String.fromCodePoint(this.nextStackID++)),t+e}};function Ko(e,t){for(let n=0;n<t.length;n++){let r=t[n];if(r.pos==e.pos&&r.sameState(e)){t[n].score<e.score&&(t[n]=e);return}}t.push(e)}var qo=class{constructor(e,t,n){this.source=e,this.flags=t,this.disabled=n}allows(e){return!this.disabled||this.disabled[e]==0}},Jo=e=>e,Yo=class{constructor(e){this.start=e.start,this.shift=e.shift||Jo,this.reduce=e.reduce||Jo,this.reuse=e.reuse||Jo,this.hash=e.hash||(()=>0),this.strict=e.strict!==!1}},Xo=class e extends ia{constructor(e){if(super(),this.wrappers=[],e.version!=14)throw RangeError(`Parser version (${e.version}) doesn't match runtime version (14)`);let t=e.nodeNames.split(` `);this.minRepeatTerm=t.length;for(let n=0;n<e.repeatNodeCount;n++)t.push(``);let n=Object.keys(e.topRules).map(t=>e.topRules[t][1]),r=[];for(let e=0;e<t.length;e++)r.push([]);function i(e,t,n){r[e].push([t,t.deserialize(String(n))])}if(e.nodeProps)for(let t of e.nodeProps){let e=t[0];typeof e==`string`&&(e=ra[e]);for(let n=1;n<t.length;){let r=t[n++];if(r>=0)i(r,e,t[n++]);else{let a=t[n+-r];for(let o=-r;o>0;o--)i(t[n++],e,a);n++}}}this.nodeSet=new ta(t.map((t,i)=>$i.define({name:i>=this.minRepeatTerm?void 0:t,id:i,props:r[i],top:n.indexOf(i)>-1,error:i==0,skipped:e.skippedNodes&&e.skippedNodes.indexOf(i)>-1}))),e.propSources&&(this.nodeSet=this.nodeSet.extend(...e.propSources)),this.strict=!1,this.bufferLength=aa;let a=jo(e.tokenData);this.context=e.context,this.specializerSpecs=e.specialized||[],this.specialized=new Uint16Array(this.specializerSpecs.length);for(let e=0;e<this.specializerSpecs.length;e++)this.specialized[e]=this.specializerSpecs[e].term;this.specializers=this.specializerSpecs.map($o),this.states=jo(e.states,Uint32Array),this.data=jo(e.stateData),this.goto=jo(e.goto),this.maxTerm=e.maxTerm,this.tokenizers=e.tokenizers.map(e=>typeof e==`number`?new Fo(a,e):e),this.topRules=e.topRules,this.dialects=e.dialects||{},this.dynamicPrecedences=e.dynamicPrecedences||null,this.tokenPrecTable=e.tokenPrec,this.termNames=e.termNames||null,this.maxNode=this.nodeSet.types.length-1,this.dialect=this.parseDialect(),this.top=this.topRules[Object.keys(this.topRules)[0]]}createParse(e,t,n){let r=new Go(this,e,t,n);for(let i of this.wrappers)r=i(r,e,t,n);return r}getGoto(e,t,n=!1){let r=this.goto;if(t>=r[0])return-1;for(let i=r[t+1];;){let t=r[i++],a=t&1,o=r[i++];if(a&&n)return o;for(let n=i+(t>>1);i<n;i++)if(r[i]==e)return o;if(a)return-1}}hasAction(e,t){let n=this.data;for(let r=0;r<2;r++)for(let i=this.stateSlot(e,r?2:1),a;;i+=3){if((a=n[i])==65535){if(n[i+1]==1)a=n[i=Zo(n,i+2)];else if(n[i+1]==2)return Zo(n,i+2);else break}if(a==t||a==0)return Zo(n,i+1)}return 0}stateSlot(e,t){return this.states[e*6+t]}stateFlag(e,t){return(this.stateSlot(e,0)&t)>0}validAction(e,t){return!!this.allActions(e,e=>e==t||null)}allActions(e,t){let n=this.stateSlot(e,4),r=n?t(n):void 0;for(let n=this.stateSlot(e,1);r==null;n+=3){if(this.data[n]==65535){if(this.data[n+1]==1)n=Zo(this.data,n+2);else break}r=t(Zo(this.data,n+1))}return r}nextStates(e){let t=[];for(let n=this.stateSlot(e,1);;n+=3){if(this.data[n]==65535){if(this.data[n+1]==1)n=Zo(this.data,n+2);else break}if(!(this.data[n+2]&1)){let e=this.data[n+1];t.some((t,n)=>n&1&&t==e)||t.push(this.data[n],e)}}return t}configure(t){let n=Object.assign(Object.create(e.prototype),this);if(t.props&&(n.nodeSet=this.nodeSet.extend(...t.props)),t.top){let e=this.topRules[t.top];if(!e)throw RangeError(`Invalid top rule name ${t.top}`);n.top=e}return t.tokenizers&&(n.tokenizers=this.tokenizers.map(e=>{let n=t.tokenizers.find(t=>t.from==e);return n?n.to:e})),t.specializers&&(n.specializers=this.specializers.slice(),n.specializerSpecs=this.specializerSpecs.map((e,r)=>{let i=t.specializers.find(t=>t.from==e.external);if(!i)return e;let a=Object.assign(Object.assign({},e),{external:i.to});return n.specializers[r]=$o(a),a})),t.contextTracker&&(n.context=t.contextTracker),t.dialect&&(n.dialect=this.parseDialect(t.dialect)),t.strict!=null&&(n.strict=t.strict),t.wrap&&(n.wrappers=n.wrappers.concat(t.wrap)),t.bufferLength!=null&&(n.bufferLength=t.bufferLength),n}hasWrappers(){return this.wrappers.length>0}getName(e){return this.termNames?this.termNames[e]:String(e<=this.maxNode&&this.nodeSet.types[e].name||e)}get eofTerm(){return this.maxNode+1}get topNode(){return this.nodeSet.types[this.top[1]]}dynamicPrecedence(e){let t=this.dynamicPrecedences;return t==null?0:t[e]||0}parseDialect(e){let t=Object.keys(this.dialects),n=t.map(()=>!1);if(e)for(let r of e.split(` `)){let e=t.indexOf(r);e>=0&&(n[e]=!0)}let r=null;for(let e=0;e<t.length;e++)if(!n[e])for(let n=this.dialects[t[e]],i;(i=this.data[n++])!=65535;)(r||=new Uint8Array(this.maxTerm+1))[i]=1;return new qo(e,n,r)}static deserialize(t){return new e(t)}};function Zo(e,t){return e[t]|e[t+1]<<16}function Qo(e){let t=null;for(let n of e){let e=n.p.stoppedAt;(n.pos==n.p.stream.end||e!=null&&n.pos>e)&&n.p.parser.stateFlag(n.state,2)&&(!t||t.score<n.score)&&(t=n)}return t}function $o(e){if(e.external){let t=+!!e.extend;return(n,r)=>e.external(n,r)<<1|t}return e.get}var es=new Lo(e=>{e.next===35&&e.peek(1)===40&&e.acceptToken(1,1)}),ts={__proto__:null,import:12,define:18,lambda:32,if:40,and:44,or:48,begin:52,cond:56,else:62,"??":68,let:74,match:86,export:92,"define-export":96,display:100,struct:104},ns=Xo.deserialize({version:14,states:"6bQYQROOQzQROOOOQP'#C`'#C`O$iQRO'#CiO$pQRO'#CjOOQP'#Ck'#CkOOQP'#Co'#CoOOQP'#Cq'#CqOOQP'#Cs'#CsOOQP'#Cu'#CuOOQP'#Cw'#CwO#wQRO'#C|O$wQRO'#EVOOQP'#DP'#DPOOQP'#DQ'#DQOOQP'#DW'#DWOOQP'#Dx'#DxOOQP'#Cd'#CdOOQP'#DZ'#DZOOQP'#D]'#D]OOQP'#D_'#D_OOQP'#Da'#DaOOQP'#Dd'#DdOOQP'#Ds'#DsOOQP'#Dh'#DhQYQROOOOQP'#C}'#C}OOQP'#Df'#DfOOQP'#Dg'#DgOOQP'#Ea'#EaOOQP'#Do'#DoQzQROOOOQP'#Di'#DiO%zQRO,59TOOQP,59T,59TO&RQRO'#EVO&rQRO,59UOOQP,59U,59UOOQP,59h,59hO&yQRO,5:qOOQP,5:q,5:qO'QQQO,5:`O'YQQO,5:iO#wQRO,5:lO'_QRO,5:mO'fQRO,5:nO#wQRO,5:oO'mQQO,5:pO'uQQO,5:rO#wQRO,5:vO'zQQO,5:cO(PQQO,5:wO(XQQO,5:xO#wQRO,5:yO(^QQO,5:zOOQP-E7f-E7fOOQP-E7m-E7mOOQP-E7g-E7gOOQP1G.o1G.oOOQP1G.p1G.pOOQP1G0]1G0]O(cQQO1G/zO(kQQO'#EOOOQP'#Cm'#CmO#wQRO1G0TO#wQRO1G0WO(vQRO1G0XOOQP1G0X1G0XO(}QRO1G0YOOQP1G0Y1G0YO)UQRO1G0ZO)]QRO'#CyOOQO'#Dk'#DkO)dQQO1G0[OOQP1G0[1G0[O)lQQO1G0[O)qQQO'#EXOOQP'#DS'#DSO#wQRO1G0^O)yQQO1G0bO#wQRO1G/}OOQO'#Dj'#DjO*RQQO1G0cOOQP1G0c1G0cO#wQRO1G0dO*ZQQO1G0eO*`QQO1G0fOOQP7+%f7+%fO*eQQO7+%fO*jQQO,5:jOOQP,5:j,5:jO*uQQO,5:kO*zQQO7+%oO#wQRO7+%rOOQP7+%s7+%sOOQP7+%t7+%tO+PQRO7+%uOOQP7+%u7+%uO#wQRO,59eO#wQRO,59fOOQO-E7i-E7iOOQP7+%v7+%vO+WQQO7+%vO+]QQO'#DTOOQO'#Dl'#DlO+tQQO,5:sOOQP,5:s,5:sO+|QQO7+%xO+]QQO'#DYOOQO'#Dn'#DnO,RQQO7+%|OOQP7+%|7+%|O,ZQQO7+%iOOQO-E7h-E7hOOQP7+%}7+%}O,`QQO7+&OOOQP7+&P7+&PO,eQQO'#EOOOQO'#Dc'#DcO,mQQO7+&QOOQP<<IQ<<IQOOQP1G0U1G0UO,rQQO1G0VO,wQQO1G0VOOQP<<IZ<<IZO,|QQO<<I^OOQP<<Ia<<IaO-RQQO1G/PO-WQQO1G/QP#wQRO'#CyOOQP<<Ib<<IbO-]QQO'#EZOOQP'#DU'#DUO-dQQO'#DVOOQP'#EY'#EYO#wQRO,59oOOQO-E7j-E7jOOQP1G0_1G0_OOQP<<Id<<IdO#wQRO,59tOOQO-E7l-E7lOOQP<<Ih<<IhOOQP<<IT<<ITOOQP<<Ij<<IjO-kQQO,5:jOOQP<<Il<<IlO-sQQO7+%qOOQP7+%q7+%qOOQPAN>xAN>xOOQO7+$k7+$kOOQO7+$l7+$lOOQO'#Dm'#DmO-xQQO,5:uOOQP,5:u,5:uO.PQQO,59qOOQP,59q,59qO.WQQO1G/ZO.]QQO1G/`OOQP<<I]<<I]OOQO-E7k-E7kOOQP1G0a1G0aOOQP1G/]1G/]OOQO7+$u7+$uOOQO7+$z7+$z",stateData:".h~O!fOSQOS~OPZOT`OV`OY`OZ`O[`OrjO!i[O!nRO!pSO~OPmOTmOUmOVmOXmOYmOZmO[mO`mObmOdmOfmOhmOjmOlmOomOrmOumO{mO!OmO!QmO!SmO!UmO!ikO!jlO!mlO!nkO!olO!pkO~OPZOT`OV`OY`OZ`O[`OrjO!isO!nRO!pSO~O!mrO~P#wO!ouO~P#wOUyOX!SO`zOd{Of|Oh}Oj!OOl!POu!QO{!RO!O!TO!Q!UO!S!VO!U!WO!jxO~P#wO!m![O~P#wO`zOd{Of|Oh}Oj!OOl!POu!QO{!RO!jxO~P#wO!o!]O~P#wO!j!^O~P#wOT!_OV!_O~O!i!`O~O!j!eO~P#wO!j!gO~P#wO!j!lO!n!iO~O!i!nO~OT!rO~OT!sO!j!uO~OT!vO~OT!xO~OT!zO!j!yO~OT!sOb!}O!j!|O~O!j#QO~P#wO!j#RO~P#wO!j#TO~P#wOo#VO~P#wO!j#XO!n!iO~O!j#XO~O!j#^O!n#ZO~O!j#cO!n#`O~OT!sO!j#fO~O!j#hO~O!i#iO~O!j#lO~OT!sOb#nO!j#mO~OT#oO~O!j#pO~O!j#rO~P#wO!j#vO~OT#zOV#zOY#zOZ#zO[#zO!i#wO!n#yO~O!j#}O!n#ZO~O!j$OO~O!j$RO!n#`O~O!j$SO~O!j$TO~OT!sO!j!|O~O!j$VO~OT$WO~O!j$XO~O!j$YO~O!m$ZO~O!m$[O~O!j$_O~P+]O!m$aO~P+]OT!sO!j#mO~O!j$dO~O!j$fO~P+]O!m$gO~P+]O!m$hO~O!m$iO~OYZ[T[~",goto:"0T#UPPPP#VPPP#VPPPP#Z#Z#ZP#}P#ZP#ZP#ZP#ZP#ZP$Q$UP#Z#ZP#Z#ZP$[$_$c$c#ZP$k#VP#VP#VP#VP$o#VP$r$r$v$|%i%w%}&T&_&ePPP&k&oPP&s&wPPPP(_)R)X)[*O*r+f,Y,|-p.d.g.s.{/o/s/w/{0PTgOi!c`ORSZ[iqstw{|}!O!R!V!b!c!d!f!h!i!p!r!v#P#S#U#V#u#{$PR!bzT!j!P!kQ!m!PR#Y!kR!p!QT#[!n#]]#z#Z#`#w#y$^$`T#a!q#bR#k!xTmPoQiOR!XiQqRQtSSw[s[!Zqtw!d!f#SQ!d|Q!f}R#S!hQ!t!TQ!{!`U#e!t!{$UR$U#iQ!k!PR#W!kQ#]!nR#|#]Q$^#wQ$`#yT$e$^$`Q#b!qR$Q#bQoPR!YoThOiTQOiTaOiSfOijpRS[qstw|}!d!f!h#SQvZQ!c{Q!h!OQ!q!RQ!w!VQ#O!bQ#P!cS#U!i#uQ#_!pQ#d!rQ#g!vQ#q#PQ#s#UQ#t#VQ$b#{R$c$P!cTORSZ[iqstw{|}!O!R!V!b!c!d!f!h!i!p!r!v#P#S#U#V#u#{$PQ!azR#j!xR!az!cUORSZ[iqstw{|}!O!R!V!b!c!d!f!h!i!p!r!v#P#S#U#V#u#{$P!cVORSZ[iqstw{|}!O!R!V!b!c!d!f!h!i!p!r!v#P#S#U#V#u#{$P!cWORSZ[iqstw{|}!O!R!V!b!c!d!f!h!i!p!r!v#P#S#U#V#u#{$P!cXORSZ[iqstw{|}!O!R!V!b!c!d!f!h!i!p!r!v#P#S#U#V#u#{$P!cYORSZ[iqstw{|}!O!R!V!b!c!d!f!h!i!p!r!v#P#S#U#V#u#{$P!c]ORSZ[iqstw{|}!O!R!V!b!c!d!f!h!i!p!r!v#P#S#U#V#u#{$P!c^ORSZ[iqstw{|}!O!R!V!b!c!d!f!h!i!p!r!v#P#S#U#V#u#{$PR!o!QQ#{#ZQ$P#`X$]#w#y$^$`]#x#Z#`#w#y$^$`!c_ORSZ[iqstw{|}!O!R!V!b!c!d!f!h!i!p!r!v#P#S#U#V#u#{$PTbOiTcOiTdOiTeOiTnPo",nodeNames:`⚠ AnonHash LineComment Program Import Identifier import String Define define Number Boolean Char Vector Obj Lambda lambda ArgList Amp If if And and Or or Begin begin Cond cond CondClause CondElseClause else AnonFn Hole ?? Application Let let Bindings Binding PApp PVector Match match MatchClause Export export DefineExport define-export Display display Struct struct FieldList SExpr Tokens Open Close`,maxTerm:97,nodeProps:[[`group`,-18,5,7,10,11,12,13,14,15,19,21,23,25,27,32,33,35,36,42,`Expression`]],skippedNodes:[0,2],repeatNodeCount:8,tokenData:"De~RsOX#`XY'wYZ'wZ]#`]^'w^p#`pq'wqr#`rs(Yst)vtu#`uv2lvw3sxy3xyz3}z{#`{|4S|}#`}!O4S!O!PBh!P!Q#`!Q![;m![!]#`!]!^Ch!^!}#`!}#ODP#O#P#`#P#QDU#Q#o#`#o#pDZ#p#q#`#q#rD`#r;'S#`;'S;=`'q<%lO#`~#e_T~OX#`Z]#`^p#`qr#`sv#`z!O#`!O!P$d!P!]#`!^!}#`#O#P#`#Q#o#`#p#q#`#r;'S#`;'S;=`'q<%lO#`~$g_OX%fZ]%f^p%fqr%fsu%fuv&mz!O%f!P!]%f!^!}%f#O#P%f#Q#o%f#p#q%f#r;'S%f;'S;=`&g<%lO%f~%k^T~OX%fZ]%f^p%fqr%fsv%fz!O%f!P!]%f!^!}%f#O#P%f#Q#o%f#p#q%f#r;'S%f;'S;=`&g<%lO%f~&jP;=`<%l%f~&r_T~OX%fZ]%f^p%fqr%fsv%fvw%fz!O%f!P!]%f!^!}%f#O#P%f#Q#o%f#p#q%f#r;'S%f;'S;=`&g<%lO%f~'tP;=`<%l#`~'|S!f~XY'wYZ'w]^'wpq'w~(]VOr(Yrs(rs#O(Y#O#P(w#P;'S(Y;'S;=`)p<%lO(Y~(wOV~~(zRO;'S(Y;'S;=`)T;=`O(Y~)WWOr(Yrs(rs#O(Y#O#P(w#P;'S(Y;'S;=`)p;=`<%l(Y<%lO(Y~)sP;=`<%l(Y~){cT~OX#`Z]#`^p#`qr#`sv#`z!O#`!O!P$d!P!]#`!^!}#`#O#P+W#Q#Y#`#Y#Z1f#Z#h#`#h#i1f#i#o#`#p#q#`#r;'S#`;'S;=`'q<%lO#`~+]mT~OX-WZ]-W^p-Wqr-Wrs.^sv-Wvx.^z{.c{|.c|}-W}!O.c!O!P0[!P!Q-W!Q![.c![!]-W!]!^.^!^!_-W!_!`.c!`!c-W!c!}.c#O#P-W#Q#R-W#R#S.c#S#T-W#T#o.c#p#q-W#r;'S-W;'S;=`1`<%lO-W~-__[~T~OX#`Z]#`^p#`qr#`sv#`z!O#`!O!P$d!P!]#`!^!}#`#O#P#`#Q#o#`#p#q#`#r;'S#`;'S;=`'q<%lO#`~.cO[~~.jj[~T~OX#`Z]#`^p#`qr#`sv#`z{.c{|.c|}#`}!O.c!O!P$d!P!Q#`!Q![.c![!]#`!^!_#`!_!`.c!`!c#`!c!}.c#O#P#`#Q#R#`#R#S.c#S#T#`#T#o.c#p#q#`#r;'S#`;'S;=`'q<%lO#`~0a_[~OX%fZ]%f^p%fqr%fsu%fuv&mz!O%f!P!]%f!^!}%f#O#P%f#Q#o%f#p#q%f#r;'S%f;'S;=`&g<%lO%f~1cP;=`<%l-W~1m_Z~T~OX#`Z]#`^p#`qr#`sv#`z!O#`!O!P$d!P!]#`!^!}#`#O#P#`#Q#o#`#p#q#`#r;'S#`;'S;=`'q<%lO#`~2q`T~OX#`Z]#`^p#`qr#`sv#`vw#`z!O#`!O!P$d!P!]#`!^!}#`#O#P#`#Q#o#`#p#q#`#r;'S#`;'S;=`'q<%lO#`~3xOb~~3}O!i~~4SO!j~~4XaT~OX#`Z]#`^p#`qr#`sv#`z!O#`!O!P5^!P!Q#`!Q![;m![!]#`!^!}#`#O#P#`#Q#o#`#p#q#`#r;'S#`;'S;=`'q<%lO#`~5aaOX%fZ]%f^p%fqr%fsu%fuv&mz!O%f!P!Q%f!Q![6f![!]%f!^!}%f#O#P%f#Q#o%f#p#q%f#r;'S%f;'S;=`&g<%lO%f~6mdY~T~OX%fZ]%f^p%fqr%fsv%fz!O%f!P!Q%f!Q![6f![!]%f!^!g%f!g!h7{!h!}%f#O#P%f#Q#X%f#X#Y7{#Y#o%f#p#q%f#r;'S%f;'S;=`&g<%lO%f~8QcT~OX%fZ]%f^p%fqr%fsv%fz{%f{|9]|}%f}!O9]!P!Q%f!Q![:d![!]%f!^!}%f#O#P%f#Q#o%f#p#q%f#r;'S%f;'S;=`&g<%lO%f~9b`T~OX%fZ]%f^p%fqr%fsv%fz!O%f!P!Q%f!Q![:d![!]%f!^!}%f#O#P%f#Q#o%f#p#q%f#r;'S%f;'S;=`&g<%lO%f~:k`Y~T~OX%fZ]%f^p%fqr%fsv%fz!O%f!P!Q%f!Q![:d![!]%f!^!}%f#O#P%f#Q#o%f#p#q%f#r;'S%f;'S;=`&g<%lO%f~;teY~T~OX#`Z]#`^p#`qr#`sv#`z!O#`!O!P=V!P!Q#`!Q![;m![!]#`!^!g#`!g!h>m!h!}#`#O#P#`#Q#X#`#X#Y>m#Y#o#`#p#q#`#r;'S#`;'S;=`'q<%lO#`~=[eY~OX%fZ]%f^p%fqr%fsu%fuv&mz!O%f!P!Q%f!Q![6f![!]%f!^!g%f!g!h7{!h!}%f#O#P%f#Q#X%f#X#Y7{#Y#o%f#p#q%f#r;'S%f;'S;=`&g<%lO%f~>rdT~OX#`Z]#`^p#`qr#`sv#`z{#`{|@Q|}#`}!O@Q!O!P$d!P!Q#`!Q![A[![!]#`!^!}#`#O#P#`#Q#o#`#p#q#`#r;'S#`;'S;=`'q<%lO#`~@VaT~OX#`Z]#`^p#`qr#`sv#`z!O#`!O!P$d!P!Q#`!Q![A[![!]#`!^!}#`#O#P#`#Q#o#`#p#q#`#r;'S#`;'S;=`'q<%lO#`~AcaY~T~OX#`Z]#`^p#`qr#`sv#`z!O#`!O!P$d!P!Q#`!Q![A[![!]#`!^!}#`#O#P#`#Q#o#`#p#q#`#r;'S#`;'S;=`'q<%lO#`~BkP!Q![Bn~BsRY~!Q![Bn!g!hB|#X#YB|~CPR{|CY}!OCY!Q![C`~C]P!Q![C`~CePY~!Q![C`~CmSQ~OYChZ;'SCh;'S;=`Cy<%lOCh~C|P;=`<%lCh~DUO!n~~DZO!m~~D`O!p~~DeO!o~",tokenizers:[es,0],topRules:{Program:[0,3],Tokens:[1,55]},specialized:[{term:5,get:e=>ts[e]||-1}],tokenPrec:616});function rs(e){let t=[0];for(let n=0;n<e.length;n++)e[n]===`
`&&t.push(n+1);return t}function is(e,t){let n=0,r=t.length-1;for(;n<r;){let i=n+r+1>>1;t[i]<=e?n=i:r=i-1}return at(n+1,e-t[n]+1,e)}function as(e){let t=rs(e),n=[],r=ns.parse(e).cursor();do if(r.name===`LineComment`){let{from:i,to:a}=r;n.push({line:e.slice(i,a).trimEnd(),range:yr(is(i,t),is(Math.max(i,a-1),t))})}while(r.next());return n}function os(e){switch(e.tag){case`prog`:return e.body;case`define`:return[e.name,e.value];case`defexport`:return[e.name,e.value];case`export`:return e.names;case`display`:return[e.value];case`stmtexp`:return[e.expr];case`struct`:return[e.name,...e.fields];case`app`:return[e.head,...e.args];case`lam`:return[...e.params,...e.restParam?[e.restParam]:[],e.body];case`let`:return[...e.bindings.flatMap(e=>[e.pat,e.value]),e.body];case`begin`:case`and`:case`or`:return e.exps;case`anonfn`:return[e.body];case`if`:return[e.guard,e.ifB,e.elseB];case`match`:return[e.scrutinee,...e.branches.flatMap(e=>[e.pat,e.body])];case`cond`:return[...e.branches.flatMap(e=>[e.test,e.body]),...e.elseBody===void 0?[]:[e.elseBody]];case`pctor`:return[e.name,...e.args];case`pvec`:return e.args;case`vec`:return e.exps;case`obj`:return e.pairs.flatMap(e=>[e.key,e.value]);case`unknown`:return e.parts;case`import`:case`lit`:case`id`:case`hole`:case`pwild`:case`plit`:return[]}}function ss(e,t){return e?[...e,...t]:[...t]}function cs(e,t){if(t.length===0)return;let n=os(e);if(n.length===0){e.dangling=ss(e.dangling,t);return}let r=0,i=[],a=null,o=e=>{a?.range.end.line===e.range.begin.line?a.trailing=ss(a.trailing,[e]):i.push(e)};for(let e of n){for(;r<t.length&&t[r].range.end.idx<e.range.begin.idx;)o(t[r++]);i.length>0&&(e.leading=ss(e.leading,i),i=[]);let n=[];for(;r<t.length&&t[r].range.end.idx<=e.range.end.idx;)n.push(t[r++]);n.length>0&&cs(e,n),a=e}for(;r<t.length;)o(t[r++]);i.length>0&&(e.dangling=ss(e.dangling,i))}function ls(e,t){t.length!==0&&cs(e,[...t].sort((e,t)=>e.range.begin.idx-t.range.begin.idx))}var us=/^[+-]?\d+$/,ds=/^[+-]?(\d+|(\d*\.\d+)|(\d+\.\d*))([eE][+-]?\d+)?$/;function fs(e){return us.test(e)?parseInt(e):parseFloat(e)}function ps(e,t){if(e.length===0)throw new A(`parseStringLiteral`,`Empty string literal (with no quote!)`);if(!e.startsWith(`"`))throw new S(`Parser`,`String literal must begin with a quote`,void 0,t);let n=``;for(let r=1;r<e.length;r++)if(e[r]===`"`)return n;else if(e[r]===`\\`){if(r+1>=e.length)throw new S(`Parser`,`Escape character "\\" cannot occur at the end of a string.`,void 0,t);let i=e[r+1];switch(i){case`a`:n+=`\x07`;break;case`b`:n+=`\b`;break;case`t`:n+=`	`;break;case`n`:n+=`
`;break;case`v`:n+=`\v`;break;case`f`:n+=`\f`;break;case`r`:n+=`\r`;break;case`e`:n+=`\x1B`;break;case`"`:n+=`"`;break;case`'`:n+=`'`;break;case`\\`:n+=`\\`;break;default:if(i>=`0`&&i<=`9`)throw new S(`Parser`,`Octal escape codes not supported`,void 0,t);if(i===`x`)throw new S(`Parser`,`Hex escape codes not supported`,void 0,t);if(i===`u`||i===`U`)throw new S(`Parser`,`Unicode escape codes not supported`,void 0,t);i===`
`||(n+=i)}r+=1}else n+=e[r];return n}function ms(e,t){let n=e.slice(2);if(n.length===1)return l(n);if(In.has(n))return l(In.get(n));throw new S(`Parser`,`Invalid character literal: ${e}`,void 0,t)}function hs(e){return!us.test(e)&&!ds.test(e)&&e!==`#t`&&e!==`#f`&&e!==`null`&&!e.startsWith(`"`)&&!e.startsWith(`#\\`)&&e.length>0}var gs=[`??`,`and`,`begin`,`cond`,`define`,`define-export`,`else`,`export`,`if`,`import`,`display`,`lambda`,`let`,`match`,`or`,`struct`];function _s(e,t){try{return e()}catch(e){if(t(e))throw e;return}}var vs=Symbol(`##SCAMPER_TAGGED##`);function ys(e,t){return{[vs]:e,value:t}}function bs(e){return typeof e==`object`&&!!e&&vs in e}function xs(e,t){return bs(e)&&e[vs]===t}function Ss(e){let t=[];for(let n=0;n<e.length;n+=2)t.push([e[n],e[n+1]]);return t}var Cs=e=>/\s/.test(e),ws={Beginning:`beginning`,PrePredicate:`pre-predicate`},Ts=class extends sa{constructor(e,t){super(`Error while parsing param in doc string: ${e}`,t)}},Es=class extends Ts{loc;constructor(e,t,n){super(t,n),this.loc=e}},Ds=class extends Ts{},Os=class extends Ts{};function ks(e){let t=e.shift();if(t===void 0)throw new A(`Docstring.parseSingleParam`,`Doc lines expected to be not empty when calling parseSingleParam`);let n=_s(()=>Ms(t),Is);if(!n)return e.unshift(t),ec.Description;let{param:r,beginningWhitespaces:i}=n,a=e.shift();if(a===void 0)throw H(`Doc string is missing function description`,t.range);if(r.description=_s(()=>Ps(a,i),Is),r.description===void 0)return e.unshift(a),r;let o=a.range;for(;e.length>0;){let t=e.shift();if(t===void 0)throw H(`Doc string is missing function description`,a.range);o=t.range;let n=_s(()=>Ps(t,i),Is);if(n===void 0)return e.unshift(t),r;r.description+=` `+n}throw H(`Doc string is missing function description`,o)}var As=1,js=1;function Ms(e){let t=Fs(e,As,ws.Beginning),{line:n,range:r}=e,i=n.slice(t).split(`:`);if(i.length<2)throw new Ds(`Line is missing separating colon between name and predicate`,r);let[a,...o]=i,s=o.join(`:`),c=a.trimEnd(),l=[];hs(c)?c.startsWith(`_`)?l.push(`Identifiers cannot begin with "_" unless inside of patterns`):gs.includes(c)&&l.push(`The identifier "${c}" is a reserved word and cannot be used as a variable name`):l.push(`Expected an identifier`);let u=l.length>0?`<error>`:c;if(l.length>0)throw new Os(`Name field is malformed, ${l[0]}`,r);let d=Fs({line:s,range:r},js,ws.PrePredicate),{program:f,diagnostics:p}=Xu(s.slice(d).trim());if(!f||p.length>0||f.length>1)throw new Os(`Predicate field is malformed${p.length>0?`, `+p[0].message:``}`,r);if(f.length<1)throw new Ds(`Predicate field is missing`,r);let m=f[0];if(!Pe(m))throw new Os(`Predicate should be an expression`,r);if(!Qs(m.expr))throw new Os(`Predicate should be either a simple predicate identifier or a complex predicate application`,r);let h=m.expr;return h.range=r,{param:{name:u,predicate:h,range:r},beginningWhitespaces:t}}var Ns=1;function Ps(e,t){let n=Fs(e,t+Ns,ws.Beginning);return e.line.slice(n).trim()}function Fs({line:e,range:t},n,r){let i=0;for(let a of e)if(Cs(a))i++;else{if(i<n)throw new Es(r,`Line does not have enough ${r} whitespace, expected at least ${n.toString()} but got ${i.toString()}`,t);break}return i}function Is(e){return!(e instanceof Es)||e.loc!==ws.Beginning}function Ls(e){let t=``;for(;e.length>0;){let n=e.shift();if(n===void 0)throw new A(`Docstring.parseFunctionDescription`,`Atomicity violation: doc lines changed while parsing?`);if(n.line.startsWith(`@`))return e.unshift(n),{stage:ec.Tags,description:t.trim()};t+=n.line+` `}return t.trim()}function Rs(e){return typeof e.contents==`object`&&e.contents!==null&&`functionCall`in e.contents&&`result`in e.contents}var zs=` -> `;function Bs(e,t,n){throw H(`Error in @example tag: ${e}${n?`, ${n}`:``}`,t)}function Vs(e,t,n){let{program:r,diagnostics:i}=Xu(e.trim());(!r||i.length>0)&&Bs(`${n} is malformed`,t,i[0]?.message),r.length<1&&Bs(`${n} is missing`,t),r.length>1&&Bs(`more than one expression found in ${n}`,t);let a=r[0];return a.range=t,a}da(`@example`,(e,t)=>{let n=e.split(zs);n.length<2&&Bs(`missing separator, expected "expression -> result"`,t);let r=n[0],i=n.slice(1).join(zs),a=Vs(r,t,`function call`);Pe(a)||Bs(`function call should be an expression`,t);let o=a.expr;Be(o)||Bs(`function call should be an application expression`,t);let s=Vs(i,t,`result`);return Pe(s)||Bs(`result should be an expression`,t),{tag:`@example`,contents:{functionCall:o,result:s.expr},range:t}});var Hs=[`null`];function Us(e,t,n=!1){if(!hs(e)&&!(n&&Hs.includes(e)))throw H(`Expected an identifier`,t);if(e.startsWith(`_`))throw H(`Identifiers cannot begin with "_" unless inside of patterns`,t);if(gs.includes(e))throw H(`The identifier "${e}" is a reserved word and cannot be used as a variable name`,t)}function Ws({line:e,range:t}){if(e.startsWith(` `))throw H(`Function signature cannot start with whitespace`,t);if(!e.startsWith(`(`)||!e.endsWith(`)`))throw H(`Malformed function signature`,t);let n=e.slice(1,-1).trim().split(/\s+/).filter(e=>e.length>0);if(n.length===0)throw H(`Function signature is missing`,t);let[r,...i]=n;Us(r,t);let a=i.indexOf(`&`),o,s;if(a===-1)o=i;else{if(a!==i.length-2)throw H(`Malformed rest parameter: expected a single "&" immediately before the final (rest) parameter name`,t);o=i.slice(0,a),s=i[a+1]}if(i.filter(e=>e===`&`).length>1)throw H(`Malformed function signature: more than one "&" found`,t);let c=o.findIndex(Gs),l=c===-1?[]:o.slice(c),u=c===-1?o:o.slice(0,c);if(!l.every(Gs))throw H(`Malformed function signature: a required parameter cannot follow an optional one`,t);let d=e=>e.map(e=>(Ks(e,t),Us(e,t),P(e,t))),f=d(u),p=d(l.map(e=>e.slice(1,-1))),m;return s!==void 0&&(Ks(s,t),Us(s,t),m=P(s,t)),{tag:`app`,head:P(r,t),args:f,optArgs:p,restParam:m,range:t}}function Gs(e){return e.length>2&&e.startsWith(`[`)&&e.endsWith(`]`)}function Ks(e,t){if(e===`&`||e.includes(`[`)||e.includes(`]`))throw H(`Malformed parameter "${e}": an optional parameter is written as a name in one pair of brackets, e.g. "[end]"`,t)}function qs({line:e,range:t}){let{program:n,diagnostics:r}=Xu(e);if(!n||r.length>0||n.length>1)throw H(`Malformed predicate field`,t);if(n.length<1)throw H(`Predicate field is missing`,t);let i=n[0];if(!Pe(i))throw H(`Not a contract signature`,t);if(!Qs(i.expr))throw H(`Not a contract signature. Expected a variable or variable application`,t);let a=i.expr;return a.range=t,a}function Js({line:e,range:t}){return e.trimStart().startsWith(`(`)?Ys(e,t):Xs(e,t)}function Ys(e,t){let n=` -> `,[r,...i]=e.split(n);if(e.split(n).length<2)throw H(`Missing separator in doc string signature`,t);return{function:Ws({line:r,range:t}),predicate:qs({line:i.join(n),range:t}),range:t,isConstant:!1}}function Xs(e,t){let n=e.indexOf(`:`);if(n===-1)throw H(`Missing separator in doc string signature: expected "(name ...) -> predicate" or "name: predicate"`,t);let r=e.slice(0,n).trim();if(r.includes(` `))throw H(`A constant signature names one binding and takes no parameters`,t);Us(r,t,!0);let i=qs({line:e.slice(n+1),range:t});return{function:{tag:`app`,head:P(r,t),args:[],optArgs:[],range:t},predicate:i,range:t,isConstant:!0}}function Zs(e){return nn(e.head)&&e.args.every(e=>nn(e)||Be(e)&&Zs(e))}function Qs(e){return nn(e)||Be(e)&&Zs(e)}var $s=Symbol(`ParseStageTag`),ec={Params:ys($s,`params`),Description:ys($s,`description`),Tags:ys($s,`tags`)};function tc(e){let t=e.shift();if(t===void 0)throw new A(`Docstring.parseDocString`,`Attempted to parse docstring from comment block with no doc lines!`);let n=t.range,r=(e.at(-1)??t).range,i=Js(t),a=[],o=[],s=new Set(i.function.optArgs.map(e=>e.name)),c,l=``,u=[],d=ec.Params;for(;e.length>0;)switch(d){case ec.Params:{let t=ks(e);if(xs(t,$s)){let e=i.function.args.length+i.function.optArgs.length+ +!!i.function.restParam;if(a.length+o.length+ +!!c!==e)throw H(i.function.restParam&&!c?`Rest parameter "${i.function.restParam.name}" was declared in the signature but not documented`:`Encountered function description before all parameters were described`,n);nc(a,i.function.args,n),nc(o,i.function.optArgs,n),d=t}else t.name===i.function.restParam?.name?c=t:s.has(t.name)?o.push(t):a.push(t);break}case ec.Description:{let t=Ls(e);typeof t==`object`&&`stage`in t?{stage:d,description:l}=t:l=t;break}case ec.Tags:ua(e,u)}if(l===``)throw H(`Docstring must have a function description`,r);return{signature:i,params:a,optParams:o,restParam:c,description:l,tags:u,range:yr(n.begin,r.end)}}function nc(e,t,n){let r=e.findIndex((e,n)=>n>=t.length||e.name!==t[n].name);if(r===-1)return;let i=e[r].name;throw H(r>=t.length?`Parameter "${i}" is not declared in the signature`:`Parameter "${i}" does not match the signature, which declares "${t[r].name}" in that position`,n)}var rc=`;;; `;function ic({line:e,range:t}){let[n,...r]=e.split(rc);if(r.length!==0&&n===``)return{line:r.join(rc),range:t}}function ac(e){return e.map(ic).filter(e=>e!==void 0)}function oc(e){let t=ac(e);if(t.length===0)return{diagnostics:[]};try{return{doc:tc(t),diagnostics:[]}}catch(e){if(e instanceof sa)return{diagnostics:[q(`Docstring`,`warning`,e.message,e.range)]};throw e}}var sc=[{name:`cons`,fields:2},{name:`pair`,fields:2},{name:`list`,fields:`any`},{name:`vector`,fields:`any`},{name:`leaf`,fields:0},{name:`node`,fields:3},{name:`scene`,fields:3},{name:`image-at`,fields:3},{name:`image-at/center`,fields:3},{name:`bitmap`,fields:3},...`reactive-file-chooser.ref.audio-pipeline.dur.dynamics.empty.event-note.instrument.mod.note.note-event.note-freq.noteHandlers.par.percussion.pickup.rest.sample.seq.tempo.trigger.above.beside.ellipse.font.hsv.overlay.overlayOffset.path.reactive-image-file.rectangle.rgb.rotate.text.triangle.wedge.withDash.dataset.plot.event-button-click.event-key-down.event-key-up.event-mouse-click.event-mouse-hover.event-timer.subscription.regex.rex-any-char.rex-any-of.rex-char-antiset.rex-char-range.rex-char-set.rex-concat.rex-empty.rex-none.rex-optional.rex-repeat.rex-repeat-0.rex-string.gradescope-test-result.gradescope-test-suite-output.test-result-error-exn.test-result-error-expected.test-result-error-gen.test-result-ok`.split(`.`).map(e=>({name:e,fields:`any`}))],cc=[`define`,`define-export`,`display`,`export`,`import`,`struct`],lc=ns.configure({top:`Tokens`}),uc={"(":`)`,"[":`]`,"{":`}`},dc=RegExp(`^\\(\\s*(?:${cc.join(`|`)})(?:[\\s()\\[\\]{}"]|$)`,`gm`),fc=(e,t,n)=>({message:`This "${e[t]}" is never closed`+(n===1?`.`:`: ${String(n)} closing brackets are missing.`),from:t,to:t+1});function pc(e,t){let n=t;for(;n>0;){let t=e.lastIndexOf(`
`,n-2)+1;if(!/^[ \t]*;/.test(e.slice(t,n)))break;n=t}return n}function mc(e){let t=[...e.matchAll(dc)].map(t=>pc(e,t.index)),n=[...new Set([0,...t,e.length])];return n.slice(1).map((t,r)=>_c(e,n[r],t))}function hc(e,t,n){let r=gc(e,t,n);return r.some(e=>e.name===`Unclosed`)?[...e.slice(t,n).matchAll(/[^\n]+/g)].flatMap(({index:n,0:r})=>{let i=t+n,a=i+r.trimEnd().length,o=gc(e,i,a),s=o.findIndex(e=>e.name===`Unclosed`);return s<0?o:[...o.slice(0,s),{...o[s],to:a}]}):r}function gc(e,t,n){let r=[],i=lc.parse(e.slice(t,n));for(let n=i.topNode.firstChild;n!==null;n=n.nextSibling){let i=n.type.isError&&e[t+n.from]===`"`;r.push({name:i?`Unclosed`:n.name,from:t+n.from,to:t+n.to})}return r}function _c(e,t,n){let r=[],i=[],a=[],o=[],s=[],c=(t,n,c=``)=>{let l=s.splice(t);if(l.length===0)return;let u=l.map(t=>uc[e[t]]).reverse();r.push({at:n,insert:c+u.join(``)}),i.push(fc(e,l[0],l.length)),o.push(...l),t===0&&a.push({from:l[0],to:n+1})};for(let{name:o,from:l,to:u}of hc(e,t,n))if(o===`Unclosed`){let t=/[^\\](?:\\\\)*\\$/.test(e.slice(l,u));r.push({at:u,insert:t?`\\"`:`"`}),i.push({message:`This string is never closed.`,from:l,to:l+1})}else if(o===`Open`)s.push(l);else if(o===`Close`){let t=s.findLastIndex(t=>uc[e[t]]===e[l]);if(t<0){r.push({at:l}),i.push({message:`This "${e[l]}" does not close anything.`,from:l,to:u});continue}c(t+1,l);let[n]=s.splice(t);t===0&&a.push({from:n,to:u})}return c(0,n===e.length?n:n-1,`
`),{...vc(e,t,n,r),repairs:i,forms:a,unclosed:o}}function vc(e,t,n,r){let i=``,a=t,o=[];for(let{at:t,insert:n}of r)i+=e.slice(a,t),a=t,n===void 0?(i+=` `,a=t+1):(o.push({from:i.length,to:i.length+n.length,at:t}),i+=n);return i+=e.slice(a,n),{text:i,toSource:e=>{let n=o.findLast(t=>t.from<=e);return n===void 0?t+e:e<n.to?n.at:n.at+(e-n.to)}}}function yc(e){let t=[0];for(let n=0;n<e.length;n++)e[n]===`
`&&t.push(n+1);return t}function bc(e,t){let n=0,r=t.length-1;for(;n<r;){let i=n+r+1>>1;t[i]<=e?n=i:r=i-1}return at(n+1,e-t[n]+1,e)}var xc=class{src;lineStarts;parsed;diagnostics;allowInternalNames;folder;anonFnDepth=0;constructor(e,t,n,r,i=!1,a){this.src=e,this.lineStarts=t,this.parsed=n,this.diagnostics=r,this.allowInternalNames=i,this.folder=a}range(e){return this.rangeOf(this.parsed.toSource(e.from),this.parsed.toSource(Math.max(e.from,e.to-1)))}errorRange(e){let{begin:t,end:n}=this.range(e),r=Math.max(0,this.src.slice(0,n.idx+1).trimEnd().length-1);return this.rangeOf(Math.min(t.idx,r),r)}written(e){let{begin:t,end:n}=this.errorRange(e);return this.src.slice(t.idx,n.idx+1)}isUnclosed(e){return this.parsed.unclosed.includes(this.parsed.toSource(e.from))}report(e,t){this.diagnostics.push(q(`Parse`,`error`,t,this.errorRange(e)))}rangeOf(e,t){return yr(bc(e,this.lineStarts),bc(t,this.lineStarts))}text(e){return this.parsed.text.slice(e.from,e.to)}};function Y(e){let t=[],n=e.firstChild;for(;n;)n.type.name!==`LineComment`&&t.push(n),n=n.nextSibling;return t}var Sc=new Set([`ArgList`,`FieldList`,`Bindings`,`Binding`,`CondClause`,`CondElseClause`,`MatchClause`]);function Cc(e){return e.flatMap(e=>Sc.has(e.type.name)?[e,...Cc(Y(e))]:[e])}var wc={Lambda:`lambda expression (a list of parameters and a body)`,If:`if expression (a guard, an if-branch, and an else-branch)`,Let:`let expression (a list of bindings and a body)`,Cond:`cond expression (a list of [test body] branches, optionally ending in [else body])`,Match:`match expression (a scrutinee and a list of [pattern body] branches)`,And:`and expression`,Or:`or expression`,Begin:`begin expression (at least one sub-expression)`,AnonFn:`anonymous function #(...)`,Application:`function application`,Vector:`vector literal`,Obj:`map literal (an even number of key/value expressions)`,PApp:`constructor pattern`,PVector:`vector pattern`,Import:`import statement (a built-in library name, or a quoted file name)`,Define:`define statement (a name and a value)`,Export:`export statement (a list of names to export)`,DefineExport:`define-export statement (a name and a value)`,Display:`display statement (a value to display)`,Struct:`struct statement (a name and a list of fields)`};function Tc(e,t){if(t.type.isError){e.report(t,`Malformed syntax.`);return}let n=wc[t.type.name]??`${t.type.name.toLowerCase()} expression`;e.report(t,`Malformed ${n}.`)}function Ec(e,t){let n=t.findLast(e=>!e.type.isError);return n?.lastChild?.type.isError===!0&&n.to===e.to&&t.every(t=>!t.type.isError||t.from===e.to)}function Dc(e,t){let n=Cc(Y(t));(t.type.isError||n.some(e=>e.type.isError))&&!e.isUnclosed(t)&&!Ec(t,n)&&Tc(e,t);for(let t of n)!t.type.isError&&!Sc.has(t.type.name)&&Dc(e,t)}var Oc=(e,t)=>t.type.isError&&/[^\s)\]}]/.test(e.text(t)),kc=e=>e.type.is(`Expression`),Ac=e=>e.type.name===`Identifier`;function jc(e,t,n=Y(t)){return ee(e.written(t),Jc(e,n),e.range(t))}function Mc(e,t){let{end:n}=e.range(t),r=Y(t).findLast(e=>!e.type.isError),i=r===void 0?n.idx:e.range(r).end.idx+1;return ee(``,[],e.rangeOf(Math.min(i,n.idx),n.idx))}function Nc(e,t,n){try{return n(Pc(e,t,e.text(t)),e.range(t))}catch(n){if(!(n instanceof S))throw n;return e.report(t,n.message),jc(e,t)}}function Pc(e,t,n){switch(t.type.name){case`Number`:return fs(n);case`String`:return ps(n,e.range(t));case`Boolean`:return n===`#t`;case`Char`:return ms(n,e.range(t));default:throw new A(`lezer-bridge.leafValue`,`Unexpected leaf node: ${t.type.name}`)}}var Fc=(e,t)=>t.type.name===`Identifier`&&e.text(t)===`null`;function Ic(e){return e===`%`||e===`%&`||/^%[1-9][0-9]*$/.test(e)}function Lc(e){return e.length>4&&e.startsWith(`##`)&&e.endsWith(`##`)}function Rc(e,t,n){let{qualifier:r,member:i}=_r(n);for(let a of[r,i]){if(gs.includes(a)||a.startsWith(`%`)){e.report(t,`The qualified name "${n}" is invalid: "${a}" is not a valid name`);return}if(Lc(a)&&!e.allowInternalNames){e.report(t,zc(a));return}}return n}function zc(e){return`The identifier "${e}" is reserved for Scamper's internal use and cannot be used in a program`}function Bc(e,t,n=`Expected an identifier`,r=!1,i=!1){let a=e.text(t);if(gs.includes(a))e.report(t,`The identifier "${a}" is a reserved word and cannot be used as a variable name`);else if(t.type.name!==`Identifier`)e.report(t,n);else{if(Zr(a)){if(!i){e.report(t,`Qualified names (like "${a}") may only be used as variable references, not as a binding name`);return}return Rc(e,t,a)}if(Lc(a)&&!e.allowInternalNames)e.report(t,zc(a));else{if(a.startsWith(`%`)){if(!Ic(a)){e.report(t,`The identifier "${a}" is invalid: identifiers cannot begin with "%" (only "%", "%1", ..., "%k", and "%&" may, and only inside an anonymous function #(...))`);return}if(!r){e.report(t,`The identifier "${a}" cannot be used as a binding name`);return}if(e.anonFnDepth===0){e.report(t,`The identifier "${a}" can only be used inside an anonymous function #(...)`);return}}return a}}}function Vc(e,t,n=`Expected an identifier`,r=!1,i=!1){let a=Bc(e,t,n,r,i);return a===void 0?void 0:P(a,e.range(t))}function Hc(e,t){return t.filter(Ac).map(t=>Vc(e,t)).filter(e=>e!==void 0)}function Uc(e,t){let n=[],r=e.range(t).begin.line-1,i=t.prevSibling;for(;i?.type.name===`LineComment`;){let t=e.range(i);if(t.begin.line!==r)break;let a=i.prevSibling;if(a!==null&&e.range(a).end.line===t.begin.line)break;n.unshift({line:e.text(i),range:t}),r=t.begin.line-1,i=a}return n.length>0?n:void 0}var Wc=new Set([`Number`,`Identifier`,`String`,`Boolean`,`Char`,`PApp`,`PVector`]),Gc=e=>Wc.has(e.type.name),Kc=(e,t)=>t.filter(t=>Gc(t)||Oc(e,t)).map(t=>qc(e,t));function qc(e,t){if(t.type.isError)return jc(e,t);let n=e.range(t),r=Y(t);switch(t.type.name){case`Number`:case`String`:case`Boolean`:case`Char`:return Nc(e,t,Ci);case`Identifier`:{if(Fc(e,t))return Ci(null,n);let r=Vc(e,t,`Expected a valid constructor name`);return r===void 0?jc(e,t):r.name===`_`?Cn(n):r}case`PApp`:{if(r.length===0)return Ci(null,n);let i=Vc(e,r[0],`The first element of a pattern list must be a constructor name`);return i===void 0?jc(e,t):un(i,Kc(e,r.slice(1)),n)}case`PVector`:return Hi(Kc(e,r),n);default:throw new A(`lezer-bridge.patFromNode`,`Unexpected pattern node: ${t.type.name}`)}}function Jc(e,t){return t.filter(t=>kc(t)||Oc(e,t)).map(t=>Xc(e,t))}function X(e,t,n,r){let i=r.filter(kc),a=Jc(e,i.length<t?r:i);return Array.from({length:t},(t,r)=>a.at(r)??Mc(e,n))}function Yc(e,t){let n=Y(t),r=n.findIndex(e=>!e.type.isError);return r<0||!Gc(n[r])?[Mc(e,t),X(e,1,t,n)[0]]:[qc(e,n[r]),X(e,1,t,n.slice(r+1))[0]]}function Xc(e,t){if(t.type.isError)return jc(e,t);let n=e.range(t),r=Y(t);switch(t.type.name){case`Number`:case`String`:case`Boolean`:case`Char`:return Nc(e,t,B);case`Identifier`:return Fc(e,t)?B(null,n):Vc(e,t,`Expected an identifier`,!0,!0)??jc(e,t,[]);case`Hole`:return si(n);case`Vector`:return Ai(Jc(e,r),n);case`Obj`:{let i=Jc(e,r);return i.length%2!=0&&(r.some(e=>e.type.isError)||e.report(t,`A map literal must have an even number of expressions (alternating keys and values), but this one has ${i.length.toString()}`),i.push(Mc(e,t))),$n(Ss(i).map(([e,t])=>({key:e,value:t})),n)}case`Lambda`:{let i=r.find(e=>e.type.name===`ArgList`),a=i===void 0?[]:Y(i),o=a.findIndex(e=>e.type.name===`Amp`),s=Hc(e,o<0?a:a.slice(0,o)),c=o<0?void 0:Hc(e,a.slice(o+1)).at(0),[l]=X(e,1,t,r);return F(s,l,n,c)}case`If`:{let[i,a,o]=X(e,3,t,r);return R(i,a,o,n)}case`And`:return _t(Jc(e,r),n);case`Or`:return Kn(Jc(e,r),n);case`Begin`:{let i=Jc(e,r);return pi(i.length===0?[Mc(e,t)]:i,n)}case`AnonFn`:{e.anonFnDepth>0&&e.report(t,`Anonymous functions #(...) cannot be nested`),e.anonFnDepth++;let[i]=X(e,1,t,r);return e.anonFnDepth--,o(i,n)}case`Application`:{let t=Jc(e,r);return t.length===0?B(null,n):I(t[0],t.slice(1),n)}case`Let`:{let i=r.find(e=>e.type.name===`Bindings`),a=(i===void 0?[]:Y(i)).filter(e=>e.type.name===`Binding`).map(t=>{let[n,r]=Yc(e,t);return{pat:n,value:r}}),[o]=X(e,1,t,r);return L(a,o,n)}case`Cond`:{let t=r.filter(e=>e.type.name===`CondClause`).map(t=>{let[n,r]=X(e,2,t,Y(t));return{test:n,body:r}}),i=r.find(e=>e.type.name===`CondElseClause`),a=i===void 0?void 0:X(e,1,i,Y(i))[0];return Nr(t,n,a)}case`Match`:{let[i]=X(e,1,t,r),a=r.filter(e=>e.type.name===`MatchClause`).map(t=>{let[n,r]=Yc(e,t);return{pat:n,body:r}});return Dr(i,a,n)}default:throw new A(`lezer-bridge.expFromNode`,`Unexpected expression node: ${t.type.name}`)}}var Zc=(e,t,n)=>Ii(jc(e,t,n),e.range(t));function Qc(e,t){let n=Y(t).filter(t=>!t.type.isError||Oc(e,t)),r=n.slice(n.findIndex(e=>!e.type.isError)+1);return r.length>0&&Ac(r[0])?{name:Vc(e,r[0]),rest:r.slice(1)}:{rest:r}}function $c(e,t){let n=e.range(t),[,r,i]=Y(t).filter(e=>!e.type.isError),a=Zc(e,t,[]);if(r===void 0)return a;let o=i&&Bc(e,i,`Expected a module alias`);if(i!==void 0&&o===void 0)return a;if(r.type.name===`String`){let t=Nc(e,r,B);if(t.tag===`unknown`)return a;let i=t.value,s=e.folder===void 0?i:Zi(e.folder,i);return s===null?(e.report(r,`Cannot import ${M.render(i)}: it is outside of this file's folder`),a):yi(s,`file`,n,o)}let s=e.text(r);if(Zr(s))return e.report(r,`Malformed import statement: a file name like "${s}" must be quoted, e.g. (import "${s}")`),a;let c=Bc(e,r);return c===void 0?a:yi(c,`builtin`,n,o)}function el(e,t){let n=e.range(t),r=Y(t);switch(t.type.name){case`Import`:return $c(e,t);case`Define`:case`DefineExport`:{let{name:r,rest:i}=Qc(e,t);if(r===void 0)return Zc(e,t,i);let[a]=X(e,1,t,i);return(t.type.name===`Define`?ei:or)(r,a,n,Uc(e,t))}case`Export`:return Rr(Hc(e,r),n);case`Display`:return gn(X(e,1,t,r)[0],n);case`Struct`:{let{name:r,rest:i}=Qc(e,t);if(r===void 0)return Zc(e,t,i);let a=i.find(e=>e.type.name===`FieldList`),o=a===void 0?[]:Y(a);return Tt(r,Hc(e,o),n)}case`SExpr`:return Ii(X(e,1,t,r)[0],n);default:throw new A(`lezer-bridge.stmtFromNode`,`Unexpected statement node: ${t.type.name}`)}}function tl(e){let t=!1;return e.iterate({enter:e=>(t||=e.type.isError,!t)}),t}var nl=(e,t)=>(e.range?.begin.idx??0)-(t.range?.begin.idx??0);function rl(e,t,{repairs:n,forms:r}){let i=e.diagnostics.length;for(let{message:t,from:r,to:i}of n)e.diagnostics.push(q(`Parse`,`error`,t,e.rangeOf(r,i-1)));let a=t=>{let{idx:n,col:i}=e.range(t).begin;return(t.type.isError||i>1)&&r.some(e=>e.from<n&&n<e.to)},o=[];for(let n of Y(t.topNode)){let t=a(n);n.type.isError&&t&&e.diagnostics.length!==i||Dc(e,n),t?n.type.isError||o.push(Zc(e,n)):n.type.isError?o.push(Zc(e,n)):o.push(el(e,n))}return o}function il(e,t){let n=t.findIndex(e=>e.tag!==`import`&&(e.tag!==`stmtexp`||e.expr.tag!==`unknown`));if(!(n<0))for(let r of t.slice(n))r.tag===`import`&&e.push(q(`Scope`,`error`,`Imports must come before everything else in a file`,r.range))}function al(e,t,n={}){let r=yc(t),i=[],a=(e,a)=>rl(new xc(t,r,e,i,n.allowInternalNames,n.folder),a,e),o=ns.parse(t),s=tl(o)?mc(t).flatMap(e=>a(e,ns.parse(e.text))):a({text:t,toSource:e=>e,repairs:[],forms:[],unclosed:[]},o);return il(i,s),e.push(...i.sort(nl)),s}var ol,sl=new Map,cl=[{module:`runtime`,kind:`builtin`},{module:`prelude`,kind:`builtin`}];function ll(){if(Vp.size===0)throw Error(`SymbolDB initialized before the libraries`);ol??=new Map([...Vp].map(([e,t])=>[e,[...t.bindings.keys()].map(e=>P(e))]))}async function ul(e){let{getFS:t}=await oa(async()=>{let{getFS:e}=await import(`./fs-43.11.0-main-c8a27a2.js`);return{getFS:e}},__vite__mapDeps([0,1,2,3,4,5])),n=await t().loadFile(e),r=[];return{prog:al(r,n,{folder:Qi(e)}),parses:r.length===0}}function dl(e){return(yl(e)??[]).map(t=>({...t,from:t.from??e}))}function fl(e){let t=new Map,n=e=>t.set(e.name,e);cl.flatMap(dl).forEach(n);for(let t of e)switch(t.tag){case`import`:t.alias===void 0&&dl(t).forEach(n);break;case`define`:case`defexport`:n(t.name);break;case`struct`:{let{name:e,range:r}=t.name;n(t.name),n(P(`${e}?`,r)),t.fields.forEach(t=>n(P(`${e}-${t.name}`,t.range)));break}}return t}function pl(e){let t=new Set(e.flatMap(e=>e.tag===`defexport`?[e.name.name]:e.tag===`export`?e.names.map(e=>e.name):[])),n=fl(e),r=[...t].flatMap(e=>{let t=n.get(e);return t===void 0?[]:[{...P(e),from:t.from}]});return{exports:r,defined:r.length===t.size}}function ml(e){return e.flatMap(e=>{if(e.tag===`struct`)return[{name:e.name.name,fields:e.fields.length}];if(e.tag!==`define`||e.value.tag!==`app`)return[];let{head:t,args:n}=e.value;if(t.tag!==`id`||t.name!==`##mkCtorFn##`)return[];let r=n[1];return r.tag===`lit`&&Array.isArray(r.value)?[{name:e.name.name,fields:r.value.length}]:[]})}function hl(e){return e.filter(e=>e.tag===`import`&&e.kind===`file`)}async function gl(e){let t=[],n=ml(e),r=new Set,i=async(e,a,o)=>{for(let s of hl(e)){let e=s.module;if(r.has(e))continue;r.add(e);let c=()=>{a!==void 0&&o!==void 0&&t.push({filename:e,importer:a,range:o.range})},l;try{l=await ul(e)}catch{c();continue}await i(l.prog,e,o??s);let{exports:u,defined:d}=pl(l.prog),f=!l.parses||!d;sl.set(e,{exports:u,broken:f}),n.push(...ml(l.prog).map(e=>l.parses?e:{...e,fields:`any`})),f&&c()}};return await i(e,void 0,void 0),{failures:t,structs:n}}function _l(e,t,n){let r=Vp.get(e)?.bindings,i=Vp.get(t)?.bindings;if(r===void 0||i===void 0||!r.has(n)||!i.has(n))return!1;let a=hn(r.get(n)),o=typeof a==`object`&&!!a;return(Er(a)||o)&&a===hn(i.get(n))}function vl(e){return sl.get(e)?.broken??!1}function yl({module:e,kind:t}){if(!ol)throw Error(`SymbolDB used before initialize()`);return t===`file`?sl.get(e)?.exports:ol.get(e)}var bl=new Map;function xl(e){if(e.tag!==`id`)return`unknown`;switch(_a(e)){case`procedure`:case`function`:return`function`;case`any`:return`unknown`;default:return`not-function`}}function Sl(e,t){switch(e.tag){case`id`:t.set(e.name,`unknown`);return;case`pctor`:case`pvec`:e.args.forEach(e=>{Sl(e,t)});return;case`pwild`:case`plit`:case`unknown`:return}}function Cl(e,t){return e===t?e:`unknown`}function wl(e,t,n=bl){switch(e.tag){case`lam`:return`function`;case`lit`:return`not-function`;case`hole`:return`unknown`;case`id`:return n.get(e.name)??t.shapes.get(e.name)??`unknown`;case`let`:{let r=new Map(n);for(let n of e.bindings){let e=wl(n.value,t,r);n.pat.tag===`id`?r.set(n.pat.name,e):Sl(n.pat,r)}return wl(e.body,t,r)}case`if`:return Cl(wl(e.ifB,t,n),wl(e.elseB,t,n));case`match`:return e.branches.length===0?`unknown`:e.branches.map(e=>{let r=new Map(n);return Sl(e.pat,r),wl(e.body,t,r)}).reduce(Cl);case`app`:return e.head.tag!==`id`||n.has(e.head.name)?`unknown`:t.returns.get(e.head.name)??`unknown`;default:return`unknown`}}function Tl(e){switch(e.tag){case`lam`:return[e];case`let`:return Tl(e.body);case`if`:return El([e.ifB,e.elseB]);case`match`:return El(e.branches.map(e=>e.body));default:return[]}}function El(e){let t=e.map(Tl);return t.some(e=>e.length===0)?[]:t.flat()}function Dl(e,t){return e.params.length===t.params.length&&e.params.every((e,n)=>e.name===t.params[n].name)&&e.restParam?.name===t.restParam?.name}function Ol(e){let t=Tl(e);if(t.length!==0)return t.every(e=>Dl(e,t[0]))?t[0]:void 0}function kl(e){let t=[`runtime`,`prelude`];for(let n of e)n.tag===`import`&&n.kind===`builtin`&&n.alias===void 0&&t.push(n.module);return t}function Al(e){let t={shapes:new Map,returns:new Map};for(let n of kl(e)){for(let[e,r]of Vp.get(n)?.bindings??[])t.shapes.set(e,Er(hn(r))?`function`:`not-function`);for(let[e,r]of Ip().get(n)??[])r.signature.isConstant||t.returns.set(e,xl(r.signature.predicate))}return jl(t,e),t}function jl(e,t){let n=t.filter(e=>e.tag===`define`);for(let t of n)e.shapes.delete(t.name.name),e.returns.delete(t.name.name);let r=!0;for(;r;){r=!1;for(let t of n){if(e.shapes.has(t.name.name))continue;let n=wl(t.value,e);n!==`unknown`&&(e.shapes.set(t.name.name,n),r=!0)}}}function Ml(e,t,n){let r=new Set;for(let i of t)r.has(i)&&e.push(q(`Scope`,`warning`,`Duplicate variable '${i}' encountered in binding list`,n)),r.add(i)}function Nl(e,t,n){switch(n.tag){case`id`:t.has(n.name)?e.push(q(`Scope`,`warning`,`Duplicate binding variable '${n.name}' encountered in pattern`,n.range)):t.add(n.name);return;case`pwild`:case`plit`:case`unknown`:return;case`pctor`:case`pvec`:n.args.forEach(n=>{Nl(e,t,n)});return}}function Pl(e,t,n,r){if(r.tag===`pctor`&&!n.includes(r.name.name)){let{name:n,range:i}=r.name,a=t=>{e.push(q(`Scope`,`warning`,`${t}, so this pattern never matches`,i))},o=new Set(t.filter(e=>e.name===n).map(e=>e.fields));if(o.size===0)a(`No struct is named '${n}'`);else if(!o.has(`any`)&&!o.has(r.args.length)){let e=[...o].sort().join(` or `);a(`Struct '${n}' has ${e} ${e===`1`?`field`:`fields`}`)}}os(r).forEach(r=>{Pl(e,t,n,r)})}function Z(e,t,n,r,i){switch(i.tag){case`id`:if(r.includes(i.name)||t.includes(i.name))return;if(Zr(i.name)){let{qualifier:t,member:r}=_r(i.name),a=n.get(t);a===void 0?e.push(q(`Scope`,`warning`,`No imported module is qualified as '${t}'`,i.range)):a.exports.has(r)||e.push(q(`Scope`,`warning`,`Module '${t}' (${a.source.module}) has no exported binding '${r}'`,i.range));return}e.push(q(`Scope`,`warning`,`Undefined variable '${i.name}'`,i.range));return;case`lit`:case`hole`:case`unknown`:return;case`app`:Z(e,t,n,r,i.head),i.args.forEach(i=>{Z(e,t,n,r,i)});return;case`lam`:{let a=(i.restParam?[...i.params,i.restParam]:i.params).map(e=>e.name);Ml(e,a,i.range),Z(e,t,n,[...r,...a],i.body);return}case`let`:{let a=new Set;i.bindings.forEach(t=>{let n=new Set;Nl(e,n,t.pat);for(let t of n)a.has(t)&&e.push(q(`Scope`,`error`,`Duplicate binding '${t}' in let`,i.range)),a.add(t)});let o=[...r,...a];i.bindings.forEach(r=>{Z(e,t,n,o,r.value)}),Z(e,t,n,o,i.body);return}case`if`:Z(e,t,n,r,i.guard),Z(e,t,n,r,i.ifB),Z(e,t,n,r,i.elseB);return;case`match`:Z(e,t,n,r,i.scrutinee),i.branches.forEach(i=>{let a=new Set;Nl(e,a,i.pat),Z(e,t,n,[...r,...a],i.body)});return;default:throw new A(`scopeCheckExp`,`Non-core expression encountered ${i.tag}`)}}function Fl(e,t,n){nn(t)?n.includes(t.name)||e.push(q(`Docstring`,`warning`,`Undefined predicate "${t.name}"`,t.range)):Il(e,t,n)}function Il(e,{head:{name:t},args:n,range:r},i){i.includes(t)||e.push(q(`Docstring`,`warning`,`Undefined predicate "${t}"`,r));for(let t of n)Fl(e,t,i)}function Ll(e,t,{name:n,value:r},i,a){let o=n.name,{signature:{function:{head:{name:s},args:c},predicate:l,range:u,isConstant:d},params:f,range:p}=t;if(o!==s&&e.push(q(`Docstring`,`warning`,`Docstring name "${s}" does not match defined name "${o}"`,u)),d){Fl(e,l,i);return}if(wl(r,a)===`not-function`){e.push(q(`Docstring`,`warning`,`Function docstring attached to non-function definition. A constant is documented "name: predicate".`,t.range));return}let m=Ol(r);if(m===void 0){Fl(e,l,i);for(let t of f)Fl(e,t.predicate,i);return}let h=m.params.map(e=>e.name),g=[...c.map(e=>e.name)];for(let t of h){let n=g.shift();n===void 0?e.push(q(`Docstring`,`warning`,`Expected function parameter "${t}" to be defined in docstring signature`,u)):t!==n&&e.push(q(`Docstring`,`warning`,`Function signature defines parameter "${t}" in this position but docstring signature instead defines "${n}"`,u))}Fl(e,l,i);let _=new Map([...h].map(e=>[e,!1]));for(let{name:t,predicate:n,range:r}of f)h.includes(t)||e.push(q(`Docstring`,`warning`,`Docstring describes unknown function parameter "${t}"`,r)),_.set(t,!0),Fl(e,n,i);for(let[t,n]of _)n||e.push(q(`Docstring`,`warning`,`Description of function parameter "${t}" missing`,p))}async function Rl(e,t){if(t.kind===`builtin`){let n=yl(t);return n===void 0&&e.push(q(`Scope`,`warning`,`No such built-in library: '${t.module}'`,t.range)),n}let{getFS:n}=await oa(async()=>{let{getFS:e}=await import(`./fs-43.11.0-main-c8a27a2.js`);return{getFS:e}},__vite__mapDeps([0,1,2,3,4,5])),r;try{r=await n().fileExists(t.module)}catch(n){e.push(q(`Scope`,`warning`,n instanceof Error?n.message:String(n),t.range));return}if(!r){e.push(q(`Scope`,`warning`,`File '${t.module}' does not exist`,t.range));return}let i=yl(t);return(i===void 0||vl(t.module))&&e.push(q(`Scope`,`warning`,`Could not load module '${t.module}'`,t.range)),i}function zl(e,t){return e?.module===t.module&&e.kind===t.kind}function Bl(e,t,n){return e?.kind===`builtin`&&t.kind===`builtin`&&_l(e.module,t.module,n)}async function Vl(e,t,n,r,i){switch(i.tag){case`import`:{let a=await Rl(e,i);if(a===void 0)return;if(i.alias!==void 0){let t=n.get(i.alias);t!==void 0&&!zl(t.source,i)?e.push(q(`Scope`,`warning`,`Qualified name '${i.alias}' is already bound to module '${t.source.module}'`,i.range)):t===void 0&&n.set(i.alias,{source:i,exports:new Set(a.map(e=>e.name))});return}for(let{name:n,from:o=i}of a){let a=r.get(n);a===void 0?(t.includes(n)||t.push(n),r.set(n,o)):zl(a,o)||Bl(a,o,n)||e.push(q(`Scope`,`warning`,`Global variable '${n}' is already defined`,i.range))}return}case`define`:{let n=i.name.name;t.includes(n)?e.push(q(`Scope`,`warning`,`Global variable '${n}' is already defined`,i.range)):t.push(n),r.set(n,null);return}case`export`:case`display`:case`stmtexp`:return;default:throw new A(`collectTopLevelBindings`,`Non-core statement encountered ${i.tag}`)}}function Hl(e,t){let{begin:n,end:r}=t.range;return e.some(e=>e.phase===`Parse`&&To(e)&&n.idx<=e.range.begin.idx&&e.range.begin.idx<=r.idx)}function Ul(e){return e.tag===`unknown`?[e]:os(e).flatMap(Ul)}function Wl(e,t){return t.tag===`import`?Hl(e,t):t.tag===`stmtexp`&&t.expr.tag===`unknown`&&/^\(\s*import\b/.test(t.expr.text)}function Gl(e,t,n){if(t.some(t=>Wl(e,t)))return{includes:()=>!0};let r=t.flatMap(t=>t.tag===`define`&&Hl(e,t)?[t.name.name]:[]),i=r.map(e=>`${e}-`),a=t.flatMap(Ul).map(e=>e.text),o=new Set([...r,...a.flatMap(e=>e.split(/[\s()[\]{}"';]+/)),...a.length>0?n.keys():[]]);return{includes:e=>o.has(e)||i.some(t=>e.startsWith(t))}}function Kl(e,t,n,r,i){switch(i.tag){case`import`:return;case`export`:for(let{name:n,range:r}of i.names)t.includes(n)||e.push(q(`Scope`,`warning`,`Exporting undefined variable '${n}'`,r));return;case`define`:if(Z(e,t,n,[],i.value),i.docComments){let{doc:n,diagnostics:a}=oc(i.docComments);e.push(...a),n&&!Hl(e,i)&&Ll(e,n,i,t,r)}return;case`display`:Z(e,t,n,[],i.value);return;case`stmtexp`:Z(e,t,n,[],i.expr);return;default:throw new A(`scopeCheckStmtBodies`,`Non-core statement encountered ${i.tag}`)}}async function ql(e,t){let{failures:n,structs:r}=await gl(t);for(let t of n)e.push(q(`Scope`,`warning`,`Could not load module '${t.filename}' (imported by '${t.importer}')`,t.range));let i=cl.flatMap(e=>(yl(e)??[]).map(e=>e.name)),a=new Map,o=new Map;for(let n of t)await Vl(e,i,o,a,n);let s=Al(t),c=Gl(e,t,o),l={includes:e=>i.includes(e)||c.includes(e)},u=[...sc,...r];for(let n of t)Kl(e,l,o,s,n),Hl(e,n)||Pl(e,u,c,n)}function Jl(e){if(e.provenance!==`and`)return null;if(e.tag===`lit`&&e.value===!0)return[];if(e.tag===`if`){let t=Jl(e.ifB);if(t!==null)return[e.guard,...t]}return null}function Yl(e){if(e.provenance!==`or`)return null;if(e.tag===`lit`&&e.value===!1)return[];if(e.tag===`if`){let t=Yl(e.elseB);if(t!==null)return[e.guard,...t]}return null}function Xl(e){if(e.tag===`if`&&e.provenance===`cond-else`)return{branches:[{test:e.guard,body:e.ifB}],elseBody:e.elseB};if(e.provenance!==`cond`)return null;if(e.tag===`app`)return{branches:[]};if(e.tag===`if`){let t=Xl(e.elseB);if(t!==null)return{branches:[{test:e.guard,body:e.ifB},...t.branches],elseBody:t.elseBody}}return null}function Zl(e){return e.provenance===`begin`&&e.tag===`let`&&e.bindings.length===1&&e.bindings[0].pat.tag===`pwild`?[e.bindings[0].value,...Zl(e.body)??[e.body]]:null}function Q(e){switch(e.tag){case`lit`:case`id`:case`hole`:case`unknown`:return e;case`app`:return e.provenance===`vector-lit`?Ai(e.args.map(Q),e.range):e.provenance===`obj-lit`?$n(Ss(e.args.map(Q)).map(([e,t])=>({key:e,value:t})),e.range):I(Q(e.head),e.args.map(Q),e.range);case`lam`:return e.provenance===`anon-fn`?o(Q(e.body),e.range):F(e.params,Q(e.body),e.range,e.restParam);case`if`:{let t=Jl(e);if(t!==null)return _t(t.map(Q),e.range);let n=Yl(e);if(n!==null)return Kn(n.map(Q),e.range);let r=Xl(e);return r===null?R(Q(e.guard),Q(e.ifB),Q(e.elseB),e.range):Nr(r.branches.map(e=>({test:Q(e.test),body:Q(e.body)})),e.range,r.elseBody===void 0?void 0:Q(r.elseBody))}case`let`:{let t=Zl(e);return t===null?L(e.bindings.map(e=>({pat:e.pat,value:Q(e.value)})),Q(e.body),e.range):pi(t.map(Q),e.range)}case`match`:return Dr(Q(e.scrutinee),e.branches.map(e=>({pat:e.pat,body:Q(e.body)})),e.range);case`begin`:return pi(e.exps.map(Q),e.range);case`and`:return _t(e.exps.map(Q),e.range);case`or`:return Kn(e.exps.map(Q),e.range);case`cond`:return Nr(e.branches.map(e=>({test:Q(e.test),body:Q(e.body)})),e.range,e.elseBody===void 0?void 0:Q(e.elseBody));case`anonfn`:return o(Q(e.body),e.range);case`vec`:return Ai(e.exps.map(Q),e.range);case`obj`:return $n(e.pairs.map(({key:e,value:t})=>({key:Q(e),value:Q(t)})),e.range)}}function Ql(e){switch(e.tag){case`pwild`:return Cn(e.range);case`plit`:return Ci(e.value,e.range);case`pvar`:return P(e.name,e.range);case`pctor`:return un(P(e.name,e.range),e.args.map(Ql),e.range);case`pvec`:return Hi(e.args.map(Ql),e.range)}}var $l=`##anonymous##`;function eu(e){return z(e)&&(e.name===void 0||e.name===$l)}function tu(e){if(e.origin!==`builtin`)return;let t=e.home?.topLevelEnv.lookupFree(`compose`);if(t===Ti||!z(t))return;let n=t.contractTarget??t,r=z(n)?n.code.at(0):void 0;if(r?.tag!==`cls`||r.body!==e.code)return;let i=e.scope?.values[e.scope.indexOf(`fs`)];return i!==tr&&Gn(i)?D(i):void 0}function nu(e,t=kr.empty){let n=tu(e);if(n!==void 0)return I(P(`compose`),ru(n,t));let r=e.restParam?[...e.params,e.restParam]:e.params;return F(e.params.map(e=>P(e)),$([],(e.home?.topLevelEnv??t).withScope(e.scope).declareScope(r),e.code.toReversed(),t),void 0,e.restParam?P(e.restParam):void 0,e.provenance)}function ru(e,t=kr.empty){return e.map(e=>iu(e,t))}function iu(e,t){return eu(e)?nu(e,t):Er(e)&&e.name?au(e.name,e,t):lu(e,Er)?I(P(`list`),ru(D(e),t)):B(e)}function au(e,t,n){let r=ou(e,t,n);return r===void 0?P(e):{...P(e),definition:r}}function ou(e,t,n){if(!Er(t))return()=>Q(iu(t,n));if(z(t)&&!su(t))return()=>Q(nu(t,n));let r=t.name;if(r===void 0||r===e)return;let i=n.lookup(r);return i.found&&i.slot===t?()=>P(r):void 0}var su=e=>e.origin===`builtin`&&e.name!==void 0&&e.home?.topLevelEnv.lookupFree(e.name)===e,cu=e=>eu(e)||lu(e,Er)&&lu(e,cu);function lu(e,t){if(!Gn(e))return!1;for(let n=e;n!==null;n=n.tail)if(t(n.head))return!0;return!1}function $(e,t,n,r=t){for(let i=n.length-1;i>=0;i--){let a=n[i];switch(a.tag){case`lit`:e.push(Er(a.value)||lu(a.value,Er)?iu(a.value,r):B(a.value,a.range,a.provenance));break;case`var`:{let n=t.lookup(a.name);!n.found||n.slot===tr?e.push(P(a.name)):Er(n.slot)||cu(n.slot)?e.push(au(a.name,n.slot,r)):e.push(iu(n.slot,r));break}case`cls`:{if(a.name!==void 0&&a.name!==$l){e.push(P(a.name));break}let n=a.restParam?[...a.params,a.restParam]:a.params;e.push(F(a.params.map(e=>P(e)),$([],t.declareScope(n),a.body.toReversed(),r),a.range,a.restParam?P(a.restParam):void 0,a.provenance));break}case`ap`:{let t=e.splice(-(a.numArgs+1)),n=t[0],r=a.numArgs===0?[]:t.slice(1);e.push(I(n,r,a.range,a.provenance));break}case`match`:{let n=cr(e,`the raise stack`),i=a.branches.map(([e,n])=>{let i=$([],t.declareScope(ni(e)),n.toReversed(),r);return{pat:Ql(e),body:i}});e.push(Dr(n,i)),t=t.declareScope([]);break}case`let`:if(a.idx===0){let n=t.declareScope(a.bindings.flatMap(e=>ni(e.pat))),i=a.bindings.map(e=>({pat:Ql(e.pat),value:$([],n,e.value.toReversed(),r)}));e.push(L(i,$([],n,a.body.toReversed(),r),a.range,a.provenance)),t=n}else{let n=cr(e,`the raise stack`),i=a.bindings.slice(a.idx-1),o=t.declareScope(i.flatMap(e=>ni(e.pat))),s=i.map((e,t)=>({pat:Ql(e.pat),value:t===0?n:$([],o,e.value.toReversed(),r)}));e.push(L(s,$([],o,a.body.toReversed(),r),a.range,a.provenance))}break;case`if`:{let n=cr(e,`the raise stack`),i=$([],t,a.thenB.toReversed(),r),o=$([],t,a.elseB.toReversed(),r);e.push(R(n,i,o,a.range,a.provenance));break}case`hole`:e.push(si(a.range));break;case`pop-scope`:t=t.popScope();break;case`probe`:break;case`ap-spread`:{let[t,n]=e.splice(-2);e.push(I(P(`apply`),[t,n]));break}case`push-handler`:break;case`pop-handler`:{let t=cr(e,`the raise stack`);e.pop(),e.push(t);break}}}return cr(e,`the raise stack`)}function uu(e){if(e.length===0)throw new A(`raiseFrames`,`no frames to raise`);let t=e[e.length-1],n=$(ru(t.values,t.env),t.env,t.remainingOps());for(let t=e.length-2;t>=0;t--){let r=ru(e[t].values,e[t].env);r.push(n),n=$(r,e[t].env,e[t].remainingOps())}return n}function du(e){return uu(e.frames)}var fu=1e3;function pu(e){if(!Gn(e))return Br(e);for(let t=e;t!==null;t=t.tail)if(typeof t.head==`object`&&t.head!==null)return Br(e);return e}var mu=class{maxRows;started=!1;full=!1;calls=0;reached=[];constructor(e=fu){this.maxRows=e}start=()=>{this.started=!0};enter=(e,t)=>{this.started&&(e.probed={order:this.calls++,args:(e.env.scope?.values??[]).map(pu),parent:hu(e,t),reached:!1,finished:!1})};reach=e=>{let t=e.probed;if(t!==void 0){if(this.reached.length>=this.maxRows)throw this.full=!0,new Yr(void 0,d);t.reached=!0,this.reached.push(t)}};record=e=>{let t=e.probed;t!==void 0&&(t.finished=!0,t.value=pu(e.values.at(-1)))};rows(){let e=[...this.reached].sort((e,t)=>e.order-t.order),t=new Map(e.map((e,t)=>[e,t]));return e.map(e=>{let n=e.parent;for(;n!==void 0&&!t.has(n);)n=n.parent;return{args:e.args,parent:n&&t.get(n),finished:e.finished,value:e.value}})}};function hu(e,t){let n=e.probed;return n===void 0?t.frames.findLast(e=>e.probed!==void 0)?.probed:n.reached?n:n.parent}function gu(e,t){if(e.full)return{tag:`full`};if(t===`timeout`)return{tag:`timeout`};let n=t.at(0);return n===void 0?{tag:`finished`}:{tag:`error`,message:v(n)}}function _u(e){switch(e.tag){case`lit`:case`id`:case`hole`:case`unknown`:return[];case`app`:return[{exp:e.head,rebuild:t=>I(t,e.args,e.range)},...e.args.map((t,n)=>({exp:t,rebuild:t=>I(e.head,e.args.map((e,r)=>r===n?t:e),e.range)}))];case`lam`:return[{exp:e.body,rebuild:t=>F(e.params,t,e.range,e.restParam)}];case`if`:return[{exp:e.guard,rebuild:t=>R(t,e.ifB,e.elseB,e.range)},{exp:e.ifB,rebuild:t=>R(e.guard,t,e.elseB,e.range)},{exp:e.elseB,rebuild:t=>R(e.guard,e.ifB,t,e.range)}];case`and`:case`or`:case`begin`:{let t={and:_t,or:Kn,begin:pi}[e.tag];return e.exps.map((n,r)=>({exp:n,rebuild:n=>t(e.exps.map((e,t)=>t===r?n:e),e.range)}))}case`anonfn`:return[{exp:e.body,rebuild:t=>o(t,e.range)}];case`let`:return[...e.bindings.map((t,n)=>({exp:t.value,rebuild:t=>L(e.bindings.map((e,r)=>r===n?{pat:e.pat,value:t}:e),e.body,e.range)})),{exp:e.body,rebuild:t=>L(e.bindings,t,e.range)}];case`cond`:{let t=e.elseBody;return[...e.branches.flatMap((n,r)=>[{exp:n.test,rebuild:n=>Nr(e.branches.map((e,t)=>t===r?{test:n,body:e.body}:e),e.range,t)},{exp:n.body,rebuild:n=>Nr(e.branches.map((e,t)=>t===r?{test:e.test,body:n}:e),e.range,t)}]),...t===void 0?[]:[{exp:t,rebuild:t=>Nr(e.branches,e.range,t)}]]}case`match`:return[{exp:e.scrutinee,rebuild:t=>Dr(t,e.branches,e.range)},...e.branches.map((t,n)=>({exp:t.body,rebuild:t=>Dr(e.scrutinee,e.branches.map((e,r)=>r===n?{pat:e.pat,body:t}:e),e.range)}))];case`vec`:return e.exps.map((t,n)=>({exp:t,rebuild:t=>Ai(e.exps.map((e,r)=>r===n?t:e),e.range)}));case`obj`:return e.pairs.flatMap((t,n)=>[{exp:t.key,rebuild:t=>$n(e.pairs.map((e,r)=>r===n?{key:t,value:e.value}:e),e.range)},{exp:t.value,rebuild:t=>$n(e.pairs.map((e,r)=>r===n?{key:e.key,value:t}:e),e.range)}])}}var vu=(e,t)=>ut(e,{before:[t.enter],after:[]});function yu(e,t,n){let r=_u(e).find(e=>Ye(e.exp.range,t)),i=e.tag===`app`&&r?.exp===e.head&&nn(e.head);if(r===void 0||i)return{exp:ut(e,{before:[n.reach],after:[n.record]}),range:e.range};let a=yu(r.exp,t,n),o=r.rebuild(a.exp);if(a.params!==void 0)return{...a,exp:o};let s=o.tag===`anonfn`?K(o):o;if(s.tag!==`lam`)return{...a,exp:o};let c=s.restParam?[...s.params,s.restParam]:s.params,l=vu(s.body,n);return{exp:F(s.params,l,s.range,s.restParam,s.provenance),range:a.range,params:c}}function bu(e){return{ok:!1,diagnostics:[q(`Query`,`error`,e)]}}function xu(e,t,n=0,r=new mu){let i=e.findIndex(e=>Ye(e.range,t)),a=e.at(i);if(i<0||a===void 0)return bu(`Highlight one expression to see its values.`);if(a.tag===`import`||a.tag===`struct`||a.tag===`export`)return bu(`This ${a.tag} has no value to show.`);let o=a.tag===`define`||a.tag===`defexport`,s=a.tag===`stmtexp`?a.expr:a.value,c=s.tag===`lam`||s.tag===`anonfn`,l=yu(s,o&&c&&!Ye(s.body.range,t)?s.body.range:t,r),u=l.params===void 0?vu(l.exp,r):l.exp,d=(l.params??[]).map(e=>e.name),f=Ii(ut(B(void 0),{before:[r.start],after:[]})),p=Su(a,u);if(o&&l.params!==void 0){let{doc:t,diagnostics:o}=oc(a.docComments??[]);if(o.length>0)return{ok:!1,diagnostics:o};let s=(t?.tags??[]).filter(e=>Rs(e)).map(e=>e.contents.functionCall),u=s.at(n);if(u!==void 0)return{ok:!0,recording:{prog:[...e.map((e,t)=>t===i?p:e),f,Ii(u,u.range)],recorder:r,range:l.range,params:d,examples:s.map(ye)}};if(c)return bu(`${a.name.name} needs an @example in its comment, so that there is a call to show values from.`)}return{ok:!0,recording:{prog:[...e.slice(0,i),f,p],recorder:r,range:l.range,params:d,examples:[]}}}function Su(e,t){switch(e.tag){case`define`:return ei(e.name,t,e.range,e.docComments);case`defexport`:return or(e.name,t,e.range,e.docComments);case`display`:return gn(t,e.range);case`stmtexp`:return Ii(t,e.range)}}function Cu(e){let t=[];for(let n of e){if(n.tag!==`define`&&n.tag!==`defexport`||n.docComments===void 0)continue;let{doc:e}=oc(n.docComments);if(e!==void 0)for(let n of e.tags)Rs(n)&&t.push({range:n.range,call:n.contents.functionCall,expected:n.contents.result})}return t}function wu(e,t){let n=Ai([t.call,t.expected]);return[...e,Ii(I(P(`##report##`),[n]))]}function Tu(e){let t=e.at(0);if(t===void 0||!(t instanceof Yr))return{status:`error`,message:t===void 0?`The example never produced a value.`:v(t)};let n=t.value;if(!vi(n)||n.length!==2)return{status:`error`,message:`The example never produced a value.`};let[r,i]=n;return oi(r,i)?{status:`pass`}:{status:`fail`,actual:r,expected:i}}var Eu=`##contract-target##`,Du=`##contracted##`;function Ou(e){return e.name.endsWith(`?`)?e.name.slice(0,-1):e.name}var ku=`aefhilmnorsx`;function Au(e){let t=!/[aeiouy]/i.test(e.split(`-`)[0]),n=e[0].toLowerCase();return(t?ku:`aeiou`).includes(n)?`an`:`a`}function ju(e){return/(?:s|x|z|ch|sh)$/i.test(e)?`${e}es`:`${e}s`}function Mu(e){if(e.tag===`id`)return;let t=e.args;return e.head.name===`or/p`&&t.length>0&&t.every(nn)?t.map(Ou):void 0}function Nu(e){return e.length===1?e[0]:e.length===2?`${e[0]} or ${e[1]}`:`${e.slice(0,-1).join(`, `)}, or ${e[e.length-1]}`}function Pu(e){if(e.tag!==`id`){let t=e.args,n=Mu(e);if(n!==void 0)return Nu(n);if(e.head.name===`list-of`&&t.length===1){let e=t[0],n=Mu(e);if(n!==void 0)return`a list of ${Nu(n.map(ju))}`;if(nn(e))return`a list of ${ju(Ou(e))}`}return`a value matching \`${ye(e)}\``}let t=Ou(e);return`${Au(t)} ${t}`}function Fu(e,t,n,r,i){return I(P(`##contractError##`,i),[P(t,i),B(`expected ${Pu(e)} as the ${hi(n)} argument`,i),B(r,i)],i)}function Iu(e,t,n){if(!t)return I(P(Eu,n),e.map(e=>P(e.name,n)),n);let r=e.reduceRight((e,t)=>I(P(`cons`,n),[P(t.name,n),e],n),P(t.name,n));return I(P(`##ap-spread##`,n),[P(Eu,n),r],n)}function Lu(e,t,n,r,i){let a=Iu([...e,...t],n,i),o=n?pi([I(P(`##checkRest##`,i),[n.predicate,P(n.name,i),P(n.name,i),B(e.length+t.length,i),B(`expected ${Pu(n.predicate)}`,i),B(r,i)],i),a],i):a,s=t.reduceRight((t,{name:n,predicate:a},o)=>s=>R(R(I(P(Hu,i),[P(n,i)],i),B(!0,i),I(a,[P(n,i)],i),i),t(s),Fu(a,n,e.length+o,r,i),i),e=>e),c=t=>{if(t===e.length)return s(o);let{name:n,predicate:a}=e[t];return R(I(a,[P(n,i)],i),c(t+1),Fu(a,n,t,r,i),i)};return c(0)}var Ru=`##opts##`,zu=`##optArg##`,Bu=`##optRest##`,Vu=`##checkArity##`,Hu=`##voidQ##`;function Uu(e,t,n,r,i){let a=()=>P(Ru,i),o=t.length,s=n?L([{pat:P(n.name,i),value:I(P(Bu,i),[a(),B(o,i)],i)}],r,i):pi([I(P(Vu,i),[a(),B(o,i),B(e,i)],i),r],i);for(let e=o-1;e>=0;e--)s=L([{pat:P(t[e].name,i),value:I(P(zu,i),[a(),B(e,i)],i)}],s,i);return s}function Wu(e){if(e.tag===`id`)return e.name;let t=e.args.map(Wu);if(t.every(e=>e!==void 0)){if(e.head.name===`or/p`&&t.length>0)return{or:t};if(e.head.name===`list-of`&&t.length===1)return{listOf:t[0]}}}var Gu=e=>typeof e==`string`?[e]:`or`in e?e.or.flatMap(Gu):Gu(e.listOf);function Ku(e){let t=[...e.params,...e.optParams,...e.restParam?[e.restParam]:[]],n=t.map(e=>Wu(e.predicate));if(!n.every(e=>e!==void 0))return;let r=new Set(t.map(e=>e.name));if(n.flatMap(Gu).some(e=>r.has(e)))return;let i=e.params.length,a=e.optParams.length;return{params:n.slice(0,i),optParams:n.slice(i,i+a),...e.restParam?{restParam:n[i+a]}:{}}}function qu(e){return e.params.length>0||e.optParams.length>0||e.restParam!==void 0}function Ju(e,t){if(t.tag!==`define`&&t.tag!==`defexport`||!t.docComments)return t;let{doc:n}=oc(t.docComments);if(!n)return t;let r=n.signature.function.head.name;if(r!==t.name.name)return e.push(q(`Docstring`,`error`,`Docstring signature names "${r}", but the definition below it is "${t.name.name}". A docstring is attached to the definition directly beneath it: move that definition above the docstring block, or correct the name in the signature.`,n.signature.range)),t;if(!qu(n))return t;let i=Lu(n.params,n.optParams,n.restParam,t.name.name,t.range),a=n.optParams.length>0,o=a?Uu(n.params.length,n.optParams,n.restParam,i,t.range):i,s=a?P(Ru,t.range):n.restParam?P(n.restParam.name,t.range):void 0,c=Ku(n),l=L([{pat:P(Eu,t.range),value:t.value}],I(P(Du,t.range),[P(Eu,t.range),F(n.params.map(e=>P(e.name,t.range)),o,t.range,s),...c?[B(c,t.range)]:[]],t.range),t.range);return t.tag===`define`?ei(t.name,l,t.range,t.docComments):or(t.name,l,t.range,t.docComments)}function Yu(e,t){return t.map(t=>Ju(e,t))}function Xu(e,t={}){let n=[],r=al(n,e,t);return n.length>0?{diagnostics:n}:{program:r,diagnostics:n}}async function Zu(e,t={}){let{insertContracts:n=!1,scopeCheck:r=!1}=t,i=Xu(e,{folder:``,...t}),a=[...i.diagnostics];if(i.program===void 0)return{diagnostics:a};let o=i.program;return r&&await ql(a,wo(o)),{prog:vo(wo(n?Yu(a,o):o)),diagnostics:a}}function Qu(e,t,n=0,r=``){let{program:i,diagnostics:a}=Xu(e,{folder:r});if(i===void 0)return{diagnostics:a};let o=xu(i,t,n);if(!o.ok)return{diagnostics:o.diagnostics};let s=vo(wo(o.recording.prog));return{recording:{...o.recording,prog:s},diagnostics:[]}}function $u(e,t=``){let{program:n,diagnostics:r}=Xu(e,{folder:t});return n===void 0?{examples:[],diagnostics:r}:{examples:Cu(n).map(e=>({range:e.range,prog:vo(wo(wu(n,e)))})),diagnostics:r}}function ed(e){return Xu(e).program?.length}function td(){return kr.empty.extendWithImport(eo.get(`runtime`)).extendWithImport(eo.get(`prelude`))}async function nd(e,t,n=new Map(e.topLevelEnv.files)){let{folder:r}=e.topLevelEnv,i=!0;for(let{name:a,kind:o,range:s}of e.imports()){let c=n=>{t.err.report(new S(`Runtime`,n,e.modName,s)),i=!1};if(o===`builtin`)eo.has(a)||c(`No such built-in library: ${a}`);else if(n.get(a)===`loading`)c(`Cannot import file "${a}" here: it is still being loaded, since it imports this file, or one that does`);else{if(!n.has(a)&&(n.set(a,`loading`),n.set(a,await rd(a,r,t,n)??`failed`),t.cancelled()))return!1;i&&=n.get(a)!==`failed`}}return e.topLevelEnv=e.topLevelEnv.withFiles(new Map([...n].filter(e=>e[1]instanceof Jn))),i}async function rd(e,t,n,r){try{let i=await id(e,n);if(i===void 0||n.cancelled())return;let{prog:a,diagnostics:o}=await Zu(i,{folder:Qi(e)});if(o.forEach(t=>{n.err.report(Eo({...t,modName:e}))}),a===void 0)return;let s=new ao(a,td().withFolder(t),`import`,e);return await nd(s,n,r)&&(s.isDone()||await n.run(s))?s.getModule():void 0}catch(t){n.cancelled()||n.err.report(t instanceof S?t:ad(e,`failed to run: ${t instanceof Error?t.toString():String(t)}`));return}}async function id(e,t){let{getFS:n}=await oa(async()=>{let{getFS:e}=await import(`./fs-43.11.0-main-c8a27a2.js`);return{getFS:e}},__vite__mapDeps([0,1,2,3,4,5])),r;try{r=await n().fileExists(e)}catch(t){throw t instanceof S?t:ad(e,`could not be read!`)}if(!r)throw ad(e,`does not exist!`);if(!t.cancelled())try{return await n().loadFile(e)}catch{throw ad(e,`failed to load!`)}}var ad=(e,t)=>new S(`Runtime`,`Attempted to import file "${e}" but it ${t}`);function od(){return new Promise(e=>{let t=new MessageChannel;t.port1.onmessage=()=>{t.port1.close(),t.port2.close(),e()},t.port2.postMessage(void 0)})}var sd=60,cd=256,ld=class{tasks=[];steppingGates=new Map;suspensions=new Map;tracesStarted=new Set;nextCaption=new Map;steppingTask;currTaskIdx=0;timeQuantum=1e3/sd;currentLoop=null;currentTask(){return this.steppingTask}enqueue(e){if(e.fiber.isDone())throw new A(`Scheduler.schedule`,`Scheduling invariant violated: scheduling completed fibers is disallowed!`);fd(e)&&e.isTracing&&(e.fiber.unfold=e.stepper?.unfold),this.tasks.push(e),this.resumeExecution()}schedule(e){fd(e)&&e.stepping&&this.steppingGates.set(e.id,{task:e,mode:`step`,resolve:()=>{},lastStmtIdx:e.fiber.stmtIndex,parked:!1}),e.fiber.imports().length===0?this.enqueue(e):(this.suspensions.set(e.id,e),nd(e.fiber,{err:e.err,cancelled:()=>!this.isSuspended(e),run:t=>this.runModule(t,e)}).then(t=>{t?this.resumeOrComplete(e):this.isSuspended(e)&&(this.dropTask(e),e.onComplete?.())},t=>{this.isSuspended(e)&&this.failTask(e,t)}))}runModule(e,t){return new Promise((n,r)=>{let i=!0;this.enqueue({id:crypto.randomUUID(),parent:t.id,run:t.run??t.id,fiber:e,err:{report:e=>{i=!1,t.err.report(e)}},onComplete:()=>{n(i)},onFatal:r})})}cancelTask(e){let t=this.wasPaused();this.pauseExecution(),this.cancelOne(e,!0),t||this.resumeExecution()}cancelOne(e,t){let n=this.steppingGates.get(e),r=this.suspensions.get(e),i=this.tasks.findIndex(t=>t.id===e);if(n===void 0&&r===void 0&&i===-1)return;t&&(n?.task.err??r?.err??this.tasks[i].err).report(new S(`Runtime`,`Evaluation cancelled`));let a=this.childrenOf(e);i!==-1&&this.tasks.splice(i,1),n&&(this.steppingGates.delete(e),n.resolve()),this.suspensions.delete(e),this.tracesStarted.delete(e),this.nextCaption.delete(e),a.forEach(e=>{this.cancelOne(e,!1)})}childrenOf(e){let t=[...this.tasks,...this.suspensions.values(),...[...this.steppingGates.values()].map(e=>e.task)];return[...new Set(t.filter(t=>t.parent===e).map(e=>e.id))]}pauseExecution(){this.currentLoop=null}resumeExecution(){if(this.currentLoop!==null)return;let e=Symbol(`execute loop`);this.currentLoop=e,this.execute(e)}stepTask(e){let{fiber:t}=e;if(t.isDone())throw new A(`Scheduler.execute`,`Scheduling invariant violated: a completed fiber remains in the task queue!`);try{return t.step()}catch(n){if(n instanceof Ri)throw new A(`Scheduler.stepTask`,`A fiber signal escaped applyFn!`);if(n instanceof Mt)return io(n.action,n.range,n.modName,n.call);if(!(n instanceof S))throw n;if(!(n instanceof Yr)&&t.handleError(n))return;if(t.currentFrame&&Aa(n,t.currentFrame),pd(e)){console.debug(n),e.err.report(n),this.endCurrFiber(e);return}this.reportAndUnwind(n,e);return}}processStepResult(e,t){let n=t.fiber;if(!e)return!1;if(e.tag===`block-on`)return this.suspendTask(t),e.action().then(e=>{this.isSuspended(t)&&(n.resumeWithValue(e)!==W&&fd(t)&&this.emitReduction(t),this.resumeOrComplete(t))},r=>{if(!this.isSuspended(t))return;let i=r instanceof S?r:new S(`Runtime`,r instanceof Error?r.message:String(r));i.range??=e.range,i.modName??=e.modName,n.handleError(i)||(n.currentFrame&&Aa(i,n.currentFrame,e.call),t.err.report(i),n.advanceStmt()),this.resumeOrComplete(t)}).catch(e=>{this.failTask(t,e)}),!0;if(!fd(t))return!1;let{out:r}=t,i=t.stepping?this.steppingGates.get(t.id):void 0,a=e.tag===`minor`||e.tag===`yield`,o=e.tag===`display`||e.tag===`trace`&&e.stmtValue===!0,s=!1;if(o&&t.isTracing&&t.stepper){let e=t.stepper.final(n.lastResult,n.topLevelEnv);e!==void 0&&(this.captionUpTo(t,n.stmtIndex-1),r.send(this.mkTraceValue(t,e)),s=!0)}else if(e.tag===`display`){this.captionUpTo(t,n.stmtIndex-1),this.steppingTask=t;let e=mo(n);this.steppingTask=void 0,r.send(n.lastResult,e)}else a||(s=this.emitReduction(t));if(i){let e=n.stmtIndex>i.lastStmtIdx;if(i.lastStmtIdx=n.stmtIndex,!n.isDone()&&(i.mode===`step`?s:i.mode===`statement`&&e))return this.parkInGate(t),!0}return!1}emitReduction(e){if(!e.isTracing||!e.stepper)return!1;let t=e.stepper.render(e.fiber);return t!==void 0&&(this.captionUpTo(e,e.fiber.stmtIndex),e.out.send(this.mkTraceValue(e,t)),!0)}mkTraceValue(e,t){return this.tracesStarted.has(e.id)?St(t):(this.tracesStarted.add(e.id),Yi(t))}captionUpTo(e,t){let n=e.src,r=e.out.beginStatement;if(n===void 0||r===void 0)return;let i=this.nextCaption.get(e.id)??0,a=i>0?e.fiber.statementAt(i-1)?.range:void 0;for(;i<=t;i++){let t=e.fiber.statementAt(i);if(t===void 0)break;let{begin:o,end:s}=t.range;if(o.idx<0||s.idx<o.idx||s.idx>=n.length||a!==void 0&&me(a,t.range))continue;let c=n.slice(o.idx,s.idx+1).trim();c.length>0&&(r.call(e.out,c,i),a=t.range)}this.nextCaption.set(e.id,i)}captionRemaining(e){fd(e)&&e.fiber.isDone()&&this.captionUpTo(e,e.fiber.statementCount-1)}suspendTask(e){this.removeTaskFromQueue(e)&&this.suspensions.set(e.id,e)}isSuspended(e){return this.suspensions.get(e.id)===e}parkInGate(e){this.removeTaskFromQueue(e);let t=this.steppingGates.get(e.id);if(t){t.parked=!0;let e=t.resolve;t.resolve=()=>{},e()}}wakeGate(e){let t=this.steppingGates.get(e);if(t?.parked){if(t.task.fiber.isDone()){this.steppingGates.delete(e),this.tracesStarted.delete(e),this.nextCaption.delete(e);let n=t.resolve;t.task.onComplete?.(),n()}else t.parked=!1,this.enqueue(t.task)}}step(e){let t=this.steppingGates.get(e);t&&(t.mode=`step`,this.wakeGate(e))}resume(e,t){let n=this.steppingGates.get(e);if(!n)return Promise.resolve();let r=n.resolve;return n.resolve=()=>{},r(),new Promise(r=>{n.mode=t,n.resolve=r,this.wakeGate(e)})}pauseStepping(e){let t=this.steppingGates.get(e);t&&(t.mode=`step`)}async execute(e){for(;this.currentLoop===e;){if(this.tasks.length===0){this.retire(e);return}await od();let t=performance.now();for(;;){let n=this.runBurst(e,t);if(n===void 0)break;let{task:r,stepResult:i}=n;try{let e=this.processStepResult(i,r);await Promise.resolve(),e||this.moveNextTask(r)}catch(t){this.failInLoop(e,r,t)}}}}runBurst(e,t){let n=0;for(;;){if(n===0){if(performance.now()-t>=this.timeQuantum)return;n=cd}if(n--,this.currentLoop!==e)return;if(this.currTaskIdx>=this.tasks.length){if(this.tasks.length===0)return;this.currTaskIdx=0}let r=this.tasks[this.currTaskIdx];try{this.steppingTask=r;let e;try{e=this.stepTask(r)}finally{this.steppingTask=void 0}if(ud(e,r))return{task:r,stepResult:e};e!==W&&e!==ro&&(n=0),this.moveNextTask(r)}catch(t){this.failInLoop(e,r,t)}}}failInLoop(e,t,n){t.onFatal===void 0&&this.retire(e),this.failTask(t,n)}dropTask(e){let t=this.tasks.findIndex(t=>t.id===e.id);t!==-1&&this.tasks.splice(t,1);let n=this.steppingGates.get(e.id);n&&(this.steppingGates.delete(e.id),n.resolve()),this.suspensions.delete(e.id),this.tracesStarted.delete(e.id),this.nextCaption.delete(e.id)}failTask(e,t){if(this.dropTask(e),e.onFatal===void 0)throw t;e.onFatal(t)}removeTaskFromQueue(e){let t=this.tasks.findIndex(t=>t.id===e.id);return t!==-1&&(this.tasks[t]=this.tasks[this.tasks.length-1],this.tasks.pop(),!0)}endCurrFiber(e){if(!this.removeTaskFromQueue(e))return;this.captionRemaining(e),this.tracesStarted.delete(e.id),this.nextCaption.delete(e.id);let t=this.steppingGates.get(e.id);t&&(this.steppingGates.delete(e.id),t.resolve()),e.onComplete?.()}resumeOrComplete(e){this.isSuspended(e)&&(this.suspensions.delete(e.id),e.fiber.isDone()?(this.captionRemaining(e),this.tracesStarted.delete(e.id),this.nextCaption.delete(e.id),e.onComplete?.()):this.enqueue(e))}moveNextTask(e){if(e.fiber.isDone())this.endCurrFiber(e);else{let t=this.tasks.findIndex(t=>t.id===e.id);t!==-1&&(this.currTaskIdx=t+1)}}reportAndUnwind(e,t){this.captionUpTo(t,t.fiber.stmtIndex),t.err.report(e),t.fiber.advanceStmt()}retire(e){this.currentLoop===e&&(this.currentLoop=null)}wasPaused(){return this.currentLoop===null}async setTimeQuantumFromFPS(){let e=await new Promise(e=>{let t=0,n=performance.now();function r(){t++;let i=performance.now()-n;i>=1e3?e(1e3/Math.floor(t*1e3/i)):requestAnimationFrame(r)}requestAnimationFrame(r)});this.timeQuantum=e}};function ud(e,t){switch(e?.tag){case`minor`:case`yield`:return dd(t);case`trace`:return dd(t)||fd(t)&&t.isTracing;case`display`:return fd(t);case`block-on`:case void 0:return!0}}function dd(e){return fd(e)&&e.stepping===!0}function fd(e){return typeof e==`object`&&`out`in e&&`isTracing`in e}function pd(e){return!fd(e)}var md=0;function hd(e,t){if(e.isDone())return Promise.resolve();let n=new ld;return new Promise((r,i)=>{n.schedule({id:`run-${(md++).toString()}`,fiber:e,out:t.out,err:t.err,isTracing:t.isTracing??!1,stepper:t.stepper,src:t.src,onComplete:r,onFatal:i})}).finally(()=>{n.pauseExecution()})}var gd=e(n(((e,t,n)=>{((n,r)=>{typeof define==`function`&&define.amd?define([],r):typeof t==`object`&&e!==void 0?t.exports=r():n.Papa=r()})(n,function e(){var t=typeof self<`u`?self:typeof window<`u`?window:t===void 0?{}:t,n=!t.document&&!!t.postMessage,r=t.IS_PAPA_WORKER||!1,i={},a=0,o={};function s(e){return e.charCodeAt(0)===65279?e.slice(1):e}function c(e){this._handle=null,this._finished=!1,this._completed=!1,this._halted=!1,this._input=null,this._baseIndex=0,this._partialLine=``,this._rowCount=0,this._start=0,this._nextChunk=null,this.isFirstChunk=!0,this._completeResults={data:[],errors:[],meta:{}},function(e){var t=y(e);t.chunkSize=parseInt(t.chunkSize),e.step||e.chunk||(t.chunkSize=null),this._handle=new p(t),(this._handle.streamer=this)._config=t}.call(this,e),this.parseChunk=function(e,n){var i=parseInt(this._config.skipFirstNLines)||0;if(this.isFirstChunk&&0<i){let t=this._config.newline;t||=(a=this._config.quoteChar||`"`,this._handle.guessLineEndings(e,a)),e=[...e.split(t).slice(i)].join(t)}this.isFirstChunk&&x(this._config.beforeFirstChunk)&&(a=this._config.beforeFirstChunk(e))!==void 0&&(e=a),this.isFirstChunk=!1,this._halted=!1;var i=this._partialLine+e,a=(this._partialLine=``,this._handle.parse(i,this._baseIndex,!this._finished));if(!this._handle.paused()&&!this._handle.aborted()){if(e=a.meta.cursor,i=(this._finished||(this._partialLine=i.substring(e-this._baseIndex),this._baseIndex=e),a&&a.data&&(this._rowCount+=a.data.length),this._finished||this._config.preview&&this._rowCount>=this._config.preview),r)t.postMessage({results:a,workerId:o.WORKER_ID,finished:i});else if(x(this._config.chunk)&&!n){if(this._config.chunk(a,this._handle),this._handle.paused()||this._handle.aborted())return void(this._halted=!0);this._completeResults=a=void 0}return this._config.step||this._config.chunk||(this._completeResults.data=this._completeResults.data.concat(a.data),this._completeResults.errors=this._completeResults.errors.concat(a.errors),this._completeResults.meta=a.meta),this._completed||!i||!x(this._config.complete)||a&&a.meta.aborted||(this._config.complete(this._completeResults,this._input),this._completed=!0),i||a&&a.meta.paused||this._nextChunk(),a}this._halted=!0},this._sendError=function(e){x(this._config.error)?this._config.error(e):r&&this._config.error&&t.postMessage({workerId:o.WORKER_ID,error:e,finished:!1})}}function l(e){var t;(e||={}).chunkSize||(e.chunkSize=o.RemoteChunkSize),c.call(this,e),this._nextChunk=n?function(){this._readChunk(),this._chunkLoaded()}:function(){this._readChunk()},this.stream=function(e){this._input=e,this._nextChunk()},this._readChunk=function(){if(this._finished)this._chunkLoaded();else{if(t=new XMLHttpRequest,this._config.withCredentials&&(t.withCredentials=this._config.withCredentials),n||(t.onload=b(this._chunkLoaded,this),t.onerror=b(this._chunkError,this)),t.ontimeout=b(this._chunkTimeout,this),t.open(this._config.downloadRequestBody?`POST`:`GET`,this._input,!n),this._config.downloadTimeout&&!n&&(t.timeout=this._config.downloadTimeout),this._config.downloadRequestHeaders){var e,r=this._config.downloadRequestHeaders;for(e in r)t.setRequestHeader(e,r[e])}var i;this._config.chunkSize&&(i=this._start+this._config.chunkSize-1,t.setRequestHeader(`Range`,`bytes=`+this._start+`-`+i));try{t.send(this._config.downloadRequestBody)}catch(e){this._chunkError(e.message)}n&&t.status===0&&this._chunkError()}},this._chunkLoaded=function(){t.readyState===4&&(t.status<200||400<=t.status?this._chunkError():(this._start+=this._config.chunkSize||t.responseText.length,this._finished=!this._config.chunkSize||this._start>=(e=>(e=e.getResponseHeader(`Content-Range`))===null?-1:parseInt(e.substring(e.lastIndexOf(`/`)+1)))(t),this.parseChunk(t.responseText)))},this._chunkError=function(e){e=t.statusText||e,this._sendError(Error(e))},this._chunkTimeout=function(){this._chunkError(`Request timed out after `+this._config.downloadTimeout+`ms`)}}function u(e){(e||={}).chunkSize||(e.chunkSize=o.LocalChunkSize),c.call(this,e);var t,n,r=typeof FileReader<`u`;this.stream=function(e){this._input=e,n=e.slice||e.webkitSlice||e.mozSlice,r?((t=new FileReader).onload=b(this._chunkLoaded,this),t.onerror=b(this._chunkError,this)):t=new FileReaderSync,this._nextChunk()},this._nextChunk=function(){this._finished||this._config.preview&&!(this._rowCount<this._config.preview)||this._readChunk()},this._readChunk=function(){var e=this._input,i=(this._config.chunkSize&&(i=Math.min(this._start+this._config.chunkSize,this._input.size),e=n.call(e,this._start,i)),t.readAsText(e,this._config.encoding));r||this._chunkLoaded({target:{result:i}})},this._chunkLoaded=function(e){this._start+=this._config.chunkSize,this._finished=!this._config.chunkSize||this._start>=this._input.size,this.parseChunk(e.target.result)},this._chunkError=function(){this._sendError(t.error)}}function d(e){var t;c.call(this,e||={}),this.stream=function(e){return t=e,this._nextChunk()},this._nextChunk=function(){var e,n;if(!this._finished)return e=this._config.chunkSize,t=e?(n=t.substring(0,e),t.substring(e)):(n=t,``),this._finished=!t,this.parseChunk(n)}}function f(e){c.call(this,e||={});var t=[],n=!0,r=!1;this.pause=function(){c.prototype.pause.apply(this,arguments),this._input.pause()},this.resume=function(){c.prototype.resume.apply(this,arguments),this._input.resume()},this.stream=function(e){this._input=e,this._input.on(`data`,this._streamData),this._input.on(`end`,this._streamEnd),this._input.on(`error`,this._streamError)},this._checkIsFinished=function(){r&&t.length===1&&(this._finished=!0)},this._nextChunk=function(){this._checkIsFinished(),t.length?this.parseChunk(t.shift()):n=!0},this._streamData=b(function(e){try{t.push(typeof e==`string`?e:e.toString(this._config.encoding)),n&&(n=!1,this._checkIsFinished(),this.parseChunk(t.shift()))}catch(e){this._streamError(e)}},this),this._streamError=b(function(e){this._streamCleanUp(),this._sendError(e)},this),this._streamEnd=b(function(){this._streamCleanUp(),r=!0,this._streamData(``)},this),this._streamCleanUp=b(function(){this._input.removeListener(`data`,this._streamData),this._input.removeListener(`end`,this._streamEnd),this._input.removeListener(`error`,this._streamError)},this)}function p(e){var t,n,r,i,a=2**53,s=-a,c=/^\s*-?(\d+\.?|\.\d+|\d+\.\d+)([eE][-+]?\d+)?\s*$/,l=/^((\d{4}-[01]\d-[0-3]\dT[0-2]\d:[0-5]\d:[0-5]\d\.\d+([+-][0-2]\d:[0-5]\d|Z))|(\d{4}-[01]\d-[0-3]\dT[0-2]\d:[0-5]\d:[0-5]\d([+-][0-2]\d:[0-5]\d|Z))|(\d{4}-[01]\d-[0-3]\dT[0-2]\d:[0-5]\d([+-][0-2]\d:[0-5]\d|Z)))$/,u=this,d=0,f=0,p=!1,g=!1,_=[],v={data:[],errors:[],meta:{}};function b(t){return e.skipEmptyLines===`greedy`?t.join(``).trim()===``:t.length===1&&t[0].length===0}function ee(){if(v&&r&&(S(`Delimiter`,`UndetectableDelimiter`,`Unable to auto-detect delimiting character; defaulted to '`+o.DefaultDelimiter+`'`),r=!1),e.skipEmptyLines&&(v.data=v.data.filter(function(e){return!b(e)})),te()){if(v){if(Array.isArray(v.data[0])){for(var t=0;te()&&t<v.data.length;t++)v.data[t].forEach(e);v.data.splice(0,1)}else v.data.forEach(e)}function e(e){_.push(e)}}function n(t,n){for(var r=e.header?{}:[],i=0;i<t.length;i++){var o=i,u=t[i],u=((t,n)=>(t=>(e.dynamicTypingFunction&&e.dynamicTyping[t]===void 0&&(e.dynamicTyping[t]=e.dynamicTypingFunction(t)),!0===(e.dynamicTyping[t]||e.dynamicTyping)))(t)?n===`true`||n===`TRUE`||n!==`false`&&n!==`FALSE`&&((e=>{if(c.test(e)&&(e=parseFloat(e),s<e&&e<a))return 1})(n)?parseFloat(n):l.test(n)?new Date(n):n===``?null:n):n)(o=e.header?i>=_.length?`__parsed_extra`:_[i]:o,u=e.transform?e.transform(u,o):u);o===`__parsed_extra`?(r[o]=r[o]||[],r[o].push(u)):r[o]=u}return e.header&&(i>_.length?S(`FieldMismatch`,`TooManyFields`,`Too many fields: expected `+_.length+` fields but parsed `+i,f+n):i<_.length&&S(`FieldMismatch`,`TooFewFields`,`Too few fields: expected `+_.length+` fields but parsed `+i,f+n)),r}var i;v&&(e.header||e.dynamicTyping||e.transform)&&(i=1,!v.data.length||Array.isArray(v.data[0])?(v.data=v.data.map(n),i=v.data.length):v.data=n(v.data,0),e.header&&v.meta&&(v.meta.fields=_),f+=i)}function te(){return e.header&&_.length===0}function S(e,t,n,r){e={type:e,code:t,message:n},r!==void 0&&(e.row=r),v.errors.push(e)}x(e.step)&&(i=e.step,e.step=function(t){v=t,te()?ee():(ee(),v.data.length!==0&&(d+=t.data.length,e.preview&&d>e.preview?n.abort():(v.data=v.data[0],i(v,u))))}),this.parse=function(i,a,s){var c=e.quoteChar||`"`,c=(e.newline||=this.guessLineEndings(i,c),r=!1,e.delimiter?x(e.delimiter)&&(e.delimiter=e.delimiter(i),v.meta.delimiter=e.delimiter):((c=((t,n,r,i,a)=>{var s,c,l,u;a||=[`,`,`	`,`|`,`;`,o.RECORD_SEP,o.UNIT_SEP];for(var d=0;d<a.length;d++){for(var f,p=a[d],m=0,g=0,_=0,v=(l=void 0,new h({comments:i,delimiter:p,newline:n,preview:10}).parse(t)),y=0;y<v.data.length;y++)r&&b(v.data[y])?_++:(f=v.data[y].length,g+=f,l===void 0?l=f:0<f&&(m+=Math.abs(f-l),l=f));0<v.data.length&&(g/=v.data.length-_),1.99<g&&(c===void 0||m<c||m===c&&u<g)&&(c=m,s=p,u=g)}return{successful:!!(e.delimiter=s),bestDelimiter:s}})(i,e.newline,e.skipEmptyLines,e.comments,e.delimitersToGuess)).successful?e.delimiter=c.bestDelimiter:(r=!0,e.delimiter=o.DefaultDelimiter),v.meta.delimiter=e.delimiter),y(e));return c.header=te(),e.preview&&e.header&&c.preview++,t=i,n=new h(c),v=n.parse(t,a,s),ee(),p?{meta:{paused:!0}}:v||{meta:{paused:!1}}},this.paused=function(){return p},this.pause=function(){p=!0,n.abort(),t=x(e.chunk)?``:t.substring(n.getCharIndex())},this.resume=function(){u.streamer._halted?(p=!1,u.streamer.parseChunk(t,!0)):setTimeout(u.resume,3)},this.aborted=function(){return g},this.abort=function(){g=!0,n.abort(),v.meta.aborted=!0,x(e.complete)&&e.complete(v),t=``},this.guessLineEndings=function(e,t){e=e.substring(0,1048576);var t=RegExp(m(t)+`([^]*?)`+m(t),`gm`),n=(e=e.replace(t,``)).split(`\r`),t=e.split(`
`),e=1<t.length&&t[0].length<n[0].length;if(n.length===1||e)return`
`;for(var r=0,i=0;i<n.length;i++)n[i][0]===`
`&&r++;return r>=n.length/2?`\r
`:`\r`}}function m(e){return e.replace(/[.*+?^${}()|[\]\\]/g,`\\$&`)}function h(e){var t=(e||={}).delimiter,n=e.newline,r=e.comments,i=e.step,a=e.preview,c=e.fastMode,l=null,u=!1,d=e.quoteChar==null?`"`:e.quoteChar,f=d;if(e.escapeChar!==void 0&&(f=e.escapeChar),(typeof t!=`string`||-1<o.BAD_DELIMITERS.indexOf(t))&&(t=`,`),r===t)throw Error(`Comment character same as delimiter`);!0===r?r=`#`:(typeof r!=`string`||-1<o.BAD_DELIMITERS.indexOf(r))&&(r=!1),n!==`
`&&n!==`\r`&&n!==`\r
`&&(n=`
`);var p=0,h=!1;this.parse=function(o,g,_){if(typeof o!=`string`)throw Error(`Input must be a string`);var v=o.length,y=t.length,b=n.length,ee=r.length,te=x(i),S=[],ne=[],C=[],re=p=0;if(!o)return O();if(c||!1!==c&&o.indexOf(d)===-1){for(var ie=o.split(n),ae=0;ae<ie.length;ae++){if(C=ie[ae],p+=C.length,ae!==ie.length-1)p+=n.length;else if(_)return O();if(!r||C.substring(0,ee)!==r){if(te){if(S=[],se(C.split(t)),de(),h)return O()}else se(C.split(t));if(a&&a<=ae)return S=S.slice(0,a),O(!0)}}return O()}for(var w=o.indexOf(t,p),T=o.indexOf(n,p),oe=new RegExp(m(f)+m(d),`g`),E=o.indexOf(d,p);;)if(o[p]===d)for(E=p,p++;;){if((E=o.indexOf(d,E+1))===-1)return _||ne.push({type:`Quotes`,code:`MissingQuotes`,message:`Quoted field unterminated`,row:S.length,index:p}),le();if(E===v-1)return le(o.substring(p,E).replace(oe,d));if(d===f&&o[E+1]===f)E++;else if(d===f||E===0||o[E-1]!==f){w!==-1&&w<E+1&&(w=o.indexOf(t,E+1));var D=ce((T=T!==-1&&T<E+1?o.indexOf(n,E+1):T)===-1?w:Math.min(w,T));if(o.substr(E+1+D,y)===t){C.push(o.substring(p,E).replace(oe,d)),o[p=E+1+D+y]!==d&&(E=o.indexOf(d,p)),w!==-1&&w<p&&(w=o.indexOf(t,p)),T!==-1&&T<p&&(T=o.indexOf(n,p));break}if(D=ce(T),o.substring(E+1+D,E+1+D+b)===n){if(C.push(o.substring(p,E).replace(oe,d)),ue(E+1+D+b),w!==-1&&w<p&&(w=o.indexOf(t,p)),E=o.indexOf(d,p),te&&(de(),h))return O();if(a&&S.length>=a)return O(!0);break}ne.push({type:`Quotes`,code:`InvalidQuotes`,message:`Trailing quote on quoted field is malformed`,row:S.length,index:p}),E++}}else if(r&&C.length===0&&o.substring(p,p+ee)===r){if(T===-1)return O();p=T+b,T=o.indexOf(n,p),w!==-1&&w<p&&(w=o.indexOf(t,p))}else if(w!==-1&&(w<T||T===-1))C.push(o.substring(p,w)),p=w+y,w=o.indexOf(t,p);else{if(T===-1)break;if(C.push(o.substring(p,T)),ue(T+b),te&&(de(),h))return O();if(a&&S.length>=a)return O(!0)}return le();function se(e){S.push(e),re=p}function ce(e){var t=0;return t=e!==-1&&(e=o.substring(E+1,e))&&e.trim()===``?e.length:t}function le(e){return _||(e===void 0&&(e=o.substring(p)),C.push(e),p=v,se(C),te&&de()),O()}function ue(e){p=e,se(C),C=[],T=o.indexOf(n,p)}function O(r){if(e.header&&!g&&S.length&&!u){var i=S[0],a=Object.create(null),o=new Set(i);let t=!1;for(let n=0;n<i.length;n++){let r=s(i[n]);if(a[r=x(e.transformHeader)?e.transformHeader(r,n):r]){let e,s=a[r];for(;e=r+`_`+s,s++,o.has(e););o.add(e),i[n]=e,a[r]++,t=!0,(l=l===null?{}:l)[e]=r}else a[r]=1,i[n]=r;o.add(r)}t&&console.warn(`Duplicate headers found and renamed.`),u=!0}return{data:S,errors:ne,meta:{delimiter:t,linebreak:n,aborted:h,truncated:!!r,cursor:re+(g||0),renamedHeaders:l}}}function de(){i(O()),S=[],ne=[]}},this.abort=function(){h=!0},this.getCharIndex=function(){return p}}function g(e){var t=e.data,n=i[t.workerId],r=!1;if(t.error)n.userError(t.error,t.file);else if(t.results&&t.results.data){var a={abort:function(){r=!0,_(t.workerId,{data:[],errors:[],meta:{aborted:!0}})},pause:v,resume:v};if(x(n.userStep)){for(var o=0;o<t.results.data.length&&(n.userStep({data:t.results.data[o],errors:t.results.errors,meta:t.results.meta},a),!r);o++);delete t.results}else x(n.userChunk)&&(n.userChunk(t.results,a,t.file),delete t.results)}t.finished&&!r&&_(t.workerId,t.results)}function _(e,t){var n=i[e];x(n.userComplete)&&n.userComplete(t),n.terminate(),delete i[e]}function v(){throw Error(`Not implemented.`)}function y(e){if(typeof e!=`object`||!e)return e;var t,n=Array.isArray(e)?[]:{};for(t in e)n[t]=y(e[t]);return n}function b(e,t){return function(){e.apply(t,arguments)}}function x(e){return typeof e==`function`}return o.parse=function(n,r){var c=(r||={}).dynamicTyping||!1;if(x(c)&&(r.dynamicTypingFunction=c,c={}),r.dynamicTyping=c,r.transform=!!x(r.transform)&&r.transform,r.downloadTimeout!==void 0){var c=parseInt(r.downloadTimeout);if(isNaN(c))throw Error(`Config downloadTimeout value (`+r.downloadTimeout+`) not parsable by parseInt(val).`);r.downloadTimeout=c}if(!r.worker||!o.WORKERS_SUPPORTED)return c=null,o.NODE_STREAM_INPUT,typeof n==`string`?(n=s(n),c=new(r.download?l:d)(r)):!0===n.readable&&x(n.read)&&x(n.on)?c=new f(r):(t.File&&n instanceof File||n instanceof Object)&&(c=new u(r)),c.stream(n);(c=(()=>{var n;return!!o.WORKERS_SUPPORTED&&(n=(()=>{var n=t.URL||t.webkitURL||null,r=e.toString();return o.BLOB_URL||=n.createObjectURL(new Blob([`var global = (function() { if (typeof self !== 'undefined') { return self; } if (typeof window !== 'undefined') { return window; } if (typeof global !== 'undefined') { return global; } return {}; })(); global.IS_PAPA_WORKER=true; `,`(`,r,`)();`],{type:`text/javascript`}))})(),(n=new t.Worker(n)).onmessage=g,n.id=a++,i[n.id]=n)})()).userStep=r.step,c.userChunk=r.chunk,c.userComplete=r.complete,c.userError=r.error,r.step=x(r.step),r.chunk=x(r.chunk),r.complete=x(r.complete),r.error=x(r.error),delete r.worker,c.postMessage({input:n,config:r,workerId:c.id})},o.unparse=function(e,t){var n=!1,r=!0,i=`,`,a=`\r
`,s=`"`,c=s+s,l=!1,u=null,d=!1,f=((()=>{if(typeof t==`object`){if(typeof t.delimiter!=`string`||o.BAD_DELIMITERS.filter(function(e){return t.delimiter.indexOf(e)!==-1}).length||(i=t.delimiter),typeof t.quotes!=`boolean`&&typeof t.quotes!=`function`&&!Array.isArray(t.quotes)||(n=t.quotes),typeof t.skipEmptyLines!=`boolean`&&typeof t.skipEmptyLines!=`string`||(l=t.skipEmptyLines),typeof t.newline==`string`&&(a=t.newline),typeof t.quoteChar==`string`&&(s=t.quoteChar,c=s+s),typeof t.header==`boolean`&&(r=t.header),Array.isArray(t.columns)){if(t.columns.length===0)throw Error(`Option columns is empty`);u=t.columns}t.escapeChar!==void 0&&(c=t.escapeChar+s),t.escapeFormulae instanceof RegExp?d=t.escapeFormulae:typeof t.escapeFormulae==`boolean`&&t.escapeFormulae&&(d=/^[=+\-@\t\r].*$/)}})(),new RegExp(m(s),`g`));if(typeof e==`string`&&(e=JSON.parse(e)),Array.isArray(e)){if(!e.length)return p(u,e,l);if(Array.isArray(e[0]))return p(null,e,l);if(typeof e[0]==`object`)return p(u||Object.keys(e[0]),e,l)}else if(typeof e==`object`)return typeof e.data==`string`&&(e.data=JSON.parse(e.data)),Array.isArray(e.data)&&(e.fields||(e.fields=e.meta&&e.meta.fields||u),e.fields||(e.fields=Array.isArray(e.data[0])?e.fields:typeof e.data[0]==`object`?Object.keys(e.data[0]):[]),Array.isArray(e.data[0])||typeof e.data[0]==`object`||(e.data=[e.data])),p(e.fields||[],e.data||[],l);throw Error(`Unable to serialize unrecognized input`);function p(e,t,n){var o=``,s=(typeof e==`string`&&(e=JSON.parse(e)),typeof t==`string`&&(t=JSON.parse(t)),Array.isArray(e)&&0<e.length),c=!Array.isArray(t[0]);if(s&&r){for(var l=0;l<e.length;l++)0<l&&(o+=i),o+=h(e[l],l);0<t.length&&(o+=a)}for(var u=0;u<t.length;u++){var d=(s?e:t[u]).length,f=!1,p=s?Object.keys(t[u]).length===0:t[u].length===0;if(n&&!s&&(f=n===`greedy`?t[u].join(``).trim()===``:t[u].length===1&&(t[u][0]==null||t[u][0].length===0)),n===`greedy`&&s){for(var m=[],g=0;g<d;g++){var _=c?e[g]:g;m.push(t[u][_])}f=m.join(``).trim()===``}if(!f){for(var v=0;v<d;v++){0<v&&!p&&(o+=i);var y=s&&c?e[v]:v;o+=h(t[u][y],v)}u<t.length-1&&(!n||0<d&&!p)&&(o+=a)}}return o}function h(e,t){var r,a,l;return e==null?``:e.constructor===Date?isNaN(e.getTime())?``:e.toISOString():(l=!1,r=e.toString(),d&&typeof e!=`number`&&typeof e!=`bigint`&&typeof e!=`boolean`&&d.test(r)&&(e=r=`'`+r,l=!0),a=r.replace(f,c),(l=l||!0===n||typeof n==`function`&&n(e,t)||Array.isArray(n)&&n[t]||((e,t)=>{for(var n=0;n<t.length;n++)if(-1<e.indexOf(t[n]))return!0;return!1})(a,o.BAD_DELIMITERS)||-1<a.indexOf(i)||-1<r.indexOf(s)||a.charAt(0)===` `||a.charAt(a.length-1)===` `)?s+a+s:a)}},o.RECORD_SEP=``,o.UNIT_SEP=``,o.BYTE_ORDER_MARK=`﻿`,o.BAD_DELIMITERS=[`\r`,`
`,`"`,o.BYTE_ORDER_MARK],o.WORKERS_SUPPORTED=!n&&!!t.Worker,o.NODE_STREAM_INPUT=1,o.LocalChunkSize=10485760,o.RemoteChunkSize=5242880,o.DefaultDelimiter=`,`,o.Parser=h,o.ParserHandle=p,o.NetworkStreamer=l,o.FileStreamer=u,o.StringStreamer=d,o.ReadableStreamStreamer=f,r&&(t.onmessage=function(e){e=e.data,o.WORKER_ID===void 0&&e&&(o.WORKER_ID=e.workerId),typeof e.input==`string`?t.postMessage({workerId:o.WORKER_ID,results:o.parse(e.input,e.config),finished:!0}):(t.File&&e.input instanceof File||e.input instanceof Object)&&(e=o.parse(e.input,e.config))&&t.postMessage({workerId:o.WORKER_ID,results:e,finished:!0})}),(l.prototype=Object.create(c.prototype)).constructor=l,(u.prototype=Object.create(c.prototype)).constructor=u,(d.prototype=Object.create(d.prototype)).constructor=d,(f.prototype=Object.create(c.prototype)).constructor=f,o})}))(),1);function _d(e){let t=gd.default.parse(e,{header:!1});if(t.errors.length>0){let e=t.errors.map(e=>`${e.type} (row ${e.row}): ${e.message}`).join(`
`);throw new S(`Runtime`,`Error(s) parsing CSV files:\n${e}`)}return On(t.data.map(On))}function vd(e){let t=Array.from(e).map(e=>l(e));return On(t)}function yd(e){let t=e.split(/\r?\n/g);return On(t)}var bd=class{data;constructor(){this.data=[]}update(e,t,n){for(let n of this.data)if(oi(n.key,e)){n.value=t(n.value);return}this.data.push({key:e,value:n})}};function xd(e){let t=new bd,n=e;for(;n!==null;){let e=n.head;t.update(e,e=>e+1,1),n=n.tail}return On(t.data.map(e=>Jr(e.key,e.value)))}var Sd=t({data_datasetBar:()=>Sr,data_datasetBubble:()=>bi,data_datasetLine:()=>Mn,data_datasetPie:()=>Bn,data_datasetPolar:()=>Wr,data_datasetQ:()=>Or,data_datasetRadar:()=>er,data_datasetScatter:()=>qn,data_parseCsv:()=>_d,data_plotCategory:()=>dn,data_plotLinear:()=>wi,data_plotQ:()=>Ui,data_plotRadial:()=>wn,data_stringToChars:()=>vd,data_stringToLines:()=>yd,data_tallyAll:()=>xd,data_withDatasetOptions:()=>Li,data_withPlotOptions:()=>Et}),Cd=t({file_fileExistsQ:()=>Td,file_fileToLines:()=>Dd,file_fileToString:()=>Ed,file_linesToFile:()=>kd,file_stringToFile:()=>Od});function wd(e){let t=e.split(/\r?\n/g);return t[t.length-1]===``&&t.pop(),t}function Td(e){let t=zr(e);throw new Mt(async()=>{let{getFS:e}=await oa(async()=>{let{getFS:e}=await import(`./fs-43.11.0-main-c8a27a2.js`);return{getFS:e}},__vite__mapDeps([0,1,2,3,4,5]));return e().fileExists(t)})}function Ed(e){throw new Mt(ci(e))}function Dd(e){let t=ci(e);throw new Mt(async()=>On(wd(await t())))}function Od(e,t){let n=Dn(t);throw new Mt(()=>n((t,n)=>t.saveFile(n,e)))}function kd(e,t){let n=Dn(t);throw new Mt(async()=>{let t=D(e).map(e=>{if(typeof e!=`string`)throw new S(`Runtime`,`lines->file: expected a list of strings, but the list contains ${M.render(e)}`);return e}),r=t.length===0?``:`${t.join(`
`)}\n`;return n((e,t)=>e.saveFile(t,r))})}function Ad(e){return kt(e)?Pi(e):xe(e)?xr(e):typeof HTMLElement<`u`&&e instanceof HTMLElement?e:void 0}var jd=t({html_button:()=>Ld,html_buttonQ:()=>Pd,html_isElement:()=>Md,html_onKeydown:()=>Bd,html_tag:()=>Rd,html_tagSetChildren:()=>zd,html_textArea:()=>Fd,html_textAreaGet:()=>Id,html_textAreaQ:()=>Nd});function Md(e){return typeof HTMLElement<`u`&&e instanceof HTMLElement}function Nd(e){return typeof HTMLTextAreaElement<`u`&&e instanceof HTMLTextAreaElement}function Pd(e){return typeof HTMLButtonElement<`u`&&e instanceof HTMLButtonElement}function Fd(e){k();let t=document.createElement(`textarea`);return t.id=e,t}function Id(e){return e.textContent}function Ld(e,t){k();let n=document.createElement(`button`);n.textContent=e;let r=j();return n.addEventListener(`click`,()=>{r.spawn(t,[])},{signal:r.signal}),n}function Rd(e,...t){k();let n=document.createElement(e);if(t.length>0&&Gn(t[0])){let e=D(t[0]);for(let t of e)if(Sn(t)){let e=t;if(!Fi(e.fst))throw new S(`Runtime`,`attribute must be a string: ${M.render(e.fst)}`);if(Fi(e.snd))n.setAttribute(e.fst,e.snd);else throw new S(`Runtime`,`attribute value must be a string: ${M.render(e.snd)}`)}t=t.slice(1)}for(let e of t)n.append(Ad(e)??e??``);return n}function zd(e,...t){if(k(),!(e instanceof HTMLElement))throw new S(`Runtime`,`expected an HTML element as the first argument, received ${M.render(e)}`);e.replaceChildren(...t.map((e,t)=>{let n=Ad(e);if(n===void 0)throw new S(`Runtime`,`expected an HTML element, a drawing or a scene as the ${hi(t)} child, received ${M.render(e)}`);return n}))}function Bd(e){k();let t=j();window.addEventListener(`keydown`,n=>{t.spawn(e,[n.key])},{signal:t.signal})}var Vd=t({color_allColorNames:()=>te,color_colorAlpha:()=>ji,color_colorBlue:()=>jt,color_colorEqualQ:()=>ce,color_colorGreen:()=>ae,color_colorNameToRgb:()=>it,color_colorQ:()=>vr,color_colorRed:()=>u,color_colorToColorName:()=>pr,color_colorToHex:()=>Je,color_colorToList:()=>et,color_colorToRgb:()=>dt,color_colorToString:()=>pe,color_componentToHex:()=>Oe,color_describeColor:()=>We,color_findColors:()=>xt,color_hexToComponent:()=>Ji,color_hexToRgb:()=>_,color_hsv:()=>Ht,color_hsvAlpha:()=>Ce,color_hsvComplement:()=>Lt,color_hsvHue:()=>Kt,color_hsvSaturation:()=>ve,color_hsvToRgb:()=>ze,color_hsvToString:()=>Xr,color_hsvValue:()=>Ne,color_isColorName:()=>tn,color_isHsv:()=>Xt,color_isRgb:()=>cn,color_isRgbComponent:()=>gt,color_isRgbaComponent:()=>a,color_rgb:()=>Ln,color_rgbAdd:()=>gi,color_rgbAlpha:()=>Ir,color_rgbAverage:()=>ri,color_rgbBlue:()=>lr,color_rgbBluer:()=>yn,color_rgbComplement:()=>Vr,color_rgbDarker:()=>li,color_rgbDistance:()=>kn,color_rgbGreen:()=>Cr,color_rgbGreener:()=>xi,color_rgbGreyscale:()=>Nn,color_rgbHue:()=>Hn,color_rgbLighter:()=>Gr,color_rgbPhaseshift:()=>Ar,color_rgbPseudoComplement:()=>nr,color_rgbRed:()=>Yn,color_rgbRedder:()=>pn,color_rgbRotateComponents:()=>Ei,color_rgbSaturation:()=>Wi,color_rgbSubtract:()=>Tn,color_rgbThicken:()=>zi,color_rgbThin:()=>Dt,color_rgbToColorName:()=>ne,color_rgbToCss:()=>Mi,color_rgbToHex:()=>Nt,color_rgbToHsv:()=>ue,color_rgbToString:()=>T,color_rgbValue:()=>ot,color_transparentConst:()=>br,drawing_above:()=>E,drawing_aboveAlign:()=>re,drawing_beside:()=>nt,drawing_besideAlign:()=>hr,drawing_canvasClass:()=>c,drawing_circle:()=>dr,drawing_circleDiameter:()=>Ke,drawing_circleQ:()=>Qe,drawing_clearDrawing:()=>ct,drawing_diamond:()=>de,drawing_diamondHeight:()=>Ee,drawing_diamondQ:()=>He,drawing_diamondWidth:()=>yt,drawing_drawingColor:()=>Ki,drawing_drawingDescription:()=>m,drawing_drawingHeight:()=>zt,drawing_drawingQ:()=>xe,drawing_drawingRecolor:()=>Ft,drawing_drawingToPixels:()=>Wt,drawing_drawingWidth:()=>ge,drawing_ellipse:()=>Ie,drawing_ellipseHeight:()=>qr,drawing_ellipseQ:()=>Ae,drawing_ellipseWidth:()=>Qt,drawing_equilateralTriangle:()=>Jt,drawing_equilateralTriangleEdge:()=>an,drawing_equilateralTriangleQ:()=>mt,drawing_fillModeQ:()=>r,drawing_isoscelesTriangle:()=>Rn,drawing_isoscelesTriangleHeight:()=>_i,drawing_isoscelesTriangleQ:()=>Lr,drawing_isoscelesTriangleWidth:()=>ii,drawing_outlinedCircle:()=>ur,drawing_outlinedDiamond:()=>bn,drawing_outlinedEllipse:()=>Hr,drawing_outlinedEquilateralTriangle:()=>ui,drawing_outlinedIsoscelesTriangle:()=>An,drawing_outlinedPolygon:()=>wr,drawing_outlinedQ:()=>Si,drawing_outlinedRectangle:()=>Pn,drawing_outlinedRightTriangle:()=>Un,drawing_outlinedSquare:()=>Kr,drawing_outlinedTriangle:()=>jr,drawing_outlinedWedge:()=>rr,drawing_overlay:()=>Xn,drawing_overlayAlign:()=>mn,drawing_overlayOffset:()=>Di,drawing_path:()=>Gi,drawing_polygon:()=>En,drawing_polygonPoints:()=>Bi,drawing_polygonQ:()=>Ot,drawing_rectangle:()=>C,drawing_rectangleHeight:()=>Ni,drawing_rectangleQ:()=>Pt,drawing_rectangleWidth:()=>O,drawing_redescribe:()=>oe,drawing_render:()=>st,drawing_renderer:()=>xr,drawing_rightTriangle:()=>p,drawing_rightTriangleHeight:()=>mr,drawing_rightTriangleQ:()=>Ze,drawing_rightTriangleWidth:()=>tt,drawing_rotate:()=>pt,drawing_solidCircle:()=>he,drawing_solidDiamond:()=>ke,drawing_solidEllipse:()=>Ge,drawing_solidEquilateralTriangle:()=>Ct,drawing_solidIsoscelesTriangle:()=>Xi,drawing_solidPolygon:()=>y,drawing_solidQ:()=>Ut,drawing_solidRectangle:()=>Te,drawing_solidRightTriangle:()=>Rt,drawing_solidSquare:()=>qt,drawing_solidTriangle:()=>be,drawing_solidWedge:()=>Ve,drawing_square:()=>Qr,drawing_squareQ:()=>Fe,drawing_squareSide:()=>rn,drawing_text:()=>Zt,drawing_triangle:()=>ln,drawing_wedge:()=>vt,drawing_wedgeAngle:()=>s,drawing_wedgeQ:()=>Fn,drawing_wedgeRadius:()=>mi,drawing_withDash:()=>Pr,font_font:()=>ti,font_fontQ:()=>sr,font_fontToFontString:()=>_n,image_blockOnFetchImage:()=>zn,image_imageLoad:()=>Ur,image_imageSave:()=>Tr,image_isReactiveImageFile:()=>Zn,image_withImageFile:()=>Wn}),Hd=t({lab_description:()=>Kd,lab_part:()=>Wd,lab_problem:()=>Gd,lab_title:()=>Ud});function Ud(e){k();let t=document.createElement(`h1`);return t.innerText=e,t}function Wd(e){k();let t=document.createElement(`h2`);return t.innerText=e,t}function Gd(e){k();let t=document.createElement(`h3`);return t.innerText=e,t}function Kd(e){k();let t=document.createElement(`p`),n=document.createElement(`em`);return n.innerText=e,t.appendChild(n),t}var qd=t({reactive_onButtonClick:()=>rf,reactive_onKeyDown:()=>sf,reactive_onKeyUp:()=>cf,reactive_onMouseClick:()=>af,reactive_onMouseHover:()=>of,reactive_onNote:()=>uf,reactive_onTimer:()=>lf,reactive_reactiveContainer:()=>Qd,reactive_reactiveScene:()=>Xd,reactive_subscriptionQ:()=>Jd});function Jd(e){return x(e,`subscription`)}var Yd=class{run=j();canvas=Pi(b);state;viewFunc;updateFunc;isDirty;finished;queue=[];updating=!1;drawing=!1;constructor(e,t,n){this.state=e,this.viewFunc=t,this.updateFunc=n,this.isDirty=!0,this.finished=!1,this.run.signal?.addEventListener(`abort`,()=>{this.finished=!0});let r=e=>{this.draw(),this.finished||requestAnimationFrame(r)};requestAnimationFrame(r)}getState(){return this.state}draw(){this.finished||this.drawing||!this.isDirty||(this.drawing=!0,this.isDirty=!1,this.run.spawn(this.viewFunc,[this.state],(e,t)=>{t?this.endFrame(!0):this.run.spawn(e=>{this.paint(e)},[e],(e,t)=>{this.endFrame(t)})}))}endFrame(e){this.drawing=!1,this.finished||=e}paint(e){if(this.run.signal?.aborted!==!0){if(!kt(e))throw new S(`Runtime`,`expected view to return a scene, received ${M.render(e)}`,void 0,void 0,`reactive-scene`);wt(this.canvas,e)}}update(e){this.finished||(this.queue=ef(this.queue,e),this.processQueue())}processQueue(){if(this.updating||this.finished||this.queue.length===0)return;this.updating=!0;let e=vn(this.queue,`the message queue`);this.run.spawn(this.updateFunc,[e,this.state],(e,t)=>{t?this.finished=!0:(this.state=e,this.isDirty=!0),this.updating=!1,this.processQueue()})}getElement(){return this.canvas}};function Xd(e,t,n,...r){if(typeof document>`u`)return;let i=new Yd(e,t,n);return r.forEach(e=>{e.register(i)}),i.getElement()}var Zd=class{run=j();container;state;viewFunc;updateFunc;finished;queue=[];processing=!1;constructor(e,t,n){this.container=document.createElement(`div`),this.state=e,this.viewFunc=t,this.updateFunc=n,this.finished=!1,this.run.signal?.addEventListener(`abort`,()=>{this.finished=!0})}renderView(e){this.run.spawn(this.viewFunc,[this.state],(t,n)=>{n?e?.():this.run.spawn(e=>{this.show(e)},[t],()=>e?.())})}show(e){let t=Ad(e);t!==void 0&&this.container.replaceChildren(t)}draw(){this.renderView()}update(e){this.finished||(this.queue=ef(this.queue,e),this.processQueue())}processQueue(){if(this.processing||this.finished||this.queue.length===0)return;this.processing=!0;let e=vn(this.queue,`the message queue`);this.run.spawn(this.updateFunc,[e,this.state],(e,t)=>{t?(this.finished=!0,this.processing=!1):(this.state=e,this.renderView(()=>{this.processing=!1,this.processQueue()}))})}getElement(){return this.container}};function Qd(e,t,n,...r){k();let i=new Zd(e,t,n);return r.forEach(e=>{e.register(i)}),i.draw(),i.getElement()}function $d(e,t){switch(t[N]){case`event-timer`:return e[`##structKind##`]===`event-timer`?{...t,elapsed:e.elapsed+t.elapsed}:void 0;case`event-mouse-hover`:return e[`##structKind##`]===`event-mouse-hover`?t:void 0;case`event-key-down`:return e[`##structKind##`]===`event-key-down`&&e.key===t.key&&e[tf]&&t[tf]?t:void 0;default:return}}function ef(e,t){for(let n=0;n<e.length;n++){let r=$d(e[n],t);if(r!==void 0)return[...e.slice(0,n),...e.slice(n+1),r]}return[...e,t]}var tf=`##repeat##`;function nf(e){return{[V]:`struct`,[N]:`subscription`,register:e}}function rf(e){let t=j();return nf(n=>{e.addEventListener(`click`,()=>{n.update({[V]:`struct`,[N]:`event-button-click`,id:e.id})},{signal:t.signal})})}function af(){let e=j();return nf(t=>{t.getElement().addEventListener(`click`,e=>{let n=t.getElement().getBoundingClientRect();t.update({[V]:`struct`,[N]:`event-mouse-click`,button:e.button,x:e.clientX-n.left,y:e.clientY-n.top})},{signal:e.signal})})}function of(){let e=j();return nf(t=>{t.getElement().addEventListener(`mousemove`,e=>{let n=t.getElement().getBoundingClientRect();t.update({[V]:`struct`,[N]:`event-mouse-hover`,x:e.clientX-n.left,y:e.clientY-n.top})},{signal:e.signal})})}function sf(){let e=j();return nf(t=>{document.addEventListener(`keydown`,e=>{t.update({[V]:`struct`,[N]:`event-key-down`,key:e.key,[tf]:e.repeat})},{signal:e.signal})})}function cf(){let e=j();return nf(t=>{document.addEventListener(`keyup`,e=>{t.update({[V]:`struct`,[N]:`event-key-up`,key:e.key})},{signal:e.signal})})}function lf(e){let t=j();return nf(n=>{let r=performance.now(),i=t.signal,a=setInterval(()=>{let e=performance.now();n.update({[V]:`struct`,[N]:`event-timer`,time:e,elapsed:e-r}),r=e},e);i?.addEventListener(`abort`,()=>{clearInterval(a)})})}function uf(e){return nf(t=>{e.push(e=>{t.update(e)})})}var df=t({renderer_setRenderer:()=>ff});function ff(e,t,n=`default`){if(!ar(n)){let e=fi.map(e=>M.render(e)).join(`, `);throw new S(`Runtime`,`expects a category that is one of ${e}, but was given ${M.render(n)}`)}throw new Ri(r=>{r.topLevelEnv=r.topLevelEnv.extendWithRenderer({category:n,accepts:e,render:t})})}var pf=t({rex_isRegex:()=>kf,rex_rexAnyChar:()=>If,rex_rexAnyOf:()=>Bf,rex_rexCharAntiset:()=>Rf,rex_rexCharRange:()=>zf,rex_rexCharSet:()=>Lf,rex_rexConcat:()=>Ff,rex_rexEmpty:()=>Af,rex_rexFindMatches:()=>Uf,rex_rexMatches:()=>Wf,rex_rexNone:()=>jf,rex_rexOptional:()=>Vf,rex_rexRegex:()=>Hf,rex_rexRepeat:()=>Nf,rex_rexRepeat0:()=>Pf,rex_rexSplitString:()=>Gf,rex_rexString:()=>Mf,rex_rexToString:()=>Kf}),mf=RegExp(`(\\/|\\.|\\*|\\+|\\?|\\||\\^|\\-|\\(|\\)|\\[|\\]|\\{|\\}|\\\\)`,`g`);function hf(e){return e.replace(mf,`\\$1`)}var gf=class{[V]=`struct`;[N]=`rex-empty`;toRegexString(){return``}},_f=class{[V]=`struct`;[N]=`rex-none`;toRegexString(){return`(?!)`}},vf=class{[V]=`struct`;[N]=`rex-string`;value;constructor(e){this.value=e}toRegexString(){return hf(this.value)}},yf=class{[V]=`struct`;[N]=`rex-repeat`;value;constructor(e){this.value=e}toRegexString(){return`(?:${this.value.toRegexString()})+`}},bf=class{[V]=`struct`;[N]=`rex-repeat-0`;value;constructor(e){this.value=e}toRegexString(){return`(?:${this.value.toRegexString()})*`}},xf=class{[V]=`struct`;[N]=`rex-concat`;values;constructor(e){this.values=e}toRegexString(){return this.values.map(e=>e.toRegexString()).join(``)}},Sf=class{[V]=`struct`;[N]=`rex-any-char`;toRegexString(){return`.`}},Cf=class{[V]=`struct`;[N]=`rex-char-set`;chars;constructor(e){this.chars=e}toRegexString(){return`[${hf(this.chars)}]`}},wf=class{[V]=`struct`;[N]=`rex-char-antiset`;chars;constructor(e){this.chars=e}toRegexString(){return this.chars.length===0?`[\\s\\S]`:`[^${hf(this.chars)}]`}},Tf=class{[V]=`struct`;[N]=`rex-char-range`;start;end;constructor(e,t){this.start=e,this.end=t}toRegexString(){return`[${hf(this.start.value)}-${hf(this.end.value)}]`}},Ef=class{[V]=`struct`;[N]=`rex-any-of`;values;constructor(e){this.values=e}toRegexString(){return`(?:${this.values.map(e=>e.toRegexString()).join(`|`)})`}},Df=class{[V]=`struct`;[N]=`rex-optional`;value;constructor(e){this.value=e}toRegexString(){return`(?:${this.value.toRegexString()})?`}},Of=class{[V]=`struct`;[N]=`regex`;pattern;constructor(e){this.pattern=e}toRegexString(){return this.pattern}};function kf(e){return x(e,`rex-empty`)||x(e,`rex-none`)||x(e,`rex-string`)||x(e,`rex-repeat`)||x(e,`rex-repeat-0`)||x(e,`rex-concat`)||x(e,`rex-any-char`)||x(e,`rex-char-set`)||x(e,`rex-char-antiset`)||x(e,`rex-char-range`)||x(e,`rex-any-of`)||x(e,`rex-optional`)||x(e,`regex`)}function Af(){return new gf}function jf(){return new _f}function Mf(e){return new vf(e)}function Nf(e){return new yf(e)}function Pf(e){return new bf(e)}function Ff(...e){return new xf(e)}function If(){return new Sf}function Lf(e){return e.length===0?new _f:new Cf(e)}function Rf(e){return new wf(e)}function zf(e,t){return new Tf(e,t)}function Bf(...e){return e.length===0?new _f:new Ef(e)}function Vf(e){return new Df(e)}function Hf(e){return new Of(e)}function Uf(e,t){let n=new RegExp(e.toRegexString(),`g`),r=[],i;for(;(i=n.exec(t))!==null;)r.push(i[0]),i.index===n.lastIndex&&n.lastIndex++;return On(r)}function Wf(e,t){return RegExp(`^${e.toRegexString()}$`).test(t)}function Gf(e,t){let n=new RegExp(e.toRegexString(),`g`),r=t.split(n);return On(r)}function Kf(e){return e.toRegexString()}var qf=t({runtime_any:()=>cp,runtime_checkArity:()=>$f,runtime_contractError:()=>ip,runtime_contracted:()=>sp,runtime_error:()=>Yf,runtime_mkCtorFn:()=>np,runtime_mkGetFn:()=>rp,runtime_mkObj:()=>up,runtime_mkPredFn:()=>tp,runtime_mkVec:()=>lp,runtime_nullQ:()=>op,runtime_optArg:()=>Zf,runtime_optRest:()=>Qf,runtime_report:()=>Jf,runtime_restError:()=>ap,runtime_voidQ:()=>ep});function Jf(e){throw new Yr(e,d)}var Yf=i(`error`,(e,t)=>{let n=typeof t==`string`?t:`error`;throw typeof e==`string`?new S(`Runtime`,e,void 0,void 0,n):new S(`Runtime`,`expected a string, received ${M.render(e)}`,void 0,void 0,n)});function Xf(e,t){let n=e;for(let e=0;e<t&&n!==null;e++)n=n.tail;return n}function Zf(e,t){let n=Xf(e,t);return n===null?void 0:n.head}function Qf(e,t){return Xf(e,t)}function $f(e,t,n){let r=Xf(e,t);if(r===null)return;let i=n+t;for(;r!==null;)i+=1,r=r.tail;throw new S(`Runtime`,w(`at most`,n+t,i))}function ep(e){return e===void 0}function tp(e){return ie(`predicate`,i(`${e}?`,t=>x(t,e)))}function np(e,t){return ie(`constructor`,i(e,(...n)=>{if(n.length!==t.length)throw new S(`Runtime`,`Constructor ${e} expects ${t.length} ${le(t.length)}, received ${n.length}`,void 0,void 0,e);return on(e,t,n)}))}function rp(e,t){let n=`${e}-${t}`;return ie(`accessor`,i(n,r=>{if(x(r,e)){if(!(t in r))throw new S(`Runtime`,`Accessor expects field ${t} but it is not present in the given struct value`,void 0,void 0,n);return r[t]}throw new S(`Runtime`,`Accessor function expects a ${e}, received ${M.render(r)}`,void 0,void 0,n)}))}function ip(e,t,n){throw new S(`Runtime`,`${t}, received ${M.render(e)}`,void 0,void 0,n)}function ap(e,t,n,r,i){let a=n+D(e).length-D(t).length;return ip(t.head,`${r} as the ${hi(a)} argument`,i)}function op(e){return e===null}function sp(e,t,n){return z(t)?n===void 0?{...t,contractTarget:e}:{...t,contractTarget:e,contract:n}:t}function cp(e){return!0}function lp(...e){return e}function up(...e){return en(e)}var dp=t({scene_frozenCopy:()=>hp,scene_pixelsQ:()=>mp,scene_placementQ:()=>pp,scene_sceneGetPixel:()=>_p,scene_sceneQ:()=>fp,scene_sceneToPixels:()=>gp});function fp(e){return kt(e)}function pp(e){return Oi(e)}function mp(e){return vi(e)&&e.every(cn)}function hp(e){let t=e.slice();return Object.freeze(t),t}function gp(e){return xn(e)}function _p(e,t,n){return Vi(e,t,n)}sn.registerCustomRenderer(Mr,$r),sn.registerCustomRenderer(di,$r);function vp(e){let t=e.data.length;return`[sample: ${t} ${t===1?`value`:`values`}]`}sn.registerCustomRenderer(Xe,vp),M.registerCustomRenderer(Xe,vp);var{prelude_charCompareFns:yp,prelude_charPredicateFns:bp,prelude_stringCompareFns:xp,...Sp}=jn,Cp=new Map([...Object.entries(f),...Object.entries(Sd),...Object.entries(Cd),...Object.entries(jd),...Object.entries(Vd),...Object.entries(Hd),...Object.entries(ai),...Object.entries(Sp),...Object.entries(yp),...Object.entries(bp),...Object.entries(xp),...Object.entries(qd),...Object.entries(df),...Object.entries(pf),...Object.entries(qf),...Object.entries(dp),...Object.entries(ir)]);function wp(e){if(!Cp.has(e))throw new S(`Runtime`,`Attempted to look up "${e}" but it is not bound!`);return Cp.get(e)}var Tp=i(`js-var`,e=>wp(e));function Ep(e){let t=[],n=[];for(let r of e){let e=n.at(-1);e!==void 0&&r.range.begin.line===e.range.begin.line+1?n.push(r):(n.length>0&&t.push(n),n=[r])}return n.length>0&&t.push(n),t}function Dp(e,t){let n=new Set(t.filter(e=>e.tag===`define`||e.tag===`defexport`||e.tag===`struct`).map(e=>e.range.begin.line)),r=new Set;for(let e of t)for(let t=e.range.begin.line;t<=e.range.end.line;t++)r.add(t);let i=as(e).filter(e=>!r.has(e.range.begin.line));for(let e of Ep(i))if(!n.has(e[e.length-1].range.begin.line+1)&&ac(e).length>0)return e}function Op(e){let t=ac(e);if(t.length===0)return;let n=t.map(e=>e.line).join(` `).trim();return n.length===0?void 0:{description:n}}function kp(e,t){let n=Dp(e,t);return n===void 0?void 0:Op(n)}var Ap=[[`audio`,`;;; The Scamper audio processing library

;;; (sample? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is an audio sample.
(define-export sample? (js-var "audio_sampleQ"))

;;; (sample-node v) -> sample?
;;;  v : vector?
;;;   of numbers between -1.0 and 1.0
;;; Returns an audio sample generated from the provided example.
;;; @category audio, sound
(define-export sample-node (js-var "audio_sampleNode"))

;;; (context? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is an audio context.
(define-export context? (js-var "audio_contextQ"))

;;; (audio-context sampleRate) -> context?
;;;  sampleRate : integer?
;;;   positive
;;; Creates an audio context with the given sample rate.
;;; @category audio, sound
(define-export audio-context (js-var "audio_audioContext"))

;;; (audio-node? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is an audio node.
(define-export audio-node? (js-var "audio_audioNodeQ"))

;;; (pipeline? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is an audio pipeline.
(define-export pipeline? (js-var "audio_pipelineQ"))

;;; (audio-pipeline ctx pipeline & n1) -> pipeline?
;;;  ctx : context?
;;;  pipeline : (or/p audio-node? sample?)
;;;  n1 : (or/p audio-node? sample?)
;;; Creates an audio pipeline from the given audio nodes, connecting the nodes in sequence.
;;; The first argument is what the pipeline plays and may be a sample; the rest are what
;;; it plays through, and must be audio nodes. A sample is played at \`ctx\`'s sample rate,
;;; one frame per element, so the context decides its pitch and duration.
;;; @category audio, sound
(define-export audio-pipeline (js-var "audio_audioPipeline"))

;;; (oscillator-node ctx type freq) -> audio-node?
;;;  ctx : context?
;;;  type : string?
;;;  freq : number?
;;;   positive
;;; Creates an oscillator node with the given type and frequency.
;;; @category audio, sound
(define-export oscillator-node (js-var "audio_oscillatorNode"))

;;; (audio-file-node ctx path) -> audio-node?
;;;  ctx : context?
;;;  path : string?
;;; Creates an audio source node connected to the audio file at the given path.
;;; @category audio, sound
(define-export audio-file-node (js-var "audio_audioFileNode"))

;;; (delay-node ctx delay) -> audio-node?
;;;  ctx : context?
;;;  delay : number?
;;;   positive
;;; Creates a delay node with the given delay time.
;;; @category audio, sound
(define-export delay-node (js-var "audio_delayNode"))

;;; (play-sample sample) -> void?
;;;  sample : sample?
;;; Plays the given audio sample. Note that due to browser limitations, the call to this function must be guarded by user input, _e.g._, by invoking it with a button press.
;;; @category audio, sound
(define-export play-sample (js-var "audio_playSample"))
`],[`color`,`;;; Functions for making, converting, and changing colors. A color is a name, such as \`"red"\`, an \`rgb\` value, or an \`hsv\` value.

;;; (color? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a valid color: a string containing a named color, an \`rgb\` value, or an \`hsv\` value.
;;; @category color, hsv, image, predicates, rgb, typecheck, color-func, find-colors, all-color-names
(define-export color? (js-var "color_colorQ"))

;;; (rgb-component? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a number between 0 and 255.
;;; @category color, image, predicates, rgb, typecheck, rgb-func, color-func, rgb?, rgb-distance
(define-export rgb-component? (js-var "color_isRgbComponent"))

;;; (rgba-component? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is an integer between 0 and 255.
;;; @category color, image, predicates, rgb, typecheck, rgb-func, color-func, rgb-component?
(define-export rgba-component? (js-var "color_isRgbaComponent"))

;;; (rgb? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a rgb value.
;;; @category color, image, predicates, rgb, typecheck, rgb-func, color-func, rgb-component?, rgb-distance
(define-export rgb? (js-var "color_isRgb"))

;;; (rgb r g b & a) -> rgb?
;;;  r : rgb-component?
;;;  g : rgb-component?
;;;  b : rgb-component?
;;;  a : rgb-component?
;;;   optional
;;; Returns an rgb value with the specified components.
;;; @category color, image, rgb, color-func, rgb?, rgb-component?, rgb-distance
(define-export rgb (js-var "color_rgb"))

;;; (rgb-red rgb) -> rgb-component?
;;;  rgb : rgb?
;;; Returns the red component of the rgb value.
;;; @category color, image, rgb, rgb-blue, rgb-green
(define-export rgb-red (js-var "color_rgbRed"))

;;; (rgb-green rgb) -> rgb-component?
;;;  rgb : rgb?
;;; Returns the green component of the rgb value.
;;; @category color, image, rgb, rgb-blue, rgb-red
(define-export rgb-green (js-var "color_rgbGreen"))

;;; (rgb-blue rgb) -> rgb-component?
;;;  rgb : rgb?
;;; Returns the blue component of the rgb value.
;;; @category color, image, rgb, rgb-green, rgb-red
(define-export rgb-blue (js-var "color_rgbBlue"))

;;; (rgb-alpha rgb) -> rgb-component?
;;;  rgb : rgb?
;;; Returns the alpha component of the rgb value.
;;; @category color, image, rgb, rgb-hue, rgb-pseudo-complement, rgb-saturation, rgb-value
(define-export rgb-alpha (js-var "color_rgbAlpha"))

;;; (rgb-distance rgb1 rgb2) -> number?
;;;  rgb1 : rgb?
;;;  rgb2 : rgb?
;;; Returns the Euclidean distance between the two rgb values.
;;; @category color, image, rgb, rgb-func, color-func, rgb?, rgb-component?
(define-export rgb-distance (js-var "color_rgbDistance"))

;;; (color-name? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a string naming a color.
;;; @category color, image, predicates, typecheck, color-func, all-color-names, find-colors
(define-export color-name? (js-var "color_isColorName"))

;;; (all-color-names) -> list?
;;; Returns a list of all valid color names. The names and values are CSS's.
;;; You may write a gray either way -- "grey" and "gray" are the same color --
;;; and this list gives the "gray" spellings, which is what Scamper answers
;;; with. CSS's dark and light prefixes are not consistent, and the pair you
;;; are likely to meet is "darkgray", which is lighter than "gray" rather than
;;; darker. For a gray that is darker than "gray", use "dimgray".
;;; @category color, constants, image, color-func, color?, find-colors, color-name?
(define-export all-color-names (js-var "color_allColorNames"))

;;; (find-colors color-name) -> list?
;;;  color-name : string?
;;; Returns a list of all color names that contain \`color-name\`, case-insensitive.
;;; Searching for "grey" finds the grays, listed under their "gray" spellings.
;;; @category image, color-func, color?, all-color-names, color-name?
(define-export find-colors (js-var "color_findColors"))

;;; (rgb->string rgb) -> string?
;;;  rgb : rgb?
;;; Returns the rgb value written as Scheme code, e.g., "(rgb 255 128 0 255)". A shape takes the rgb value itself as its color, not this string.
;;; @category color, image, rgb, color-name->rgb, hsv->rgb, rgb->hsv, hsv->string
(define-export rgb->string (js-var "color_rgbToString"))

;;; (color->string v) -> string?
;;;  v : color?
;;; Returns \`v\` as an rgb value written as Scheme code, e.g., "(rgb 255 0 0 255)" for "red".
;;; @category color, image, color-func, rgb->string, color->rgb, color->hex
(define-export color->string (js-var "color_colorToString"))

;;; (component->hex c) -> string?
;;;  c : rgb-component?
;;; Returns \`c\` as two hex digits, e.g., "0a" for 10. A fraction is rounded first.
;;; @category color, image, rgb, hex->component, rgb->hex
(define-export component->hex (js-var "color_componentToHex"))

;;; (hex->component hex) -> rgb-component?
;;;  hex : string?
;;;   two hex digits
;;; Returns the component that \`hex\` stands for, e.g., 10 for "0a".
;;; @category color, image, rgb, component->hex, hex->rgb
(define-export hex->component (js-var "color_hexToComponent"))

;;; (rgb->hex rgb) -> string?
;;;  rgb : rgb?
;;; Returns the red, green and blue components of the rgb value as six hex digits, e.g., "ff8000". The alpha component is ignored.
;;; @category color, image, rgb, hex->rgb, color->hex, component->hex
(define-export rgb->hex (js-var "color_rgbToHex"))

;;; (color->hex v) -> string?
;;;  v : color?
;;; Returns the red, green and blue components of \`v\` as six hex digits, e.g., "ff0000" for "red". The alpha component is ignored.
;;; @category color, image, color-func, rgb->hex, hex->rgb, color->string
(define-export color->hex (js-var "color_colorToHex"))

;;; (hex->rgb hex) -> rgb?
;;;  hex : string?
;;;   six hex digits, without a # in front
;;; Returns the rgb value that \`hex\` stands for, e.g., \`(rgb 255 128 0)\` for "ff8000".
;;; @category color, image, rgb, rgb->hex, color->hex, hex->component
(define-export hex->rgb (js-var "color_hexToRgb"))

;;; (hsv? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a hsv value.
;;; @category color, image, hsv, predicates, typecheck, hsv-func
(define-export hsv? (js-var "color_isHsv"))

;;; (hsv h s v & a) -> hsv?
;;;  h : number?
;;;   0 <= h <= 360
;;;  s : number?
;;;   0 <= s <= 100
;;;  v : number?
;;;   0 <= v <= 100
;;;  a : number?
;;;   0 <= a <= 255
;;; Returns a hsv value with the specified components.
;;; @category color, hsv, image, hsv?
(define-export hsv (js-var "color_hsv"))

;;; (hsv-hue hsv) -> number?
;;;  hsv : hsv?
;;; Returns the hue component of the hsv value.
;;; @category color, hsv, image, hsv-alpha, hsv-complement, hsv-saturation, hsv-value
(define-export hsv-hue (js-var "color_hsvHue"))

;;; (hsv-saturation hsv) -> number?
;;;  hsv : hsv?
;;; Returns the saturation component of the hsv value.
;;; @category color, hsv, image, hsv-alpha, hsv-hue, hsv-complement, hsv-value
(define-export hsv-saturation (js-var "color_hsvSaturation"))

;;; (hsv-value hsv) -> number?
;;;  hsv : hsv?
;;; Returns the value component of the hsv value.
;;; @category color, hsv, image, hsv-alpha, hsv-hue, hsv-complement, hsv-saturation
(define-export hsv-value (js-var "color_hsvValue"))

;;; (hsv-alpha hsv) -> number?
;;;  hsv : hsv?
;;; Returns the alpha component of the hsv value.
;;; @category color, hsv, image, hsv-hue, hsv-complement, hsv-saturation, hsv-value
(define-export hsv-alpha (js-var "color_hsvAlpha"))

;;; (hsv-complement hsv) -> hsv?
;;;  hsv : hsv?
;;; Returns the complement of the hsv value.
;;; @category color, hsv, image, hsv-alpha, hsv-hue, hsv-saturation, hsv-value
(define-export hsv-complement (js-var "color_hsvComplement"))

;;; (rgb-hue rgb) -> number?
;;;  rgb : rgb?
;;; Returns the hue component of the rgb value. A gray has no hue, so its result is 0.
;;; @category color, hsv, image, rgb, rgb-alpha, rgb-pseudo-complement, rgb-saturation, rgb-value
(define-export rgb-hue (js-var "color_rgbHue"))

;;; (rgb-saturation rgb) -> number?
;;;  rgb : rgb?
;;; Returns the saturation component of the rgb value.
;;; @category color, hsv, image, rgb, rgb-alpha, rgb-hue, rgb-pseudo-complement, rgb-value
(define-export rgb-saturation (js-var "color_rgbSaturation"))

;;; (rgb-value rgb) -> number?
;;;  rgb : rgb?
;;; Returns the value component of the rgb value.
;;; @category color, hsv, image, rgb, rgb-alpha, rgb-hue, rgb-pseudo-complement, rgb-saturation
(define-export rgb-value (js-var "color_rgbValue"))

;;; (rgb->hsv rgb) -> hsv?
;;;  rgb : rgb?
;;; Converts the rgb value to an hsv value.
;;; @category color, hsv, image, rgb, color-name->rgb, hsv->rgb, rgb->string
(define-export rgb->hsv (js-var "color_rgbToHsv"))

;;; (hsv->string hsv) -> string?
;;;  hsv : hsv?
;;; Returns the hsv value written as Scheme code, e.g., "(hsv 30 100 100 255)".
;;; @category color, hsv, image, rgb->hsv, hcv->rgb
(define-export hsv->string (js-var "color_hsvToString"))

;;; (color-name->rgb color-name) -> rgb?
;;;  color-name : string?
;;; Returns the rgb value of the color name. See \`all-color-names\` for which
;;; names exist and which are not shaded the way you would guess.
;;; @category color, image, rgb, hsv->rgb, rgb->hsv, rgb->string, all-color-names
(define-export color-name->rgb (js-var "color_colorNameToRgb"))

;;; (color->rgb v) -> rgb?
;;;  v : color?
;;; Returns \`v\` as an rgb value, whatever form it was given in. When \`v\` is a
;;; color name, see \`all-color-names\` for which names exist.
;;; @category color, image, rgb, color-func, rgb->color-name, describe-color, all-color-names
(define-export color->rgb (js-var "color_colorToRgb"))

;;; (color->hsv v) -> hsv?
;;;  v : color?
;;; Returns \`v\` as an hsv value, whatever form it was given in.
;;; @category color, hsv, image, color-func, color->rgb, rgb->hsv, color-hue, color-saturation, color-value
(define-export color->hsv
  (lambda (v) (if (hsv? v) v (rgb->hsv (color->rgb v)))))

;;; (color->list v) -> list?
;;;  v : color?
;;; Returns a list of the red, green, blue, and alpha components of \`v\`.
;;; @category color, image, color-func, color->rgb, color-red, color-green, color-blue, color-alpha
(define-export color->list (js-var "color_colorToList"))

;;; (color-red v) -> rgb-component?
;;;  v : color?
;;; Returns the red component of \`v\`.
;;; @category color, image, color-func, color->rgb, color-green, color-blue, color-alpha
(define-export color-red (js-var "color_colorRed"))

;;; (color-green v) -> rgb-component?
;;;  v : color?
;;; Returns the green component of \`v\`.
;;; @category color, image, color-func, color->rgb, color-red, color-blue, color-alpha
(define-export color-green (js-var "color_colorGreen"))

;;; (color-blue v) -> rgb-component?
;;;  v : color?
;;; Returns the blue component of \`v\`.
;;; @category color, image, color-func, color->rgb, color-red, color-green, color-alpha
(define-export color-blue (js-var "color_colorBlue"))

;;; (color-alpha v) -> rgb-component?
;;;  v : color?
;;; Returns the alpha component of \`v\`.
;;; @category color, image, color-func, color->rgb, color-red, color-green, color-blue
(define-export color-alpha (js-var "color_colorAlpha"))

;;; (color-hue v) -> number?
;;;  v : color?
;;; Returns the hue component of \`v\`. A gray that is not an \`hsv\` value has no hue, so its result is 0.
;;; @category color, hsv, image, color-func, color->hsv, color-saturation, color-value
(define-export color-hue
  (lambda (v) (if (hsv? v) (hsv-hue v) (rgb-hue (color->rgb v)))))

;;; (color-saturation v) -> number?
;;;  v : color?
;;; Returns the saturation component of \`v\`.
;;; @category color, hsv, image, color-func, color->hsv, color-hue, color-value
(define-export color-saturation
  (lambda (v) (if (hsv? v) (hsv-saturation v) (rgb-saturation (color->rgb v)))))

;;; (color-value v) -> number?
;;;  v : color?
;;; Returns the value component of \`v\`.
;;; @category color, hsv, image, color-func, color->hsv, color-hue, color-saturation
(define-export color-value
  (lambda (v) (if (hsv? v) (hsv-value v) (rgb-value (color->rgb v)))))

;;; (color-complement v) -> color?
;;;  v : color?
;;; Returns the complement of \`v\`: the color with the opposite hue. The complement of an hsv value is an hsv value, and that of any other color is an rgb value.
;;; @category color, hsv, image, color-func, hsv-complement, rgb-complement
(define-export color-complement
  (lambda (v) (if (hsv? v) (hsv-complement v) (rgb-complement (color->rgb v)))))

;;; (color-equal? v1 v2) -> boolean?
;;;  v1 : color?
;;;  v2 : color?
;;; Returns \`#t\` if and only if \`v1\` and \`v2\` are the same color, alpha component included, whatever form each was given in. So "red" equals \`(rgb 255 0 0)\`.
;;; @category color, image, predicates, color-func, color->rgb, equal?
(define-export color-equal? (js-var "color_colorEqualQ"))

;;; transparent: rgb?
;;; The color that shows nothing: black with an alpha component of 0.
;;; @category color, image, constants, rgb, rgb-alpha
(define-export transparent (js-var "color_transparentConst"))

;;; (rgb->color-name rgb) -> string?
;;;  rgb : rgb?
;;; Returns the name of the color closest to \`rgb\`. The alpha component is ignored, so only the hue is matched.
;;; @category color, image, rgb, color-func, color->color-name, describe-color
(define-export rgb->color-name (js-var "color_rgbToColorName"))

;;; (color->color-name v) -> string?
;;;  v : color?
;;; Returns the name of the color closest to \`v\`, or \`v\` itself when it already names one.
;;; @category color, image, color-func, rgb->color-name, describe-color
(define-export color->color-name (js-var "color_colorToColorName"))

;;; (describe-color v) -> string?
;;;  v : color?
;;; Returns \`v\` in words, e.g. "red", "semi-transparent blue", or "approximately red" when no name matches exactly. This is how a color reads in the description an image generates for itself.
;;; @category color, image, color-func, color->color-name, drawing-description
(define-export describe-color (js-var "color_describeColor"))

;;; (hsv->rgb hsv) -> rgb?
;;;  hsv : hsv?
;;; Converts the hsv value to an rgb value.
;;; @category color, hsv, image, rgb, color-name->rgb, rgb->hsv, rgb->string, hsv->string
(define-export hsv->rgb (js-var "color_hsvToRgb"))

;;; (rgb-darker rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a darker version of the rgb value.
;;; @category color, image, rgb, rgb-lighter
(define-export rgb-darker (js-var "color_rgbDarker"))

;;; (rgb-lighter rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a lighter version of the rgb value.
;;; @category color, image, rgb, rgb-lighter
(define-export rgb-lighter (js-var "color_rgbLighter"))

;;; (rgb-redder rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a redder version of the rgb value.
;;; @category color, image, rgb, rgb-bluer, rgb-greener
(define-export rgb-redder (js-var "color_rgbRedder"))

;;; (rgb-bluer rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a bluer version of the rgb value.
;;; @category color, image, rgb, rgb-greener, rgb-redder
(define-export rgb-bluer (js-var "color_rgbBluer"))

;;; (rgb-greener rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a greener version of the rgb value.
;;; @category color, image, rgb, rgb-bluer, rgb-redder
(define-export rgb-greener (js-var "color_rgbGreener"))

;;; (rgb-complement rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns the complement of the rgb value: the color with the opposite hue.
;;; @category color, image, rgb, hsv-complement, rgb-pseudo-complement
(define-export rgb-complement (js-var "color_rgbComplement"))

;;; (rgb-pseudo-complement rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a pseudo-complement of the rgb value.
;;; @category color, image, rgb, rgb-greyscale, rgb-phaseshift, rgb-rotate-components
(define-export rgb-pseudo-complement (js-var "color_rgbPseudoComplement"))

;;; (rgb-greyscale rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a greyscale version of the rgb value.
;;; @category color, image, rgb, rgb-phaseshift, rgb-rotate-components
(define-export rgb-greyscale (js-var "color_rgbGreyscale"))

;;; (rgb-phaseshift rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a phaseshifted version of the rgb value.
;;; @category color, image, rgb, rgb-greyscale, rgb-rotate-components
(define-export rgb-phaseshift (js-var "color_rgbPhaseshift"))

;;; (rgb-rotate-components rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a rotated version of the rgb value.
;;; @category color, image, rgb, rgb-greyscale, rgb-phaseshift
(define-export rgb-rotate-components (js-var "color_rgbRotateComponents"))

;;; (rgb-thin rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a thinner version of the rgb value.
;;; @category color, image, rgb, rgb-thicken
(define-export rgb-thin (js-var "color_rgbThin"))

;;; (rgb-thicken rgb) -> rgb?
;;;  rgb : rgb?
;;; Returns a thicker version of the rgb value.
;;; @category color, image, rgb, rgb-thin
(define-export rgb-thicken (js-var "color_rgbThicken"))

;;; (rgb-add rgb1 rgb2) -> rgb?
;;;  rgb1 : rgb?
;;;  rgb2 : rgb?
;;; Returns the sum of the two rgb values.
;;; @category color, image, rgb, rgb-subtract, rgb-average
(define-export rgb-add (js-var "color_rgbAdd"))

;;; (rgb-subtract rgb1 rgb2) -> rgb?
;;;  rgb1 : rgb?
;;;  rgb2 : rgb?
;;; Returns the difference of the two rgb values.
;;; @category color, image, rgb, rgb-add, rgb-average
(define-export rgb-subtract (js-var "color_rgbSubtract"))

;;; (rgb-average rgb1 rgb2) -> rgb?
;;;  rgb1 : rgb?
;;;  rgb2 : rgb?
;;; Returns the average of the two rgb values.
;;; @category color, image, rgb, rgb-add, rgb-subtract
(define-export rgb-average (js-var "color_rgbAverage"))
`],[`data`,`;;; Data processing and visualization functionality

;;; (parse-csv data) -> list?
;;;  data : string?
;;; Parses \`data\` as a CSV-formatted string and returns a list of rows where each row is a list of fields as strings.
;;; @category data, parse
(define-export parse-csv (js-var "data_parseCsv"))

;;; (string->chars s) -> list?
;;;  s : string?
;;; Converts the string \`s\` into a list of char values.
;;; @category data, string->lines, string->words, tally-all
(define-export string->chars (js-var "data_stringToChars"))

;;; (string->lines s) -> list?
;;;  s : string?
;;; Splits the string \`s\` into a list of strings, where each string is a line of text.
;;; @category data, string->chars, string->words, tally-all
(define-export string->lines (js-var "data_stringToLines"))

;;; (tally-all lst) -> list?
;;;  lst : list?
;;; Takes a list \`lst\` and returns a list of pairs where each pair consists of an element from \`lst\` and the number of times that element appears in \`lst\`.
;;; @category data, string->chars, string->lines, tally, tally-value
(define-export tally-all (js-var "data_tallyAll"))

;;; (dataset? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if \`v\` is a dataset, \`#f\` otherwise.
;;; @category data, create, plot?
(define-export dataset? (js-var "data_datasetQ"))

;;; (plot? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if \`v\` is a plot, \`#f\` otherwise.
;;; @category data, create, plot, dataset?
(define-export plot? (js-var "data_plotQ"))

;;; (with-plot-options options plot) -> plot?
;;;  options : list?
;;;   of key-value pairs
;;;  plot : plot?
;;; Takes an association list of options and a plot, and returns a new plot with the specified options applied. Valid options include: - 'x-min': sets the minimum x-axis value - 'x-max': sets the maximum x-axis value - 'y-min': sets the minimum y-axis value - 'y-max': sets the maximum y-axis value - 'x-label': sets the label for the x-axis - 'y-label': sets the label for the y-axis
;;; @category data, create, plot, with-dataset-options
(define-export with-plot-options (js-var "data_withPlotOptions"))

;;; (with-dataset-options options dataset) -> dataset?
;;;  options : list?
;;;   of key-value pairs
;;;  dataset : dataset?
;;; Takes an association list of options and a dataset, and returns a new dataset with the specified options applied. Valid options include: - 'background-color': sets the background color of the dataset - 'border-color': sets the border color of the dataset. A color is a color name, a color made by \`rgb\` or \`hsv\`, or a CSS color. A list of colors gives one to each bar or slice.
;;; @category data, create, with-plot-options
(define-export with-dataset-options (js-var "data_withDatasetOptions"))

;;; (plot-linear & datasets) -> plot?
;;;  datasets : dataset?
;;; Creates a linear plot from the provided list of datasets. Valid datasets for this plot include line, bar, scatter, and bubble datasets.
;;; @category data, create, plot, plot-category, plot-radial
(define-export plot-linear (js-var "data_plotLinear"))

;;; (plot-category labels & datasets) -> plot?
;;;  labels : (list-of string?)
;;;  datasets : dataset?
;;; Creates a categorical plot from the provided list of labels and datasets. It is assumed that the dataset provides a value for each label. Valid datasets for this plot include line and bar datasets.
;;; @category data, create, plot, plot-linear, plot-radial
(define-export plot-category (js-var "data_plotCategory"))

;;; (plot-radial labels & datasets) -> plot?
;;;  labels : (list-of string?)
;;;  datasets : dataset?
;;; Creates a radial plot from the provided list of labels and datasets. It is assumed that the dataset provides a value for each label. Valid datasets for this plot include line and bar datasets.
;;; @category data, create, plot, plot-category, plot-linear
(define-export plot-radial (js-var "data_plotRadial"))

;;; (dataset-line title data) -> dataset?
;;;  title : string?
;;;  data : (list-of (or/p number? pair?))
;;; Creates a line dataset with the given \`title\` and \`data\` points. If the dataset is used in a numeric (e.g., linear) plot, the data points must be a list of pairs of numbers. If the dataset is used in a categorical plot, the data points must be a list of numbers.
;;; @category data, create, dataset-bar, dataset-bubble, dataset-pie, dataset-polar, dataset-radar, dataset-scatter
(define-export dataset-line (js-var "data_datasetLine"))

;;; (dataset-bar title data) -> dataset?
;;;  title : string?
;;;  data : (list-of number?)
;;; Creates a bar dataset with the given \`title\` and \`data\` points.
;;; @category data, create, dataset-bubble, dataset-line, dataset-pie, dataset-polar, dataset-radar, dataset-scatter
(define-export dataset-bar (js-var "data_datasetBar"))

;;; (dataset-scatter title data) -> dataset?
;;;  title : string?
;;;  data : (list-of pair?)
;;; Creates a scatter dataset with the given \`title\` and \`data\` points, each a pair of an x- and a y-coordinate.
;;; @category data, create, dataset-bar, dataset-bubble, dataset-line, dataset-pie, dataset-polar, dataset-radar
(define-export dataset-scatter (js-var "data_datasetScatter"))

;;; (dataset-bubble title data) -> dataset?
;;;  title : string?
;;;  data : (list-of list?)
;;; Creates a bubble dataset with the given \`title\` and \`data\` points. The three numbers of each data point represent x-coordinate, y-coordinate, and radius of each point.
;;; @category data, create, dataset-bar, dataset-line, dataset-pie, dataset-polar, dataset-radar, dataset-scatter
(define-export dataset-bubble (js-var "data_datasetBubble"))

;;; (dataset-pie title data) -> dataset?
;;;  title : string?
;;;  data : (list-of number?)
;;; Creates a pie dataset with the given \`title\` and \`data\` points.
;;; @category data, create, dataset-bar, dataset-bubble, dataset-line, dataset-polar, dataset-radar, dataset-scatter
(define-export dataset-pie (js-var "data_datasetPie"))

;;; (dataset-polar title data) -> dataset?
;;;  title : string?
;;;  data : (list-of number?)
;;; Creates a polar dataset with the given \`title\` and \`data\` points.
;;; @category data, create, dataset-bar, dataset-bubble, dataset-line, dataset-pie, dataset-radar, dataset-scatter
(define-export dataset-polar (js-var "data_datasetPolar"))

;;; (dataset-radar title data) -> dataset?
;;;  title : string?
;;;  data : (list-of number?)
;;; Creates a radar dataset with the given \`title\` and \`data\` points.
;;; @category data, create, dataset-bar, dataset-bubble, dataset-line, dataset-pie, dataset-polar, dataset-scatter
(define-export dataset-radar (js-var "data_datasetRadar"))
`],[`drawing`,`;;; Functions for making drawings: shapes and text, and the ways of combining them.

;; N.B., private, since the \`color\` library is where a program finds it: this
;; module's own contracts name it, and a contract predicate must resolve in the
;; module that uses it.
(define color? (js-var "color_colorQ"))

;;; (font? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a font.
;;; @category image, typecheck, font, text
(define-export font? (js-var "font_fontQ"))

;;; (font face [system-face] [bold?] [italic?]) -> font?
;;;  face : string?
;;;   a valid font name
;;;  system-face : string?
;;;   a generic font family name; defaults to "sans-serif"
;;;  bold? : boolean?
;;;   defaults to #f
;;;  italic? : boolean?
;;;   defaults to #f
;;; Returns a new font value with the given arguments. The \`system-face\` name is drawn from one of the possible system font families, a list can be found on [MDN (font-family)](https://developer.mozilla.org/en-US/docs/Web/CSS/font-family#syntax)
;;; @category image, font?, text
(define-export font (js-var "font_font"))

;;; (drawing? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a drawing: the kind of value the shape constructors build. A scene is not a drawing, and neither is a loaded image file, which is a scene.
;;; @category image, predicates, typecheck, shapes, scene?
(define-export drawing? (js-var "drawing_drawingQ"))

;;; (fill-mode? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a fill mode: the string \`"solid"\` or \`"outline"\`.
;;; @category image, shapes, typecheck, predicates, ellipse, rectangle
(define-export fill-mode? (js-var "drawing_fillModeQ"))

;;; (ellipse width height fill color [line-width] [description]) -> drawing?
;;;  width : integer?
;;;  height : integer?
;;;  fill : fill-mode?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a new drawing containing an ellipse with dimensions \`width × height\`. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, solid-ellipse, outlined-ellipse
(define-export ellipse (js-var "drawing_ellipse"))

;;; (circle diameter fill color [line-width] [description]) -> drawing?
;;;  diameter : number?
;;;  fill : fill-mode?
;;;   either "solid" or "outline"
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of a circle \`diameter\` wide and \`diameter\` tall, the same size as \`(square diameter fill color)\`. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, solid-circle, outlined-circle
(define-export circle (js-var "drawing_circle"))

;;; (rectangle width height fill color [line-width] [description]) -> drawing?
;;;  width : number?
;;;  height : number?
;;;  fill : fill-mode?
;;;   either "solid" or "outline"
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of a rectangle with dimensions \`width × height\`. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, solid-rectangle, outlined-rectangle
(define-export rectangle (js-var "drawing_rectangle"))

;;; (square width fill color [line-width] [description]) -> drawing?
;;;  width : number?
;;;  fill : fill-mode?
;;;   either "solid" or "outline"
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of a square with length \`width\`. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, solid-square, outlined-square
(define-export square (js-var "drawing_square"))

;;; (triangle length fill color [line-width] [description]) -> drawing?
;;;  length : number?
;;;  fill : fill-mode?
;;;   either "solid" or "outline"
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of a equilateral triangle with length \`length\`. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, solid-triangle, outlined-triangle
(define-export triangle (js-var "drawing_triangle"))

;;; (isosceles-triangle width height fill color [line-width] [description]) -> drawing?
;;;  width : number?
;;;  height : number?
;;;  fill : fill-mode?
;;;   either "solid" or "outline"
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of a isosceles triangle with base \`width\` and height \`height\`. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, solid-isosceles-triangle, outlined-isosceles-triangle
(define-export isosceles-triangle (js-var "drawing_isoscelesTriangle"))

;;; (path width height points fill color [line-width] [description]) -> drawing?
;;;  width : number?
;;;  height : number?
;;;  points : list?
;;;   a list of points, pairs of numbers
;;;  fill : fill-mode?
;;;   either "solid" or "outline"
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing with dimensions \`width × height\` formed by connecting the points in \`points\` with straight lines. The points are specified as a \`pair\` of coordinates. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, path, with-dash
(define-export path (js-var "drawing_path"))

;;; (beside & d1) -> drawing?
;;;  d1 : drawing?
;;; Creates a new drawing formed by places the drawing \`d1\`, \`d2\`, ..., beside each other (horizontally).
;;; @category composition/placement, image, beside/align, above, above/align, overlay, overlay/align, overlay/offset, rotate
(define-export beside (js-var "drawing_beside"))

;;; (beside/align align & d1) -> drawing?
;;;  align : string?
;;;   either "top", "center", or "bottom"
;;;  d1 : drawing?
;;; Creates a new drawing formed by places the drawing \`d1\`, \`d2\`, ..., beside each other on the x-axis, aligning them along the y-axis according to \`align\`.
;;; @category composition/placement, image, beside, above, above/align, overlay, overlay/align, overlay/offset, rotate
(define-export beside/align (js-var "drawing_besideAlign"))

;;; (above & d1) -> drawing?
;;;  d1 : drawing?
;;; Creates a new drawing formed by places the drawing \`d1\`, \`d2\`, ..., above each other (vertically in descending order).
;;; @category composition/placement, image, beside, beside/align, above/align, overlay, overlay/align, overlay/offset, rotate
(define-export above (js-var "drawing_above"))

;;; (above/align align & d1) -> drawing?
;;;  align : string?
;;;   either "left", "middle", or "right"
;;;  d1 : drawing?
;;; Creates a new drawing formed by places the drawing \`d1\`, \`d2\`, ..., above each other on the y-axis, aligning them along the x-axis according to \`align\`.
;;; @category composition/placement, image, beside, beside/align, above, overlay, overlay/align, overlay/offset, rotate
(define-export above/align (js-var "drawing_aboveAlign"))

;;; (overlay & d1) -> drawing?
;;;  d1 : drawing?
;;; Creates a new drawing formed by places the drawing \`d1\`, \`d2\`, ..., on top of each other. (\`d1\` is the topmost drawing).
;;; @category composition/placement, image, beside, beside/align, above, above/align, overlay/align, overlay/offset, rotate
(define-export overlay (js-var "drawing_overlay"))

;;; (overlay/align xAlign yAlign & d1) -> drawing?
;;;  xAlign : string?
;;;   either "left", "middle", or "right"
;;;  yAlign : string?
;;;   either "top", "center", or "bottom"
;;;  d1 : drawing?
;;; Creates a new drawing formed by places the drawing \`d1\`, \`d2\`, ..., on top of each other, aligning them according to \`xAlign\` and \`yAlign\`.
;;; @category composition/placement, image, beside, beside/align, above, above/align, overlay, overlay/offset, rotate
(define-export overlay/align (js-var "drawing_overlayAlign"))

;;; (overlay/offset dx dy d1 d2) -> drawing?
;;;  dx : number?
;;;  dy : number?
;;;  d1 : drawing?
;;;  d2 : drawing?
;;; Creates a new drawing formed by places the drawing \`d1\` on top of \`d2\`, offset by \`(dx, dy)\`.
;;; @category composition/placement, image, beside, beside/align, above, above/align, overlay, overlay/align, rotate
(define-export overlay/offset (js-var "drawing_overlayOffset"))

;;; (rotate angle d) -> drawing?
;;;  angle : number?
;;;   in degrees
;;;  d : drawing?
;;; Returns a new drawing formed by rotating drawing \`d\` by \`angle\` degrees. Its bounding box is just big enough to hold the rotated shapes, except that a \`path\` or \`text\` counts as filling the whole of its own box.
;;; @category image, beside, beside/align, above, above/align, overlay, overlay/align, overlay/offset
(define-export rotate (js-var "drawing_rotate"))

;;; (with-dash dash-spec d) -> drawing?
;;;  dash-spec : list?
;;;   a list of numbers
;;;  d : drawing?
;;; Returns a new drawing formed by drawing \`d\` but with lines drawn according to \`dash-spec\`. \`dash-spec\` is a list of numbers where each successive pair of numbers describe the length of a dash and the length of the subsequent gap.
;;; @category image, shapes, path-func
(define-export with-dash (js-var "drawing_withDash"))

;;; (text str size color [font]) -> drawing?
;;;  str : string?
;;;  size : number?
;;;   a valid font size (in px)
;;;  color : color?
;;;  font : font?
;;;   defaults to (font "Arial")
;;; Returns a new drawing formed by drawing \`str\` with the given arguments.
;;; @category image, font, font?
(define-export text (js-var "drawing_text"))

;;; (solid-square width color [description]) -> drawing?
;;;  width : number?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of a solid square with length \`width\`.
;;; @category image, shapes, square, outlined-square
(define-export solid-square (js-var "drawing_solidSquare"))

;;; (outlined-square width color [line-width] [description]) -> drawing?
;;;  width : number?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of an outline square with length \`width\`. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, square, solid-square
(define-export outlined-square (js-var "drawing_outlinedSquare"))

;;; (solid-rectangle width height color [description]) -> drawing?
;;;  width : number?
;;;  height : number?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of a solid rectangle with dimensions \`width × height\`.
;;; @category image, shapes, rectangle, outlined-rectangle
(define-export solid-rectangle (js-var "drawing_solidRectangle"))

;;; (outlined-rectangle width height color [line-width] [description]) -> drawing?
;;;  width : number?
;;;  height : number?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of an outlined rectangle with dimensions \`width × height\`. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, rectangle, solid-rectangle
(define-export outlined-rectangle (js-var "drawing_outlinedRectangle"))

;;; (solid-circle diameter color [description]) -> drawing?
;;;  diameter : number?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of a solid circle \`diameter\` wide and \`diameter\` tall, the same size as \`(solid-square diameter color)\`.
;;; @category image, shapes, circle, outlined-circle
(define-export solid-circle (js-var "drawing_solidCircle"))

;;; (outlined-circle diameter color [line-width] [description]) -> drawing?
;;;  diameter : number?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of an outlined circle of diameter \`diameter\`, drawn with a \`line-width\`-wide outline. The drawing is \`diameter\` + \`line-width\` across, since the outline is drawn centred on the circle.
;;; @category image, shapes, circle, solid-circle
(define-export outlined-circle (js-var "drawing_outlinedCircle"))

;;; (solid-ellipse width height color [description]) -> drawing?
;;;  width : integer?
;;;  height : integer?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a new drawing containing a solid ellipse with dimensions \`width × height\`.
;;; @category image, shapes, ellipse, outlined-ellipse
(define-export solid-ellipse (js-var "drawing_solidEllipse"))

;;; (outlined-ellipse width height color [line-width] [description]) -> drawing?
;;;  width : integer?
;;;  height : integer?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a new drawing containing an outlined ellipse with dimensions \`width × height\`. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, ellipse, solid-ellipse
(define-export outlined-ellipse (js-var "drawing_outlinedEllipse"))

;;; (solid-triangle length color [description]) -> drawing?
;;;  length : number?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of a solid equilateral triangle with length \`length\`.
;;; @category image, shapes, triangle, outlined-triangle
(define-export solid-triangle (js-var "drawing_solidTriangle"))

;;; (outlined-triangle length color [line-width] [description]) -> drawing?
;;;  length : number?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of an outlined equilateral triangle with length \`length\`. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, triangle, solid-triangle
(define-export outlined-triangle (js-var "drawing_outlinedTriangle"))

;;; (solid-isosceles-triangle width height color [description]) -> drawing?
;;;  width : number?
;;;  height : number?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of a solid isosceles triangle with base \`width\` and height \`height\`.
;;; @category image, shapes, isosceles-triangle, outlined-isosceles-triangle
(define-export solid-isosceles-triangle (js-var "drawing_solidIsoscelesTriangle"))

;;; (outlined-isosceles-triangle width height color [line-width] [description]) -> drawing?
;;;  width : number?
;;;  height : number?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of an outlined isosceles triangle with base \`width\` and height \`height\`. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, isosceles-triangle, solid-isosceles-triangle
(define-export outlined-isosceles-triangle (js-var "drawing_outlinedIsoscelesTriangle"))

;;; (polygon points fill color [line-width] [description]) -> drawing?
;;;  points : (list-of pair?)
;;;   a list of points, pairs of numbers
;;;  fill : fill-mode?
;;;   either "solid" or "outline"
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing of the polygon whose vertices are \`points\`. Unlike \`path\`, the drawing is sized to fit its own points, so they may be given in whatever coordinates suit. The edges of the polygon should not cross. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, solid-polygon, outlined-polygon, path
(define-export polygon (js-var "drawing_polygon"))

;;; (solid-polygon points color [description]) -> drawing?
;;;  points : (list-of pair?)
;;;   a list of points, pairs of numbers
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing of the solid polygon whose vertices are \`points\`.
;;; @category image, shapes, polygon, outlined-polygon
(define-export solid-polygon (js-var "drawing_solidPolygon"))

;;; (outlined-polygon points color [line-width] [description]) -> drawing?
;;;  points : (list-of pair?)
;;;   a list of points, pairs of numbers
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing of the outlined polygon whose vertices are \`points\`. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, polygon, solid-polygon
(define-export outlined-polygon (js-var "drawing_outlinedPolygon"))

;;; (diamond width height fill color [line-width] [description]) -> drawing?
;;;  width : number?
;;;  height : number?
;;;  fill : fill-mode?
;;;   either "solid" or "outline"
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of a diamond with dimensions \`width × height\`, i.e. the polygon whose vertices are the midpoints of that box's sides. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, solid-diamond, outlined-diamond
(define-export diamond (js-var "drawing_diamond"))

;;; (solid-diamond width height color [description]) -> drawing?
;;;  width : number?
;;;  height : number?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of a solid diamond with dimensions \`width × height\`.
;;; @category image, shapes, diamond, outlined-diamond
(define-export solid-diamond (js-var "drawing_solidDiamond"))

;;; (outlined-diamond width height color [line-width] [description]) -> drawing?
;;;  width : number?
;;;  height : number?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of an outlined diamond with dimensions \`width × height\`. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, diamond, solid-diamond
(define-export outlined-diamond (js-var "drawing_outlinedDiamond"))

;;; (wedge radius angle fill color [line-width] [description]) -> drawing?
;;;  radius : number?
;;;  angle : number?
;;;   how far the wedge sweeps, in degrees
;;;  fill : fill-mode?
;;;   either "solid" or "outline"
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of a wedge: the slice of a circle of radius \`radius\` that sweeps \`angle\` degrees counterclockwise from due east. The size of \`angle\` is what counts, and anything past 360 draws the whole circle. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, solid-wedge, outlined-wedge
(define-export wedge (js-var "drawing_wedge"))

;;; (solid-wedge radius angle color [description]) -> drawing?
;;;  radius : number?
;;;  angle : number?
;;;   how far the wedge sweeps, in degrees
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of a solid wedge of radius \`radius\` sweeping \`angle\` degrees.
;;; @category image, shapes, wedge, outlined-wedge
(define-export solid-wedge (js-var "drawing_solidWedge"))

;;; (outlined-wedge radius angle color [line-width] [description]) -> drawing?
;;;  radius : number?
;;;  angle : number?
;;;   how far the wedge sweeps, in degrees
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of an outlined wedge of radius \`radius\` sweeping \`angle\` degrees. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, wedge, solid-wedge
(define-export outlined-wedge (js-var "drawing_outlinedWedge"))

;;; (right-triangle width height fill color [line-width] [description]) -> drawing?
;;;  width : number?
;;;  height : number?
;;;  fill : fill-mode?
;;;   either "solid" or "outline"
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of a right triangle with dimensions \`width × height\`, with the right angle at the bottom-left. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, solid-right-triangle, outlined-right-triangle
(define-export right-triangle (js-var "drawing_rightTriangle"))

;;; (solid-right-triangle width height color [description]) -> drawing?
;;;  width : number?
;;;  height : number?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of a solid right triangle with dimensions \`width × height\`.
;;; @category image, shapes, right-triangle, outlined-right-triangle
(define-export solid-right-triangle (js-var "drawing_solidRightTriangle"))

;;; (outlined-right-triangle width height color [line-width] [description]) -> drawing?
;;;  width : number?
;;;  height : number?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of an outlined right triangle with dimensions \`width × height\`. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, right-triangle, solid-right-triangle
(define-export outlined-right-triangle (js-var "drawing_outlinedRightTriangle"))

;;; (equilateral-triangle edge fill color [line-width] [description]) -> drawing?
;;;  edge : number?
;;;  fill : fill-mode?
;;;   either "solid" or "outline"
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of an equilateral triangle whose sides are \`edge\` long. The same as \`(triangle edge fill color)\`. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, triangle, solid-equilateral-triangle, outlined-equilateral-triangle
(define-export equilateral-triangle (js-var "drawing_equilateralTriangle"))

;;; (solid-equilateral-triangle edge color [description]) -> drawing?
;;;  edge : number?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of a solid equilateral triangle whose sides are \`edge\` long. The same as \`(solid-triangle edge color)\`.
;;; @category image, shapes, equilateral-triangle, outlined-equilateral-triangle
(define-export solid-equilateral-triangle (js-var "drawing_solidEquilateralTriangle"))

;;; (outlined-equilateral-triangle edge color [line-width] [description]) -> drawing?
;;;  edge : number?
;;;  color : color?
;;;   either a color name, or a color made by rgb or hsv
;;;  line-width : number?
;;;   how wide the outline is drawn; defaults to 1
;;;  description : string?
;;;   what the image shows, for a screen reader; generated if omitted
;;; Returns a drawing consisting of an outlined equilateral triangle whose sides are \`edge\` long. An outlined shape is \`line-width\` wider and taller than the size it is given, since the outline is drawn centred on that size.
;;; @category image, shapes, equilateral-triangle, solid-equilateral-triangle
(define-export outlined-equilateral-triangle (js-var "drawing_outlinedEquilateralTriangle"))

;;; (ellipse? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is an ellipse.
;;; @category image, shapes, predicates, typecheck, circle?, ellipse-width, ellipse-height
(define-export ellipse? (js-var "drawing_ellipseQ"))

;;; (circle? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a circle, i.e. an ellipse that is as wide as it is tall. A circle need not have been made by \`circle\`: \`(circle? (solid-ellipse 20 20 "red"))\` is \`#t\`.
;;; @category image, shapes, predicates, typecheck, ellipse?, circle-diameter
(define-export circle? (js-var "drawing_circleQ"))

;;; (rectangle? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a rectangle.
;;; @category image, shapes, predicates, typecheck, square?, rectangle-width, rectangle-height
(define-export rectangle? (js-var "drawing_rectangleQ"))

;;; (square? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a square, i.e. a rectangle that is as wide as it is tall. A square need not have been made by \`square\`.
;;; @category image, shapes, predicates, typecheck, rectangle?, square-side
(define-export square? (js-var "drawing_squareQ"))

;;; (isosceles-triangle? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is an isosceles triangle.
;;; @category image, shapes, predicates, typecheck, equilateral-triangle?, isosceles-triangle-width
(define-export isosceles-triangle? (js-var "drawing_isoscelesTriangleQ"))

;;; (equilateral-triangle? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is an equilateral triangle, i.e. an isosceles triangle whose three sides are the same length. It need not have been made by \`equilateral-triangle\`.
;;; @category image, shapes, predicates, typecheck, isosceles-triangle?, equilateral-triangle-edge
(define-export equilateral-triangle? (js-var "drawing_equilateralTriangleQ"))

;;; (polygon? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a polygon. A drawing made by \`path\` is one too, since both are a shape given by its vertices.
;;; @category image, shapes, predicates, typecheck, polygon-points, diamond?, right-triangle?
(define-export polygon? (js-var "drawing_polygonQ"))

;;; (diamond? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a diamond, i.e. a polygon whose four vertices are the midpoints of the sides of its box.
;;; @category image, shapes, predicates, typecheck, polygon?, diamond-width, diamond-height
(define-export diamond? (js-var "drawing_diamondQ"))

;;; (right-triangle? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a right triangle, i.e. a polygon whose three vertices form a right angle at the bottom-left of its box.
;;; @category image, shapes, predicates, typecheck, polygon?, right-triangle-width, right-triangle-height
(define-export right-triangle? (js-var "drawing_rightTriangleQ"))

;;; (wedge? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a wedge.
;;; @category image, shapes, predicates, typecheck, wedge-radius, wedge-angle
(define-export wedge? (js-var "drawing_wedgeQ"))

;;; (solid? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a shape that is filled in. A composition such as \`beside\` is not a shape, so it is neither solid nor outlined.
;;; @category image, shapes, predicates, typecheck, outlined?, fill-mode?
(define-export solid? (js-var "drawing_solidQ"))

;;; (outlined? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a shape that is drawn as an outline. A composition such as \`beside\` is not a shape, so it is neither solid nor outlined.
;;; @category image, shapes, predicates, typecheck, solid?, fill-mode?
(define-export outlined? (js-var "drawing_outlinedQ"))

;;; (ellipse-width e) -> number?
;;;  e : ellipse?
;;; Returns the width \`e\` was given, which for an outlined ellipse is the width inside the outline.
;;; @category image, shapes, ellipse?, ellipse-height
(define-export ellipse-width (js-var "drawing_ellipseWidth"))

;;; (ellipse-height e) -> number?
;;;  e : ellipse?
;;; Returns the height \`e\` was given, which for an outlined ellipse is the height inside the outline.
;;; @category image, shapes, ellipse?, ellipse-width
(define-export ellipse-height (js-var "drawing_ellipseHeight"))

;;; (circle-diameter c) -> number?
;;;  c : circle?
;;; Returns the diameter \`c\` was given, which for an outlined circle is the diameter inside the outline.
;;; @category image, shapes, circle?, ellipse-width
(define-export circle-diameter (js-var "drawing_circleDiameter"))

;;; (rectangle-width r) -> number?
;;;  r : rectangle?
;;; Returns the width \`r\` was given, which for an outlined rectangle is the width inside the outline.
;;; @category image, shapes, rectangle?, rectangle-height
(define-export rectangle-width (js-var "drawing_rectangleWidth"))

;;; (rectangle-height r) -> number?
;;;  r : rectangle?
;;; Returns the height \`r\` was given, which for an outlined rectangle is the height inside the outline.
;;; @category image, shapes, rectangle?, rectangle-width
(define-export rectangle-height (js-var "drawing_rectangleHeight"))

;;; (square-side s) -> number?
;;;  s : square?
;;; Returns the side length \`s\` was given, which for an outlined square is the length inside the outline.
;;; @category image, shapes, square?, rectangle-width
(define-export square-side (js-var "drawing_squareSide"))

;;; (isosceles-triangle-width t) -> number?
;;;  t : isosceles-triangle?
;;; Returns the width \`t\` was given, which for an outlined triangle is the width inside the outline.
;;; @category image, shapes, isosceles-triangle?, isosceles-triangle-height
(define-export isosceles-triangle-width (js-var "drawing_isoscelesTriangleWidth"))

;;; (isosceles-triangle-height t) -> number?
;;;  t : isosceles-triangle?
;;; Returns the height \`t\` was given, which for an outlined triangle is the height inside the outline.
;;; @category image, shapes, isosceles-triangle?, isosceles-triangle-width
(define-export isosceles-triangle-height (js-var "drawing_isoscelesTriangleHeight"))

;;; (equilateral-triangle-edge t) -> number?
;;;  t : equilateral-triangle?
;;; Returns the length of \`t\`'s sides, which for an outlined triangle is the length inside the outline.
;;; @category image, shapes, equilateral-triangle?, isosceles-triangle-width
(define-export equilateral-triangle-edge (js-var "drawing_equilateralTriangleEdge"))

;;; (right-triangle-width t) -> number?
;;;  t : right-triangle?
;;; Returns the width \`t\` was given.
;;; @category image, shapes, right-triangle?, right-triangle-height
(define-export right-triangle-width (js-var "drawing_rightTriangleWidth"))

;;; (right-triangle-height t) -> number?
;;;  t : right-triangle?
;;; Returns the height \`t\` was given.
;;; @category image, shapes, right-triangle?, right-triangle-width
(define-export right-triangle-height (js-var "drawing_rightTriangleHeight"))

;;; (diamond-width d) -> number?
;;;  d : diamond?
;;; Returns the width \`d\` was given.
;;; @category image, shapes, diamond?, diamond-height
(define-export diamond-width (js-var "drawing_diamondWidth"))

;;; (diamond-height d) -> number?
;;;  d : diamond?
;;; Returns the height \`d\` was given.
;;; @category image, shapes, diamond?, diamond-width
(define-export diamond-height (js-var "drawing_diamondHeight"))

;;; (polygon-points p) -> list?
;;;  p : polygon?
;;; Returns the vertices of \`p\` as a list of pairs of numbers, measured from the top-left corner of \`p\` itself rather than in whatever coordinates the polygon was written in.
;;; @category image, shapes, polygon?, polygon
(define-export polygon-points (js-var "drawing_polygonPoints"))

;;; (wedge-radius w) -> number?
;;;  w : wedge?
;;; Returns the radius \`w\` was given.
;;; @category image, shapes, wedge?, wedge-angle
(define-export wedge-radius (js-var "drawing_wedgeRadius"))

;;; (wedge-angle w) -> number?
;;;  w : wedge?
;;; Returns the angle \`w\` sweeps, in degrees.
;;; @category image, shapes, wedge?, wedge-radius
(define-export wedge-angle (js-var "drawing_wedgeAngle"))

;;; (drawing-description drawing) -> string?
;;;  drawing : drawing?
;;; Returns the description of \`drawing\`: the one it was given, or one built from what it is made of. This is what a screen reader reads out when the drawing is displayed.
;;; @category image, redescribe, describe-color
(define-export drawing-description (js-var "drawing_drawingDescription"))

;;; (redescribe img description) -> drawing?
;;;  img : drawing?
;;;  description : string?
;;; Returns \`img\` with \`description\` as its description. Use this to describe a drawing built with \`beside\`, \`above\`, or \`overlay\`, which take no description of their own.
;;; @category image, drawing-description
(define-export redescribe (js-var "drawing_redescribe"))

;;; (drawing-width drawing) -> number?
;;;  drawing : drawing?
;;; Returns the width of the drawing.
;;; @category image, drawing-height
(define-export drawing-width (js-var "drawing_drawingWidth"))

;;; (drawing-height drawing) -> number?
;;;  drawing : drawing?
;;; Returns the height of the drawing.
;;; @category image, drawing-width
(define-export drawing-height (js-var "drawing_drawingHeight"))

;;; (drawing-color drawing) -> rgb?
;;;  drawing : drawing?
;;; Returns the color of the drawing. For a composite drawing, this is the average of its parts' colors.
;;; @category image, drawing-recolor
(define-export drawing-color (js-var "drawing_drawingColor"))

;;; (drawing-recolor drawing color) -> drawing?
;;;  drawing : drawing?
;;;  color : color?
;;; Returns a new drawing with the same dimensions as \`drawing\` but with the color \`color\`.
;;; @category image, drawing-color
(define-export drawing-recolor (js-var "drawing_drawingRecolor"))
`],[`file`,`;;; Functions for handling files. The name of a file starts from the folder that the program is in, as \`"data.csv"\` or, for one in a folder inside it, \`"data/scores.csv"\`. A program can only use files in its folder and the folders inside it.

;;; (file-exists? fname) -> boolean?
;;;  fname : string?
;;; Returns \`#t\` if there is a file named \`fname\` and \`#f\` otherwise. A folder is not a file.
;;; @category file, file->string, file->lines, string->file, lines->file
(define-export file-exists? (js-var "file_fileExistsQ"))

;;; (file->string fname) -> string?
;;;  fname : string?
;;; Reads the contents of the file named \`fname\` and returns it as a string. Raises an error if the file does not exist, so use \`file-exists?\` first if that is a possibility.
;;; @category file, file-exists?, file->lines, string->file, lines->file, with-file
(define-export file->string (js-var "file_fileToString"))

;;; (file->lines fname) -> list?
;;;  fname : string?
;;; Reads the contents of the file named \`fname\` and returns it as a list of strings, one per line. A trailing newline at the end of the file does not produce a final empty line. Raises an error if the file does not exist, so use \`file-exists?\` first if that is a possibility.
;;; @category file, file-exists?, file->string, lines->file, string->file, with-file
(define-export file->lines (js-var "file_fileToLines"))

;;; (string->file str fname) -> void?
;;;  str : string?
;;;  fname : string?
;;; Writes the string \`str\` to the file named \`fname\`, creating the file if it does not exist and replacing its contents if it does.
;;; @category file, lines->file, file->string, file->lines, file-exists?
(define-export string->file (js-var "file_stringToFile"))

;;; (lines->file lines fname) -> void?
;;;  lines : list?
;;;  fname : string?
;;; Writes \`lines\`, a list of strings, to the file named \`fname\`, one line each, creating the file if it does not exist and replacing its contents if it does. A non-empty list is written with a trailing newline, so that \`file->lines\` reads it back unchanged; the empty list writes an empty file. A string that itself contains a newline is written as-is, so it reads back as more than one line.
;;; @category file, string->file, file->lines, file->string, file-exists?
(define-export lines->file (js-var "file_linesToFile"))
`],[`gradescope`,`;;; The Gradescope autograder library

;;
;; A \`gradescope-test-suite-output\` prints as exactly the JSON blob Gradescope
;; reads from \`results/results.json\`, so an autograder is a Scamper program
;; whose last expression is a call to \`gradescope-test-suite\`. The harness that
;; runs one lives in \`gradescope/\` at the root of this repository.
;;
;; N.B., the two struct types are built from the runtime's struct primitives
;; rather than declared with \`struct\`, so that each of their functions carries
;; a docstring (and, from it, a contract) as the rest of the standard library
;; does. \`struct\` is sugar for exactly these calls -- see expansion.ts.

;;; (gradescope-test-result name status score max-score output) -> gradescope-test-result?
;;;  name : string?
;;;   the name Gradescope shows for the case
;;;  status : string?
;;;   "passed" or "failed"
;;;  score : number?
;;;  max-score : number?
;;;  output : any
;;;   the text shown under the case; a string is used as it is, and any other
;;;   value is rendered the way Scamper prints it
;;; Returns a single Gradescope test case. Build one directly for a case that
;;; is not simply one point -- a bonus mark, or work you scored by hand -- and
;;; hand it to \`gradescope-test-suite\` alongside your test results.
;;; @category testing
(define-export gradescope-test-result
  ((js-var "runtime_mkCtorFn")
    "gradescope-test-result"
    ((js-var "prelude_vector") "name" "status" "score" "max-score" "output")))

;;; (gradescope-test-result? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a Gradescope test case.
(define-export gradescope-test-result?
  ((js-var "runtime_mkPredFn") "gradescope-test-result"))

;;; (gradescope-test-result-name c) -> string?
;;;  c : gradescope-test-result?
;;; Returns the name Gradescope shows for the case \`c\`.
;;; @category testing
(define-export gradescope-test-result-name
  ((js-var "runtime_mkGetFn") "gradescope-test-result" "name"))

;;; (gradescope-test-result-status c) -> string?
;;;  c : gradescope-test-result?
;;; Returns the status of the case \`c\`, either "passed" or "failed".
;;; @category testing
(define-export gradescope-test-result-status
  ((js-var "runtime_mkGetFn") "gradescope-test-result" "status"))

;;; (gradescope-test-result-score c) -> number?
;;;  c : gradescope-test-result?
;;; Returns the points the case \`c\` awards.
;;; @category testing
(define-export gradescope-test-result-score
  ((js-var "runtime_mkGetFn") "gradescope-test-result" "score"))

;;; (gradescope-test-result-max-score c) -> number?
;;;  c : gradescope-test-result?
;;; Returns the points the case \`c\` is out of.
;;; @category testing
(define-export gradescope-test-result-max-score
  ((js-var "runtime_mkGetFn") "gradescope-test-result" "max-score"))

;;; (gradescope-test-result-output c) -> any
;;;  c : gradescope-test-result?
;;; Returns the value shown as the output of the case \`c\`.
;;; @category testing
(define-export gradescope-test-result-output
  ((js-var "runtime_mkGetFn") "gradescope-test-result" "output"))

;; N.B., the suite constructor is deliberately *not* exported.
;; \`gradescope-test-suite\` is the only way to build one, so every case a suite
;; holds has been checked to be one -- the renderer
;; (src/js/gradescope/renderers/json.ts) reads their fields without re-checking,
;; and a suite built by hand from the wrong values would otherwise print JSON
;; missing the fields Gradescope needs, which it accepts without complaint.
(define mk-suite-output
  ((js-var "runtime_mkCtorFn")
    "gradescope-test-suite-output"
    ((js-var "prelude_vector") "tests" "score")))

;;; (gradescope-test-suite-output? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is the results of a whole Gradescope test
;;; suite.
(define-export gradescope-test-suite-output?
  ((js-var "runtime_mkPredFn") "gradescope-test-suite-output"))

;;; (gradescope-test-suite-output-tests s) -> list?
;;;  s : gradescope-test-suite-output?
;;; Returns the list of \`gradescope-test-result?\` cases the suite \`s\` holds.
;;; @category testing
(define-export gradescope-test-suite-output-tests
  ((js-var "runtime_mkGetFn") "gradescope-test-suite-output" "tests"))

;;; (gradescope-test-suite-output-score s) -> any
;;;  s : gradescope-test-suite-output?
;;; Returns the score of the whole suite \`s\`, or \`#f\` if it has none of its
;;; own, in which case Gradescope adds up the scores of its cases.
;;; @category testing
(define-export gradescope-test-suite-output-score
  ((js-var "runtime_mkGetFn") "gradescope-test-suite-output" "score"))

;; A test result as the Gradescope test case it becomes: worth one point,
;; awarded only when it passed, with the result itself as the case's output so
;; the student reads the same message the IDE would have shown them. A case
;; built by hand is already in its final form and passes straight through.
(define test-result->case
  (lambda (r)
    (match r
      [(gradescope-test-result _ _ _ _ _) r]
      [(test-result-ok desc)
       (gradescope-test-result desc "passed" 1 1 r)]
      [(test-result-error-expected desc _ _)
       (gradescope-test-result desc "failed" 0 1 r)]
      [(test-result-error-exn desc _)
       (gradescope-test-result desc "failed" 0 1 r)]
      [(test-result-error-gen desc _)
       (gradescope-test-result desc "failed" 0 1 r)]
      [_ (error "gradescope-test-suite: expected a list of test results")])))

;; The points \`cases\` earned over the points they were out of: for ordinary
;; tests, the fraction that passed. Cases worth nothing altogether, as an empty
;; suite's are, score 0 rather than dividing by it.
(define fraction-earned
  (lambda (cases)
    (let ([earned (fold + 0 (map gradescope-test-result-score cases))]
          [possible (fold + 0 (map gradescope-test-result-max-score cases))])
      (if (zero? possible) 0 (/ earned possible)))))

;; The fraction earned, or \`cap\` if that is smaller. A cap that is not itself a
;; fraction is refused: 99, meant as a percentage, would never limit anything.
(define capped-score
  (lambda (cap cases)
    (if (<= 0 cap 1)
        (min cap (fraction-earned cases))
        (error "gradescope-test-suite: expected a cap from 0 to 1, ex. 0.99"))))

;;; (gradescope-test-suite tests [cap]) -> gradescope-test-suite-output?
;;;  tests : list?
;;;   a list of test-result? values, and any gradescope-test-result? cases
;;;   built by hand
;;;  cap : number?
;;;   the highest score to report, from 0 to 1, ex. 0.99; 1 for no limit
;;; Collects \`tests\` into the results Gradescope expects of an autograder: each
;;; test result is worth one point, awarded only if it passed, and carries its
;;; usual message as its output; a hand-built case is kept as it is. The result
;;; prints as the JSON blob to write to \`results/results.json\`.
;;;
;;; Gradescope adds up the points of the cases to score the submission. Given a
;;; \`cap\`, the score is instead the fraction of the points earned, a number
;;; from 0 to 1, or \`cap\` if that is smaller.
;;; @category testing
(define-export gradescope-test-suite
  (lambda (tests cap)
    (let ([cases (map test-result->case tests)])
      (mk-suite-output
        cases
        (if (void? cap) #f (capped-score cap cases))))))
`],[`html`,`;;; Functions for manipulating HTML DOM elements in Scamper

;;; (element? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is an HTML element.
;;; @category html, html?, on-keydown!
(define-export element? (js-var "html_isElement"))

;;; (text-area? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a text area.
;;; @category html, text-area, text-area-get
(define-export text-area? (js-var "html_textAreaQ"))

;;; (text-area id) -> text-area?
;;;  id : string?
;;; Creates a text area with the given id.
;;; @category html, text-area?, text-area-get
(define-export text-area (js-var "html_textArea"))

;;; (text-area-get text-area) -> string?
;;;  text-area : text-area?
;;; Returns the text in the given text area.
;;; @category html, text-area, text-area?
(define-export text-area-get (js-var "html_textAreaGet"))

;;; (button? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a button.
;;; @category html, button
(define-export button? (js-var "html_buttonQ"))

;;; (button label fn) -> button?
;;;  label : string?
;;;  fn : procedure?
;;; Creates a button with the given label and function that is called when the button is pressed.
;;; @category html, button?
(define-export button (js-var "html_button"))

;;; (tag name & c) -> element?
;;;  name : string?
;;;  c : any
;;; Creates an HTML element with the given name and children. A child is an HTML element, a drawing, a scene, or a string.
;;; @category html, tag-set-children?
(define-export tag (js-var "html_tag"))

;; Named by the contract below; \`drawing\` and \`scene\` are the libraries that
;; provide them.
(define drawing? (js-var "drawing_drawingQ"))
(define scene? (js-var "scene_sceneQ"))

;;; (tag-set-children! elt & c) -> void?
;;;  elt : element?
;;;  c : (or/p element? drawing? scene?)
;;; Sets \`elt\`'s children to be \`c1\`, \`c2\`, ..
;;; @category html, mutation, predicates, tag-func
(define-export tag-set-children! (js-var "html_tagSetChildren"))

;;; (on-keydown! fn) -> void?
;;;  fn : procedure?
;;; Calls \`fn\` whenever a key is pressed while the page is focused. \`fn\` takes a single argument, the key pressed by the user as a string.
;;; @category html, mutation, predicates, element?
(define-export on-keydown! (js-var "html_onKeydown"))
`],[`image`,`;;; Functions for images of every kind: drawings, scenes, and vectors of pixels. Importing \`image\` also imports everything in \`color\`, \`drawing\`, and \`scene\`.

;;
;; N.B., the loader is what includes those three (see \`libraryIncludes\` in
;; src/lib/index.ts), so their names are in scope here.

;;; (image? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is an image: a drawing, a scene, or a vector of pixels.
;;; @category image, predicates, typecheck, drawing?, scene?, pixels?
(define-export image?
  (lambda (v) (or (drawing? v) (scene? v) (pixels? v))))

;;; (image->pixels img) -> pixels?
;;;  img : image?
;;; Returns the pixels of \`img\` as a vector of rgb values, read left-to-right and top-to-bottom. A vector of pixels is returned as it is.
;;; @category image, pixel, image?, drawing->pixels, scene->pixels
(define-export image->pixels
  (lambda (img)
    (cond
      [(drawing? img) (drawing->pixels img)]
      [(scene? img) (scene->pixels img)]
      [else img])))

;;; (html? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is an HTML element.
;;; @category html, typecheck, predicates
(define-export html? (js-var "html_isElement"))

;;; (with-image-file callback) -> html?
;;;  callback : procedure?
;;; Returns a container with a file chooser that, when used, calls \`callback\` with the selected image, a scene, and replaces the container's contents with the output produced by \`callback\`.
;;; @category image, with-image-from-url, image-load
(define-export with-image-file (js-var "image_withImageFile"))

;;; (image-load fname) -> scene?
;;;  fname : string?
;;; Reads the image stored in the file named \`fname\` and returns it as a scene. Raises an error if the file does not exist, if its name does not end in an image extension such as \`.png\` or \`.jpg\`, or if its contents are not a readable image.
;;; @category image, image-save!, with-image-file, with-image-from-url
(define-export image-load (js-var "image_imageLoad"))

;;; (image-save! s fname) -> void?
;;;  s : scene?
;;;  fname : string?
;;; Writes \`s\` to the file named \`fname\`, creating the file if it does not exist and replacing its contents if it does. The image is written in the format \`fname\` names, which must be one of \`.png\`, \`.jpg\`, \`.jpeg\`, or \`.webp\`.
;;; @category image, image-load, scene
(define-export image-save! (js-var "image_imageSave"))

;;; (with-image-from-url url callback) -> any
;;;  url : string?
;;;  callback : procedure?
;;; Loads the image at \`url\` and passes it (as a scene) to \`callback\`. The output of \`callback\` is returned (and rendered to the screen if this is a top-level expression).
;;; @category image, with-image-file, image-load
(define-export with-image-from-url
  (lambda (url callback)
    (callback ((js-var "image_blockOnFetchImage") url))))
`],[`lab`,`;;; Functions for creating lab outlines within Scamper source code

;;; (html? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is an HTML element.
(define-export html? (js-var "html_isElement"))

;;; (title text) -> html?
;;;  text : string?
;;; Returns a title element.
;;; @category formatting, html?, part, problem, description
(define-export title (js-var "lab_title"))

;;; (part text) -> html?
;;;  text : string?
;;; Returns a part element.
;;; @category formatting, html?, title, problem, description
(define-export part (js-var "lab_part"))

;;; (problem text) -> html?
;;;  text : string?
;;; Returns a problem element.
;;; @category formatting, html?, title, part, description
(define-export problem (js-var "lab_problem"))

;;; (description text) -> html?
;;;  text : string?
;;; Returns a description element.
;;; @category formatting, html?, title, part, problem
(define-export description (js-var "lab_description"))
`],[`music`,`;;; The Scamper music library, inspired from Hudak's Euterpea library for the Haskell programming language

;;; (dur? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a duration.
;;; @category duration, music, predicates, sound, typecheck, dur
(define-export dur? (js-var "music_durQ"))

;;; (dur num den) -> dur?
;;;  num : integer?
;;;  den : integer?
;;; Creates a new duration object representing the ratio \`num/den\`.
;;; @category duration, music, sound, dur?
(define-export dur (js-var "music_dur"))

;;; (numerator dur) -> integer?
;;;  dur : dur?
;;; Returns the numerator of \`dur\`.
;;; @category duration, music, sound, denominator
(define-export numerator (js-var "music_numerator"))

;;; (denominator dur) -> integer?
;;;  dur : dur?
;;; Returns the denominator of \`dur\`.
;;; @category duration, music, sound, numerator
(define-export denominator (js-var "music_denominator"))

;;; (pitch? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is a valid pitch, a string denoting a pitch class, e.g., \`"Ab"\`.
;;; @category modifications, music, predicates, sound, typecheck, octave?
(define-export pitch? (js-var "music_isPitchClass"))

;;; (octave? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is a valid octave, an integer in the range (0, 10).
;;; @category modifications, music, predicates, sound, typecheck, pitch?
(define-export octave? (js-var "music_isOctave"))

;;; (note-value? n) -> boolean?
;;;  n : number?
;;; Returns \`#t\` if and only \`n\` is a valid MIDI note value (0--127).
;;; @category music, note, predicates, sound, typecheck, note
(define-export note-value? (js-var "music_isValidMidiNote"))

;;; (note midi-note dur) -> composition?
;;;  midi-note : note-value?
;;;  dur : dur?
;;; Creates a new composition consisting of a single note from the given MIDI note value and duration.
;;; @category music, note, sound, note-value?, composition?, empty, instrument, mod, note-event, note-freq, play-composition, repeat, rest, trigger
(define-export note (js-var "music_note"))

;;; (note-freq freq dur) -> composition?
;;;  freq : integer?
;;;   0 <= frequency <= 4000
;;;  dur : dur?
;;; Creates a new composition consisting of a single note of the given frequency and duration.
;;; @category music, note, sound, composition?, empty, instrument, mod, note, note-event, play-composition, repeat, rest, trigger
(define-export note-freq (js-var "music_noteFreq"))

;;; (repeat n comp) -> composition?
;;;  n : nonnegative-integer?
;;;  comp : composition?
;;; Creates a new composition formed by repeating \`comp\` \`n\` times sequentially.
;;; @category music, sound, composition?, empty, instrument, mod, nonnegative-integer?, note, note-event, note-freq, play-composition, rest, trigger
(define-export repeat (js-var "music_repeat"))

;;; (empty) -> composition?
;;; The empty composition.
;;; @category constants, music, note, sound, composition?, instrument, mod, note, note-event, note-freq, play-composition, repeat, rest, trigger
(define-export empty (js-var "music_empty"))

;;; (rest dur) -> composition?
;;;  dur : dur?
;;; Creates a new composition consisting of a single rest from the given duration.
;;; @category music, note, sound, composition?, empty, instrument, mod, note, note-event, note-freq, play-composition, repeat, trigger
(define-export rest (js-var "music_rest"))

;;; (trigger proc) -> composition?
;;;  proc : procedure?
;;;   a procedure that takes no arguments
;;; Creates a new composition that calls the function \`proc\` when played.
;;; @category constants, interactive, music, sound, composition?, empty, instrument, mod, note, note-event, note-freq, play-composition, repeat, rest
(define-export trigger (js-var "music_trigger"))

;;; (par & comp1) -> composition?
;;;  comp1 : composition?
;;; Creates a new composition that plays \`comp1\`, \`comp2\`, ..., in parallel.
;;; @category music, sound, pickup, seq
(define-export par (js-var "music_par"))

;;; (seq & comp1) -> composition?
;;;  comp1 : composition?
;;; Creates a new composition that plays \`comp1\`, \`comp2\`, ..., in sequence.
;;; @category music, sound, par, pickup
(define-export seq (js-var "music_seq"))

;;; (pickup c1 c2) -> composition?
;;;  c1 : composition?
;;;  c2 : composition?
;;; Creates a new composition that plays \`c2\` preceded by \`c1\`. \`c1\`'s duration is not factored into the duration of the overall composition.
;;; @category pickup, par, seq
(define-export pickup (js-var "music_pickup"))

;;; (mod? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is a valid modification.
;;; @category modifications, music, predicates, sound, typecheck, dynamics, mod, note-handlers, percussion, tempo
(define-export mod? (js-var "music_modQ"))

;;; percussion: mod?
;;; A modification that switches playback to percussion mode (MIDI channel 9). In percussion mode, each note corresponds to one percussion instrument.
;;; @category constants, modifications, music, sound, load-percussion, dynamics, mod, mod?, note-handlers, tempo
(define-export percussion (js-var "music_percussion"))

;;; (tempo beat bpm) -> mod?
;;;  beat : dur?
;;;   the pulse of the tempo
;;;  bpm : number?
;;;   beats per minute
;;; A modification that plays the modified composition at the given \`beat\` and \`bpm\`.
;;; @category modifications, music, duration, sound, dynamics, mod, mod?, note-handlers, percussion
(define-export tempo (js-var "music_tempo"))

;;; (dynamics velocity) -> mod?
;;;  velocity : integer?
;;;   0 <= level <= 127
;;; A modification that plays the modified composition at the given MIDI \`velocity\` level. Note than a \`velocity\` of \`127\` corresponds to full volume for that note.
;;; @category modifications, music, sound, mod, mod?, note-handlers, percussion, tempo
(define-export dynamics (js-var "music_dynamics"))

;;; (instrument prog) -> mod?
;;;  prog : integer?
;;;   a valid MIDI program number (0--127)
;;; A modification that plays the modified composition with MIDI sound or program \`prog\`. See the "General MIDI" Wikipedia article for a complete list of MIDI program numbers to sound mappings. Additionally, you should call \`load-instrument\` at the top-level of your program to download the desired instrument's soundfont before using this function.
;;; @category instruments, music, sound, load-instrument, use-high-quality-instruments, composition?, empty, mod, note, note-event, note-freq, play-composition, repeat, rest, trigger
(define-export instrument (js-var "music_instrument"))

;;; (note-handlers handlers) -> mod?
;;;  handlers : vector?
;;; Create a new modification that plays the composition with the given note handlers. This modification should be used at the top-level of a composition as nested handlers will take precedence over outer handlers.
;;; @category music, note, sound, make-note-handlers, dynamics, mod, mod?, percussion, tempo
(define-export note-handlers (js-var "music_noteHandlers"))

;;; (mod kind comp) -> composition?
;;;  kind : mod?
;;;  comp : composition?
;;; Creates a new composition that plays \`comp\` with the given modification \`mod\`.
;;; @category modifications, music, sound, dynamics, mod?, note-handlers, percussion, tempo, play-composition
(define-export mod (js-var "music_mod"))

;;; (note-event id) -> composition?
;;;  id : any
;;; Creates a new zero-length composition that triggers an event with the given \`id\`.
;;; @category music, note, sound, composition?, empty, instrument, mod, note, note-freq, play-composition, repeat, rest, trigger
(define-export note-event (js-var "music_noteEvent"))

;;; (composition? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is a valid composition.
;;; @category music, predicates, sound, typecheck, empty, instrument, mod, note, note-event, note-freq, play-composition, repeat, rest, trigger
(define-export composition? (js-var "music_compositionQ"))

;;; (load-instrument prog) -> void?
;;;  prog : integer?
;;;   a valid MIDI program number (0--127)
;;; Downloads and loads the requested MIDI instrument soundfont.
;;; @category instruments, music, sound, instrument, use-high-quality-instruments
(define-export load-instrument (js-var "music_loadInstrument"))

;;; (load-percussion prog) -> void?
;;;  prog : integer?
;;;   a valid MIDI program number (0--127)
;;; Loads the requested percussion MIDI instrument soundfont.
;;; @category instruments, music, sound, percussion
(define-export load-percussion (js-var "music_loadPercussion"))

;;; (use-high-quality-instruments enable) -> void?
;;;  enable : boolean?
;;;   whether to use high-quality MIDI instruments
;;; Enables (or disables) the use of high-quality MIDI instruments. Note that high-quality instruments are much bigger and take longer to load.
;;; @category instruments, music, sound, instrument, load-instrument
(define-export use-high-quality-instruments (js-var "music_useHighQualityInstruments"))

;;; (make-note-handlers) -> vector?
;;; Makes an empty vector of note handlers appropriate for use with \`note-handlers\` and \`on-note\`
;;; @category music, note, sound, note-handlers
(define-export make-note-handlers (js-var "music_makeNoteHandlers"))

;;; (play-composition comp) -> void?
;;;  comp : composition?
;;; Plays the given composition. Note that this function must be triggered from some user action on the screen, _e.g._, a button click. Otherwise, the browser will silently block audio playback.
;;; @category music, sound, composition?, empty, instrument, mod, note, note-event, note-freq, repeat, rest, trigger
(define-export play-composition (js-var "music_playComposition"))

;;; wn: dur?
;;; A whole note duration (4/4).
;;; @category constants, duration, music, sound, hn, qn, en, sn, tn
(define-export wn (js-var "music_wn"))

;;; hn: dur?
;;; A half note duration (2/4).
;;; @category constants, duration, music, sound, wn, qn, en, sn, tn
(define-export hn (js-var "music_hn"))

;;; qn: dur?
;;; A quarter note duration (1/4).
;;; @category constants, music, note, sound, wn, hn, en, sn, tn
(define-export qn (js-var "music_qn"))

;;; en: dur?
;;; An eighth note duration (1/8).
;;; @category constants, duration, music, sound, wn, hn, qn, sn, tn
(define-export en (js-var "music_en"))

;;; sn: dur?
;;; A sixteenth note duration (1/16).
;;; @category constants, duration, music, sound, wn, hn, qn, en, tn
(define-export sn (js-var "music_sn"))

;;; tn: dur?
;;; A thirty-secondth note duration (1/32).
;;; @category duration, music, sound, wn, hn, qn, en, sn
(define-export tn (js-var "music_tn"))
`],[`prelude`,`;;; The Scamper core library

;;; (apply f args) -> any?
;;;  f : procedure?
;;;  args : list?
;;; Calls \`f\` with the elements of \`args\` as its arguments, so
;;; \`(apply + (list 1 2 3))\` is \`(+ 1 2 3)\`.
;;; @category function
(define-export apply (js-var "prelude_apply"))

;;; (with-handler handler thunk) -> any?
;;;  handler : procedure?
;;;  thunk : procedure?
;;; Runs \`(thunk)\`. Returns its value if it completes normally; if it raises an
;;; error, calls \`(handler msg)\` with the error's message string and returns that
;;; instead. \`handler\`/\`thunk\` being procedures is enforced by this contract,
;;; which runs before the handler is installed.
;;; @category function
(define-export with-handler (js-var "prelude_withHandler"))

;;; (error msg) -> any?
;;;  msg : string?
;;; Raises a runtime error reporting \`msg\`, stopping the program unless a
;;; \`with-handler\` is waiting for it. It never returns a value. R7RS allows
;;; extra values after the message, which Scamper does not: it shows only the
;;; message, so accepting more would silently drop them.
;;; @category function, with-handler
(define-export error (js-var "prelude_error"))

;;; (equal? v1 v2) -> boolean?
;;;  v1 : any
;;;  v2 : any
;;; Returns \`#t\` if and only if \`v1\` and \`v2\` are structurally equal, i.e. they
;;; are built the same way out of equal parts. Two separately created vectors
;;; holding the same elements are \`equal?\`; use \`eqv?\` to ask the sharper
;;; question of whether they are the very same vector.
;;; @category predicates, eq?, eqv?
(define-export equal? (js-var "prelude_equalQ"))

;;; (eqv? v1 v2) -> boolean?
;;;  v1 : any
;;;  v2 : any
;;; Returns \`#t\` if and only if \`v1\` and \`v2\` are the same value: the same
;;; vector, map, or reference cell rather than merely equal ones, and otherwise
;;; the same number, string, character, or boolean. So \`(eqv? (ref 1) (ref 1))\`
;;; is \`#f\` while \`equal?\` of the two is \`#t\`. Unlike R7RS, \`2\` and \`2.0\` are
;;; \`eqv?\` (Scamper has no exactness) and so are \`0\` and \`-0\`; \`(sqrt -1)\` is
;;; not \`eqv?\` to itself, matching \`=\` and \`equal?\`.
;;; @category predicates, eq?, equal?
(define-export eqv? (js-var "prelude_eqvQ"))

;;; (eq? v1 v2) -> boolean?
;;;  v1 : any
;;;  v2 : any
;;; An alias for \`(eqv? v1 v2)\`. R7RS allows \`eq?\` to draw finer distinctions
;;; than \`eqv?\`, but Scamper represents values so that there are none to draw,
;;; so the two always agree here.
;;; @category predicates, eqv?, equal?
(define-export eq? (js-var "prelude_eqvQ"))

;;; (number? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is a number.
;;; @category math, comparator, typecheck, predicates, even?, integer?, negative?, odd?, positive?, real?, zero?
(define-export number? (js-var "prelude_numberQ"))

;;; (real? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is a real number.
;;; @category math, comparator, typecheck, predicates, even?, integer?, negative?, number?, odd?, positive?, zero?
(define-export real? (js-var "prelude_realQ"))

;;; (integer? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is an integer.
;;; @category math, comparator, typecheck, predicates, boolean?, char?, string?, even?, negative?, nonnegative-integer?, number?, odd?, positive?, positive-integer?, real?, zero?
(define-export integer? (js-var "prelude_integerQ"))

;;; (nonnegative-integer? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is an integer that is zero or greater, i.e., a
;;; possible size or length.
;;; @category math, typecheck, predicates, integer?, negative?, positive?, positive-integer?, zero?, make-list, make-string, make-vector
(define-export nonnegative-integer? (js-var "prelude_nonnegativeIntegerQ"))

;;; (positive-integer? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is an integer that is greater than zero, i.e.,
;;; a possible count of things to choose from.
;;; @category math, typecheck, predicates, integer?, negative?, nonnegative-integer?, positive?, zero?, random
(define-export positive-integer? (js-var "prelude_positiveIntegerQ"))

;;; (nan? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is the number \`NaN\`.
;;; @category math, comparator, typecheck, predicates, min, max, >=, >, <=, <, = 
(define-export nan? (js-var "prelude_nanQ"))

;;; (< v1 v2 & v3) -> boolean?
;;;  v1 : number?
;;;  v2 : number?
;;;  v3 : number?
;;; Returns \`#t\` if and only \`v1\`, \`v2\`, ... are strictly increasing.
;;; @category math, comparator, min, max, nan?, >=, >, <=, =
(define-export < (js-var "prelude_lt"))

;;; (<= v1 v2 & v3) -> boolean?
;;;  v1 : number?
;;;  v2 : number?
;;;  v3 : number?
;;; Returns \`#t\` if and only \`v1\`, \`v2\`, ... are non-decreasing.
;;; @category math, comparator, min, max, nan?, >=, >, <, =
(define-export <= (js-var "prelude_leq"))

;;; (> v1 v2 & v3) -> boolean?
;;;  v1 : number?
;;;  v2 : number?
;;;  v3 : number?
;;; Returns \`#t\` if and only \`v1\`, \`v2\`, ... are strictly decreasing.
;;; @category math, comparator, min, max, nan?, >=, <=, <, =
(define-export > (js-var "prelude_gt"))

;;; (>= v1 v2 & v3) -> boolean?
;;;  v1 : number?
;;;  v2 : number?
;;;  v3 : number?
;;; Returns \`#t\` if and only \`v1\`, \`v2\`, ... are non-increasing.
;;; @category math, comparator, min, max, nan?, >, <=, <, =
(define-export >= (js-var "prelude_geq"))

;;; (= v1 v2 & v3) -> boolean?
;;;  v1 : number?
;;;  v2 : number?
;;;  v3 : number?
;;; Returns \`#t\` if and only \`v1\`, \`v2\`, ... are all equal.
;;; @category math, comparator, min, max, nan?, >=, >, <=, <
(define-export = (js-var "prelude_eq"))

;;; (=-eps n) -> procedure?
;;;  n : number?
;;; Returns a function that takes two numbers \`x\` and \`y\` as input returns \`#t\` if \`|x - y| < n\`.
;;; @category function composition, all-of, any-of, compose, o, |>
(define-export =-eps (js-var "prelude_equalsEps"))

;;; (zero? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is zero.
;;; @category comparator, math, predicates, typecheck, even?, integer?, negative?, number?, odd?, positive?, real?
(define-export zero? (js-var "prelude_zeroQ"))

;;; (positive? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is positive.
;;; @category math, comparator, typecheck, predicates, even?, integer?, negative?, nonnegative-integer?, number?, odd?, positive-integer?, real?, zero?
(define-export positive? (js-var "prelude_positiveQ"))

;;; (negative? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is negative.
;;; @category math, comparator, typecheck, predicates, even?, integer?, nonnegative-integer?, number?, odd?, positive?, positive-integer?, real?, zero?
(define-export negative? (js-var "prelude_negativeQ"))

;;; (odd? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is odd.
;;; @category math, comparator, typecheck, predicates, even?, integer?, negative?, number?, positive?, real?, zero?
(define-export odd? (js-var "prelude_oddQ"))

;;; (even? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is even.
;;; @category math, comparator, predicates, integer?, negative?, number?, odd?, positive?, real?, zero?
(define-export even? (js-var "prelude_evenQ"))

;;; (max v1 & v) -> number?
;;;  v1 : number?
;;;  v : number?
;;; Returns the maximum of the given numbers.
;;; @category math, comparator, min, nan?, >=, >, <=, <, =
(define-export max (js-var "prelude_max"))

;;; (min v1 & v) -> number?
;;;  v1 : number?
;;;  v : number?
;;; Returns the minimum of the given numbers.
;;; @category math, comparator, max, nan?, >=, >, <=, <, =
(define-export min (js-var "prelude_min"))

;;; (+ & v1) -> number?
;;;  v1 : number?
;;; Returns the sum of \`v1\`, \`v2\`, ... .
;;; @category math, algebra, -, *, /, modulo, quotient, remainder 
(define-export + (js-var "prelude_plus"))

;;; (- v1 & v2) -> number?
;;;  v1 : number?
;;;  v2 : number?
;;; Returns the difference of \`v1\`, \`v2\`, ... . Given \`v1\` alone, returns its
;;; additive inverse, so \`(- 5)\` is \`-5\`.
;;; @category math, algebra, +, *, /, modulo, quotient, remainder
(define-export - (js-var "prelude_minus"))

;;; (* & v1) -> number?
;;;  v1 : number?
;;; Returns the product of \`v1\`, \`v2\`, ... .
;;; @category math, algebra, +, -, /, modulo, quotient, remainder
(define-export * (js-var "prelude_times"))

;;; (/ v1 & v2) -> number?
;;;  v1 : number?
;;;  v2 : number?
;;; Returns the quotient of \`v1\`, \`v2\`, ... . Given \`v1\` alone, returns its
;;; reciprocal, so \`(/ 4)\` is \`0.25\`.
;;; @category math, algebra, +, -, *, modulo, quotient, remainder
(define-export / (js-var "prelude_div"))

;;; (add1 n) -> number?
;;;  n : number?
;;; Returns \`n\` plus one.
;;; @category math, algebra, sub1, increment, decrement
(define-export add1 (lambda (n) (+ n 1)))

;;; (sub1 n) -> number?
;;;  n : number?
;;; Returns \`n\` minus one.
;;; @category math, algebra, add1, increment, decrement
(define-export sub1 (lambda (n) (- n 1)))

;;; (increment n) -> number?
;;;  n : number?
;;; Returns \`n\` plus one. The same as \`add1\`.
;;; @category math, algebra, add1, sub1, decrement
(define-export increment (lambda (n) (+ n 1)))

;;; (decrement n) -> number?
;;;  n : number?
;;; Returns \`n\` minus one. The same as \`sub1\`.
;;; @category math, algebra, add1, sub1, increment
(define-export decrement (lambda (n) (- n 1)))

;;; (abs v) -> number?
;;;  v : number?
;;; Returns the absolute value of \`v\`.
;;; @category math, algebra, ceiling, floor, round, truncate
(define-export abs (js-var "prelude_abs"))

;;; (quotient v1 v2) -> number?
;;;  v1 : integer?
;;;  v2 : integer?
;;; Returns the quotient of \`v1\` and \`v2\`, _i.e._, the whole number part of \`v1 / v2\`.
;;; @category math, algebra, +, -, *, /, modulo, remainder
(define-export quotient (js-var "prelude_quotient"))

;;; (remainder v1 v2) -> number?
;;;  v1 : integer?
;;;  v2 : integer?
;;; Returns the remainder of \`v1\` and \`v2\`, _i.e._, the remainder of \`v1 / v2\`.
;;; @category math, algebra, +, -, *, /, modulo, quotient
(define-export remainder (js-var "prelude_remainder"))

;;; (modulo v1 v2) -> number?
;;;  v1 : number?
;;;  v2 : number?
;;; Returns \`k = n - d * q\` where \`q\` is the integer such that \`k\` has the same sign as the divisor \`d\` while being as close to 0 as possible. (Source: [MDN docs](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Reference/Operators/Remainder).)
;;; @category math, algebra, +, -, *, /, quotient, remainder
(define-export modulo (js-var "prelude_modulo"))

;;; (floor v) -> integer?
;;;  v : number?
;;; Returns the largest integer less than or equal to \`v\`.
;;; @category math, algebra, abs, ceiling, round, truncate
(define-export floor (js-var "prelude_floor"))

;;; (ceiling v) -> integer?
;;;  v : number?
;;; Returns the smallest integer greater than or equal to \`v\`.
;;; @category math, algebra, abs, floor, round, truncate
(define-export ceiling (js-var "prelude_ceiling"))

;;; (truncate v) -> integer?
;;;  v : number?
;;; Returns the integer closest to \`v\` less than or equal to \`v\`.
;;; @category math, algebra, abs, ceiling, floor, round
(define-export truncate (js-var "prelude_truncate"))

;;; (round v) -> integer?
;;;  v : number?
;;; Returns the integer closest to \`v\`.
;;; @category math, algebra, abs, ceiling, floor, truncate
(define-export round (js-var "prelude_round"))

;;; (sqr v) -> number?
;;;  v : number?
;;; Returns the square of \`v\`.
;;; @category math, algebra, exp, expt, sqrt, log
(define-export sqr (js-var "prelude_sqr"))

;;; (sqrt v) -> number?
;;;  v : number?
;;; Returns the square root of \`v\`.
;;; @category math, algebra, exp, expt, sqr, log
(define-export sqrt (js-var "prelude_sqrt"))

;;; (expt x y) -> number?
;;;  x : number?
;;;  y : number?
;;; Returns \`x\` raised to the power of \`y\`.
;;; @category math, algebra, exp, sqr, sqrt, log  
(define-export expt (js-var "prelude_expt"))

;;; (number->string v) -> string?
;;;  v : number?
;;; Returns the string representation of \`v\`.
;;; @category string, char->integer, digit-value, integer->char, string->number
(define-export number->string (js-var "prelude_numberToString"))

;;; (value->string v) -> string?
;;;  v : any
;;; Returns \`v\` as text, written as Scheme code where it can be. So a string comes back in quotes: \`(value->string "a")\` is \`"\\"a\\""\`.
;;; @category string, number->string, list->string, vector->string, string-append
(define-export value->string (js-var "prelude_valueToString"))

;;; (string->number s [radix]) -> number?
;;;  s : string?
;;;  radix : integer?
;;;   the base \`s\` is written in, from 2 to 36; defaults to 10
;;; Returns the number denoted by \`s\`, or \`#f\` if \`s\`
;;; does not denote a number. In a base other than 10, only whole numbers are
;;; read, so \`s\` written with a decimal point gives \`#f\`.
;;; @category string, number->string, string->list, string->words, string->vector, char->integer, digit-value, integer->char
(define-export string->number (js-var "prelude_stringToNumber"))

;;; (exp v) -> number?
;;;  v : number?
;;; Returns the exponential of \`v\`.
;;; @category math, algebra, expt, sqr, sqrt, log
(define-export exp (js-var "prelude_exp"))

;;; (log v) -> number?
;;;  v : number?
;;; Returns the natural logarithm of \`v\`.
;;; @category math, algebra, exp, expt, sqr, sqrt
(define-export log (js-var "prelude_log"))

;;; (sin v) -> number?
;;;  v : number?
;;; Returns the sine of \`v\`.
;;; @category math, trigonometry, acos, asin, atan, cos, tan, pi, π  
(define-export sin (js-var "prelude_sin"))

;;; (cos v) -> number?
;;;  v : number?
;;; Returns the cosine of \`v\`.
;;; @category math, trigonometry, acos, asin, atan, sin, tan, pi, π  
(define-export cos (js-var "prelude_cos"))

;;; (tan v) -> number?
;;;  v : number?
;;; Returns the tangent of \`v\`.
;;; @category math, trigonometry, acos, asin, atan, cos, sin, pi, π  
(define-export tan (js-var "prelude_tan"))

;;; (asin v) -> number?
;;;  v : number?
;;; Returns the arc sine of \`v\`.
;;; @category math, trigonometry, acos, atan, cos, sin, tan, pi, π  
(define-export asin (js-var "prelude_asin"))

;;; (acos v) -> number?
;;;  v : number?
;;; Returns the arc cosine of \`v\`.
;;; @category math, trigonometry, asin, atan, cos, sin, tan, pi, π  
(define-export acos (js-var "prelude_acos"))

;;; (atan v) -> number?
;;;  v : number?
;;; Returns the arc tangent of \`v\`.
;;; @category math, trigonometry, acos, asin, cos, sin, tan, pi, π  
(define-export atan (js-var "prelude_atan"))

;;; (not v) -> boolean?
;;;  v : boolean?
;;; Returns \`#t\` if and only \`v\` is \`#f\`.
;;; @category boolean/logic, and, nand, nor, xor, or, true?, false?
(define-export not (js-var "prelude_not"))

;;; (boolean? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is a boolean.
;;; @category typecheck, boolean/logic, predicates, char?, string?, integer?, true?, false?
(define-export boolean? (js-var "prelude_booleanQ"))

;;; (true? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is \`#t\`. Equivalent to \`(equal? v #t)\`.
;;; @category boolean/logic, predicates, boolean?, false?, not
(define-export true? (js-var "prelude_trueQ"))

;;; (false? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is \`#f\`. Equivalent to \`(equal? v #f)\`; unlike \`not\`, it accepts any value.
;;; @category boolean/logic, predicates, boolean?, true?, not
(define-export false? (js-var "prelude_falseQ"))

;;; (nand & v1) -> boolean?
;;;  v1 : boolean?
;;; Equivalent to \`(not (and v1 v2 ...))\`.
;;; @category boolean/logic, and, nor, not, xor, or
(define-export nand (js-var "prelude_nand"))

;;; (nor & v1) -> boolean?
;;;  v1 : boolean?
;;; Equivalent to \`(not (or v1 v2 ...))\`.
;;; @category boolean/logic, and, nand, not, xor, or
(define-export nor (js-var "prelude_nor"))

;;; (implies v1 v2) -> boolean?
;;;  v1 : boolean?
;;;  v2 : boolean?
;;; Equivalent to \`(if v1 v2 #t)\`.
;;; @category boolean/logic, predicates
(define-export implies (js-var "prelude_implies"))

;;; (xor v1 v2) -> boolean?
;;;  v1 : boolean?
;;;  v2 : boolean?
;;; Equivalent to \`(or (and v1 (not v2)) (and (not v1) v2))\`.
;;; @category boolean/logic, and, nand, nor, not, or
(define-export xor (js-var "prelude_xor"))

;;; (any-of & f1) -> procedure?
;;;  f1 : procedure?
;;;   that takes a value as input and returns a boolean.
;;; Returns a unary function that returns \`#t\` if and only one of \`f1\`, \`f2\`, ... is \`#t\` for its argument.
;;; @category function composition, boolean/logic, all-of, andmap, ormap, compose, =-eps, o, |>
(define-export any-of
  (lambda (& fs)
    (lambda (v)
      (some-satisfy? (lambda (g) (g v)) fs))))

;;; (all-of & f1) -> procedure?
;;;  f1 : procedure?
;;;   that takes a value as input and returns a boolean.
;;; Returns a unary function that returns \`#t\` if and only all of \`f1\`, \`f2\`, ... are \`#t\` for its argument.
;;; @category function composition, boolean/logic, any-of, andmap, ormap, compose, =-eps, o, |>
(define-export all-of
  (lambda (& fs)
    (lambda (v)
      (all-satisfy? (lambda (g) (g v)) fs))))

;;; (non pred?) -> procedure?
;;;  pred? : procedure?
;;;   that takes a value as input and returns a boolean.
;;; Returns a unary function that returns \`#t\` if and only if \`pred?\` is \`#f\` for its argument. It is an error if \`pred?\` answers anything but a boolean.
;;; @category function composition, boolean/logic, predicates, all-of, any-of, not, compose, o
;; N.B., applying \`not\` here reaches it *behind* its contract, since a library
;; definition that names a sibling at top level gets the value the wrapper
;; wraps (#553/#476). \`prelude_not\` is guarded for that reason -- see the note
;; there -- and is listed on the surface that
;; library-native-bypass-surface.test.ts pins.
(define-export non
  (lambda (pred?)
    (lambda (v)
      (not (pred? v)))))

;;; (pair? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is a pair.
;;; @category typecheck, predicates, list?, null?, procedure?, function?, ref?, rex?, vector?, void?
(define-export pair? (js-var "prelude_pairQ"))

;;; (list-of p) -> procedure?
;;;  p : procedure?
;;;   returns \`#t\` if its argument is of the desired type
;;; Returns a new predicate that tests whether its argument is a list of elements that satisfy the predicate \`p\`.
;;; @category list, function composition, association list, vector-of, andmap, apply, filter, fold, fold-left, fold-right, for-range, map, ormap, reduce, reduce-right
(define-export list-of
  (lambda (p)
    (lambda (l)
      (and (list? l) (all-satisfy? p l)))))

;;; (vector-of p) -> procedure?
;;;  p : procedure?
;;;   returns \`#t\` if its argument is of the desired type
;;; Returns a new predicate that tests whether its argument is a vector of elements that satisfy the predicate \`p\`.
;;; @category vectors, function composition, predicates, list-of, all-of, any-of, vector-filter, vector-map
(define-export vector-of
  (lambda (p)
    (lambda (v)
      (and (vector? v) (all-satisfy? p (vector->list v))))))

;; N.B., deliberately plain Scamper (not js-var-backed): \`list-of\` and the rest
;; need to call an arbitrary predicate -- possibly a user-defined closure --
;; once per element, and JS code can no longer call back into Scamper
;; (Closure.call/callScamperFn are both disabled). Written in Scamper, the
;; call to pred? is ordinary application, so it works uniformly whether
;; pred? is a closure or a js-var-backed primitive.
;; N.B., left undocumented like "any", for the same reason: it's
;; compiler-support infrastructure, not a documented user-facing binding.
(define-export all-satisfy?
  (lambda (pred? lst)
    (if (null? lst)
        #t
        (if (pred? (car lst))
            (all-satisfy? pred? (cdr lst))
            #f))))

;;; (cons v1 v2) -> list?
;;;  v1 : any
;;;  v2 : list?
;;; Returns a new list with \`v1\` at the front of the list \`v2\`.
;;; @category list, list manipulation, association list, car, cdr
(define-export cons (js-var "prelude_cons"))

;;; (pair v1 v2) -> pair?
;;;  v1 : any
;;;  v2 : any
;;; Returns a new pair containing \`v1\` and \`v2\`.
;;; @category list, list creation, list, string, regex, vector, void
(define-export pair (js-var "prelude_pair"))

;; N.B., left undocumented, like all-satisfy?: it's contract-support
;; infrastructure (or/p's fold over its predicates), not a user-facing
;; binding.
(define-export some-satisfy?
  (lambda (pred? lst)
    (match lst
      [null #f]
      [(cons x rest) (if (pred? x) #t (some-satisfy? pred? rest))])))

;; N.B., or/p combines predicates disjunctively: (or/p p q) is a predicate
;; that holds when p OR q holds. Written in plain Scamper (not a js-var) so
;; that applying each predicate is ordinary Scamper application -- JS code can
;; no longer call back into Scamper (Closure.call/callScamperFn are disabled).
;; Left UNDOCUMENTED for the same reason as some-satisfy?: a docstring would
;; make contract.ts wrap it, and that wrapper's checks would recurse through
;; car/cdr into or/p (which car/cdr's own contract references), re-creating the
;; cycle. Requires at least one predicate: the arglist grammar has no
;; zero-fixed-param rest form, and or/p over no predicates is never needed.
(define-export or/p
  (lambda (first & rest)
    (lambda (x) (some-satisfy? (lambda (p) (p x)) (cons first rest)))))

;;; (car v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Returns the first element of \`v\`.
;;; @category list, list manipulation, association list, cdr, cons
(define-export car (js-var "prelude_car"))

;;; (cdr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Returns the second element of \`v\`.
;;; @category list, list manipulation, association list, car, cons
(define-export cdr (js-var "prelude_cdr"))

;;; (null? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is the empty list.
;;; @category list, association list, typecheck, predicates, pair?, list?, procedure?, function?, ref?, vector?, void?
(define-export null? (js-var "prelude_nullQ"))

;;; (list? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is a list.
;;; @category list, association list, typecheck, predicates, pair?, null?, procedure?, function?, ref?, rex?, vector?, void?
(define-export list? (js-var "prelude_listQ"))

;;; (nonempty-list? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a non-empty list.
;;; @category typecheck, predicates, cons?
(define-export nonempty-list? (js-var "prelude_nonemptyListQ"))

;;; (cons? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a cons cell, _i.e._, a non-empty list. The same test as \`nonempty-list?\`. A cons cell is not a pair, so use \`(any-of pair? cons?)\` to ask whether \`car\` and \`cdr\` will accept a value.
;;; @category typecheck, predicates, nonempty-list?, pair?, list?, null?, car, cdr
(define-export cons? (js-var "prelude_nonemptyListQ"))

;;; (list & v1) -> list?
;;;  v1 : any
;;; Returns a new list containing \`v1\`, \`v2\`, ... .
;;; @category list, list creation, association list, pair, string, regex, vector, void
(define-export list (js-var "prelude_list"))

;;; (make-list n v) -> list?
;;;  n : nonnegative-integer?
;;;  v : any
;;; Returns a new list containing \`n\` copies of \`v\`.
;;; @category list, list creation, association list, make-string, make-vector, append, list-drop, list-tail, list-take, nonnegative-integer?, range, reverse, sort
(define-export make-list (js-var "prelude_makeList"))

;;; (length v) -> integer?
;;;  v : list?
;;; Returns the length of \`v\`.
;;; @category list, list manipulation, index-of, range, string-length, tally, tally-value, vector-length, vector-range, vector-ref 
(define-export length (js-var "prelude_length"))

;;; (append & l1) -> list?
;;;  l1 : list?
;;; Returns a new list containing the elements of lists \`l1\`, \`l2\`, ... in sequence.
;;; @category list, list manipulation, list-drop, list-tail, list-take, make-list, range, reverse, sort
(define-export append (js-var "prelude_append"))

;;; (reverse l) -> list?
;;;  l : list?
;;; Returns a new list containing the elements of \`l\` in reverse order.
;;; @category list, list manipulation, append, list-drop, list-tail, list-take, make-list, make-string, range, sort
(define-export reverse (js-var "prelude_reverse"))

;;; (list-tail l k) -> list?
;;;  l : list?
;;;  k : integer?
;;;   0 <= k <= (length l)
;;; Returns \`l\` but with the first \`k\` elements of \`l\` omitted.
;;; @category list, list manipulation, association list, append, list-drop, list-take, make-list, range, reverse, sort
(define-export list-tail (js-var "prelude_listTail"))

;;; (list-take l k) -> list?
;;;  l : list?
;;;  k : integer?
;;;   0 <= k <= (length l)
;;; Returns a new list containing the first \`k\` elements of \`l\`.
;;; @category list, list manipulation, association list, append, list-drop, list-tail, make-list, range, reverse, sort
(define-export list-take (js-var "prelude_listTake"))

;;; (list-drop l k) -> list?
;;;  l : list?
;;;  k : integer?
;;;   0 <= k <= (length l)
;;; An alias for \`(list-tail l k)\`.
;;; @category list, list manipulation, association list, append, list-tail, list-take, make-list, range, reverse, sort
(define-export list-drop (js-var "prelude_listTail"))

;;; (list-ref l n) -> any
;;;  l : list?
;;;  n : integer?
;;;   0 <= n < (length l)
;;; Returns the \`n\`th element of \`l\`.
;;; @category list, association list, assoc-ref, deref, ref, ref-set!, string-ref
(define-export list-ref (js-var "prelude_listRef"))

;;; (index-of v l) -> integer?
;;;  v : any
;;;  l : list?
;;; Returns the index of the first occurrence of \`v\` in \`l\` or \`-1\` if \`v\` is not in \`l\`.
;;; @category list, list manipulation, association list, member?, range, string-length, tally, tally-value, vector-length, vector-range, vector-ref
(define-export index-of (js-var "prelude_indexOf"))

;;; (member? v l) -> boolean?
;;;  v : any
;;;  l : list?
;;; Returns \`#t\` if and only if \`v\` appears in \`l\`, compared with \`equal?\`.
;;; @category list, predicates, assoc-key?, index-of, tally-value
(define-export member? (js-var "prelude_memberQ"))

;;; (assoc-key? k l) -> any
;;;  k : any
;;;  l : list?
;;;   an association list
;;; Returns \`#t\` if \`k\` is a key in association list \`l\`.
;;; @category list, list manipulation, association list, predicates, assoc-ref, assoc-set, member?
(define-export assoc-key? (js-var "prelude_assocKey"))

;;; (assoc-ref k l) -> any
;;;  k : any
;;;  l : list?
;;;   an association list
;;; Returns the value associated with key \`k\` in association list \`l\`.
;;; @category list, list manipulation, association list, deref, list-ref, ref, ref-set!, string-ref, assoc-key?
(define-export assoc-ref (js-var "prelude_assocRef"))

;;; (assoc-set k v l) -> list?
;;;  k : any
;;;  v : any
;;;  l : list?
;;;   an association list
;;; Returns a new association list containing the same key-value pairs as \`l\` except that \`k\` is associated with \`v\`.
;;; @category list, list manipulation, association list, assoc-key?, assoc-ref
(define-export assoc-set (js-var "prelude_assocSet"))

;; N.B., internal helper for sort: merges two lists that are each already
;; sorted by lt? into one sorted list, onto \`acc\`, which holds the elements
;; merged so far in reverse. Tail-recursive (#794) and undocumented for the
;; reasons given above map-onto. Ties favor xs (the left list) to keep sort
;; stable.
(define-export sort-merge
  (lambda (lt? xs ys acc)
    (cond
      [(null? xs) (append (reverse acc) ys)]
      [(null? ys) (append (reverse acc) xs)]
      [(lt? (car ys) (car xs)) (sort-merge lt? xs (cdr ys) (cons (car ys) acc))]
      [else (sort-merge lt? (cdr xs) ys (cons (car xs) acc))])))

;;; (sort l lt?) -> list?
;;;  l : list?
;;;  lt? : procedure?
;;;   returns \`#t\` if the first arg is less than the second
;;; Returns a new list containing the elements of \`l\` sorted in ascending order according to the comparison function \`lt?\`.
;;; @category list, list manipulation, association list, append, list-drop, list-tail, list-take, make-list, make-string, range, reverse
(define-export sort
  (lambda (l lt?)
    (if (<= (length l) 1)
        l
        (let ([mid (quotient (length l) 2)])
          (sort-merge lt?
                      (sort (list-take l mid) lt?)
                      (sort (list-drop l mid) lt?)
                      null)))))

;;; (char? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is a character.
;;; @category typecheck, char, predicates, boolean?, string?, integer?
(define-export char? (js-var "prelude_charQ"))

;;; (digit-value c) -> integer?
;;;  c : char?
;;; Returns the numeric value of \`c\` if \`c\` is a decimal digit (0-10), otherwise raises an error.
;;; @category typecheck, char, char->integer, integer->char, number->string, string->number
(define-export digit-value (js-var "prelude_digitalValue"))

;;; (char->integer c) -> integer?
;;;  c : char?
;;; Returns the codepoint value of character \`c\`.
;;; @category char, digit-value, integer->char, number->string, string->number
(define-export char->integer (js-var "prelude_charToInteger"))

;;; (integer->char n) -> char?
;;;  n : integer?
;;; Returns the character with codepoint value \`n\`.
;;; @category char, char->integer, digit-value, number->string, string->number
(define-export integer->char (js-var "prelude_integerToChar"))

;;; (char-upcase c) -> char?
;;;  c : char?
;;; Returns the upper-case equivalent of \`c\`, or \`c\` itself when its upper-case form is more than one character.
;;; @category char, char-downcase, char-foldcase
(define-export char-upcase (js-var "prelude_charUpcase"))

;;; (char-downcase c) -> char?
;;;  c : char?
;;; Returns the lower-case equivalent of \`c\`, or \`c\` itself when its lower-case form is more than one character.
;;; @category char, char-upcase, char-foldcase
(define-export char-downcase (js-var "prelude_charDowncase"))

;;; (char-foldcase c) -> char?
;;;  c : char?
;;; Returns the case-folded equivalent of \`c\`, or \`c\` itself when its folded form is more than one character. This is a version of \`c\` that is appropriate for case-insensitive comparison.
;;; @category char, char-upcase, char-downcase
(define-export char-foldcase (js-var "prelude_charFoldcase"))

;;; (string? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is a string.
;;; @category typecheck, string, predicates, boolean?, char?, integer? 
(define-export string? (js-var "prelude_stringQ"))

;;; (make-string k c) -> string?
;;;  k : nonnegative-integer?
;;;  c : char?
;;; Returns a string of length \`k\` with each character set to \`c\`.
;;; @category string, make-list, make-vector, nonnegative-integer?, string-append, string-map
(define-export make-string (js-var "prelude_makeString"))

;;; (string & c1) -> string?
;;;  c1 : char?
;;; Returns a string consisting of the characters \`c1\`, \`c2\`, ...
;;; @category string, list, pair, rex, vector
(define-export string (js-var "prelude_string"))

;;; (string-length v) -> integer?
;;;  v : string?
;;; Returns the length of \`v\`.
;;; @category string, index-of, length, range, string-length, vector-range, vector-ref 
(define-export string-length (js-var "prelude_stringLength"))

;;; (string-ref s n) -> char?
;;;  s : string?
;;;  n : integer?
;;;   a valid index into s
;;; Returns the character at index \`n\` of string \`s\`.
;;; @category string, assoc-ref, deref, list-ref, ref, ref-set!
(define-export string-ref (js-var "prelude_stringRef"))

;;; (string-upcase s) -> string?
;;;  s : string?
;;; Returns the upper-case version of \`s\`.
;;; @category string, string-downcase, string-foldcase, string-titlecase, substring, string-split, string-split-vector
(define-export string-upcase (js-var "prelude_stringUpcase"))

;;; (string-downcase s) -> string?
;;;  s : string?
;;; Returns the lower-case version of \`s\`.
;;; @category string, string-upcase, string-foldcase, string-titlecase, substring, string-split, string-split-vector
(define-export string-downcase (js-var "prelude_stringDowncase"))

;;; (string-foldcase s) -> string?
;;;  s : string?
;;; Returns the case-folded version of \`s\`. This is a version of \`s\` that is appropriate for case-insensitive comparison.
;;; @category string, string-downcase, string-upcase, string-titlecase, substring, string-split, string-split-vector
(define-export string-foldcase (js-var "prelude_stringFoldcase"))

;;; (string-titlecase s) -> string?
;;;  s : string?
;;; Returns a version of \`s\` with each word capitalized: the word's first letter is upper-cased and the rest lower-cased. A word runs through letters, digits and underscores and may hold an apostrophe, so \`"y2k"\` becomes \`"Y2k"\` and \`"don't"\` becomes \`"Don't"\`; a hyphen or a space ends one, so \`"hello-world"\` becomes \`"Hello-World"\`.
;;; @category string, string-upcase, string-downcase, string-foldcase, substring, string-split, string-split-vector
(define-export string-titlecase (js-var "prelude_stringTitlecase"))

;;; (substring s start [end]) -> string?
;;;  s : string?
;;;  start : integer?
;;;   0 <= start <= end <= (string-length s)
;;;  end : integer?
;;;   where the substring ends; defaults to the end of \`s\`
;;; Returns the substring of \`s\` from index \`start\` (inclusive) to index \`end\` (exclusive), or to the end of \`s\` when \`end\` is left out.
;;; @category string, string-downcase, string-upcase, string-foldcase, string-split, string-split-vector
(define-export substring (js-var "prelude_substring"))

;;; (string-append & s1) -> string?
;;;  s1 : string?
;;; Returns a string made by joining \`s1\`, \`s2\`, ... together.
;;; @category string, append, make-string, range, string-map
(define-export string-append (js-var "prelude_stringAppend"))

;;; (string->list s) -> list?
;;;  s : string?
;;; Returns a list of the characters in \`s\`.
;;; @category list, list creation, string, list->string, string->number, string->words, string->vector
(define-export string->list (js-var "prelude_stringToList"))

;;; (list->string l) -> string?
;;;  l : list?
;;; Returns a string made by joining the characters in \`l\` together.
;;; @category list, list manipulation, association list, string->list, list->vector
(define-export list->string (js-var "prelude_listToString"))

;;; (string->vector s) -> vector?
;;;  s : string?
;;; Returns a vector of the characters in \`s\`.
;;; @category string, vectors, vector->string, string->list, string->number, string->words
(define-export string->vector (js-var "prelude_stringToVector"))

;;; (vector->string v) -> string?
;;;  v : vector?
;;; Returns a string made by joining the characters in \`v\` together.
;;; @category vectors, string->vector, vector->list
(define-export vector->string (js-var "prelude_vectorToString"))

;;; (string-contains s1 s2) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;; Returns \`#t\` if and only if string \`s1\` contains string \`s2\`.
;;; @category string, string=?, string>=?, string>?, string<=?, string<?, string-ci=?, string-ci>=?, string-ci>?, string-ci<=?, string-ci<?
(define-export string-contains (js-var "prelude_stringContains"))

;;; (string-split s sep) -> list?
;;;  s : string?
;;;  sep : string?
;;; Returns a list of strings obtained by splitting \`s\` at occurrences of \`sep\`.
;;; One \`sep\` at each end of \`s\` is ignored, so it does not produce an empty
;;; string in the result; a string that is nothing but \`sep\` splits into
;;; nothing at all.
;;; @category string, string-downcase, string-upcase, string-foldcase, substring, string-split-vector
(define-export string-split (js-var "prelude_stringSplit"))

;;; (string-split-vector s sep) -> vector?
;;;  s : string?
;;;  sep : string?
;;; Returns a vector of strings obtained by splitting \`s\` at occurrences of \`sep\`.
;;; One \`sep\` at each end of \`s\` is ignored, so it does not produce an empty
;;; string in the result; a string that is nothing but \`sep\` splits into
;;; nothing at all.
;;; @category string, vectors, string-downcase, string-upcase, string-foldcase, substring, string-split 
(define-export string-split-vector (js-var "prelude_stringSplitVector"))

;;; (vector? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is a vector.
;;; @category typecheck, vectors, predicates, pair?, list?, null?, procedure?, function?, ref?, rex?, void?
(define-export vector? (js-var "prelude_vectorQ"))

;;; (vector & v1) -> vector?
;;;  v1 : any
;;; Returns a vector consisting of the values \`v1\`, \`v2\`, ...
;;; @category vectors, list, pair, string, regex, void
(define-export vector (js-var "prelude_vector"))

;;; (make-vector k v) -> vector?
;;;  k : nonnegative-integer?
;;;  v : any
;;; Returns a vector of length \`k\` with each element set to \`v\`.
;;; @category vectors, make-list, make-string, nonnegative-integer?
(define-export make-vector (js-var "prelude_makeVector"))

;;; (vector-length v) -> integer?
;;;  v : vector?
;;; Returns the length of vector \`v\`.
;;; @category vectors, vector-range, vector-ref, string-length, index-of, length, range
(define-export vector-length (js-var "prelude_vectorLength"))

;;; (vector-ref v n) -> any
;;;  v : vector?
;;;  n : integer?
;;;   a valid index into v
;;; Returns the value at index \`n\` of vector \`v\`.
;;; @category vectors, index-of, length, range, string-length, vector-length, vector-range
(define-export vector-ref (js-var "prelude_vectorRef"))

;;; (vector-set! v n x) -> void?
;;;  v : vector?
;;;  n : integer?
;;;   a valid index into v
;;;  x : any
;;; Sets the value at index \`n\` of vector \`v\` to \`x\`.
;;; @category vectors, mutation, predicates, vector-append, vector-fill!, vector-filter, vector-for-each, vector-map, vector-map!
(define-export vector-set! (js-var "prelude_vectorSet"))

;;; (vector-fill! v x) -> void?
;;;  v : vector?
;;;  x : any
;;; Sets each element of vector \`v\` to \`x\`.
;;; @category vectors, mutation, predicates, vector-append, vector-filter, vector-for-each, vector-map, vector-map!, vector-set!
(define-export vector-fill! (js-var "prelude_vectorFill"))

;;; (vector->list v) -> list?
;;;  v : vector?
;;; Returns a list consisting of the values in vector \`v\`.
;;; @category list, list creation, vectors, list->vector, vector->string
(define-export vector->list (js-var "prelude_vectorToList"))

;;; (list->vector l) -> vector?
;;;  l : list?
;;; Returns a vector consisting of the values in list \`l\`.
;;; @category list, list manipulation, association list, vectors, list->vector, vector->list
(define-export list->vector (js-var "prelude_listToVector"))

;;; (vector-range n1 & args) -> vector?
;;;  n1 : integer?
;;;  args : integer?
;;; Can be called with one, two, or three arguments, all of which are integers.
;;; (vector-range end) returns a vector containing the numbers from 0 to \`end\` (exclusive).
;;; (vector-range beg end) returns a vector containing the numbers from \`beg\` to \`end\`
;;; (exclusive). (vector-range beg end step) returns a vector containing the numbers from
;;; \`beg\` to \`end\` (exclusive) with a step size of \`step\`. \`step\` must be non-zero
;;; to avoid an infinite loop.
;;; @category vectors,  index-of, length, range, string-length, vector-length, vector-ref 
(define-export vector-range (js-var "prelude_vectorRange"))

;;; (vector-append & v1) -> vector?
;;;  v1 : vector?
;;; Returns a new vector containing the elements of \`v1\`, ..., \`vk\` in order.
;;; @category vectors, vector-fill!, vector-filter, vector-for-each, vector-map, vector-map!, vector-set!
(define-export vector-append (js-var "prelude_vectorAppend"))

;;; (vector-copy v [start] [end]) -> vector?
;;;  v : vector?
;;;  start : integer?
;;;   where the copy begins; 0 <= start <= end <= (vector-length v), and defaults to 0
;;;  end : integer?
;;;   where the copy ends; defaults to the length of \`v\`
;;; Returns a new vector holding the elements of \`v\` from index \`start\` (inclusive) to index \`end\` (exclusive), or to the end of \`v\` when \`end\` is left out. The result is a new vector, so \`vector-set!\` on one does not affect the other; its elements are the same values, so a mutable element -- a vector, a \`ref\` or a map -- is still shared.
;;; @category vectors, vector-append, vector-fill!, vector-filter, vector-length, vector-ref, list-take, substring
(define-export vector-copy (js-var "prelude_vectorCopy"))

;;; (procedure? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is a procedure.
;;; @category typecheck, predicates, function?, pair?, list?, null?, ref?, rex?, vector?, void?
(define-export procedure? (js-var "prelude_procedureQ"))

;;; (function? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is a function. The same test as \`procedure?\`.
;;; @category typecheck, predicates, procedure?, pair?, list?, null?, ref?, rex?, vector?, void?
(define-export function? (js-var "prelude_procedureQ"))

;;; (string-map f s) -> string?
;;;  f : procedure?
;;;  s : string?
;;; Returns a new string containing the results of applying \`f\` to each character of \`s\`.
;;; @category string, make-string, string-append, map, vector-map, vector-map!
(define-export string-map
  (lambda (f s)
    (list->string (map f (string->list s)))))

;; N.B., internal helpers for n-ary map, andmap and ormap: given a list of
;; lists, collect the cars (heads) or cdrs (tails) of each, or ask whether the
;; walk is done. Natives, since they never call back into Scheme and run once
;; per element (#787). Undocumented (like all-satisfy?) so the contract-check
;; codegen leaves them alone: a contract here would be checked on every step.
(define-export lists-cars (js-var "prelude_listsCars"))

(define-export lists-cdrs (js-var "prelude_listsCdrs"))

(define-export lists-done? (js-var "prelude_listsDone"))

;; N.B., the \`-onto\` helpers below (map-onto, filter-onto, fold-right-onto)
;; exist so that map, filter, fold-right, and reduce-right recurse in *tail*
;; position. Written naively they held one live frame per element and blew
;; past Fiber.maxCallStackDepth at ~10,000 elements -- a 100x100 image (#453).
;;
;; Two rules govern where such a helper may go, both learned the hard way:
;;
;;   1. Define it at the top level, and never as a \`let\`-bound lambda inside
;;      the function it serves. A tail call *replaces* the caller's frame, so
;;      tail-calling a helper built at call time pops the frame that was hiding
;;      the library's insides. That used to spill map's \`cond\` into the
;;      student's reduction trace: a closure built at call time was not marked
;;      as library code. Since #476 it is (a closure takes the origin of the
;;      frame that built it -- see ClsHandler), and since #478 the shield
;;      survives the tail call itself (see Frame.hidden), so the machine now
;;      holds this rather than the rule; keeping the helpers at the top level
;;      is still clearer.
;;   2. Put it *above* the neighbouring \`;;;\` docstring block, never between
;;      that block and the function it documents -- a docstring binds to the
;;      define directly below it. Since #479 the compiler checks this, so
;;      getting it wrong stops the library from loading rather than handing
;;      the helper someone else's contract.
;;
;; They are undocumented (like lists-cars above) so the codegen leaves them
;; alone, which also means map's own contract is checked once per call rather
;; than once per element.
(define-export map-onto
  (lambda (f lsts acc)
    (cond
      ;; N.B., lists-done? holds for no lists at all, and all-satisfy? is
      ;; vacuously true, so \`(map f)\` lands here and yields null.
      [(lists-done? lsts)
       (if (all-satisfy? null? lsts)
           (reverse acc)
           (error "map: all lists must have the same length"))]
      [else (map-onto f (lists-cdrs lsts)
                      (cons (apply f (lists-cars lsts)) acc))])))

; N.B., map-onto for exactly one list, which calls \`f\` directly rather than
; through lists-cars and apply (#787). andmap and ormap use all-satisfy? and
; some-satisfy? the same way.
(define-export map-one-onto
  (lambda (f l acc)
    (if (null? l)
        (reverse acc)
        (map-one-onto f (cdr l) (cons (f (car l)) acc)))))

;;; (map f & l) -> list?
;;;  f : procedure?
;;;  l : list?
;;; Returns a new list containing the results of applying \`f\` to each element of \`l\`. When several lists are given, \`f\` is applied element-wise across them and all lists must have the same length.
;;; @category list, list manipulation, association list, andmap, ormap, reduce, reduce-right, set-maximum-recursion-depth!, string-map, vector-map, vector-map!
(define-export map
  (lambda (f & lsts)
    (match lsts
      [(cons l null) (map-one-onto f l null)]
      [_ (map-onto f lsts null)])))

; N.B., filter's tail-recursive worker; see the note above map-onto.
(define-export filter-onto
  (lambda (f l acc)
    (cond
      [(null? l) (reverse acc)]
      [(f (car l)) (filter-onto f (cdr l) (cons (car l) acc))]
      [else (filter-onto f (cdr l) acc)])))

;;; (filter f l) -> list?
;;;  f : procedure?
;;;  l : list?
;;; Returns a new list containing the elements of \`l\` for which \`f\` returns \`#t\`.
;;; @category list, list manipulation, association list, andmap, apply, fold, fold-left, fold-right, for-range, list-of, map, ormap, reduce, reduce-right, tally
(define-export filter
  (lambda (f l)
    (filter-onto f l null)))

; N.B., andmap's and ormap's tail-recursive workers; see the note above
; map-onto, whose shape and length check these copy. They are not named \`-onto\`
; because there is nothing to accumulate onto: each stops as soon as one element
; decides the answer, so the answer *is* the return value.
;
; N.B., all-satisfy? and some-satisfy? above are the single-list versions of
; exactly these walks. Resist folding the two spellings together: those two are
; contract-support infrastructure and stay undocumented, while andmap and ormap
; are documented, so they are separate definitions that *call* them -- one
; contracted wrapper around uncontracted internals, which is fine.
(define-export andmap-lists
  (lambda (f lsts)
    (cond
      ;; N.B., as in map-onto, \`(andmap f)\` lands here and yields #t.
      [(lists-done? lsts)
       (if (all-satisfy? null? lsts)
           #t
           (error "andmap: all lists must have the same length"))]
      [(apply f (lists-cars lsts)) (andmap-lists f (lists-cdrs lsts))]
      [else #f])))

;;; (andmap f & l) -> boolean?
;;;  f : procedure?
;;;   takes one element from each list and returns a boolean
;;;  l : list?
;;; Returns \`#t\` if and only if \`f\` returns \`#t\` for every element of \`l\`, stopping at the first element for which it does not. An empty list, or no list at all, yields \`#t\`. When several lists are given, \`f\` is applied element-wise across them and all lists must have the same length.
;;; @category list, list manipulation, boolean/logic, ormap, all-of, any-of, filter, list-of, map
(define-export andmap
  (lambda (f & lsts)
    (match lsts
      [(cons l null) (all-satisfy? f l)]
      [_ (andmap-lists f lsts)])))

; N.B., ormap's worker; see andmap-lists above.
(define-export ormap-lists
  (lambda (f lsts)
    (cond
      [(lists-done? lsts)
       (if (all-satisfy? null? lsts)
           #f
           (error "ormap: all lists must have the same length"))]
      [(apply f (lists-cars lsts)) #t]
      [else (ormap-lists f (lists-cdrs lsts))])))

;;; (ormap f & l) -> boolean?
;;;  f : procedure?
;;;   takes one element from each list and returns a boolean
;;;  l : list?
;;; Returns \`#t\` if and only if \`f\` returns \`#t\` for at least one element of \`l\`, stopping at the first element for which it does. An empty list, or no list at all, yields \`#f\`. When several lists are given, \`f\` is applied element-wise across them and all lists must have the same length.
;;; @category list, list manipulation, boolean/logic, andmap, all-of, any-of, filter, list-of, map
(define-export ormap
  (lambda (f & lsts)
    (match lsts
      [(cons l null) (some-satisfy? f l)]
      [_ (ormap-lists f lsts)])))

;;; (fold f v l) -> any
;;;  f : procedure?
;;;  v : any
;;;  l : list?
;;; Returns the result of accumulating the result of applying \`f\` to each element of \`l\`, starting with initial value \`v\`. The function \`f\` takes two arguments, the first is the accumulated value and the second is the current element.
;;; @category list, list manipulation, association list, fold-left, fold-right, for-range, list-of, map, reduce, reduce-left, reduce-right, apply, filter
(define-export fold
  (lambda (f v l)
    (if (null? l)
        v
        (fold f (f v (car l)) (cdr l)))))

;;; (reduce f l) -> any
;;;  f : procedure?
;;;  l : list?
;;; Like \`fold\` but uses the first element of \`l\` as the initial value.
;;; @category list, list manipulation, reduce-left, reduce-right, apply, filter, fold, fold-left, fold-right, for-range, list-of, map, set-maximum-recursion-depth!
(define-export reduce
  (lambda (f l)
    (fold f (car l) (cdr l))))

;;; (fold-left f v l) -> any
;;;  f : procedure?
;;;  v : any
;;;  l : list?
;;; Like \`fold\`, but the combining function \`f\` takes the current element as its first argument and the accumulated value as its second.
;;; @category list, list manipulation, association list, fold, fold-right, for-range, list-of, map, reduce, reduce-left, reduce-right, apply, filter
(define-export fold-left
  (lambda (f v l)
    (if (null? l) v (fold-left f (f (car l) v) (cdr l)))))

; N.B., reduce-left repeats reduce's body rather than calling it, deliberately
; (#664, #712): the point of the name is to pin the leftward direction while
; \`reduce\` stays free to change its implementation. Delegating would also
; re-label the empty-list error as \`(reduce)\`, which both test suites pin.

;;; (reduce-left f l) -> any
;;;  f : procedure?
;;;  l : list?
;;; Like \`reduce\`, with the leftward direction of the fold fixed in the name: the combining function \`f\` takes the accumulated value as its first argument and the current element as its second.
;;; @category list, list manipulation, reduce, reduce-right, apply, filter, fold, fold-left, fold-right, for-range, list-of, map, set-maximum-recursion-depth!
(define-export reduce-left
  (lambda (f l)
    (fold f (car l) (cdr l))))

; N.B., fold-right's and reduce-right's tail-recursive worker: \`rev\` is the
; list reversed, so walking it forwards combines from the right end inwards --
; and so \`f\` is applied to the rightmost element first, exactly as the naive
; nesting did. See the note above map-onto.
(define-export fold-right-onto
  (lambda (f acc rev)
    (if (null? rev)
        acc
        (fold-right-onto f (f (car rev) acc) (cdr rev)))))

;;; (fold-right f v l) -> any
;;;  f : procedure?
;;;  v : any
;;;  l : list?
;;; Returns the result of accumulating the result of applying \`f\` to each element of \`l\` in reverse order, starting with initial value \`v\`. The function \`f\` takes two arguments, the first is the current element and the second is the accumulated value.
;;; @category list, list manipulation, association list, fold, fold-left, for-range, list-of, map, reduce, reduce-left, reduce-right, apply, filter
(define-export fold-right
  (lambda (f v l)
    (fold-right-onto f v (reverse l))))

;;; (reduce-right f l) -> any
;;;  f : procedure?
;;;  l : list?
;;; Like \`fold-right\` but uses the last element of \`l\` as the initial value.
;;; @category list, list manipulation, reduce, reduce-left, apply, filter, fold, fold-left, fold-right, for-range, list-of, map, set-maximum-recursion-depth!
(define-export reduce-right
  (lambda (f l)
    (match (reverse l)
      [(cons x null) x]
      [(cons x rest) (fold-right-onto f x rest)])))

;;; (tally lst pred?) -> integer?
;;;  lst : list?
;;;  pred? : procedure?
;;;   returns \`#t\` for an element that should be counted
;;; Returns the number of elements of \`lst\` for which \`pred?\` returns \`#t\`.
;;; @category list, list manipulation, filter, index-of, length, map, tally-value
(define-export tally
  (lambda (lst pred?)
    (length (filter pred? lst))))

;;; (tally-value lst value) -> integer?
;;;  lst : list?
;;;  value : any
;;; Returns the number of times \`value\` appears in \`lst\`, compared with \`equal?\`.
;;; @category list, list manipulation, equal?, index-of, length, tally, tally-all, member?
(define-export tally-value
  (lambda (lst value)
    (tally lst (lambda (x) (equal? x value)))))

;;; (vector-map f & v) -> vector?
;;;  f : procedure?
;;;  v : vector?
;;; Returns a new vector containing the results of applying \`f\` to each element of \`v1\`, ..., \`vk\` in a element-wise fashion.
;;; @category vectors, map, string-map, vector-append, vector-fill!, vector-filter, vector-for-each, vector-map!, vector-set!
(define-export vector-map
  (lambda (f & vs)
    (match vs
      ;; The one-vector case -- overwhelmingly the common one, and the one
      ;; \`pixel-map\` drives -- fills a result vector directly, rather than
      ;; routing a whole image through a list and back (#453). The k-vector
      ;; case still does, since \`map\` is what defines element-wise behavior
      ;; across several vectors.
      [(cons v null)
       (let ([result (make-vector (vector-length v) void)])
         (begin
           (for-range (lambda (i) (vector-set! result i (f (vector-ref v i))))
             0 (vector-length v))
           result))]
      [_ (list->vector (apply map (cons f (map vector->list vs))))])))

;;; (vector-map! f v) -> void?
;;;  f : procedure?
;;;  v : vector?
;;; Mutates \`v\` in place, replacing each element with the result of applying \`f\` to it.
;;; @category vectors, mutation, predicates, map, string-map, vector-append, vector-fill!, vector-filter, vector-for-each, vector-map, vector-set!
(define-export vector-map!
  (lambda (f v)
    (for-range (lambda (i) (vector-set! v i (f (vector-ref v i))))
      0 (vector-length v))))

;;; (vector-for-each f v) -> void?
;;;  f : procedure?
;;;  v : vector?
;;; Runs \`f\` on each element of \`v\` in order, for its side effects.
;;; @category vectors, vector-append, vector-fill!, vector-filter, vector-map, vector-map!, vector-set!
(define-export vector-for-each
  (lambda (f v)
    (for-range (lambda (i) (f (vector-ref v i)))
      0 (vector-length v))))

;;; (for-range f beg end) -> void?
;;;  f : procedure?
;;;  beg : number?
;;;  end : number?
;;; Runs \`f\` on each integer in the range \`[beg, end)\`. \`f\` takes one argument, the current value of integer.
;;; @category other, fold-left, fold-right, list-of, map, reduce, reduce-right, apply, filter
(define-export for-range
  (lambda (f beg end)
    (cond
      [(< beg end) (begin (f beg) (for-range f (+ beg 1) end))]
      [(> beg end) (begin (f beg) (for-range f (- beg 1) end))]
      [else void])))

;;; (vector-filter f v) -> vector?
;;;  f : procedure?
;;;  v : vector?
;;; Returns a new vector containing the elements of \`v\` for which \`f\` returns \`#t\`.
;;; @category vectors, vector-append, vector-fill!, vector-for-each, vector-map, vector-map!, vector-set!
(define-export vector-filter
  (lambda (f v)
    (list->vector (filter f (vector->list v)))))

;;; (void? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is the void value.
;;; @category predicates, typecheck, pair?, list?, null?, procedure?, function?, ref?, vector?
(define-export void? (js-var "prelude_voidQ"))

;;; (compose & f1) -> procedure?
;;;  f1 : procedure?
;;; Returns a new procedure that is the composition of the given functions, _i.e._, \`f(x) = f1(f2(...(fk(x))))\`.
;;; @category function composition, all-of, any-of, =-eps, o, |>, l-s, r-s, id
(define-export compose
  (lambda (& fs)
    (lambda (x)
      (fold-right (lambda (g acc) (g acc)) x fs))))

;;; (o & f) -> procedure?
;;;  f : procedure?
;;; A synonym for \`compose\`.
;;; @category function composition, all-of, any-of, compose, =-eps, |>, l-s, r-s, id
(define-export o
  (lambda (& fs)
    (apply compose fs)))

;;; (|> v & f1) -> any
;;;  v : any
;;;  f1 : procedure?
;;; Returns the result of applying the given function in sequence, starting with initial value \`v\`, _i.e._, \`(fk (fk-1(...(f1 v)))\`.
;;; @category function composition, all-of, any-of, compose, =-eps, o, l-s, r-s, id
(define-export |>
  (lambda (v & fs)
    (fold (lambda (acc f) (f acc)) v fs)))

;;; (l-s f x) -> procedure?
;;;  f : procedure?
;;;  x : any
;;; Returns a procedure that takes one argument \`y\` and computes \`(f x y)\`, _i.e._, \`f\` with its left argument fixed to \`x\`. \`((l-s - 10) 3)\` is \`7\`.
;;; @category function composition, compose, o, |>, r-s, id, Sfv*
(define-export l-s
  (lambda (f x)
    (lambda (y) (f x y))))

;;; (r-s f x) -> procedure?
;;;  f : procedure?
;;;  x : any
;;; Returns a procedure that takes one argument \`y\` and computes \`(f y x)\`, _i.e._, \`f\` with its right argument fixed to \`x\`. \`((r-s - 10) 3)\` is \`-7\`.
;;; @category function composition, compose, o, |>, l-s, id, Sf*v
(define-export r-s
  (lambda (f x)
    (lambda (y) (f y x))))

;;; (id val) -> any
;;;  val : any
;;; Returns \`val\` itself. The identity function.
;;; @category function composition, compose, o, |>, l-s, r-s
(define-export id
  (lambda (val)
    val))

;;; (range n1 & args) -> list?
;;;  n1 : integer?
;;;  args : integer?
;;; Can be called with one, two, or three arguments, all of which are integers.
;;; (range end) returns a list containing the numbers from 0 to \`end\` (exclusive).
;;; (range beg end) returns a list containing the numbers from \`beg\` to \`end\`
;;; (exclusive). (range beg end step) returns a list containing the numbers from
;;; \`beg\` to \`end\` (exclusive) with a step size of \`step\`. \`step\` must be non-zero
;;; to avoid an infinite loop.
;;; @category list, list creation, append, list-drop, list-tail, list-take, make-list, reverse, sort, index-of, length, string-length, vector-length, vector-range, vector-ref 
(define-export range (js-var "prelude_range"))

;;; (random n) -> number?
;;;  n : positive-integer?
;;; Returns a random number in the range 0 to n (exclusive).
;;; @category other, positive-integer?
(define-export random (js-var "prelude_random"))

;;; (ignore v) -> void?
;;;  v : any
;;; Suppresses the output of value \`v\` to the page.
;;; @category other
(define-export ignore (js-var "prelude_ignore"))

;;; (probe v) -> any
;;;  v : any
;;; Returns \`v\`, and prints it to the Debug Console, which the View menu opens
;;; (or to standard error on the command line, and to the browser's own console
;;; in a reading). Wrap any part of an expression in it to see the value of that
;;; part: \`(+ 1 (probe (* 2 3)))\` prints \`6\` and is still \`7\`. It prints no more
;;; than the first 2,000 characters.
;;; @category other, ignore
(define-export probe (js-var "prelude_probe"))

;;; (dark-mode?) -> boolean?
;;; Returns \`#t\` if and only if the page is in dark mode, so that a program can choose colors that suit it, ex. \`(if (dark-mode?) "white" "black")\`. The answer is for the moment of the call: after switching between light and dark, run the program again to see the difference. Always \`#f\` outside of a browser.
;;; @category other, color, predicates
(define-export dark-mode? (js-var "prelude_darkModeQ"))

;;; (set-maximum-recursion-depth! n) -> void?
;;;  n : integer?
;;;   a whole number between 1 and 200000
;;; Sets the maximum recursion depth of Scamper to \`n\`, in effect until the program is run again. Note that tail call-optimized functions do _not_ count towards this limit. Each level of recursion costs memory, so a very deep limit may exhaust it before it is reached.
;;; @category mutation, predicates, map, reduce, reduce-right
(define-export set-maximum-recursion-depth! (js-var "prelude_setMaximumRecursionDepth"))

;;; (string->words s) -> list?
;;;  s : string?
;;; Returns a list of the words in \`s\`, stripping whitespace and punctuation.
;;; @category string, string->list, string->number, string->vector, string->chars, string->lines
(define-export string->words (js-var "prelude_stringToWords"))

;;; (ref v) -> ref?
;;;  v : any
;;; Returns a reference cell initially containing \`v\`.
;;; @category other
(define-export ref (js-var "prelude_ref"))

;;; (ref? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only \`v\` is a reference cell.
;;; @category typecheck, predicates, pair?, list?, null?, procedure?, function?, rex?, vector?, void?
(define-export ref? (js-var "prelude_isRef"))

;;; (deref r) -> any
;;;  r : ref?
;;; Returns the value contained in reference cell \`r\`.
;;; @category other, assoc-ref, list-ref, ref-set!, string-ref
(define-export deref (js-var "prelude_deref"))

;;; (ref-set! r v) -> void?
;;;  r : ref?
;;;  v : any
;;; Sets the value contained in reference cell \`r\` to \`v\`.
;;; @category mutation, assoc-ref, deref, list-ref, string-ref
(define-export ref-set! (js-var "prelude_refSet"))

;;; (make-hash & k1) -> hash?
;;;  k1 : any
;;; Returns a new map pairing \`k1\` with the value after it, \`k2\` with the value after that, and so on. Every key must be a string. This is the \`{k1 v1 ...}\` literal written as a call, so \`(make-hash)\` is the empty map \`{}\`.
;;; @category hashmap, hash-set, hash-ref, list->hash, hash-keys
(define-export make-hash (js-var "prelude_makeHash"))

;;; (hash? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a map, the kind of value a \`{ ... }\` literal or \`make-hash\` produces.
;;; @category hashmap, typecheck, predicates, make-hash, hash-ref, hash-set, hash-keys
(define-export hash? (js-var "prelude_hashQ"))

;;; (hash-ref h k) -> any
;;;  h : hash?
;;;  k : string?
;;; Returns the value that map \`h\` associates with key \`k\`. Raises an error if \`h\` has no such key; use \`hash-ref-or\` to supply a default instead.
;;; @category hashmap, hash-ref-or, hash-has-key?, hash-set, hash-keys
(define-export hash-ref (js-var "prelude_hashRef"))

;;; (hash-ref-or h k default) -> any
;;;  h : hash?
;;;  k : string?
;;;  default : any
;;; Returns the value that map \`h\` associates with key \`k\`, or \`default\` if \`h\` has no such key.
;;; @category hashmap, hash-ref, hash-has-key?, hash-set
(define-export hash-ref-or (js-var "prelude_hashRefOr"))

;;; (hash-has-key? h k) -> boolean?
;;;  h : hash?
;;;  k : string?
;;; Returns \`#t\` if and only if map \`h\` associates a value with key \`k\`.
;;; @category hashmap, typecheck, predicates, hash-ref, hash-ref-or, hash-keys
(define-export hash-has-key? (js-var "prelude_hashHasKeyQ"))

;;; (hash-set h k v) -> hash?
;;;  h : hash?
;;;  k : string?
;;;  v : any
;;; Returns a new map like \`h\` but with key \`k\` associated with \`v\`. \`h\` itself is unchanged.
;;; @category hashmap, hash-remove, hash-ref, hash-count
(define-export hash-set (js-var "prelude_hashSet"))

;;; (hash-set! h k v) -> void?
;;;  h : hash?
;;;  k : string?
;;;  v : any
;;; Mutates map \`h\` in place, associating key \`k\` with \`v\`. Unlike \`hash-set\`, no new map is made, so every binding that refers to \`h\` sees the change.
;;; @category hashmap, mutation, hash-set, hash-ref, hash-remove
(define-export hash-set! (js-var "prelude_hashSetBang"))

;;; (hash-remove h k) -> hash?
;;;  h : hash?
;;;  k : string?
;;; Returns a new map like \`h\` but with key \`k\` removed. \`h\` itself is unchanged, and removing a key that is not present is not an error.
;;; @category hashmap, hash-set, hash-ref, hash-count
(define-export hash-remove (js-var "prelude_hashRemove"))

;;; (hash-count h) -> integer?
;;;  h : hash?
;;; Returns the number of key-value pairs in map \`h\`.
;;; @category hashmap, hash-keys, hash-values, hash-set
(define-export hash-count (js-var "prelude_hashCount"))

;;; (hash-keys h) -> list?
;;;  h : hash?
;;; Returns a list of the keys of map \`h\`.
;;; @category hashmap, hash-values, hash->list, hash-count, hash-has-key?
(define-export hash-keys (js-var "prelude_hashKeys"))

;;; (hash-values h) -> list?
;;;  h : hash?
;;; Returns a list of the values of map \`h\`, in the same order as \`hash-keys\`.
;;; @category hashmap, hash-keys, hash->list, hash-count
(define-export hash-values (js-var "prelude_hashValues"))

;;; (hash->list h) -> list?
;;;  h : hash?
;;; Returns the contents of map \`h\` as a list of key-value pairs.
;;; @category hashmap, list->hash, hash-keys, hash-values
(define-export hash->list (js-var "prelude_hashToList"))

;;; (list->hash l) -> hash?
;;;  l : list?
;;; Returns a map built from \`l\`, a list of key-value pairs whose keys are strings. If a key appears more than once, the last pair wins.
;;; @category hashmap, hash->list, make-hash, hash-set, hash-keys
(define-export list->hash (js-var "prelude_listToHash"))

;;; null: list?
;;; The empty list.
;;; @category list, list creation, association list, constants
(define-export null (js-var "prelude_nullConst"))

;;; pi: number?
;;; The constant π.
;;; @category math, algebra, constants, acos, asin, atan, cos, sin, tan, π  
(define-export pi (js-var "prelude_piConst"))

;;; π: number?
;;; The constant π.
;;; @category math, algebra, constants, acos, asin, atan, cos, sin, tan, pi  
(define-export π (js-var "prelude_piConst"))

;;; void: void?
;;; The void value.
;;; @category constants, list, pair, vector
(define-export void (js-var "prelude_voidConst"))

;;; (with-file filename fn) -> any
;;;  filename : string?
;;;  fn : procedure?
;;; Loads \`filename\` from storage and passes its contents to \`fn\` as input. The output of \`fn\` is returned (and rendered to the screen if this is a top-level expression).
;;; @category other, with-file-chooser, with-handler, file->lines, file->string
(define-export with-file
  (lambda (filename fn)
    (fn ((js-var "prelude_blockOnReadFile") filename))))

;;; (with-file-chooser fn) -> void?
;;;  fn : procedure?
;;; Renders a file chooser widget. When the user selects a file, its contents are passed to \`fn\` as input. The output of \`fn\` is then rendered to the screen.
;;; @category interactive, with-file, with-handler, file->lines, file->string
(define-export with-file-chooser (js-var "prelude_withFileChooser"))

;;; (caar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(car (car v))\`.
;;; @category list, list manipulation, association list
(define-export caar (lambda (v) (car (car v))))

;;; (cadr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(car (cdr v))\`.
;;; @category list, list manipulation, association list
(define-export cadr (lambda (v) (car (cdr v))))

;;; (cdar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(cdr (car v))\`.
;;; @category list, list manipulation, association list
(define-export cdar (lambda (v) (cdr (car v))))

;;; (cddr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(cdr (cdr v))\`.
;;; @category list, list manipulation, association list
(define-export cddr (lambda (v) (cdr (cdr v))))

;;; (caaar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(car (car (car v)))\`.
;;; @category list, list manipulation, association list
(define-export caaar (lambda (v) (car (car (car v)))))

;;; (cadar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(car (cdr (car v)))\`.
;;; @category list, list manipulation, association list
(define-export cadar (lambda (v) (car (cdr (car v)))))

;;; (cdaar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(cdr (car (car v)))\`.
;;; @category list, list manipulation, association list
(define-export cdaar (lambda (v) (cdr (car (car v)))))

;;; (cddar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(cdr (cdr (car v)))\`.
;;; @category list, list manipulation, association list
(define-export cddar (lambda (v) (cdr (cdr (car v)))))

;;; (caadr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(car (car (cdr v)))\`.
;;; @category list, list manipulation, association list
(define-export caadr (lambda (v) (car (car (cdr v)))))

;;; (caddr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(car (cdr (cdr v)))\`.
;;; @category list, list manipulation, association list
(define-export caddr (lambda (v) (car (cdr (cdr v)))))

;;; (cdadr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(cdr (car (cdr v)))\`.
;;; @category list, list manipulation, association list
(define-export cdadr (lambda (v) (cdr (car (cdr v)))))

;;; (cdddr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(cdr (cdr (cdr v)))\`.
;;; @category list, list manipulation, association list
(define-export cdddr (lambda (v) (cdr (cdr (cdr v)))))

;;; (caaaar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(car (car (car (car v))))\`.
;;; @category list, list manipulation, association list
(define-export caaaar (lambda (v) (car (car (car (car v))))))

;;; (cadaar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(car (cdr (car (car v))))\`.
;;; @category list, list manipulation, association list
(define-export cadaar (lambda (v) (car (cdr (car (car v))))))

;;; (cdaaar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(cdr (car (car (car v))))\`.
;;; @category list, list manipulation, association list
(define-export cdaaar (lambda (v) (cdr (car (car (car v))))))

;;; (cddaar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(cdr (cdr (car (car v))))\`.
;;; @category list, list manipulation, association list
(define-export cddaar (lambda (v) (cdr (cdr (car (car v))))))

;;; (caadar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(car (car (cdr (car v))))\`.
;;; @category list, list manipulation, association list
(define-export caadar (lambda (v) (car (car (cdr (car v))))))

;;; (caddar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(car (cdr (cdr (car v))))\`.
;;; @category list, list manipulation, association list
(define-export caddar (lambda (v) (car (cdr (cdr (car v))))))

;;; (cdadar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(cdr (car (cdr (car v))))\`.
;;; @category list, list manipulation, association list
(define-export cdadar (lambda (v) (cdr (car (cdr (car v))))))

;;; (cdddar v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(cdr (cdr (cdr (car v))))\`.
;;; @category list, list manipulation, association list
(define-export cdddar (lambda (v) (cdr (cdr (cdr (car v))))))

;;; (caaadr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(car (car (car (cdr v))))\`.
;;; @category list, list manipulation, association list
(define-export caaadr (lambda (v) (car (car (car (cdr v))))))

;;; (cadadr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(car (cdr (car (cdr v))))\`.
;;; @category list, list manipulation, association list
(define-export cadadr (lambda (v) (car (cdr (car (cdr v))))))

;;; (cdaadr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(cdr (car (car (cdr v))))\`.
;;; @category list, list manipulation, association list
(define-export cdaadr (lambda (v) (cdr (car (car (cdr v))))))

;;; (cddadr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(cdr (cdr (car (cdr v))))\`.
;;; @category list, list manipulation, association list
(define-export cddadr (lambda (v) (cdr (cdr (car (cdr v))))))

;;; (caaddr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(car (car (cdr (cdr v))))\`.
;;; @category list, list manipulation, association list
(define-export caaddr (lambda (v) (car (car (cdr (cdr v))))))

;;; (cadddr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(car (cdr (cdr (cdr v))))\`.
;;; @category list, list manipulation, association list
(define-export cadddr (lambda (v) (car (cdr (cdr (cdr v))))))

;;; (cdaddr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(cdr (car (cdr (cdr v))))\`.
;;; @category list, list manipulation, association list
(define-export cdaddr (lambda (v) (cdr (car (cdr (cdr v))))))

;;; (cddddr v) -> any
;;;  v : (or/p pair? nonempty-list?)
;;; Equivalent to \`(cdr (cdr (cdr (cdr v))))\`.
;;; @category list, list manipulation, association list
(define-export cddddr (lambda (v) (cdr (cdr (cdr (cdr v))))))

;;; (char=? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns \`#t\` if and only \`c1\`, \`c2\`, ... are all equivalent characters.
;;; @category char, predicates, char>=?, char>?, char<=?, char<?
(define-export char=? (js-var "prelude_char=?"))

;;; (char<? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns \`#t\` if and only \`c1\`, \`c2\`, ... have strictly increasing character values.
;;; @category char, predicates, char=?, char>=?, char>?, char<=?
(define-export char<? (js-var "prelude_char<?"))

;;; (char>? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns \`#t\` if and only \`c1\`, \`c2\`, ... have strictly decreasing character values.
;;; @category char, predicates, char=?, char>=?, char<=?, char<?
(define-export char>? (js-var "prelude_char>?"))

;;; (char<=? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns \`#t\` if and only \`c1\`, \`c2\`, ... have non-decreasing character values.
;;; @category char, predicates, char=?, char>=?, char>?, char<?
(define-export char<=? (js-var "prelude_char<=?"))

;;; (char>=? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns \`#t\` if and only \`c1\`, \`c2\`, ... have non-increasing character values.
;;; @category char, predicates, char=?, char>?, char<=?, char<?
(define-export char>=? (js-var "prelude_char>=?"))

;;; (char-ci=? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns \`#t\` if and only \`c1\`, \`c2\`, ... are all equivalent characters, ignoring case.
;;; @category char, predicates, char-ci>=?, char-ci>?, char-ci<=?, char-ci<?
(define-export char-ci=? (js-var "prelude_char-ci=?"))

;;; (char-ci<? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns \`#t\` if and only \`c1\`, \`c2\`, ... have strictly increasing character values, ignoring case.
;;; @category char, predicates, char-ci=?, char-ci>=?, char-ci>?, char-ci<=?
(define-export char-ci<? (js-var "prelude_char-ci<?"))

;;; (char-ci>? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns \`#t\` if and only \`c1\`, \`c2\`, ... have strictly decreasing character values, ignoring case.
;;; @category char, predicates, char-ci=?, char-ci>=?, char-ci<=?, char-ci<?
(define-export char-ci>? (js-var "prelude_char-ci>?"))

;;; (char-ci<=? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns \`#t\` if and only \`c1\`, \`c2\`, ... have non-decreasing character values, ignoring case.
;;; @category char, predicates, char-ci=?, char-ci>=?, char-ci>?, char-ci<?
(define-export char-ci<=? (js-var "prelude_char-ci<=?"))

;;; (char-ci>=? c1 c2 & c3) -> boolean?
;;;  c1 : char?
;;;  c2 : char?
;;;  c3 : char?
;;; Returns \`#t\` if and only \`c1\`, \`c2\`, ... have non-increasing character values, ignoring case.
;;; @category char, predicates, char-ci=?, char-ci>?, char-ci<=?, char-ci<?
(define-export char-ci>=? (js-var "prelude_char-ci>=?"))

;;; (char-alphabetic? c) -> boolean?
;;;  c : char?
;;; Returns \`#t\` if and only \`c\` is an alphabetic character.
;;; @category typecheck, char, predicates, char-numeric?, char-lower-case?, char-upper-case?, char-whitespace?
(define-export char-alphabetic? (js-var "prelude_char-alphabetic?"))

;;; (char-numeric? c) -> boolean?
;;;  c : char?
;;; Returns \`#t\` if and only \`c\` is a numeric character.
;;; @category typecheck, char, predicates, char-alphabetic?, char-lower-case?, char-upper-case?, char-whitespace?
(define-export char-numeric? (js-var "prelude_char-numeric?"))

;;; (char-whitespace? c) -> boolean?
;;;  c : char?
;;; Returns \`#t\` if and only \`c\` is a whitespace character.
;;; @category typecheck, char, predicates, char-alphabetic?, char-numeric?, char-lower-case?, char-upper-case?
(define-export char-whitespace? (js-var "prelude_char-whitespace?"))

;;; (char-upper-case? c) -> boolean?
;;;  c : char?
;;; Returns \`#t\` if and only \`c\` is an upper-case character.
;;; @category typecheck, char, predicates, char-alphabetic?, char-numeric?, char-lower-case?, char-whitespace?
(define-export char-upper-case? (js-var "prelude_char-upper-case?"))

;;; (char-lower-case? c) -> boolean?
;;;  c : char?
;;; Returns \`#t\` if and only \`c\` is a lower-case character.
;;; @category char, predicates, char-alphabetic?, char-numeric?, char-upper-case?, char-whitespace?
(define-export char-lower-case? (js-var "prelude_char-lower-case?"))

;;; (string=? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns \`#t\` if and only \`s1\`, \`s2\`, ... are equivalent strings.
;;; @category string, predicates, string>=?, string>?, string<=?, string<?, string-contains
(define-export string=? (js-var "prelude_string=?"))

;;; (string<? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns \`#t\` if and only \`s1\`, \`s2\`, ... are in strictly lexicographically increasing order.
;;; @category string, predicates, string=?, string>=?, string>?, string<=?, string-contains
(define-export string<? (js-var "prelude_string<?"))

;;; (string>? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns \`#t\` if and only \`s1\`, \`s2\`, ... are in strictly lexicographically decreasing order.
;;; @category string, predicates, string=?, string>=?, string<=?, string<?, string-contains
(define-export string>? (js-var "prelude_string>?"))

;;; (string<=? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns \`#t\` if and only \`s1\`, \`s2\`, ... are in lexicographical order.
;;; @category string, predicates, string=?, string>=?, string>?, string<?, string-contains
(define-export string<=? (js-var "prelude_string<=?"))

;;; (string>=? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns \`#t\` if and only \`s1\`, \`s2\`, ... are in reverse lexicographical order.
;;; @category string, predicates, string=?, string>?, string<=?, string<?, string-contains
(define-export string>=? (js-var "prelude_string>=?"))

;;; (string-ci=? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns \`#t\` if and only \`s1\`, \`s2\`, ... are equivalent strings, ignoring case.
;;; @category string, predicates, string-ci>=?, string-ci>?, string-ci<=?, string-ci<?, string-contains
(define-export string-ci=? (js-var "prelude_string-ci=?"))

;;; (string-ci<? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns \`#t\` if and only \`s1\`, \`s2\`, ... are in strictly lexicographically increasing order, ignoring case.
;;; @category string, predicates, string-ci=?, string-ci>=?, string-ci>?, string-ci<=?, string-contains
(define-export string-ci<? (js-var "prelude_string-ci<?"))

;;; (string-ci>? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns \`#t\` if and only \`s1\`, \`s2\`, ... are in strictly lexicographically decreasing order, ignoring case.
;;; @category string, predicates, string-ci=?, string-ci>=?, string-ci<=?, string-ci<?, string-contains
(define-export string-ci>? (js-var "prelude_string-ci>?"))

;;; (string-ci<=? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns \`#t\` if and only \`s1\`, \`s2\`, ... are in lexicographical order, ignoring case.
;;; @category string, predicates, string-ci=?, string-ci>=?, string-ci>?, string-ci<?, string-contains
(define-export string-ci<=? (js-var "prelude_string-ci<=?"))

;;; (string-ci>=? s1 s2 & s3) -> boolean?
;;;  s1 : string?
;;;  s2 : string?
;;;  s3 : string?
;;; Returns \`#t\` if and only \`s1\`, \`s2\`, ... are in reverse lexicographical order, ignoring case.
;;; @category string, predicates, string-ci=?, string-ci>?, string-ci<=?, string-ci<?, string-contains
(define-export string-ci>=? (js-var "prelude_string-ci>=?"))
`],[`reactive`,`;;; Scamper's reactive functional programming library

;;; (html? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is an HTML element.
(define-export html? (js-var "html_isElement"))

;;; (button? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a button.
(define-export button? (js-var "html_buttonQ"))

;;; (subscription? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a subscription.
;;; @category reactive, html?
(define-export subscription? (js-var "reactive_subscriptionQ"))

;;; (reactive-scene initial view update & sub1) -> html?
;;;  initial : any
;;;  view : procedure?
;;;   takes a state and returns the scene that shows it.
;;;  update : procedure?
;;;   takes a message and a state and returns the new state.
;;;  sub1 : subscription?
;;; Creates a component that shows a scene and responds to events. It starts in the state \`initial\`, and shows what \`view\` returns for the current state. \`update\` handles all messages generated by the given subscriptions. The component is as big as its scene. On the command line, where there is no page to show it on, this does nothing.
;;; @category reactive, scene, html, html?, reactive-container, on-timer, on-mouse-click
(define-export reactive-scene (js-var "reactive_reactiveScene"))

;;; (reactive-container initial view update & sub1) -> html?
;;;  initial : any
;;;  view : any
;;;   function? takes a state as input and outputs an HTML element, a drawing, or a scene as output.
;;;  update : any
;;;   function? takes a message and state as input and returns a new state as output.
;;;  sub1 : subscription?
;;; Creates a reactive HTML container. The container renders a model with the given \`initial\` value and \`view\` function. The \`view\` function outputs what the container displays: an HTML tree, a drawing, or a scene. The \`update\` function handles all messages generated by the given subscriptions.
;;; @category reactive, html, html?, reactive-scene
(define-export reactive-container (js-var "reactive_reactiveContainer"))

;;; (on-button-click button) -> subscription?
;;;  button : button?
;;; Returns a subscription that emits a message of the form \`(event-button-click id)\` whenever the given button is clicked. The \`id\` is the given button's id or \`void\` is no \`id\` assigned to the button.
;;; @category reactive, subscription?, on-mouse-click, on-mouse-hover
(define-export on-button-click (js-var "reactive_onButtonClick"))

;;; (on-mouse-click) -> subscription?
;;; Returns a subscription that emits a message of the form \`(event-mouse-click button x y)\` whenever the reactive element is clicked. \`button\` indicates which mouse button was clicked and \`(x, y)\` are the coordinates where the click occurred, relative to the element's top-left corner.
;;; @category reactive, subscription?, on-button-click, on-mouse-hover
(define-export on-mouse-click (js-var "reactive_onMouseClick"))

;;; (on-mouse-hover) -> subscription?
;;; Returns a subscription that emits a message of the form \`(event-mouse-hover x y)\` whenever the mouse moves over the reactive element. \`(x, y)\` are the coordinates of the mouse, relative to the element's top-left corner. Positions arriving faster than the component can process them are dropped; the most recent one is always delivered.
;;; @category reactive, subscription?, on-button-click, on-mouse-click
(define-export on-mouse-hover (js-var "reactive_onMouseHover"))

;;; (on-key-down) -> subscription?
;;; Returns a subscription that emits a message of the form \`(event-key-down key)\` whenever a key is pressed. \`key\` indicates the key that was pressed. Holding a key down repeats the message; if the component cannot keep up, the repeats it missed arrive as one, though the first press is always delivered.
;;; @category reactive, subscription?, on-key-up
(define-export on-key-down (js-var "reactive_onKeyDown"))

;;; (on-key-up) -> subscription?
;;; Returns a subscription that emits a message of the form \`(event-key-up key)\` whenever a key is released. \`key\` indicates the key that was released.
;;; @category reactive, subscription?, on-key-down
(define-export on-key-up (js-var "reactive_onKeyUp"))

;;; (on-timer interval) -> subscription?
;;;  interval : integer?
;;;   non-negative
;;; Returns a subscription that emits a message of the form \`(event-timer time elapsed)\` every \`interval\` milliseconds. \`time\` is the current time since the page was loaded and \`elapsed\` is the time since the last timer message, all in milliseconds. If the component cannot keep up, the ticks it missed arrive as a single message whose \`elapsed\` covers them all, so no time is lost.
;;; @category reactive, subscription?, on-note
(define-export on-timer (js-var "reactive_onTimer"))

;;; (on-note handlers) -> subscription?
;;;  handlers : vector?
;;; Returns a subscription that emits a message of the form \`(event-note id)\` whenever \`(note-event id)\` is played in a composition that users \`handlers\` to handle events.
;;; @category reactive, subscription?, on-timer
(define-export on-note (js-var "reactive_onNote"))
`],[`renderer`,';;; Renderers: procedures that decide how values are shown. A renderer you set applies to everything your program prints after it, also inside a list or another value.\n\n;;; (set-renderer! pred? render [category]) -> void?\n;;;  pred? : procedure?\n;;;   that takes a value and returns `#t` if `render` is for it\n;;;  render : procedure?\n;;;   that takes such a value and returns what to show in its place\n;;;  category : string?\n;;;   one of `"default"` (the default), `"debug"` or `"text"`: which choice in the View menu it is for\n;;; Shows every value that `pred?` accepts as what `render` returns for it. A string is shown without its quotes, and anything else, such as an image, as usual; to show the value itself as usual, return it. When several renderers accept a value, the last one set is used.\n;;;\n;;; Where only text can be shown, such as on the command line, a `"text"` renderer is used. Without one, a `"default"` renderer is used if it returns a string.\n;;;\n;;; A renderer runs when a value is drawn, which can be later than when it was printed, so what it returns should depend on nothing that changes. It cannot wait for something else, as `with-file` does, and it is stopped if it takes longer than a second.\n;;; @category renderers\n(define-export set-renderer! (js-var "renderer_setRenderer"))\n'],[`rex`,`;;; Regular expression functions

;;; (rex? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if \`v\` is a regex, \`#f\` otherwise.
;;; @category predicates, regexes, typecheck, rex-matches?, pair?, list?, procedure?, function?, ref?, vector?
(define-export rex? (js-var "rex_isRegex"))

;;; (rex-empty) -> rex?
;;; Returns a regex that matches the empty string, and only the empty string.
;;; @category regexes, rex-empty, rex-none, rex-split-string, rex-string, rex->string
(define-export rex-empty (js-var "rex_rexEmpty"))

;;; (rex-none) -> rex?
;;; Returns a regex that matches nothing at all: no string matches it, not even the empty string.
;;; @category regexes, rex-empty, rex-any-of, rex-char-set
(define-export rex-none (js-var "rex_rexNone"))

;;; (rex-string s) -> rex?
;;;  s : string?
;;; Returns a regex that matches the exact string \`s\`.
;;; @category regexes, rex-empty, rex-split-string, rex->string
(define-export rex-string (js-var "rex_rexString"))

;;; (rex-repeat r) -> rex?
;;;  r : rex?
;;; Returns a regex that matches one or more repetitions of the regex \`r\`.
;;; @category regexes, rex-concat, rex-repeat-o
(define-export rex-repeat (js-var "rex_rexRepeat"))

;;; (rex-repeat-0 r) -> rex?
;;;  r : rex?
;;; Returns a regex that matches zero or more repetitions of the regex \`r\`.
;;; @category regexes, rex-concat, rex-repeat
(define-export rex-repeat-0 (js-var "rex_rexRepeat0"))

;;; (rex-concat & xs) -> rex?
;;;  xs : rex?
;;; Returns a regex that matches the concatenation of the regexes \`xs\` in order.
;;; @category regexes, rex-repeat, rex-repeat-o
(define-export rex-concat (js-var "rex_rexConcat"))

;;; (rex-any-char) -> rex?
;;; Returns a regex that matches any single character.
;;; @category regexes, rex-char-antiset, rex-char-range, rex-char-set
(define-export rex-any-char (js-var "rex_rexAnyChar"))

;;; (rex-char-set s) -> rex?
;;;  s : string?
;;; Returns a regex that matches any single character in the string \`s\`.
;;; With no characters to choose from, the result is \`(rex-none)\`.
;;; @category regexes, rex-any-char, rex-char-antiset, rex-char-range, rex-none
(define-export rex-char-set (js-var "rex_rexCharSet"))

;;; (rex-char-antiset s) -> rex?
;;;  s : string?
;;; Returns a regex that matches any single character not in the string \`s\`.
;;; @category regexes, rex-any-char, rex-char-range, rex-char-set
(define-export rex-char-antiset (js-var "rex_rexCharAntiset"))

;;; (rex-char-range start end) -> rex?
;;;  start : char?
;;;  end : char?
;;; Returns a regex that matches any single character in the inclusive range from \`start\` to \`end\`.
;;; @category regexes, rex-any-char, rex-char-antiset, rex-char-set
(define-export rex-char-range (js-var "rex_rexCharRange"))

;;; (rex-any-of & xs) -> rex?
;;;  xs : rex?
;;; Returns a regex that matches any one of the regexes \`xs\`.
;;; With no regexes, the result is \`(rex-none)\`, which matches nothing.
;;; @category regexes, rex-optional, rex-none
(define-export rex-any-of (js-var "rex_rexAnyOf"))

;;; (rex-optional r) -> rex?
;;;  r : rex?
;;; Returns a regex that matches either the regex \`r\` or the empty string.
;;; @category regexes, rex-any-of
(define-export rex-optional (js-var "rex_rexOptional"))

;;; (regex pattern) -> rex?
;;;  pattern : string?
;;; Returns a regex that matches a Javascript regex \`pattern\`. See [the MDN documentation](https://developer.mozilla.org/en-US/docs/Web/JavaScript/Guide/Regular_expressions) for more details.
;;; @category regexes, list, pair, string, vector
(define-export regex (js-var "rex_rexRegex"))

;;; (rex-find-matches r s) -> list?
;;;  r : rex?
;;;  s : string?
;;; Returns a list of all non-overlapping matches of the regex \`r\` in the string \`s\`.
;;; @category regexes, rex-matches?, rex-split-string
(define-export rex-find-matches (js-var "rex_rexFindMatches"))

;;; (rex-matches? r s) -> boolean?
;;;  r : rex?
;;;  s : string?
;;; Returns \`#t\` if the regex \`r\` matches the entire string \`s\`, \`#f\` otherwise.
;;; @category predicates, regexes, typecheck, rex-find-matches, rex?
(define-export rex-matches? (js-var "rex_rexMatches"))

;;; (rex-split-string r s) -> list?
;;;  r : rex?
;;;  s : string?
;;; Splits the string \`s\` at each match of the regex \`r\` and returns a list of the resulting substrings.
;;; @category regexes, rex-empty, rex-string, rex->string, rex-find-matches
(define-export rex-split-string (js-var "rex_rexSplitString"))

;;; (rex->string r) -> string?
;;;  r : rex?
;;; Returns the Javascript regex string representation of the regex \`r\`.
;;; @category regexes, rex-empty, rex-split-string, rex-string
(define-export rex->string (js-var "rex_rexToString"))
`],[`runtime`,`; The interop layer: the \`##...##\` primitives expansion and contract insertion
; inject by reference. This is the one file allowed to write that shape (the
; reader's \`allowInternalNames\`, set by src/lib/index.ts); anywhere else, naming
; one is a parse error, reference as well as binding (#532).
;
; N.B., a \`;;;\` docstring here may not use an \`@example\` that calls one of
; these, nor an internal as a parameter or return predicate: those parts are
; re-parsed by the docstring sub-parsers (src/scheme/docstring/) with
; tokenizeAndParse's *default* options, which reject the name -- and that makes
; the whole docstring malformed, which is silently dropped (no contract, no docs
; entry). The signature line itself is hand-tokenized, so it may name one.
; Threading the option through those sub-parsers can wait until one is wanted.

(define-export ##mkPredFn## (js-var "runtime_mkPredFn"))

(define-export ##mkCtorFn## (js-var "runtime_mkCtorFn"))

(define-export ##mkGetFn## (js-var "runtime_mkGetFn"))

; Internal: builds the vector a vector literal [e1 ... ek] denotes, and the
; Javascript object a map literal {k1 v1 ... kn vn} denotes. Expansion rewrites
; every [...] / {...} into a call to these. They are internal (rather than the
; prelude's \`vector\`) so that a user binding cannot change what a literal means.
(define-export ##mkVec## (js-var "runtime_mkVec"))

(define-export ##mkObj## (js-var "runtime_mkObj"))

; Internal: raises a runtime error carrying its argument. Expansion injects it
; for a \`cond\` fall-through. It is internal (rather than the prelude's \`error\`)
; so that a user binding named \`error\` cannot change what those forms do.
(define-export ##error## (js-var "runtime_error"))

; Internal: aborts the running fiber and reports its argument as the answer to a
; live-evaluation query. A query wraps its target sub-expression in
; (##report## <expr>).
(define-export ##report## (js-var "runtime_report"))

; Internal: the pieces a contract wrapper needs to take a signature's optional
; parameters off its own rest parameter -- the i'th optional (or void), what
; follows the optionals, the too-many-arguments check, and the void test the
; predicate checks skip on. They are internal (rather than the prelude's \`car\`,
; \`list-tail\`, and \`void?\`) so that a documented parameter named after one of
; those cannot change what every call to its own function does.
(define-export ##optArg## (js-var "runtime_optArg"))

(define-export ##optRest## (js-var "runtime_optRest"))

(define-export ##checkArity## (js-var "runtime_checkArity"))

(define-export ##voidQ## (js-var "runtime_voidQ"))

; Internal: how a contract wrapper reports an argument that fails its predicate,
; and how it checks the arguments a rest parameter collected, reporting the first
; that fails. The check is written here since only Scamper code can apply a
; predicate that is a closure.
(define-export ##contractError## (js-var "runtime_contractError"))

(define-export ##restError## (js-var "runtime_restError"))

(define-export ##nullQ## (js-var "runtime_nullQ"))

(define-export ##checkRest##
  (lambda (pred? all left numBefore expected name)
    (if (##nullQ## left)
        #t
        (if (pred? (##optArg## left 0))
            (##checkRest## pred? all (##optRest## left 1) numBefore expected name)
            (##restError## all left numBefore expected name)))))

; Internal: tags a contract wrapper with the value it wraps, so that library
; code naming this function reaches that value and skips the checks (see
; VarHandler), and with the spec applyFn checks it natively from. Contract
; insertion injects it; it is internal for the same reason the rest of this
; file's bindings are.
(define-export ##contracted## (js-var "runtime_contracted"))

(define-export any (js-var "runtime_any"))
`],[`scene`,`;;; Scenes: pictures of a fixed size, made by placing drawings and other scenes at coordinates. A scene is a value like a number or a list, so it can be compared, taken apart with \`match\`, and used again inside another scene.

;;
;; N.B., as in tree.scm, \`struct\` has no place for docstrings, so its procedures
;; are defined again below, each under its docstring. src/js/scene paints these
;; structs, and makes one for an image file.

(struct scene (width height placements))
(struct image-at (x y image))
(struct image-at/center (x y image))

; The pixels of a scene that is not made of drawings. It is a placement that
; fills its scene, and \`source\` is a vector of rgb values that cannot be changed,
; or the picture that the browser read from a file.
(struct bitmap (width height source))

;;; (scene? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a scene.
;;; @category scene, image, predicates, typecheck, placement?
(define-export scene? (js-var "scene_sceneQ"))

;;; (placement? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a placement: something \`image-at\` or \`image-at/center\` returns, or that a scene is made of.
;;; @category scene, image, predicates, typecheck, scene?, image-at, image-at/center, scene-placements
(define-export placement? (js-var "scene_placementQ"))

;;; (scene width height placements) -> scene?
;;;  width : nonnegative-integer?
;;;  height : nonnegative-integer?
;;;  placements : (list-of placement?)
;;; Returns a scene of the given size, in pixels, that shows \`placements\`. Later placements cover earlier ones, whatever lies outside the scene is cut off, and whatever is left empty is transparent. A \`match\` takes a scene apart with the pattern \`(scene width height placements)\`.
;;; @category scene, image, image-at, image-at/center, reactive-scene
(define-export scene scene)

;; What this library needs of \`drawing\`, which a program may not have imported.
(define drawing? (js-var "drawing_drawingQ"))
(define drawing-width (js-var "drawing_drawingWidth"))
(define drawing-height (js-var "drawing_drawingHeight"))
(define solid-rectangle (js-var "drawing_solidRectangle"))

;;; (image-at x y image) -> placement?
;;;  x : number?
;;;  y : number?
;;;  image : (or/p drawing? scene?)
;;; Returns a placement of \`image\` whose top-left corner is \`x\` pixels from the left and \`y\` pixels from the top of the scene it is put in.
;;; @category scene, image, image-at/center
(define-export image-at image-at)

;;; (image-at/center x y image) -> placement?
;;;  x : number?
;;;  y : number?
;;;  image : (or/p drawing? scene?)
;;; Returns a placement of \`image\` whose center is \`x\` pixels from the left and \`y\` pixels from the top of the scene it is put in.
;;; @category scene, image, image-at
(define-export image-at/center image-at/center)

;;; (scene-width s) -> nonnegative-integer?
;;;  s : scene?
;;; Returns the width of \`s\` in pixels.
;;; @category scene, image, scene-height
(define-export scene-width scene-width)

;;; (scene-height s) -> nonnegative-integer?
;;;  s : scene?
;;; Returns the height of \`s\` in pixels.
;;; @category scene, image, scene-width
(define-export scene-height scene-height)

;;; (scene-placements s) -> list?
;;;  s : scene?
;;; Returns the list of placements that \`s\` is made of, in the order they are painted.
;;; @category scene, image, placement?
(define-export scene-placements scene-placements)

;;; (drawing->scene d) -> scene?
;;;  d : drawing?
;;; Returns a scene that shows \`d\` on a white background and is just big enough to hold it.
;;; @category scene, image, drawing->pixels, pixels->scene
(define-export drawing->scene
  (lambda (d)
    (let ([width (ceiling (drawing-width d))]
          [height (ceiling (drawing-height d))])
      (scene width height
             (list (image-at 0 0 (solid-rectangle width height "white"))
                   (image-at 0 0 d))))))

;;; (drawing->pixels d) -> pixels?
;;;  d : drawing?
;;; Returns a vector of rgb values corresponding to the pixels of the given drawing.
;;; @category image, pixel, drawing->scene
(define-export drawing->pixels (js-var "drawing_drawingToPixels"))

;;; (pixels? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a vector of \`rgb\` values, the representation \`scene->pixels\` produces and \`pixels->scene\` consumes.
;;; @category image, pixel, typecheck, predicates, scene->pixels, pixels->scene
(define-export pixels? (js-var "scene_pixelsQ"))

(define frozen-copy (js-var "scene_frozenCopy"))

;;; (pixels->scene pixels width height) -> scene?
;;;  pixels : pixels?
;;;  width : nonnegative-integer?
;;;  height : nonnegative-integer?
;;; Returns a scene of the given size that shows \`pixels\`, which are read left-to-right and top-to-bottom and must number \`width × height\`. The scene keeps a copy, so changing the vector does not change it.
;;; @category scene, image, pixel, pixel-map, scene-get-pixel, scene->pixels
(define-export pixels->scene
  (lambda (pixels width height)
    (if (= (vector-length pixels) (* width height))
        (scene width height (list (bitmap width height (frozen-copy pixels))))
        (error (string-append "pixels->scene: expected " (number->string (* width height))
                              " pixels for a scene of this size, received "
                              (number->string (vector-length pixels)))))))

;;; (scene->pixels s) -> pixels?
;;;  s : scene?
;;; Returns the pixels of \`s\` as a new vector of \`rgb\` values, read left-to-right and top-to-bottom.
;;; @category scene, image, pixel, pixel-map, scene-get-pixel, pixels->scene
(define-export scene->pixels (js-var "scene_sceneToPixels"))

;;; (scene-get-pixel s x y) -> rgb?
;;;  s : scene?
;;;  x : integer?
;;;  y : integer?
;;; Returns the rgb value of the pixel at position \`(x, y)\` of \`s\`. A position outside the scene is transparent.
;;; @category scene, color, image, pixel, rgb, pixel-map, scene->pixels, pixels->scene
(define-export scene-get-pixel (js-var "scene_sceneGetPixel"))

;;; (pixel-map fn s) -> scene?
;;;  fn : procedure?
;;;  s : scene?
;;; Returns a scene that is the result of applying \`fn\` to each pixel (an rgb value) of \`s\`. \`fn\` must return an rgb value for each pixel it is given.
;;; @category scene, image, pixel, scene-get-pixel, scene->pixels, pixels->scene
(define-export pixel-map
  (lambda (fn s)
    ;; N.B., \`pixels->scene\` is called here without its contract (#553), and the
    ;; error should name \`fn\` in any case, so what it returned is checked here.
    (let ([pixels (vector-map fn (scene->pixels s))])
      (if (pixels? pixels)
          (pixels->scene pixels (scene-width s) (scene-height s))
          (error "pixel-map: expected fn to return an rgb value for each pixel")))))
`],[`section`,`;;; Sections: a procedure with some of its arguments filled in ahead of time.
;;; Each name has one letter per argument of the procedure: a \`v\` is a value you give now, and a \`*\` is an argument the result takes. For example, \`(Sf*v - 1)\` is a procedure that subtracts \`1\` from its argument.

;;; (Sf*v f x2) -> procedure?
;;;  f : procedure?
;;;   that takes two arguments
;;;  x2 : any
;;; Returns \`(lambda (x1) (f x1 x2))\`. \`((Sf*v - 1) 10)\` is \`9\`. The same as \`r-s\`.
;;; @category function composition, r-s, Sfv*
(define-export Sf*v
  (lambda (f x2)
    (lambda (x1) (f x1 x2))))

;;; (Sfv* f x1) -> procedure?
;;;  f : procedure?
;;;   that takes two arguments
;;;  x1 : any
;;; Returns \`(lambda (x2) (f x1 x2))\`. \`((Sfv* - 1) 10)\` is \`-9\`. The same as \`l-s\`.
;;; @category function composition, l-s, Sf*v
(define-export Sfv*
  (lambda (f x1)
    (lambda (x2) (f x1 x2))))

;;; (Sf*vv f x2 x3) -> procedure?
;;;  f : procedure?
;;;   that takes three arguments
;;;  x2 : any
;;;  x3 : any
;;; Returns \`(lambda (x1) (f x1 x2 x3))\`. \`((Sf*vv substring 1 3) "abcd")\` is \`"bc"\`.
;;; @category function composition, Sfv*v, Sfvv*, Sf**v, Sf*v*, Sfv**
(define-export Sf*vv
  (lambda (f x2 x3)
    (lambda (x1) (f x1 x2 x3))))

;;; (Sfv*v f x1 x3) -> procedure?
;;;  f : procedure?
;;;   that takes three arguments
;;;  x1 : any
;;;  x3 : any
;;; Returns \`(lambda (x2) (f x1 x2 x3))\`. \`((Sfv*v substring "abcd" 3) 1)\` is \`"bc"\`.
;;; @category function composition, Sf*vv, Sfvv*, Sf**v, Sf*v*, Sfv**
(define-export Sfv*v
  (lambda (f x1 x3)
    (lambda (x2) (f x1 x2 x3))))

;;; (Sfvv* f x1 x2) -> procedure?
;;;  f : procedure?
;;;   that takes three arguments
;;;  x1 : any
;;;  x2 : any
;;; Returns \`(lambda (x3) (f x1 x2 x3))\`. \`((Sfvv* substring "abcd" 1) 3)\` is \`"bc"\`.
;;; @category function composition, Sf*vv, Sfv*v, Sf**v, Sf*v*, Sfv**
(define-export Sfvv*
  (lambda (f x1 x2)
    (lambda (x3) (f x1 x2 x3))))

;;; (Sf**v f x3) -> procedure?
;;;  f : procedure?
;;;   that takes three arguments
;;;  x3 : any
;;; Returns \`(lambda (x1 x2) (f x1 x2 x3))\`. \`((Sf**v substring 3) "abcd" 1)\` is \`"bc"\`.
;;; @category function composition, Sf*vv, Sfv*v, Sfvv*, Sf*v*, Sfv**
(define-export Sf**v
  (lambda (f x3)
    (lambda (x1 x2) (f x1 x2 x3))))

;;; (Sf*v* f x2) -> procedure?
;;;  f : procedure?
;;;   that takes three arguments
;;;  x2 : any
;;; Returns \`(lambda (x1 x3) (f x1 x2 x3))\`. \`((Sf*v* substring 1) "abcd" 3)\` is \`"bc"\`.
;;; @category function composition, Sf*vv, Sfv*v, Sfvv*, Sf**v, Sfv**
(define-export Sf*v*
  (lambda (f x2)
    (lambda (x1 x3) (f x1 x2 x3))))

;;; (Sfv** f x1) -> procedure?
;;;  f : procedure?
;;;   that takes three arguments
;;;  x1 : any
;;; Returns \`(lambda (x2 x3) (f x1 x2 x3))\`. \`((Sfv** substring "abcd") 1 3)\` is \`"bc"\`.
;;; @category function composition, Sf*vv, Sfv*v, Sfvv*, Sf**v, Sf*v*
(define-export Sfv**
  (lambda (f x1)
    (lambda (x2 x3) (f x1 x2 x3))))
`],[`test`,`;;; Scamper's unit testing functions

;;; (test-result-ok desc) -> test-result?
;;;  desc : string?
;;; Returns a test result indicating that the test named \`desc\` passed.
;;; @category testing
(define-export test-result-ok (js-var "test_testResultOk"))

;;; (test-result-error-expected desc expected actual) -> test-result?
;;;  desc : string?
;;;  expected : any
;;;  actual : any
;;; Returns a test result indicating that the test named \`desc\` failed because
;;; it produced \`actual\` instead of the \`expected\` value.
;;; @category testing
(define-export test-result-error-expected (js-var "test_testResultErrorExpected"))

;;; (test-result-error-exn desc exn) -> test-result?
;;;  desc : string?
;;;  exn : any
;;; Returns a test result indicating that the test named \`desc\` failed because
;;; it raised the unexpected exception \`exn\`.
;;; @category testing
(define-export test-result-error-exn (js-var "test_testResultErrorExn"))

;;; (test-result-error-gen desc reason) -> test-result?
;;;  desc : string?
;;;  reason : string?
;;; Returns a test result indicating that the test named \`desc\` failed for the
;;; given \`reason\`. (This constructor was formerly named \`test-error\`.)
;;; @category testing
(define-export test-result-error-gen (js-var "test_testResultErrorGeneric"))

;;; (test-result? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a test result.
(define-export test-result? (js-var "test_isResult"))

;;; (test-case desc same? expected test-fn) -> test-result?
;;;  desc : string?
;;;  same? : procedure?
;;;   a function that tests for equality between two values
;;;  expected : any
;;;  test-fn : procedure?
;;;   a function that produces the actual value to be tested
;;; Returns a test result indicating whether the given equality test passed: \`(same? expected (test-fn))\`.
;;; @category testing
(define-export test-case
  (lambda (desc same? expected test-fn)
    (with-handler
      (lambda (err) (test-result-error-exn desc err))
      (lambda ()
        (let ([actual (test-fn)]
              [is-equal (same? expected actual)])
          (cond
            [(equal? is-equal #t) (test-result-ok desc)]
            [(equal? is-equal #f) (test-result-error-expected desc expected actual)]
            [else (error "Test case function should have produced a boolean")]))))))

;;; (test-exn desc test-fn) -> test-result?
;;;  desc : string?
;;;  test-fn : procedure?
;;;   a function that should throw an exception
;;; Returns a test result indicating whether the given function threw an exception.
;;; @category testing
(define-export test-exn
  (lambda (desc test-fn)
    (with-handler
      (lambda (err) (test-result-ok desc))
      (lambda ()
        (begin
          (test-fn)
          (test-result-error-gen desc "Test case did not throw an exception"))))))
`],[`tree`,`;;; Binary trees: a value at the top, with a left and a right subtree below it.
;;; A tree is either the empty tree, \`(leaf)\`, or a node, \`(node left right value)\`, so a procedure over trees can take one apart with \`match\`. A tree that is not empty is shown as a picture, with a drawing in it drawn as itself and any other value written as code. For its code, use \`value->string\`, or choose "Values as Text" in the View menu.

;;
;; The library is these two structs and the procedures of the CSC 151 reading on
;; trees (#836).
;;
;; N.B., \`struct\` has no place for docstrings, which are also what checks the
;; arguments, so its procedures are defined again below, each under its docstring.

(struct leaf ())
(struct node (left right value))

; The struct's own \`leaf\`, since the one below also takes a value.
(define make-empty-tree leaf)

;;; (binary-tree? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a binary tree: the empty tree or a node.
;;; @category trees, predicates, typecheck, leaf?, node?, empty-tree?
(define-export binary-tree?
  (lambda (v) (or (leaf? v) (node? v))))

;;; (leaf? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is the empty tree. A tree made by \`(leaf value)\` is a node, so it is not one.
;;; @category trees, predicates, typecheck, empty-tree?, node?, binary-tree?, leaf
(define-export leaf? leaf?)

;;; (node? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is a binary tree that is not empty.
;;; @category trees, predicates, typecheck, leaf?, empty-tree?, binary-tree?, node
(define-export node? node?)

;;; (node left right value) -> node?
;;;  left : binary-tree?
;;;  right : binary-tree?
;;;  value : any
;;; Returns a tree with \`value\` at its top and the subtrees \`left\` and \`right\`. \`binary-tree\` does the same, but takes the value first.
;;; @category trees, binary-tree, leaf, node-left, node-right, node-value
(define-export node node)

;;; (leaf [value]) -> binary-tree?
;;;  value : any
;;; Returns a tree with \`value\` at its top and no subtrees or, without a \`value\`, the empty tree. In a \`match\`, the pattern \`(leaf)\` is the empty tree, and \`(node (leaf) (leaf) value)\` is a tree made by \`(leaf value)\`.
;;; @category trees, empty-tree, node, binary-tree, leaf?
(define-export leaf
  ; A missing argument arrives as void, so a void \`value\` counts as missing too.
  (lambda (value)
    (if (void? value)
        (make-empty-tree)
        (node (make-empty-tree) (make-empty-tree) value))))

;;; (node-left t) -> binary-tree?
;;;  t : node?
;;; Returns the left subtree of \`t\`.
;;; @category trees, binary-tree-left, node-right, node-value
(define-export node-left node-left)

;;; (node-right t) -> binary-tree?
;;;  t : node?
;;; Returns the right subtree of \`t\`.
;;; @category trees, binary-tree-right, node-left, node-value
(define-export node-right node-right)

;;; (node-value t) -> any
;;;  t : node?
;;; Returns the value at the top of \`t\`.
;;; @category trees, binary-tree-top, node-left, node-right
(define-export node-value node-value)

;;; (empty-tree) -> binary-tree?
;;; Returns the empty tree, as \`(leaf)\` does.
;;; @category trees, leaf, empty-tree?
(define-export empty-tree
  (lambda () (make-empty-tree)))

;;; (empty-tree? v) -> boolean?
;;;  v : any
;;; Returns \`#t\` if and only if \`v\` is the empty tree. A synonym for \`leaf?\`.
;;; @category trees, predicates, typecheck, leaf?, node?, binary-tree?, empty-tree
(define-export empty-tree? leaf?)

;;; (binary-tree value left right) -> node?
;;;  value : any
;;;  left : binary-tree?
;;;  right : binary-tree?
;;; Returns a tree with \`value\` at its top and the subtrees \`left\` and \`right\`. \`node\` does the same, but takes the value last.
;;; @category trees, node, leaf, empty-tree, binary-tree-top, binary-tree-left, binary-tree-right
(define-export binary-tree
  (lambda (value left right) (node left right value)))

;;; (binary-tree-top t) -> any
;;;  t : node?
;;; Returns the value at the top of \`t\`.
;;; @category trees, bt/t, node-value, binary-tree-left, binary-tree-right
(define-export binary-tree-top node-value)

;;; (binary-tree-left t) -> binary-tree?
;;;  t : node?
;;; Returns the left subtree of \`t\`.
;;; @category trees, bt/l, node-left, binary-tree-top, binary-tree-right
(define-export binary-tree-left node-left)

;;; (binary-tree-right t) -> binary-tree?
;;;  t : node?
;;; Returns the right subtree of \`t\`.
;;; @category trees, bt/r, node-right, binary-tree-top, binary-tree-left
(define-export binary-tree-right node-right)

;; The reading's short names. As in \`cadr\`, the letters apply from right to left:
;; \`bt/tl\` is the top of the left subtree.

;;; (bt/t t) -> any
;;;  t : node?
;;; Returns the value at the top of \`t\`. A synonym for \`binary-tree-top\`.
;;; @category trees, binary-tree-top, bt/l, bt/r
(define-export bt/t node-value)

;;; (bt/l t) -> binary-tree?
;;;  t : node?
;;; Returns the left subtree of \`t\`. A synonym for \`binary-tree-left\`.
;;; @category trees, binary-tree-left, bt/t, bt/r
(define-export bt/l node-left)

;;; (bt/r t) -> binary-tree?
;;;  t : node?
;;; Returns the right subtree of \`t\`. A synonym for \`binary-tree-right\`.
;;; @category trees, binary-tree-right, bt/t, bt/l
(define-export bt/r node-right)

;;; (bt/tl t) -> any
;;;  t : node?
;;; Returns the value at the top of the left subtree of \`t\`, i.e., \`(bt/t (bt/l t))\`.
;;; @category trees, bt/t, bt/ll, bt/rl
(define-export bt/tl
  (lambda (t) (bt/t (bt/l t))))

;;; (bt/ll t) -> binary-tree?
;;;  t : node?
;;; Returns the left subtree of the left subtree of \`t\`, i.e., \`(bt/l (bt/l t))\`.
;;; @category trees, bt/l, bt/tl, bt/rl
(define-export bt/ll
  (lambda (t) (bt/l (bt/l t))))

;;; (bt/rl t) -> binary-tree?
;;;  t : node?
;;; Returns the right subtree of the left subtree of \`t\`, i.e., \`(bt/r (bt/l t))\`.
;;; @category trees, bt/r, bt/tl, bt/ll
(define-export bt/rl
  (lambda (t) (bt/r (bt/l t))))

;;; (bt/tr t) -> any
;;;  t : node?
;;; Returns the value at the top of the right subtree of \`t\`, i.e., \`(bt/t (bt/r t))\`.
;;; @category trees, bt/t, bt/lr, bt/rr
(define-export bt/tr
  (lambda (t) (bt/t (bt/r t))))

;;; (bt/lr t) -> binary-tree?
;;;  t : node?
;;; Returns the left subtree of the right subtree of \`t\`, i.e., \`(bt/l (bt/r t))\`.
;;; @category trees, bt/l, bt/tr, bt/rr
(define-export bt/lr
  (lambda (t) (bt/l (bt/r t))))

;;; (bt/rr t) -> binary-tree?
;;;  t : node?
;;; Returns the right subtree of the right subtree of \`t\`, i.e., \`(bt/r (bt/r t))\`.
;;; @category trees, bt/r, bt/tr, bt/lr
(define-export bt/rr
  (lambda (t) (bt/r (bt/r t))))

;;; (bt/tll t) -> any
;;;  t : node?
;;; Returns the value at the top of the left subtree of the left subtree of \`t\`, i.e., \`(bt/t (bt/l (bt/l t)))\`.
;;; @category trees, bt/t, bt/lll, bt/rll
(define-export bt/tll
  (lambda (t) (bt/t (bt/l (bt/l t)))))

;;; (bt/lll t) -> binary-tree?
;;;  t : node?
;;; Returns the left subtree of the left subtree of the left subtree of \`t\`, i.e., \`(bt/l (bt/l (bt/l t)))\`.
;;; @category trees, bt/l, bt/tll, bt/rll
(define-export bt/lll
  (lambda (t) (bt/l (bt/l (bt/l t)))))

;;; (bt/rll t) -> binary-tree?
;;;  t : node?
;;; Returns the right subtree of the left subtree of the left subtree of \`t\`, i.e., \`(bt/r (bt/l (bt/l t)))\`.
;;; @category trees, bt/r, bt/tll, bt/lll
(define-export bt/rll
  (lambda (t) (bt/r (bt/l (bt/l t)))))

;;; (bt/trl t) -> any
;;;  t : node?
;;; Returns the value at the top of the right subtree of the left subtree of \`t\`, i.e., \`(bt/t (bt/r (bt/l t)))\`.
;;; @category trees, bt/t, bt/lrl, bt/rrl
(define-export bt/trl
  (lambda (t) (bt/t (bt/r (bt/l t)))))

;;; (bt/lrl t) -> binary-tree?
;;;  t : node?
;;; Returns the left subtree of the right subtree of the left subtree of \`t\`, i.e., \`(bt/l (bt/r (bt/l t)))\`.
;;; @category trees, bt/l, bt/trl, bt/rrl
(define-export bt/lrl
  (lambda (t) (bt/l (bt/r (bt/l t)))))

;;; (bt/rrl t) -> binary-tree?
;;;  t : node?
;;; Returns the right subtree of the right subtree of the left subtree of \`t\`, i.e., \`(bt/r (bt/r (bt/l t)))\`.
;;; @category trees, bt/r, bt/trl, bt/lrl
(define-export bt/rrl
  (lambda (t) (bt/r (bt/r (bt/l t)))))

;;; (bt/tlr t) -> any
;;;  t : node?
;;; Returns the value at the top of the left subtree of the right subtree of \`t\`, i.e., \`(bt/t (bt/l (bt/r t)))\`.
;;; @category trees, bt/t, bt/llr, bt/rlr
(define-export bt/tlr
  (lambda (t) (bt/t (bt/l (bt/r t)))))

;;; (bt/llr t) -> binary-tree?
;;;  t : node?
;;; Returns the left subtree of the left subtree of the right subtree of \`t\`, i.e., \`(bt/l (bt/l (bt/r t)))\`.
;;; @category trees, bt/l, bt/tlr, bt/rlr
(define-export bt/llr
  (lambda (t) (bt/l (bt/l (bt/r t)))))

;;; (bt/rlr t) -> binary-tree?
;;;  t : node?
;;; Returns the right subtree of the left subtree of the right subtree of \`t\`, i.e., \`(bt/r (bt/l (bt/r t)))\`.
;;; @category trees, bt/r, bt/tlr, bt/llr
(define-export bt/rlr
  (lambda (t) (bt/r (bt/l (bt/r t)))))

;;; (bt/trr t) -> any
;;;  t : node?
;;; Returns the value at the top of the right subtree of the right subtree of \`t\`, i.e., \`(bt/t (bt/r (bt/r t)))\`.
;;; @category trees, bt/t, bt/lrr, bt/rrr
(define-export bt/trr
  (lambda (t) (bt/t (bt/r (bt/r t)))))

;;; (bt/lrr t) -> binary-tree?
;;;  t : node?
;;; Returns the left subtree of the right subtree of the right subtree of \`t\`, i.e., \`(bt/l (bt/r (bt/r t)))\`.
;;; @category trees, bt/l, bt/trr, bt/rrr
(define-export bt/lrr
  (lambda (t) (bt/l (bt/r (bt/r t)))))

;;; (bt/rrr t) -> binary-tree?
;;;  t : node?
;;; Returns the right subtree of the right subtree of the right subtree of \`t\`, i.e., \`(bt/r (bt/r (bt/r t)))\`.
;;; @category trees, bt/r, bt/trr, bt/lrr
(define-export bt/rrr
  (lambda (t) (bt/r (bt/r (bt/r t)))))

;;
;; The picture of a tree: each value above its subtrees, joined to them by lines.
;;

(define set-renderer! (js-var "renderer_setRenderer"))
(define rgb (js-var "color_rgb"))
(define drawing? (js-var "drawing_drawingQ"))
(define rectangle (js-var "drawing_rectangle"))
(define ellipse (js-var "drawing_ellipse"))
(define path (js-var "drawing_path"))
(define text (js-var "drawing_text"))
(define beside/align (js-var "drawing_besideAlign"))
(define above/align (js-var "drawing_aboveAlign"))
(define overlay (js-var "drawing_overlay"))
(define overlay/align (js-var "drawing_overlayAlign"))
(define drawing-width (js-var "drawing_drawingWidth"))
(define drawing-height (js-var "drawing_drawingHeight"))
(define drawing-description (js-var "drawing_drawingDescription"))
(define redescribe (js-var "drawing_redescribe"))

; A tree with more nodes, or whose picture is wider or higher than so many pixels,
; is written as code: a browser needs a lot of memory for a large picture, and
; shows nothing at all for one that is larger still.
(define max-nodes 200)
(define max-size 4000)

; Returns \`n\` less the number of nodes in \`t\`, or some number below 0 if there are
; more than that. It stops counting then.
(define count-down
  (lambda (n t)
    (if (or (< n 0) (leaf? t))
        n
        (count-down (count-down (- n 1) (node-left t)) (node-right t)))))

; What the picture shows for a value, cut short if it is long.
(define value->label
  (lambda (v)
    (let ([s (value->string v)])
      (if (<= (string-length s) 40)
          s
          (string-append (substring s 0 39) "…")))))

; In words, for a screen reader.
(define describe
  (lambda (t)
    (let ([v (if (drawing? (node-value t))
                 (drawing-description (node-value t))
                 (value->label (node-value t)))]
          [side (lambda (name subtree)
                  (string-append name ": " (describe subtree)))]
          [left (node-left t)]
          [right (node-right t)])
      (cond
        [(and (leaf? left) (leaf? right)) v]
        [(leaf? right) (string-append v " (" (side "left" left) ")")]
        [(leaf? left) (string-append v " (" (side "right" right) ")")]
        [else (string-append v " (" (side "left" left) ", " (side "right" right) ")")]))))

; Returns the value of a node in an oval, without which a tree of one node would look
; the same as its value.
(define draw-value
  (lambda (v color)
    (let ([inside (if (drawing? v) v (text (value->label v) 16 color))])
      (overlay inside
               (ellipse (max 30 (+ 14 (* 1.15 (drawing-width inside))))
                        (if (drawing? v) (+ 14 (* 1.15 (drawing-height v))) 30)
                        "outline" color)))))

(define space
  (lambda (width height)
    (rectangle width height "solid" (rgb 0 0 0 0))))

; Returns a pair of the picture of \`t\` and the x at which a line to it ends: the
; middle of its value.
(define draw-tree
  (lambda (t color)
    (if (leaf? t)
        (pair (space 20 1) 10)
        (let ([value (draw-value (node-value t) color)]
              [half (/ (drawing-width value) 2)])
          (if (and (leaf? (node-left t)) (leaf? (node-right t)))
              (pair value half)
              (draw-above value half color (node-left t) (node-right t)))))))

; Draws \`value\` above and between the pictures of its subtrees.
(define draw-above
  (lambda (value half color left right)
    (let ([l (draw-tree left color)]
          [r (draw-tree right color)]
          [gap 14]
          [below (beside/align "top" (car l) (space gap 1) (car r))]
          [left-x (cdr l)]
          [right-x (+ (drawing-width (car l)) gap (cdr r))]
          [x (/ (+ left-x right-x) 2)]
          [line-to (lambda (subtree to-x)
                     (path (drawing-width below) 24
                           (if (leaf? subtree) null (list (pair x 0) (pair to-x 24)))
                           "outline" color))]
          [lines (overlay/align "left" "top"
                                (line-to left left-x) (line-to right right-x))]
          ; How far a wide value sticks out to the left of what is below it.
          [out (max 0 (- half x))])
      (pair (above/align "left"
              (beside/align "top" (space (max 0 (- x half)) 1) value)
              (beside/align "top" (space out 1) (above/align "left" lines below)))
            (+ x out)))))

; Returns the picture of \`t\`, or its code if that would be too large.
(define show-tree
  (lambda (t)
    (if (< (count-down max-nodes t) 0)
        (value->string t)
        (let ([picture (car (draw-tree t (if (dark-mode?) (rgb 255 255 255) (rgb 0 0 0))))])
          (if (> (max (drawing-width picture) (drawing-height picture)) max-size)
              (value->string t)
              (redescribe picture (string-append "binary tree: " (describe t))))))))

(set-renderer! node? show-tree)

; As code: the pictures would be made only to be thrown away.
(set-renderer! node? (lambda (t) t) "text")
`]],jp=new Map([[`image`,[`scene`,`drawing`,`color`]]]);async function Mp(e,t,n){let r=new ao(g(t),n.extendWithTopLevel([`js-var`,Tp]),`builtin`),a=new Me(!1,!1);if(await hd(r,{out:a,err:a}),a.errLog.length>0)throw new A(`lib.loadLibrary`,`Failed to run builtin library "${e}": ${a.errLog.join(`; `)}`);e===`runtime`&&r.addExports([`js-var`],d);for(let[e,t]of r.topLevelEnv.getTopLevel())Qn(t)&&i(e,t);return r.getModule()}function Np(e){let t=new Map;for(let n of e){if(n.tag!==`define`&&n.tag!==`defexport`||!n.docComments)continue;let{doc:e}=oc(n.docComments);e&&t.set(n.name.name,e)}return t}var Pp;function Fp(){if(Pp===void 0){let e=new Map;Pp={functions:new Map,modules:new Map};for(let[t,n]of Ap){let{program:r}=Xu(n,{allowInternalNames:t===`runtime`});e.set(t,r?Np(r):new Map);let i=r?kp(n,r):void 0;i!==void 0&&Pp.modules.set(t,i)}for(let t of e.keys()){let n=[...jp.get(t)??[],t];Pp.functions.set(t,new Map(n.flatMap(t=>[...e.get(t)??[]])))}}return Pp}function Ip(){return Fp().functions}function Lp(){return Fp().modules}var Rp=!1;async function zp(){return(await oa(async()=>{let{libraryPrograms:e}=await import(`./programs-4.11.0-main-c8a27a2.js`);return{libraryPrograms:e}},[])).libraryPrograms}async function Bp(){if(Rp)return;let e=new Map(await zp()),t=new Map,n=async n=>{await Promise.all(n.map(async n=>{let r=e.get(n);if(r===void 0)throw new A(`lib.initializeLibs`,`No library "${n}"`);let i=[`runtime`,`prelude`,...jp.get(n)??[]].reduce((e,n)=>{let r=t.get(n);return r===void 0?e:e.extendWithImport(r)},kr.empty);t.set(n,await Mp(n,r,i))}))};await n([`runtime`]),await n([`prelude`]);let r=[...e.keys()].filter(e=>!t.has(e));await n(r.filter(e=>!jp.has(e))),await n(r.filter(e=>jp.has(e)));for(let n of e.keys()){let e=[...jp.get(n)??[],n].flatMap(e=>t.get(e)??[]);eo.set(n,e.length>1?Jn.fromLibs(...e):e[0])}Rp=!0}var Vp=eo;export{Xo as A,eo as B,oc as C,ns as D,as as E,K as F,_a as G,ma as H,wo as I,G as L,Eo as M,To as N,Yo as O,q as P,mo as R,al as S,ls as T,va as U,ha as V,ga as W,ql as _,ld as a,dl as b,Qu as c,Tu as d,gu as f,Q as g,iu as h,Lp as i,Io as j,Lo as k,ed as l,du as m,Bp as n,Zu as o,tu as p,jp as r,$u as s,Ip as t,Xu as u,ll as v,gs as w,fl as x,gl as y,ao as z};