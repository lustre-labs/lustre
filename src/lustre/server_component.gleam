//// Server components are an advanced feature that allows you to run components
//// or full Lustre applications on the server. Updates are broadcast to a small
//// (10kb!) client runtime that patches the DOM and events are sent back to the
//// server component in real-time.
////
//// ```text
//// -- SERVER -----------------------------------------------------------------
////
////                  Message                            Element(Message)
//// +--------+        v        +----------------+        v        +------+
//// |        | <-------------- |                | <-------------- |      |
//// | update |                 | Lustre runtime |                 | view |
//// |        | --------------> |                | --------------> |      |
//// +--------+        ^        +----------------+        ^        +------+
////         #(model, Effect(message))  |        ^          Model
////                                |        |
////                                |        |
////                    DOM patches |        | DOM events
////                                |        |
////                                v        |
////                        +-----------------------+
////                        |                       |
////                        | Your WebSocket server |
////                        |                       |
////                        +-----------------------+
////                                |        ^
////                                |        |
////                    DOM patches |        | DOM events
////                                |        |
////                                v        |
//// -- BROWSER ----------------------------------------------------------------
////                                |        ^
////                                |        |
////                    DOM patches |        | DOM events
////                                |        |
////                                v        |
////                            +----------------+
////                            |                |
////                            | Client runtime |
////                            |                |
////                            +----------------+
//// ```
////
//// > **Note**: Lustre's server component runtime is separate from your application's
//// > WebSocket server. You're free to bring your own stack, connect multiple
//// > clients to the same Lustre instance, or keep the application alive even when
//// > no clients are connected.
////
//// Lustre server components run next to the rest of your backend code, your
//// services, your database, etc. Real-time applications like chat services, games,
//// or components that can benefit from direct access to your backend services
//// like an admin dashboard or data table are excellent candidates for server
//// components.
////
//// ## Examples
////
//// Server components are a new feature in Lustre and we're still working on the
//// best ways to use them and show them off. Here are a few examples we've
//// developed so far:
////
//// - [Basic setup on Erlang](https://github.com/lustre-labs/lustre/tree/main/examples/06-server-components/01-basic-setup-erlang)
////
//// - [Basic setup on JavaScript](https://github.com/lustre-labs/lustre/tree/main/examples/06-server-components/01-basic-setup-javascript)
////
//// - [Custom attributes and events](https://github.com/lustre-labs/lustre/tree/main/examples/06-server-components/02-attributes-and-events)
////
//// - [Decoding DOM events](https://github.com/lustre-labs/lustre/tree/main/examples/06-server-components/03-event-include)
////
//// - [Connecting more than one client](https://github.com/lustre-labs/lustre/tree/main/examples/06-server-components/04-multiple-clients)
////
//// - [Adding publish-subscribe](https://github.com/lustre-labs/lustre/tree/main/examples/06-server-components/05-publish-subscribe)
////
//// ## Getting help
////
//// If you're having trouble with Lustre or not sure what the right way to do
//// something is, the best place to get help is the [Gleam Discord server](https://discord.gg/Fm8Pwmy).
//// You could also open an issue on the [Lustre GitHub repository](https://github.com/lustre-labs/lustre/issues).
////

// IMPORTS ---------------------------------------------------------------------

import gleam/dynamic/decode.{type Decoder}
import gleam/json.{type Json}
import gleam/string
import lustre/attribute.{type Attribute, attribute}
import lustre/effect.{type Effect}
import lustre/element.{type Element}
import lustre/element/html
import lustre/runtime/server/runtime
import lustre/runtime/transport
import lustre/vdom/vattr.{Event}

@target(erlang)
import gleam/erlang/process.{type Pid, type Selector, type Subject}
@target(erlang)
import lustre.{type Runtime, type RuntimeMessage}

// We don't want users of the JavaScript target to see warnings about an unused
// `Pid` type so we use target-specific imports to only pull in the types we need
// for each target.
@target(javascript)
import gleam/erlang/process.{type Selector, type Subject}
@target(javascript)
import lustre.{type RuntimeMessage}

// TYPES -----------------------------------------------------------------------

/// A type representing the messages sent to the server component _client_
/// runtime. This instruct the client runtime to do things like update the DOM
/// or emit an event from the element.
///
pub type ClientMessage(message) =
  transport.ClientMessage(message)

/// The type of transport the client runtime should use to communicate with your
/// server component. This is set by the [`method`](#method) attribute on the
/// server component element.
///
pub type TransportMethod {
  WebSocket
  ServerSentEvents
  Polling
}

// ELEMENTS --------------------------------------------------------------------

/// Render the server component custom element. This element acts as the thin
/// client runtime for a server component running remotely. There are a handful
/// of attributes you should provide to configure the client runtime:
///
/// - [`route`](#route) is the URL your server component should connect to. This
///   **must** be provided before the client runtime will do anything. The route
///   can be a relative URL, in which case it will be resolved against the current
///   page URL.
///
/// - [`method`](#method) is the transport method the client runtime should use.
///   This defaults to `WebSocket` enabling duplex communication between the client
///   and server runtime. Other options include `ServerSentEvents` and `Polling`
///   which are unidirectional transports.
///
/// > **Note**: the server component runtime bundle must be included and sent to
/// > the client for this to work correctly. You can do this by including the
/// > JavaScript bundle found in Lustre's `priv/static` directory or by inlining
/// > the script source directly with the [`script`](#script) element below.
///
pub fn element(
  attributes: List(Attribute(message)),
  children: List(Element(message)),
) -> Element(message) {
  element.element("lustre-server-component", attributes, children)
}

/// Inline the server component client runtime as a `<script>` tag. Where possible
/// you should prefer serving the pre-built client runtime from Lustre's `priv/static`
/// directory, but this inline script can be useful for development or scenarios
/// where you don't control the HTML document.
///
pub fn script() -> Element(message) {
  html.script(
    [attribute.type_("module")],
    // <<INJECT RUNTIME>>
    "var u=class{withFields(e){let t=Object.keys(this).map(n=>n in e?e[n]:this[n]);return new this.constructor(...t)}},D=class{static fromArray(e,t){return ln(e,t)}[Symbol.iterator](){return new oe(this)}toArray(){return[...this]}atLeastLength(e){let t=this;for(;e-- >0&&t;)t=t.tail;return t!==void 0}hasLength(e){let t=this;for(;e-- >0&&t;)t=t.tail;return e===-1&&t instanceof a}countLength(){let e=this,t=0;for(;e;)e=e.tail,t++;return t-1}};function ln(i,e){let t=e||_;for(let n=i.length-1;n>=0;--n)t=new ce(i[n],t);return t}var oe=class{#r;constructor(e){this.#r=e}next(){if(this.#r instanceof a)return{done:!0};{let{head:e,tail:t}=this.#r;return this.#r=t,{value:e,done:!1}}}},a=class extends D{},_=new a;var ce=class extends D{constructor(e,t){super(),this.head=e,this.tail=t}};var ue=i=>i.head,q=i=>i.tail;function S(i){return i.replaceAll(/[><&\"']/g,e=>{switch(e){case\">\":return\"&gt;\";case\"<\":return\"&lt;\";case\"'\":return\"&#39;\";case\"&\":return\"&amp;\";case'\"':return\"&quot;\";default:return e}})}var C=class extends u{},R=new C;var M=class extends u{},F=new M;var le=class extends u{},H=new le;var V=class extends u{},ae=new V;var pn=5,Er=(1<<pn)-1;var pe=class extends u{},Rr=new pe,de=class extends u{},Fr=new de;var nt=[\" \",\"	\",`\\n`,\"\\v\",\"\\f\",\"\\r\",\"\\x85\",\"\\u2028\",\"\\u2029\"].join(\"\"),bi=new RegExp(`^[${nt}]*`),yi=new RegExp(`[${nt}]*$`);var wi=-(2**31),ki=2**31-1,vi=2**32,Ei=Number.MAX_SAFE_INTEGER,ji=Number.MIN_SAFE_INTEGER;var me=class extends u{},es=new me;var xe=class extends u{},Es=new xe,$e=class extends u{},js=new $e;var ge=class extends u{},ho=new ge;var gt=0,bt=1,yt=2,wt=0;var ke=2;var Q=0,ee=1,ve=2,kt=3,N=4,vt=5;var Et=0,jt=1,St=2,Ct=3,Mt=4,At=5,Tt=6;var Ee=class extends u{},Qo=new Ee;var Bt=\"\\r\",zt=\"	\";var g=(i,e)=>{if(Array.isArray(i))for(let t=0;t<i.length;t++)e(i[t]);else if(i)for(i;q(i);i=q(i))e(ue(i))};var je=\"http://www.w3.org/1999/xhtml\";var Nt=!!globalThis.HTMLElement?.prototype?.moveBefore;var Hn=globalThis.setTimeout,Se=globalThis.clearTimeout,Vn=(i,e)=>globalThis.document.createElementNS(i,e),Ut=i=>globalThis.document.createTextNode(i),Lt=i=>globalThis.document.createComment(i),Gn=()=>globalThis.document.createDocumentFragment(),k=(i,e,t)=>i.insertBefore(e,t),Dt=Nt?(i,e,t)=>i.moveBefore(e,t):k,qt=(i,e)=>i.removeChild(e),Wn=(i,e)=>i.getAttribute(e),Pt=(i,e,t)=>i.setAttribute(e,t),Jn=(i,e)=>i.removeAttribute(e),Xn=(i,e,t,n)=>i.addEventListener(e,t,n),Rt=(i,e,t)=>i.removeEventListener(e,t),Yn=(i,e)=>i.innerHTML=e,Zn=(i,e)=>i.data=e,m=Symbol(\"lustre\"),Me=class{constructor(e,t,n,r){this.kind=e,this.key=r,this.parent=t,this.children=[],this.node=n,this.endNode=null,this.handlers=new Map,this.throttles=new Map,this.debouncers=new Map}get isVirtual(){return this.kind===Q||this.kind===N}get parentNode(){return this.isVirtual?this.node.parentNode:this.node}};var U=(i,e,t,n,r)=>{let s=new Me(i,e,t,r);return t[m]=s,e?.children.splice(n,0,s),s},Kn=i=>{let e=\"\";for(let t=i[m];t.parent;t=t.parent){let n=t.parent&&t.parent.kind===N?Bt:zt;if(t.key)e=`${n}${t.key}${e}`;else{let r=t.parent.children.indexOf(t);e=`${n}${r}${e}`}}return e.slice(1)},L=class{#r=null;#e;#t;#i=!1;constructor(e,t,n,{debug:r=!1}={}){this.#r=e,this.#e=t,this.#t=n,this.#i=r}mount(e){U(ee,null,this.#r,0,null),this.#m(this.#r,null,this.#r[m],0,e)}push(e,t=null){this.#n=t,this.#s.push({node:this.#r[m],patch:e}),this.#u()}#n;#s=[];#u(){let e=this.#s;for(;e.length;){let{node:t,patch:n}=e.pop(),{path:r,changes:s,removed:o,children:c}=n;g(r,f=>{t=t.children[f]});let{children:l}=t;g(s,f=>this.#o(t,f)),o&&this.#d(t,l.length-o,o),g(c,f=>{let y=l[f.index|0];this.#s.push({node:y,patch:f})})}}#o(e,t){switch(t.kind){case Et:this.#y(e,t);break;case jt:this.#x(e,t);break;case St:this.#b(e,t);break;case Ct:this.#c(e,t);break;case Mt:this.#g(e,t);break;case At:this.#l(e,t);break;case Tt:this.#a(e,t);break}}#a(e,{children:t,before:n}){let r=Gn(),s=this.#p(e,n);this.#w(r,null,e,n|0,t),k(e.parentNode,r,s)}#l(e,{index:t,with:n}){this.#d(e,t|0,1);let r=this.#p(e,t);this.#m(e.parentNode,r,e,t|0,n)}#p(e,t){t=t|0;let{children:n}=e,r=n.length;if(t<r)return n[t].node;if(e.endNode)return e.endNode;if(!e.isVirtual)return null;for(;e.isVirtual&&e.children.length;){if(e.endNode)return e.endNode.nextSibling;e=e.children[e.children.length-1]}return e.node.nextSibling}#c(e,{key:t,before:n}){n=n|0;let{children:r,parentNode:s}=e,o=r[n].node,c=r[n];for(let l=n+1;l<r.length;++l){let f=r[l];if(r[l]=c,c=f,f.key===t){r[n]=f;break}}this.#f(s,c,o)}#_(e,t,n){for(let r=0;r<t.length;++r)this.#f(e,t[r],n)}#f(e,t,n){Dt(e,t.node,n),t.isVirtual&&this.#_(e,t.children,n),t.endNode&&Dt(e,t.endNode,n)}#g(e,{index:t}){this.#d(e,t,1)}#d(e,t,n){let{children:r,parentNode:s}=e,o=r.splice(t,n);for(let c=0;c<o.length;++c){let l=o[c],{node:f,endNode:y,isVirtual:v,children:h}=l;qt(s,f),y&&qt(s,y),this.#h(l),v&&o.push(...h)}}#h(e){let{debouncers:t,children:n}=e;for(let{timeout:r}of t.values())r&&Se(r);t.clear(),g(n,r=>this.#h(r))}#b({node:e,handlers:t,throttles:n,debouncers:r},{added:s,removed:o}){g(o,({name:c})=>{t.delete(c)?(Rt(e,c,Ce),this.#$(n,c,0),this.#$(r,c,0)):(Jn(e,c),Ht[c]?.removed?.(e,c))}),g(s,c=>this.#E(e,c))}#y({node:e},{content:t}){Zn(e,t??\"\")}#x({node:e},{inner_html:t}){Yn(e,t??\"\")}#w(e,t,n,r,s){g(s,o=>this.#m(e,t,n,r++,o))}#m(e,t,n,r,s){switch(s.kind){case ee:{let o=this.#k(n,r,s);this.#w(o,null,o[m],0,s.children),k(e,o,t);break}case ve:{let o=this.#j(n,r,s);k(e,o,t);break}case Q:{let o=\"lustre:fragment\",c=this.#v(o,n,r,s);k(e,c,t),this.#w(e,t,c[m],0,s.children),this.#i&&(c[m].endNode=Lt(` /${o} `),k(e,c[m].endNode,t));break}case kt:{let o=this.#k(n,r,s);this.#x({node:o},s),k(e,o,t);break}case N:{let o=this.#v(\"lustre:map\",n,r,s);k(e,o,t),this.#m(e,t,o[m],0,s.child);break}case vt:{let o=this.#n?.get(s.view)??s.view();this.#m(e,t,n,r,o);break}}}#k(e,t,{kind:n,key:r,tag:s,namespace:o,attributes:c}){let l=Vn(o||je,s);return U(n,e,l,t,r),this.#i&&r&&Pt(l,\"data-lustre-key\",r),g(c,f=>this.#E(l,f)),l}#j(e,t,{kind:n,key:r,content:s}){let o=Ut(s??\"\");return U(n,e,o,t,r),o}#v(e,t,n,{kind:r,key:s}){let o=this.#i?Lt(Qn(e,s)):Ut(\"\");return U(r,t,o,n,s),o}#E(e,t){let{debouncers:n,handlers:r,throttles:s}=e[m],{kind:o,name:c,value:l,prevent_default:f,debounce:y,throttle:v}=t;switch(o){case gt:{let h=l??\"\";if(c===\"virtual:defaultValue\"){e.defaultValue=h;return}else if(c===\"virtual:defaultChecked\"){e.defaultChecked=!0;return}else if(c===\"virtual:defaultSelected\"){e.defaultSelected=!0;return}h!==Wn(e,c)&&Pt(e,c,h),Ht[c]?.added?.(e,h);break}case bt:e[c]=l;break;case yt:{r.has(c)&&Rt(e,c,Ce);let h=f.kind===wt;Xn(e,c,Ce,{passive:h}),this.#$(s,c,v),this.#$(n,c,y),r.set(c,E=>this.#S(t,E));break}}}#$(e,t,n){let r=e.get(t);if(n>0)r?r.delay=n:e.set(t,{delay:n});else if(r){let{timeout:s}=r;s&&Se(s),e.delete(t)}}#S(e,t){let{currentTarget:n,type:r}=t,{debouncers:s,throttles:o}=n[m],c=Kn(n),{prevent_default:l,stop_propagation:f,include:y}=e;l.kind===ke&&t.preventDefault(),f.kind===ke&&t.stopPropagation(),t instanceof window.SubmitEvent&&(t.detail??={},t.detail.formData=[...new FormData(t.target,t.submitter).entries()]);let v=this.#e(t,c,r,y),h=o.get(r);if(h){let qe=Date.now(),un=h.last||0;qe>un+h.delay&&(h.last=qe,h.lastEvent=t,this.#t(t,v))}let E=s.get(r);E&&(Se(E.timeout),E.timeout=Hn(()=>{t!==o.get(r)?.lastEvent&&this.#t(t,v)},E.delay)),!h&&!E&&this.#t(t,v)}},Qn=(i,e)=>e?` ${i} key=\"${S(e)}\" `:` ${i} `,Ce=i=>{let{currentTarget:e,type:t}=i;e[m].handlers.get(t)(i)},Ft=i=>({added(e){e[i]=!0},removed(e){e[i]=!1}}),er=i=>({added(e,t){e[i]=t}}),Ht={checked:Ft(\"checked\"),selected:Ft(\"selected\"),value:er(\"value\"),autofocus:{added(i){queueMicrotask(()=>{i.focus?.()})}},autoplay:{added(i){try{i.play?.()}catch(e){console.error(e)}}}};var Ae=class extends u{},Iu=new Ae,Te=class extends u{},Nu=new Te,Oe=class extends u{},Uu=new Oe,Be=class extends u{},Lu=new Be,ze=class extends u{},Du=new ze;var Yt=new WeakMap;async function Zt(i){let e=[];for(let n of globalThis.document.querySelectorAll(\"link[rel=stylesheet], style\"))n.sheet||e.push(new Promise((r,s)=>{n.addEventListener(\"load\",r),n.addEventListener(\"error\",s)}));if(await Promise.allSettled(e),!i.host.isConnected)return[];i.adoptedStyleSheets=i.host.getRootNode().adoptedStyleSheets;let t=[];for(let n of globalThis.document.styleSheets)try{i.adoptedStyleSheets.push(n)}catch{try{let r=Yt.get(n);if(!r){r=new CSSStyleSheet;for(let s of n.cssRules)r.insertRule(s.cssText,r.cssRules.length);Yt.set(n,r)}i.adoptedStyleSheets.push(r)}catch{let r=n.ownerNode.cloneNode(!0);i.prepend(r),t.push(r)}}return t}var ne=class extends Event{constructor(e,t,n){super(\"context-request\",{bubbles:!0,composed:!0}),this.context=e,this.callback=t,this.subscribe=n}},re=class extends CustomEvent{isLustreEvent=!0;constructor(e,t){super(e,{detail:t,bubbles:!0,composed:!0})}};var Ie=\"5.8.0\",Kt=0,Qt=1,en=2,tn=3,nn=4,rn=5,ie=0,sn=1,on=2,se=3,cn=4;var Ne=class extends HTMLElement{static get observedAttributes(){return[\"route\",\"method\",\"csrf-token\",\"provides\"]}#r;#e=\"ws\";#t=null;#i=null;#n=null;#s=[];#u;#o=new Set;#a=new Set;#l=!1;#p=!1;#c=new Map;#_=new Set;#f=new Map;#g=new MutationObserver(e=>{if(!this.#l)return;let t=[];for(let n of e){if(n.type!==\"attributes\")continue;let r=n.attributeName;this.#o.has(r)&&t.push([r,this.getAttribute(r)])}if(t.length===1){let[n,r]=t[0];this.#n?.send({kind:ie,name:n,value:r})}else t.length&&this.#n?.send({kind:se,messages:t.map(([n,r])=>({kind:ie,name:n,value:r}))})});constructor(){super(),this.internals=this.attachInternals(),this.#g.observe(this,{attributes:!0}),this.addEventListener(\"context-request\",e=>{if(!e.context||!e.callback||!this.#c.has(e.context))return;e.stopImmediatePropagation();let t=this.#c.get(e.context);if(e.subscribe){let n=()=>{t.subscribers=t.subscribers.filter(([r,s])=>r!==e.callback)};t.subscribers.push([e.callback,n]),e.callback(t.value,n)}else e.callback(t.value)})}connectedCallback(){}attributeChangedCallback(e,t,n){switch(e){case(t!==n&&\"route\"):{this.#t=new URL(n,location.href),this.#i=this.#d(),this.#t.searchParams.set(\"csrf-token\",this.#i),this.#h();return}case\"method\":{let r=n.toLowerCase();if(r==this.#e)return;[\"ws\",\"sse\",\"polling\"].includes(r)&&(this.#e=r,this.#e==\"ws\"&&(this.#t.protocol==\"https:\"&&(this.#t.protocol=\"wss:\"),this.#t.protocol==\"http:\"&&(this.#t.protocol=\"ws:\")),this.#h());return}case\"csrf-token\":{t!==n&&this.#l&&this.#n?.close(),this.#i=this.#d(),this.#t&&this.#t.searchParams.set(\"csrf-token\",this.#i),this.#l&&this.#h();return}case(t!==n&&\"provides\"):{let r=this.#_,s=n?new Set(n.split(\" \").map(o=>o.trim())):new Set;for(let o of r)this.#c.get(o)?.subscribers.length==0&&!s.has(o)&&this.#c.delete(o);for(let o of s)this.#c.has(o)||this.provide(o,null);this.#_=s;return}}}async messageReceivedCallback(e){switch(e.kind){case Kt:{for(this.#b(e.version),this.#r??=this.attachShadow({mode:e.open_shadow_root?\"open\":\"closed\"});this.#r.firstChild;)this.#r.firstChild.remove();let t=(s,o,c,l)=>{let f=this.#x(s,l??[]);return{kind:sn,path:o,name:c,event:f}},n=(s,o)=>{this.#n?.send(o)};this.#u=new L(this.#r,t,n),this.#o=new Set(e.observed_attributes);let r=Array.from(this.#o).flatMap(s=>this.hasAttribute(s)?[{kind:ie,name:s,value:this.getAttribute(s)}]:[]);this.#a=new Set(e.observed_properties);for(let s of this.#a)Object.defineProperty(this,s,{get(){return this[`_${s}`]},set(o){this[`_${s}`]=o,this.#n?.send({kind:on,name:s,value:o})}});for(let[s,o]of Object.entries(e.provided_contexts))this.provide(s,o);for(let s of[...new Set(e.requested_contexts)])this.subscribe(s);r.length&&this.#n.send({kind:se,messages:r}),e.will_adopt_styles&&await this.#y(),this.#u.mount(e.vdom),this.dispatchEvent(new CustomEvent(\"lustre:mount\"));break}case Qt:{this.#u.push(e.patch);break}case en:{this.dispatchEvent(new re(e.name,e.data));break}case tn:{this.provide(e.key,e.value);break}case nn:{this.subscribe(e.key);break}case rn:{this.unsubscribe(e.key);break}}}disconnectedCallback(){this.unsubscribeAll(),this.#n&&(this.#n.close(),this.#n=null)}provide(e,t){if(!this.#c.has(e))this.#c.set(e,{value:t,subscribers:[]});else{let n=this.#c.get(e);n.value=t;for(let r=n.subscribers.length-1;r>=0;r--){let[s,o]=n.subscribers[r];if(!s){n.subscribers.splice(r,1);continue}s(t,o)}}}subscribe(e){e&&(this.#f.get(e)?.(),this.dispatchEvent(new ne(e,(t,n)=>{this.#n?.send({kind:cn,key:e,value:t});let r=this.#f.get(e);r!==n&&r?.(),this.#f.set(e,n)}),!0))}unsubscribe(e){this.#f.get(e)?.(),this.#f.delete(e)}unsubscribeAll(){for(let[e,t]of this.#f)t?.();this.#f.clear()}#d(){return this.hasAttribute(\"csrf-token\")?this.getAttribute(\"csrf-token\")||null:document.querySelector('meta[name=\"csrf-token\"]')?.getAttribute(\"content\")||null}#h(){if(!this.#t||!this.#e)return;this.#n&&this.#n.close();let r={onConnect:()=>{this.#l=!0,this.dispatchEvent(new CustomEvent(\"lustre:connect\"),{detail:{route:this.#t,method:this.#e}})},onMessage:s=>{this.messageReceivedCallback(s)},onClose:()=>{this.#l=!1;for(let[s,{subscribers:o}]of this.#c)!this.#_.has(s)&&o?.length===0&&this.#c.delete(s);this.dispatchEvent(new CustomEvent(\"lustre:close\",{detail:{route:this.#t,method:this.#e}}))},csrfToken:this.#i};switch(this.#e){case\"ws\":this.#n=new Ue(this.#t,r);break;case\"sse\":this.#n=new Le(this.#t,r);break;case\"polling\":this.#n=new De(this.#t,r);break}}#b(e){if(e===Ie||this.#p)return;this.#p=!0;let t=this.getAttribute(\"route\"),n=e?`Lustre v${e}`:\"an older version of Lustre\";console.error(`[lustre] The server component at \"${t}\" is running ${n} but this client runtime is from Lustre v${Ie}. They need to be the same version or the component may not work correctly.`)}async#y(){for(this.shadowRoot.adoptedStyleSheets=[];this.#s.length;)this.#s.pop().remove();this.#s=await Zt(this.#r)}#x(e,t=[]){let n={};e.isLustreEvent&&t.push(\"detail\"),(e.type===\"input\"||e.type===\"change\")&&(e.target.type===\"checkbox\"?t.push(\"target.checked\"):t.push(\"target.value\")),(e.type===\"keydown\"||e.type===\"keyup\"||e.type===\"keypress\")&&t.push(\"key\"),e.type===\"submit\"&&t.push(\"detail.formData\");for(let r of t){let s=r.split(\".\");for(let o=0,c=e,l=n;o<s.length;o++){if(o===s.length-1){l[s[o]]=c[s[o]];break}l=l[s[o]]??={},c=c[s[o]]}}return n}},Ue=class{#r;#e;#t=!1;#i=[];#n=!0;#s=500;#u=1e4;#o;#a;#l;constructor(e,{onConnect:t,onMessage:n,onClose:r}){this.#r=e,this.#o=t,this.#a=n,this.#l=r,this.#p()}#p(){this.#e=new WebSocket(this.#r),this.#n=!0,this.#i=[],this.#e.onopen=()=>{this.#s=500,this.#o()},this.#e.onmessage=({data:e})=>{try{this.#a(JSON.parse(e))}finally{this.#i.length?this.#e.send(JSON.stringify({kind:se,messages:this.#i})):this.#t=!1,this.#i=[]}},this.#e.onclose=e=>{this.#l(),e.code!==1e3&&this.#n&&this.#c()}}#c(){let e=()=>{this.#n&&(this.#p(),this.#s=Math.min(this.#s*2,this.#u))};if(document.hidden){let t=()=>{!document.hidden&&this.#n&&(document.removeEventListener(\"visibilitychange\",t),e())};document.addEventListener(\"visibilitychange\",t)}else setTimeout(e,this.#s)}send(e){if(!(!this.#e||this.#e.readyState!==WebSocket.OPEN))if(this.#t){this.#i.push(e);return}else this.#e.send(JSON.stringify(e)),this.#t=!0}close(){this.#n=!1,this.#e.close(1e3),this.#e=null}},Le=class{#r;#e;#t=!0;#i=500;#n=1e4;#s;#u;#o;constructor(e,{onConnect:t,onMessage:n,onClose:r}){this.#r=e,this.#s=t,this.#u=n,this.#o=r,this.#a()}#a(){this.#e=new EventSource(this.#r),this.#i=500,this.#t=!0,this.#e.onopen=()=>{this.#s()},this.#e.onmessage=({data:e})=>{try{this.#u(JSON.parse(e))}catch{}},this.#e.onerror=()=>{this.#e.close(),this.#o(),this.#t&&this.#l()}}#l(){let e=()=>{this.#t&&(this.#a(),this.#i=Math.min(this.#i*2,this.#n))};if(document.hidden){let t=()=>{!document.hidden&&this.#t&&(document.removeEventListener(\"visibilitychange\",t),e())};document.addEventListener(\"visibilitychange\",t)}else setTimeout(e,this.#i)}send(e){}close(){this.#t=!1,this.#e.close(),this.#o()}},De=class{#r;#e;#t;#i;#n;#s;#u;constructor(e,{onConnect:t,onMessage:n,onClose:r,csrfToken:s,interval:o}){this.#r=e,this.#e=s,this.#t=o??5e3,this.#n=t,this.#s=n,this.#u=r,this.#o().finally(()=>{this.#n(),this.#i=setInterval(()=>this.#o(),this.#t)})}async send(e){}close(){clearInterval(this.#i),this.#u()}#o(){let e=Object.assign({},this.#e&&{\"x-csrf-token\":this.#e});return fetch(this.#r,{headers:e}).then(t=>t.json()).then(this.#s).catch(console.error)}};customElements.define(\"lustre-server-component\",Ne);export{Ne as ServerComponent};",
  )
}

// ATTRIBUTES ------------------------------------------------------------------

/// The `route` attribute tells the client runtime what route it should use to
/// set up the WebSocket connection to the server. Whenever this attribute is
/// changed (by a clientside Lustre app, for example), the client runtime will
/// destroy the current connection and set up a new one.
///
pub fn route(path: String) -> Attribute(message) {
  attribute("route", path)
}

///
///
pub fn method(value: TransportMethod) -> Attribute(message) {
  attribute("method", case value {
    WebSocket -> "ws"
    ServerSentEvents -> "sse"
    Polling -> "polling"
  })
}

/// Properties of a JavaScript event object are typically not serialisable. This
/// means if we want to send them to the server Lustre first needs to make a copy
/// of any fields we want to decode first.
///
/// This attribute tells Lustre what properties to include from an event. Properties
/// can come from nested fields by using dot notation. For example, you could include
/// the `id` of the target `element` by passing `["target.id"]`:
///
/// ```gleam
/// import gleam/dynamic/decode
/// import lustre/element.{type Element}
/// import lustre/element/html
/// import lustre/event
/// import lustre/server_component
///
/// pub fn custom_button(on_click: fn(String) -> message) -> Element(message) {
///   let handler = fn(event) {
///     use id <- decode.at(["target", "id"], decode.string)
///     decode.success(on_click(id))
///   }
///
///   html.button(
///     [event.on("click", handler) |> server_component.include(["target.id"])],
///     [html.text("Click me!")],
///   )
/// }
/// ```
///
pub fn include(
  event: Attribute(message),
  properties: List(String),
) -> Attribute(message) {
  case event {
    Event(..) -> Event(..event, include: properties)
    _ -> event
  }
}

/// If this attribute is present, the client runtime will include the CSRF token
/// in the query parameters when connecting to the server. This can be used to
/// mitigate cross-site request forgery attacks, by ensuring that only clients
/// that have access to the token can connect to the server component runtime.
/// 
/// *Note**: When this attribute is not provided, the client runtime will look for
/// a `<meta name="csrf-token" content="...">` tag in the page and use the content
/// of that tag as the CSRF token. We recommend using this approach over the
/// `csrf_token` attribute where possible.
/// 
pub fn csrf_token(token: String) -> Attribute(message) {
  attribute("csrf-token", token)
}

/// Declare any contexts that a server component will provide when it connects.
/// Any contexts named here will automatically provide the value `null` when the
/// `<lustre-server-component>` element is first rendered, preventing timing issues
/// related to slotted content with context subscriptions.
/// 
pub fn provides(names: List(String)) -> Attribute(message) {
  attribute("provides", string.join(names, " "))
}

// ACTIONS ---------------------------------------------------------------------

@target(erlang)
/// Recover the `Subject` of the server component runtime so that it can be used
/// in supervision trees or passed to other processes. If you want to hand out
/// different `Subject`s to send messages to your application, take a look at the
/// [`select`](#select) effect.
///
/// > **Note**: this function is not available on the JavaScript target.
///
pub fn subject(runtime: Runtime(message)) -> Subject(RuntimeMessage(message)) {
  coerce(runtime)
}

@target(erlang)
/// Recover the `Pid` of the server component runtime so that it can be used in
/// supervision trees or passed to other processes. If you want to hand out
/// different `Subject`s to send messages to your application, take a look at the
/// [`select`](#select) effect.
///
/// > **Note**: this function is not available on the JavaScript target.
///
pub fn pid(runtime: Runtime(message)) -> Pid {
  let assert Ok(pid) = process.subject_owner(subject(runtime))

  pid
}

@target(erlang)
@external(erlang, "gleam@function", "identity")
fn coerce(value: a) -> b

/// Register a `Subject` to receive messages and updates from Lustre's server
/// component runtime. The process that owns this will be monitored and the
/// subject will be gracefully removed if the process dies.
///
/// > **Note**: if you are developing a server component for the JavaScript runtime,
/// > you should use [`register_callback`](#register_callback) instead.
///
pub fn register_subject(
  client: Subject(ClientMessage(message)),
) -> RuntimeMessage(message) {
  runtime.ClientRegisteredSubject(client)
}

/// Deregister a `Subject` to stop receiving messages and updates from Lustre's
/// server component runtime. The subject should first have been registered with
/// [`register_subject`](#register_subject) otherwise this will do nothing.
///
pub fn deregister_subject(
  client: Subject(ClientMessage(message)),
) -> RuntimeMessage(message) {
  runtime.ClientDeregisteredSubject(client)
}

/// Register a callback to be called whenever the server component runtime
/// produces a message. Avoid using anonymous functions with this function, as
/// they cannot later be removed using [`deregister_callback`](#deregister_callback).
///
/// > **Note**: server components running on the Erlang target are **strongly**
/// > encouraged to use [`register_subject`](#register_subject) instead of this
/// > function.
///
pub fn register_callback(
  callback: fn(ClientMessage(message)) -> Nil,
) -> RuntimeMessage(message) {
  runtime.ClientRegisteredCallback(callback)
}

/// Deregister a callback to be called whenever the server component runtime
/// produces a message. The callback to remove is determined by function equality
/// and must be the same function that was passed to [`register_callback`](#register_callback).
///
/// > **Note**: server components running on the Erlang target are **strongly**
/// > encouraged to use [`register_subject`](#register_subject) instead of this
/// > function.
///
pub fn deregister_callback(
  callback: fn(ClientMessage(message)) -> Nil,
) -> RuntimeMessage(message) {
  runtime.ClientDeregisteredCallback(callback)
}

// EFFECTS ---------------------------------------------------------------------

/// Instruct any connected clients to emit a DOM event with the given name and
/// data. This lets your server component communicate to the frontend the same way
/// any other HTML elements do: you might emit a `"change"` event when some part
/// of the server component's state changes, for example.
///
/// This is a real DOM event and any JavaScript on the page can attach an event
/// listener to the server component element and listen for these events.
///
pub fn emit(event: String, data: Json) -> Effect(message) {
  effect.event(event, data)
}

/// On the Erlang target, Lustre's server component runtime is an OTP
/// [actor](https://hexdocs.pm/gleam_otp/gleam/otp/actor.html) that can be
/// communicated with using the standard process API and the `Subject` returned
/// when starting the server component.
///
/// Sometimes, you might want to hand a different `Subject` to a process to restrict
/// the type of messages it can send or to distinguish messages from different
/// sources from one another. The `select` effect creates a fresh `Subject` each
/// time it is run. By returning a `Selector` you can teach the Lustre server
/// component runtime how to listen to messages from this `Subject`.
///
/// The `select` effect also gives you the dispatch function passed to `effect.from`.
/// This is useful in case you want to store the provided `Subject` in your model
/// for later use. For example you may subscribe to a pubsub service and later use
/// that same `Subject` to unsubscribe.
///
/// > **Note**: This effect does nothing on the JavaScript runtime, where `Subject`s
/// > and `Selector`s don't exist, and is the equivalent of returning `effect.none()`.
///
pub fn select(
  sel: fn(fn(message) -> Nil, Subject(a)) -> Selector(message),
) -> Effect(message) {
  effect.select(sel)
}

// DECODERS --------------------------------------------------------------------

/// The server component client runtime sends JSON-encoded messages for the server
/// runtime to execute. Because your own WebSocket server sits between the two
/// parts of the runtime, you need to decode these actions and pass them to the
/// server runtime yourself.
///
pub fn runtime_message_decoder() -> Decoder(RuntimeMessage(message)) {
  decode.map(
    transport.server_message_decoder(),
    runtime.ClientDispatchedMessage,
  )
}

// ENCODERS --------------------------------------------------------------------

/// Encode a message you can send to the client runtime to respond to. The server
/// component runtime will send messages to any registered clients to instruct
/// them to update their DOM or emit events, for example.
///
/// Because your WebSocket server sits between the two parts of the runtime, you
/// need to encode these actions and send them to the client runtime yourself.
///
pub fn client_message_to_json(message: ClientMessage(message)) -> Json {
  transport.client_message_to_json(message)
}
