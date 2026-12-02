import{mkdirSync,readFileSync,readdirSync,writeFileSync}from"node:fs"
const priority={"=":1,"<>":1,"<":1,">":1,"<=":1,">=":1,"&":2,"+":3,"-":3,"*":4,"/":4,"^":5,"%":6
},address=/^\$?([A-Z])\$?([1-9]\d{0,2})$/i,index=([,e,t])=>26*(Number(t)-1)+e.toUpperCase().charCodeAt(0)-65
function parse(e){const t=e.match(/"(?:[^"]|"")*"|\$?[a-z]+(?:\$?\d+)?|\d+(?:\.\d+)?|<>|<=|>=|[^\s]/gi)
let r=0
return function e(o=0){const n=t[r++],s=n.toUpperCase(),i=n.match(address)
let c
if("("===n)c=e(),r++
else if("+"===n||"-"===n)c=["+"===n?"pos":"neg",e(6)]
else if('"'===n[0])c=n.slice(1,-1).replaceAll('""','"')
else if(/^\d/.test(n))c=Number(n)
else if("("===t[r])if(c=[s],r++,")"!==t[r])do{c.push(e())}while(","===t[r++])
else r++
else i?(c=["@",index(i)],":"===t[r]&&(r++,c.push(index(t[r++].match(address))))):c="TRUE"===s||"FALSE"===s?"TRUE"===s:["?"]
for(;priority[t[r]]>o;){const o=t[r++]
c="%"===o?[o,c]:[o,c,e(priority[o])]}return c}()}function bounds([,e,t=e]){
const r=e%26,o=t%26,n=Math.floor(e/26),s=Math.floor(t/26)
return[Math.min(r,o),Math.min(n,s),Math.max(r,o),Math.max(n,s)]}function*cells(e){const[t,r,o,n]=bounds(e)
for(let e=r;e<=n;e++)for(let r=t;r<=o;r++)yield 26*e+r}function*references(e){
if(Array.isArray(e))if("@"===e[0])yield*cells(e)
else for(const t of e.slice(1))yield*references(t)}function cycles(e){
const t=new Map([...e].map(([t,r])=>[t,[...new Set(references(r))].filter(t=>e.has(t))])),r=new Map,o=new Map,n=[],s=new Set,i=new Set
function c(e){r.set(e,r.size),o.set(e,r.get(e)),n.push(e),s.add(e)
for(const n of t.get(e))r.has(n)?s.has(n)&&o.set(e,Math.min(o.get(e),r.get(n))):(c(n),
o.set(e,Math.min(o.get(e),o.get(n))))
if(o.get(e)!==r.get(e))return
const f=[]
do{f.push(n.pop()),s.delete(f.at(-1))}while(f.at(-1)!==e)
if(f.length>1||t.get(e).includes(e))for(const e of f)i.add(e)}for(const t of e.keys())r.has(t)||c(t)
return i}const error=e=>{throw Symbol.for(e)},checked=e=>{if("symbol"==typeof e)throw e
return e},finite=e=>Number.isFinite(e)?e:error("#NUM!")
function number(e){if("string"!=typeof e)return Number(e)
const t=e.trim()
return/^[+-]?(?:\d+(?:\.\d+)?|\.\d+)(?:e[+-]?\d+)?%?$/i.test(t)||error("#VALUE!"),
t.endsWith("%")?Number(t.slice(0,-1))/100:Number(t)}
const text=e=>"number"==typeof e?String(+e.toPrecision(15)):"boolean"==typeof e?e?"TRUE":"FALSE":e??""
function bool(e){return"string"!=typeof e?Boolean(e):!!/^true$/i.test(e)||!/^false$/i.test(e)&&void error("#VALUE!")}
const empty=e=>"string"==typeof e?"":"boolean"!=typeof e&&0
function compare(e,t){e??=empty(t),t??=empty(e)
const r=["number","string","boolean"],o=r.indexOf(typeof e)-r.indexOf(typeof t)
return o||("string"==typeof e&&(e=e.toLowerCase(),t=t.toLowerCase()),e>t?1:e<t?-1:0)}const arity={IF:[2,3],
VLOOKUP:[3,4],INDEX:[2,3],MATCH:[2,3],LEFT:[1,2],RIGHT:[1,2],LEN:[1,1],DATE:[3,3],YEAR:[1,1],MONTH:[1,1],DAY:[1,1]
},epoch=Date.UTC(1899,11,30),day=864e5,serial=e=>e>=61&&e<=2958465?e:error("#NUM!")
function solve(e){const t=new Map,r=new Map,o=new Map
for(const n of e.split("\n").filter(Boolean)){const[e,s]=n.replace(/\r$/,"").split("\t"),i=index(e.match(address))
s.startsWith("=")?(t.set(i,parse(s.slice(1))),o.set(i,e)):r.set(i,"'"===s[0]?s.slice(1):"TRUE"===s||"FALSE"!==s&&(/^-?\d+(\.\d+)?$/.test(s)?Number(s):s))
}for(const e of cycles(t))r.set(e,Symbol.for("#CIRC!"))
function n(e){if(!r.has(e)&&t.has(e))try{r.set(e,i(t.get(e)))}catch(t){if("symbol"!=typeof t)throw t
r.set(e,t)}return r.get(e)??null}function s(e,t,r){let o=-1,s=0
for(const i of t){const t=n(i)
if(typeof e==typeof t){const n=compare(t,e)
if(!r&&!n)return s
if(r){if(n*r>0)break
o=s}}s++}return o<0?error("#N/A"):o}function i(e){if(!Array.isArray(e))return e
const[t,...r]=e,[o,c,f,l]=r,u=r.length,a=e=>i(r[e]),p=e=>Math.trunc(number(a(e)))
if("@"===t)return 1===u?checked(n(o)):error("#VALUE!")
if("pos"===t)return a(0)
if("neg"===t)return-number(a(0))
if("%"===t)return number(a(0))/100
if(Object.hasOwn(priority,t)){const e=a(0),r=a(1)
if("&"===t)return text(e)+text(r)
if("= <> < > <= >=".split(" ").includes(t)){const o=compare(e,r)
return{"=":0===o,"<>":0!==o,"<":o<0,">":o>0,"<=":o<=0,">=":o>=0}[t]}const o=number(e),n=number(r)
return(!n&&"/"===t||!o&&n<0&&"^"===t)&&error("#DIV/0!"),o||n||"^"!==t||error("#NUM!"),
finite("+"===t?o+n:"-"===t?o-n:"*"===t?o*n:"/"===t?o/n:o**n)}
if("SUM AVERAGE MIN MAX COUNT CONCAT".split(" ").includes(t)){const e=[]
let o=""
for(const s of r){const r="@"===s?.[0]
if("COUNT"===t)if(r)for(const t of cells(s))"number"==typeof n(t)&&e.push(1)
else try{const t=i(s)
null!==t&&(number(t),e.push(1))}catch(e){if("symbol"!=typeof e)throw e
}else for(const c of r?Array.from(cells(s),n):[i(s)])checked(c),
"CONCAT"===t?o+=text(c):r&&"number"!=typeof c||e.push(number(c))}if("CONCAT"===t)return o
if("COUNT"===t)return e.length
if("MIN"===t||"MAX"===t)return e.length?e.reduce("MIN"===t?(e,t)=>Math.min(e,t):(e,t)=>Math.max(e,t)):0
const s=finite(e.reduce((e,t)=>e+t,0))
return"SUM"===t?s:e.length?s/e.length:error("#DIV/0!")}if(Object.hasOwn(arity,t)||error("#NAME?"),
(u<arity[t][0]||u>arity[t][1])&&error("#VALUE!"),"IF"===t)return bool(a(0))?a(1):3===u&&a(2)
if("INDEX"===t||"MATCH"===t||"VLOOKUP"===t){const e="INDEX"===t?null:a(0),r="INDEX"===t?o:c
"INDEX"!==t&&null===e&&error("#N/A"),Array.isArray(r)&&"@"===r[0]||error("#VALUE!")
const[i,f,l,y]=bounds(r),d=l-i+1,h=y-f+1
let m=1,A=1
if("INDEX"===t)m=p(1),3===u?A=p(2):1===h&&d>1&&(A=m,m=1)
else{if("MATCH"===t){const t=3===u?Math.sign(p(2)):1
return d>1&&h>1&&error("#N/A"),1+s(e,cells(r),t)}{A=p(2)
const t=4===u?+bool(a(3)):1
A<1&&error("#VALUE!"),A>d&&error("#REF!"),m=1+s(e,cells(["@",26*f+i,26*y+i]),t)}}return(m<1||A<1)&&error("#VALUE!"),
(m>h||A>d)&&error("#REF!"),checked(n(26*(f+m-1)+i+A-1))}if("LEFT"===t||"RIGHT"===t||"LEN"===t){const e=text(a(0))
if("LEN"===t)return e.length
const r=2===u?p(1):1
return r<0&&error("#VALUE!"),"LEFT"===t?e.slice(0,r):e.slice(Math.max(0,e.length-r))}if("DATE"===t){
const e=p(0),t=p(1),r=p(2)
return(e<1900||e>9999)&&error("#NUM!"),serial((Date.UTC(e,t-1,r)-epoch)/day)}
const y=new Date(epoch+day*serial(Math.floor(number(a(0)))))
return"YEAR"===t?y.getUTCFullYear():"MONTH"===t?y.getUTCMonth()+1:y.getUTCDate()}let c=""
for(const[e,t]of o){const r=n(e)
c+=`${t}\t${"symbol"==typeof r?Symbol.keyFor(r):"string"==typeof r?JSON.stringify(r):"boolean"==typeof r?text(r):String(r??0)}\n`
}return c}const input=process.env.MAKEFUN_INPUT_DIR??"/input",output=process.env.MAKEFUN_OUTPUT_DIR??"/output"
for(const e of readdirSync(input)){const t=solve(readFileSync(`${input}/${e}/workbook.txt`,"utf8"))
mkdirSync(`${output}/${e}`,{recursive:!0}),writeFileSync(`${output}/${e}/values.txt`,t)}