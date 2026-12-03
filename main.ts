import { mkdirSync, readdirSync, readFileSync, writeFileSync } from 'node:fs';

const div='#DIV/0!',num='#NUM!',na='#N/A';
function fail(e='#VALUE!') { throw e; }
const dec=/^-?\d+(\.\d+)?$/;
const address=(r,c)=>String.fromCharCode(c)+r;
const bp={'=':1,'<>':1,'<':1,'>':1,'<=':1,'>=':1,'&':2,'+':3,'-':3,'*':4,'/':4,'^':5,'%':6};
const addr=/^\$?([A-Z])\$?([1-9]\d{0,2})$/i;

function* cells([r,c,h,w]) {
  for (let i=0; i<h; i++)
    for (let j=0; j<w; j++) yield address(r+i,c+j);
}

function parse(s) {
  const ts=s.match(/"(?:[^"]|"")*"|\d+(?:\.\d+)?|[\w$.]+|[<>]=|<>|\S/g)??[];
  const refs=[];
  let p=0;
  const take=t=>ts[p]===t && ++p;
  const need=t=>take(t)||fail();
  function atom() {
    const t=ts[p++]??fail();
    if (t==='+'||t==='-') return ['sign',t,expr(7)];
    if (t==='(') { const a=expr(); need(')'); return a; }
    if (t[0]==='"') return t.slice(1,-1).replaceAll('""','"');
    if (dec.test(t)) return +t;
    const u=t.toUpperCase();
    if (take('(')) {
      const args=[];
      if (!take(')')) {
        do { args.push(expr()); } while (take(','));
        need(')');
      }
      return ['call',u,args];
    }
    if (/^(TRUE|FALSE)$/.test(u)) return u==='TRUE';
    const a=addr.exec(t);
    if (!a) return ['?'];
    const range=take(':');
    const b=range ? addr.exec(ts[p++])??fail() : a;
    const r=+a[2],y=+b[2],c=a[1].charCodeAt()&95,x=b[1].charCodeAt()&95;
    const box=[Math.min(r,y),Math.min(c,x),Math.abs(y-r)+1,Math.abs(x-c)+1];
    refs.push(box);
    return ['ref',box,range];
  }
  function expr(min=1) {
    let n=atom();
    while (bp[ts[p]]>=min) {
      const op=ts[p++];
      // Exclude equal precedence on the RHS.
      n=op==='%' ? ['sign',op,n] : [op,n,expr(bp[op]+1)];
    }
    return n;
  }
  try {
    const tree=expr();
    if (p===ts.length) return [tree,refs];
  } catch {}
  return [['?','#VALUE!'],[]];
}
function number(v) {
  if (typeof v!=='string') return +(v??0);
  const m=/^\s*([+-]?(?:\d+\.?\d*|\.\d+)(?:e[+-]?\d+)?)\s*(%?)\s*$/i.exec(v);
  return m ? +m[1]/(m[2]?100:1) : fail();
}

const boolean=v=>typeof v!=='string' ? !!v : /^true$/i.test(v)||(!/^false$/i.test(v)&&fail());

function str(v) {
  return typeof v==='number' ? String(+v.toPrecision(15)) :
    typeof v==='boolean' ? v?'TRUE':'FALSE' : v??'';
}

const zero={number:0,string:'',boolean:false,undefined:0};
function cmp(a,b) {
  a??=zero[typeof b];
  b??=zero[typeof a];
  if (typeof a!==typeof b) return typeof a==='number'||typeof b==='boolean' ? -1 : 1;
  if (typeof a==='string') [a,b]=[a.toLowerCase(),b.toLowerCase()];
  return a<b ? -1 : +(a>b);
}

const finite=v=>isFinite(v)?v:fail(num);
const epoch=Date.UTC(1899,11,30), day=86400000;
const serial=v=>v>=61&&v<=2958465 ? v : fail(num);
function workbook(input) {
  const forms={},cache={};
  for (const line of input.split('\n')) if (line) {
    const [k,s]=line.split('\t');
    if (s[0]==='=') forms[k]=parse(s.slice(1));
    else cache[k]=s[0]==="'" ? s.slice(1) :
      /^(TRUE|FALSE)$/.test(s) ? s==='TRUE' : dec.test(s) ? +s : s;
  }
  for (const k in forms) {
    const seen=new Set();
    function cycle(x) {
      if (seen.has(x)) return;
      seen.add(x);
      for (const b of forms[x]?.[1]??[]) for (const y of cells(b))
        if (y===k || cycle(y)) return true;
    }
    if (cycle(k)) cache[k]=['#CIRC!'];
  }
  // Arrays in the cache hold errors.
  function read(k) {
    if (!(k in cache)&&forms[k])
      try { cache[k]=ev(forms[k][0])??0; }
      catch (e) { cache[k]=[e]; }
    const x=cache[k];
    return Array.isArray(x)?fail(...x):x;
  }

  function ev(node) {
    if (!Array.isArray(node)) return node;
    const [op,a,b]=node;
    if (op==='?') fail(a??'#NAME?');
    if (op==='ref') return b?fail():read(address(...a));
    if (op==='call') return call(a,b,read,ev);
    if (op==='sign') return a==='+'?ev(b):finite(number(ev(b))/(a==='-'?-1:100));
    const l=ev(a);
    if (op==='&') return str(l)+str(ev(b));
    if ('=<>'.includes(op[0])) {
      const d=cmp(l,ev(b));
      return {'=':!d,'<>':!!d,'<':d<0,'>':d>0,'<=':d<=0,'>=':d>=0}[op];
    }
    const x=number(l), y=number(ev(b));
    if (!y&&op==='/') fail(div);
    if (!x&&op==='^'&&y<=0) fail(y?div:num);
    return finite(op==='+'?x+y:op==='-'?x-y:op==='*'?x*y:op==='/'?x/y:x**y);
  }
  return Object.keys(forms).map(k=>{
    let x;
    try {
      x=read(k);
      x=typeof x==='string'?JSON.stringify(x):x===true?'TRUE':x===false?'FALSE':x;
    } catch (e) { x=e; }
    return k+'\t'+x+'\n';
  }).join('');
}
const parts={YEAR:'FullYear',MONTH:'Month',DAY:'Date'};
const sizes={IF:23,INDEX:23,MATCH:23,VLOOKUP:34,LEFT:12,RIGHT:12,LEN:11,DATE:33,YEAR:11,MONTH:11,DAY:11};

function call(f,args,read,ev) {
  const len=args.length,v=i=>ev(args[i]),n=i=>Math.trunc(number(v(i)));
  if (/^(SUM|AVERAGE|MIN|MAX|COUNT|CONCAT)$/.test(f)) {
    const count=f==='COUNT',concat=f==='CONCAT';
    const bound=f==='MIN'?Math.min:f==='MAX'?Math.max:null;
    let sum=0,n=0,text='';
    for (const arg of args) for (const k of arg[0]==='ref'?cells(arg[1]):[null]) {
      try {
        const x=k?read(k):ev(arg);
        if (concat) text+=str(x);
        else if (k?typeof x==='number':x!==undefined||!count) {
          const y=number(x);
          if (!count) sum=bound?n?bound(sum,y):y:sum+y;
          n++;
        }
      } catch (e) { if (!count) throw e; }
    }
    return concat?text:count?n:bound?sum:finite(sum/(f==='SUM'?1:n||fail(div)));
  }
  const size=sizes[f]||fail('#NAME?');
  if (len<(size/10|0)||len>size%10) fail();
  if (f==='IF') return boolean(v(0))?v(1):len===3&&v(2);
  if (f==='DATE') {
    const y=n(0), t=Date.UTC(y,n(1)-1,n(2));
    return y<1900||y>9999 ? fail(num) : serial((t-epoch)/day);
  }
  if (parts[f]) return new Date(epoch+day*serial(Math.floor(number(v(0)))))['getUTC'+parts[f]]()+(f==='MONTH');
  if (/^(LEN|LEFT|RIGHT)$/.test(f)) {
    const s=str(v(0)), k=len===2 ? n(1) : 1;
    return k<0 ? fail() : f==='LEN' ? s.length : f==='LEFT' ? s.slice(0,k) : k ? s.slice(-k) : '';
  }

  const index=f==='INDEX', table=f==='VLOOKUP';
  const target=index?null:v(0), arg=args[index?0:1];
  if (target===undefined) fail(na);
  const [r,c,h,w]=arg[0]==='ref'?arg[1]:fail();
  let i=index?n(1):1, j=table||index&&len===3?n(2):1;
  const dir=index?0:table?+(len<4||boolean(v(3))):len<3?1:Math.sign(n(2));
  if (index&&len===2&&h===1&&w>1) [i,j]=[1,i];
  if (i<1||j<1) fail();
  if (i>h||j>w) fail('#REF!');
  if (index) return read(address(r+i-1,c+j-1));
  if (!table&&h>1&&w>1) fail(na);

  let pos=0,hit=0;
  for (const k of cells([r,c,h,table?1:w])) {
    pos++;
    let x;
    try { x=read(k); } catch { continue; }
    if (typeof x!==typeof target) continue;
    const d=cmp(x,target);
    if (d*dir>0) break;
    if (dir||!d) hit=pos;
    if (!dir&&hit) break;
  }
  return !hit?fail(na):table?read(address(r+hit-1,c+j-1)):hit;
}
const I=process.env.MAKEFUN_INPUT_DIR??'/input',O=process.env.MAKEFUN_OUTPUT_DIR??'/output';
for (const id of readdirSync(I)) {
  mkdirSync(O+'/'+id,{recursive:true});
  writeFileSync(O+'/'+id+'/values.txt',workbook(readFileSync(I+'/'+id+'/workbook.txt','utf8')));
}
