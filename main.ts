import { mkdirSync, readdirSync, readFileSync, writeFileSync } from 'node:fs';

const div='#DIV/0!', num='#NUM!', na='#N/A';
function fail(e='#VALUE!') { throw e; }
const dec=/^-?\d+(\.\d+)?$/;
const address=(r,c)=>String.fromCharCode(c)+r;
const ref=n=>n[0]==='ref';
const ops=['= <> < > <= >=','&','+ -','* /','^'].map(s=>s.split(' '));

function* cells([r,c,h,w]) {
  for (let i=0; i<h; i++)
    for (let j=0; j<w; j++) yield address(r+i,c+j);
}

const name=s=>s.toUpperCase().replaceAll('$','');
function parse(s) {
  const ts=s.match(/"(?:[^"]|"")*"|\d+(?:\.\d+)?|[a-z0-9$_.]+|[<>]=|<>|\S/gi);
  const refs=[];
  let p=0;
  function atom() {
    const t=ts[p++], u=name(t);
    if ('+-'.includes(t)) return ['sign',t,atom()];
    if (t==='(') { const a=expr(0); p++; return a; }
    if (t[0]==='"') return t.slice(1,-1).replaceAll('""','"');
    if (dec.test(t)) return +t;
    if (ts[p]==='(') {
      const args=[];
      while (ts[++p]!==')') {
        args.push(expr(0));
        if (ts[p]!==',') break;
      }
      p++;
      return ['call',u,args];
    }
    if (u==='TRUE' || u==='FALSE') return u==='TRUE';
    if (!/^[A-Z]\d+$/.test(u)) return ['?'];
    const range=ts[p]===':';
    const xy=t=>[+t.slice(1),t.charCodeAt(0)];
    const [r,c]=xy(u), [y,x]=range ? xy(name(ts[(p+=2)-1])) : [r,c];
    const box=[Math.min(r,y),Math.min(c,x),Math.abs(y-r)+1,Math.abs(x-c)+1];
    refs.push(box);
    return ['ref',box,range];
  }
  function expr(l) {
    let n=ops[l] ? expr(l+1) : atom();
    if (ops[l]) while (ops[l].includes(ts[p])) n=[ts[p++],n,expr(l+1)];
    else while (ts[p]==='%') { p++; n=['sign','%',n]; }
    return n;
  }
  return [expr(0),refs];
}
function number(v) {
  if (typeof v!=='string') return +(v??0);
  const m=v.trim().match(/^([+-]?(?:\d+\.?\d*|\.\d+)(?:e[+-]?\d+)?)\s*(%?)$/i);
  return m ? +m[1]/(m[2]?100:1) : fail();
}

const boolean=v=>typeof v!=='string' ? !!v : /^true$/i.test(v) || (/^false$/i.test(v) ? false : fail());

function str(v) {
  return typeof v==='number' ? String(+v.toPrecision(15)) :
    typeof v==='boolean' ? v?'TRUE':'FALSE' : v ?? '';
}

function cmp(a,b) {
  const zero={number:0,string:'',boolean:false,undefined:0};
  a ??= zero[typeof b];
  b ??= zero[typeof a];
  if (typeof a!==typeof b) return typeof a==='number' || typeof b==='boolean' ? -1 : 1;
  if (typeof a === 'string') [a,b] = [a.toLowerCase(),b.toLowerCase()];
  return a<b ? -1 : +(a>b);
}

const finite=v=> isFinite(v) ? v : fail(num);
const epoch=Date.UTC(1899,11,30), day=86400000;
const serial=v=>v>=61 && v<=2958465 ? v : fail(num);
function workbook(input) {
  const forms={}, cache={};
  for (const line of input.split('\n')) if (line) {
    const [k,s]=line.split('\t');
    if (s[0] === '=') forms[k]=parse(s.slice(1));
    else cache[k]=() => s[0] === "'" ? s.slice(1) :
      s === 'TRUE' || s === 'FALSE' ? s === 'TRUE' : dec.test(s) ? +s : s;
  }
  // Include lazy branches.
  for (const k in forms) {
    const seen=new Set();
    function cycle(x) {
      if (!forms[x] || seen.has(x)) return;
      seen.add(x);
      for (const b of forms[x][1]) for (const y of cells(b))
        if (y===k || cycle(y)) return true;
    }
    if (cycle(k)) cache[k]=()=>fail('#CIRC!');
  }
  function read(k) {
    if (!cache[k] && forms[k])
      try { const x=ev(forms[k][0])??0; cache[k]=()=>x; }
      catch (e) { cache[k]=()=>fail(e); }
    return cache[k]?.();
  }

  function ev(node) {
    if (!Array.isArray(node)) return node;
    const [type,a,b]=node;
    if (type==='?') fail('#NAME?');
    if (type==='ref') return b ? fail() : read(address(...a));
    if (type==='call') return call(a,b,read,ev);
    if (type==='sign') return a==='+' ? ev(b) : number(ev(b))/(a==='-' ? -1 : 100);
    const l=ev(a);
    if (type==='&') return str(l)+str(ev(b));
    if ('=<>'.includes(type[0])) {
      const d=cmp(l,ev(b));
      return {'=':!d,'<>':!!d,'<':d<0,'>':d>0,'<=':d<=0,'>=':d>=0}[type];
    }
    const x=number(l), y=number(ev(b));
    if (!y && type==='/') fail(div);
    if (!x && type==='^' && y<=0) fail(y ? div : num);
    return finite(type==='+' ? x+y : type==='-' ? x-y : type==='*' ? x*y : type==='/' ? x/y : x**y);
  }
  let out='';
  for (const k in forms) {
    let s;
    try {
      const x=read(k);
      s=typeof x==='string' ? JSON.stringify(x) : typeof x==='boolean' ? str(x) : x;
    } catch (e) { s=e; }
    out+=k+'\t'+s+'\n';
  }
  return out;
}
const parts={YEAR:'FullYear',MONTH:'Month',DAY:'Date'};
const sizes={IF:23,INDEX:23,MATCH:23,VLOOKUP:34,LEFT:12,RIGHT:12,LEN:11,DATE:33,YEAR:11,MONTH:11,DAY:11};

function call(f,args,read,ev) {
  const len=args.length, v=i=>ev(args[i]), n=i=>Math.trunc(number(v(i)));
  if (/^(SUM|AVERAGE|MIN|MAX|COUNT|CONCAT)$/.test(f)) {
    const xs=[];
    let text='';
    for (const arg of args) for (const k of ref(arg) ? cells(arg[1]) : [null]) {
      try {
        const x=k ? read(k) : ev(arg);
        if (f==='CONCAT') text+=str(x);
        else if (k ? typeof x==='number' : x!==undefined || f!=='COUNT') xs.push(number(x));
      } catch (e) { if (f!=='COUNT') throw e; }
    }
    if (f==='CONCAT') return text;
    if (f==='COUNT') return xs.length;
    if (/^M(IN|AX)$/.test(f)) return xs.reduce((a,b)=>f==='MIN' ? a<b?a:b : a>b?a:b,xs[0] ?? 0);
    const sum=xs.reduce((a,b)=>a+b,0);
    return f==='SUM' ? finite(sum) : xs.length ? finite(sum/xs.length) : fail(div);
  }
  const size=sizes[f]||fail('#NAME?');
  if (len<(size/10|0) || len>size%10) fail();
  if (f === 'IF') return boolean(v(0)) ? v(1) : len===3 && v(2);
  if (f === 'DATE') {
    const y=n(0), m=n(1), d=n(2);
    return y<1900 || y>9999 ? fail(num) : serial((Date.UTC(y,m-1,d)-epoch)/day);
  }
  if (parts[f]) return new Date(epoch+day*serial(Math.floor(number(v(0)))))['getUTC'+parts[f]]()+ +(f==='MONTH');
  if (/^(LEFT|RIGHT|LEN)$/.test(f)) {
    const s = str(v(0)), k = len===2 ? n(1) : 1;
    return k<0 ? fail() : f==='LEN' ? s.length : f==='LEFT' ? s.slice(0,k) : k ? s.slice(-k) : '';
  }

  const index=f==='INDEX', table=f==='VLOOKUP';
  const target=index?null:v(0), arg=args[index?0:1];
  if (target===undefined) fail(na);
  if (!ref(arg)) fail();
  const [r,c,h,w]=arg[1];
  let i=index?n(1):1, j=table||index&&len===3?n(2):1;
  const mode=index?0:table?len<4||boolean(v(3)):len<3?1:Math.sign(n(2));
  if (index&&len===2&&h===1&&w>1) [i,j] = [1,i];
  if (i<1||j<1) fail();
  if (i>h||j>w) fail('#REF!');
  if (index) return read(address(r+i-1,c+j-1));
  if (!table&&h>1&&w>1) fail(na);

  let pos=0,hit=0;
  for (const k of cells([r,c,h,table ? 1 : w])) {
    pos++;
    let x;
    try { x=read(k); } catch { continue; }
    if (typeof x !== typeof target) continue;
    const d=cmp(x,target);
    if (d*mode>0) break;
    if (mode || !d) hit=pos;
    if (!mode && !d) break;
  }
  return !hit ? fail(na) : table ? read(address(r+hit-1,c+j-1)) : hit;
}
const I=process.env.MAKEFUN_INPUT_DIR??'/input', O=process.env.MAKEFUN_OUTPUT_DIR??'/output';
for (const id of readdirSync(I)) {
  mkdirSync(O+'/'+id,{recursive:true});
  writeFileSync(O+'/'+id+'/values.txt',workbook(readFileSync(I+'/'+id+'/workbook.txt','utf8')));
}
