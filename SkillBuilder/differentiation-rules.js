
'use strict';
(()=>{
const rule=document.documentElement.dataset.rule;
const byId=id=>document.getElementById(id),choose=items=>items[Math.floor(Math.random()*items.length)];
let current;
const nonzero=[-3,-2,-1,1,2,3];
function linear(a,b,variable='x'){return (a===1?'':a===-1?'-':a)+variable+(b===0?'':b>0?'+'+b:String(b));}
function basic(kind=null){
  kind=kind||choose(['polynomial','sin','cos','ln','exp']);
  const a=choose(nonzero);
  if(kind==='polynomial'){
    const n=choose([1,2,3]),b=choose([-3,-2,-1,1,2,3]);
    return {expression:linear(a,b,n===1?'x':'x^'+n),derivative:n===1?String(a):linear(a*n,0,n===2?'x':'x^'+(n-1))};
  }
  const multiplier=a===1?'':a===-1?'-':String(a);
  if(kind==='sin')return {expression:multiplier+'sin(x)',derivative:multiplier+'cos(x)'};
  if(kind==='cos')return {expression:multiplier+'cos(x)',derivative:(-a===1?'':-a===-1?'-':String(-a))+'sin(x)'};
  if(kind==='ln')return {expression:multiplier+'ln(x)',derivative:a+'/x'};
  return {expression:multiplier+'e^x',derivative:multiplier+'e^x'};
}
function outer(kind,argument,n){
  if(kind==='power')return '('+argument+')^'+n;
  return kind==='exp'?'e^('+argument+')':kind+'('+argument+')';
}
function outerDerivative(kind,argument,n){
  if(kind==='power')return n+'*('+argument+')^'+(n-1);
  if(kind==='sin')return 'cos('+argument+')';
  if(kind==='cos')return '-sin('+argument+')';
  if(kind==='ln')return '1/('+argument+')';
  return 'e^('+argument+')';
}
function generateQuestion(){
  if(rule==='chain'){
    const kind=choose(['power','sin','cos','ln','exp']),n=choose([2,3,4,5]);
    let inner;
    if(kind==='ln'||choose([true,true,false])){
      const a=choose([1,2,3]),b=choose([1,2,3]),power=choose([1,2]);
      inner={kind:'polynomial',a,b,power,expression:linear(a,b,power===1?'x':'x^2'),derivative:power===1?String(a):linear(2*a,0)};
    }else inner=basic(choose(['sin','cos','ln','exp']));
    const answer='('+outerDerivative(kind,inner.expression,n)+')*('+inner.derivative+')';
    return {kind,n,inner,expression:outer(kind,inner.expression,n),answer,signature:kind+':'+n+':'+inner.expression};
  }
  let u=basic('polynomial'),v=basic();
  while(v.expression===u.expression)v=basic();
  if(choose([true,false]))[u,v]=[v,u];
  const expression=rule==='product'?'('+u.expression+')*('+v.expression+')':'('+u.expression+')/('+v.expression+')';
  const numerator='('+u.derivative+')*('+v.expression+')-('+u.expression+')*('+v.derivative+')';
  const answer=rule==='product'?'('+u.derivative+')*('+v.expression+')+('+u.expression+')*('+v.derivative+')':'('+numerator+')/('+v.expression+')^2';
  return {u,v,expression,answer,signature:expression};
}
// A restricted expression parser supplies the preview and evaluates expressions without eval.
function parse(text){
  const source=text.trim().replace(/[−–]/g,'-').replace(/^\s*(?:dy\s*\/\s*dx|y')\s*=\s*/,'').replace(/\s/g,'');
  if(!source||source.length>450)throw Error('Enter an expression for the derivative.');
  const tokens=source.match(/sin|cos|ln|exp|sqrt|pi|\d+(?:\.\d+)?|[xe()+*/^\-]/g)||[];
  if(tokens.join('')!==source||tokens.length>240)throw Error('Use x, numbers, brackets, powers, sin(x), cos(x), ln(x), or e^x.');
  let i=0,depth=0;
  const node=(tex,evaluate,grouped=false,ast=null)=>({tex,evaluate,grouped,ast});
  const group=a=>a.grouped?a.tex:'\\left('+a.tex+'\\right)';
  const simple=a=>a.grouped||/^(?:[0-9.]+|x|e|\\\\pi)$/.test(a.tex)?a.tex:group(a);
  function atom(){
    if(++depth>35)throw Error('Use fewer nested brackets.');
    const token=tokens[i++];let result;
    if(token==='x')result=node('x',x=>x,false,{type:'x'});
    else if(token==='e')result=node('e',()=>Math.E,false,{type:'e'});
    else if(token==='pi')result=node('\\pi',()=>Math.PI,false,{type:'number',value:Math.PI});
    else if(token&&/^\d/.test(token)){
      const value=Number(token);if(!Number.isFinite(value)||value>1e6)throw Error('Use smaller numbers.');result=node(token,()=>value,false,{type:'number',value});
    }else if(token==='('){result=sum();if(tokens[i++]!==')')throw Error('Check your brackets.');result=node(group(result),result.evaluate,true,result.ast);}
    else if(['sin','cos','ln','exp','sqrt'].includes(token)){
      if(tokens[i++]!=='(')throw Error('Use brackets after a function name.');
      const arg=sum();if(tokens[i++]!==')')throw Error('Check your brackets.');
      const fn={sin:Math.sin,cos:Math.cos,ln:Math.log,exp:Math.exp,sqrt:Math.sqrt}[token];
      const tex=token==='exp'?'e^{'+arg.tex+'}':token==='sqrt'?'\\sqrt{'+arg.tex+'}':'\\'+token+'\\left('+arg.tex+'\\right)';
      result=node(tex,x=>fn(arg.evaluate(x)),false,{type:'function',name:token,arg:arg.ast});
    }else throw Error('Finish your expression and check the brackets.');
    depth--;return result;
  }
  function power(){const a=atom();if(tokens[i]!=='^')return a;i++;const b=unary();return node(simple(a)+'^{'+b.tex+'}',x=>a.evaluate(x)**b.evaluate(x),false,{type:'^',left:a.ast,right:b.ast});}
  function unary(){if(tokens[i]==='+'||tokens[i]==='-'){const sign=tokens[i++],a=unary();return node(sign+simple(a),x=>sign==='-'?-a.evaluate(x):a.evaluate(x),false,{type:'unary',sign,arg:a.ast});}return power();}
  function product(){
    let a=unary();
    while(i<tokens.length){
      let op=tokens[i];
      if(op==='*'||op==='/')i++;
      else if(op==='('||['x','e','sin','cos','ln','exp','sqrt','pi'].includes(op)||/^\d/.test(op))op='*';
      else break;
      const b=unary(),left=a;
      a=op==='/'?node('\\frac{'+left.tex+'}{'+b.tex+'}',x=>left.evaluate(x)/b.evaluate(x),false,{type:'/',left:left.ast,right:b.ast}):node(left.tex+'\\times '+b.tex,x=>left.evaluate(x)*b.evaluate(x),false,{type:'*',left:left.ast,right:b.ast});
    }
    return a;
  }
  function sum(){let a=product();while(tokens[i]==='+'||tokens[i]==='-'){const op=tokens[i++],b=product(),left=a;a=node(left.tex+op+b.tex,x=>op==='+'?left.evaluate(x)+b.evaluate(x):left.evaluate(x)-b.evaluate(x),false,{type:op,left:left.ast,right:b.ast});}return a;}
  const result=sum();if(i!==tokens.length)throw Error('Check your brackets and operators.');return result;
}

// Exact rational arithmetic and polynomial collection for the generated derivative families.
function simplified(q){
  const atoms=new Map();
  const gcd=(a,b)=>{a=Math.abs(a);b=Math.abs(b);while(b)[a,b]=[b,a%b];return a;};
  const rat=(n,d=1)=>{if(!d)throw Error('Zero denominator');if(!n)return [0,1];const g=gcd(n,d)*(d<0?-1:1);return [n/g,d/g];};
  const addC=(a,b)=>rat(a[0]*b[1]+b[0]*a[1],a[1]*b[1]);
  const mulC=(a,b)=>rat(a[0]*b[0],a[1]*b[1]);
  const one=()=>new Map([['[]',[1,1]]]);
  const constant=n=>n?new Map([['[]',rat(n)]]):new Map();
  const atom=name=>new Map([[JSON.stringify([[name,1]]),[1,1]]]);
  const scale=(p,c)=>new Map([...p].map(([k,v])=>[k,mulC(v,c)]).filter(([,v])=>v[0]));
  function addP(a,b,sign=1){const p=new Map(a);for(const[k,v]of b){const c=addC(p.get(k)||[0,1],[sign*v[0],v[1]]);if(c[0])p.set(k,c);else p.delete(k);}return p;}
  function mulP(a,b){
    const p=new Map();for(const [ka,ca]of a)for(const[kb,cb]of b){
      const powers=new Map(JSON.parse(ka));for(const[name,n]of JSON.parse(kb))powers.set(name,(powers.get(name)||0)+n);
      const k=JSON.stringify([...powers].sort(([a],[b])=>a.localeCompare(b))),c=addC(p.get(k)||[0,1],mulC(ca,cb));if(c[0])p.set(k,c);else p.delete(k);
    }return p;
  }
  const R=p=>({num:p,den:one()});
  const mulR=(a,b)=>({num:mulP(a.num,b.num),den:mulP(a.den,b.den)});
  const divR=(a,b)=>{if(!b.num.size)throw Error('Zero denominator');return {num:mulP(a.num,b.den),den:mulP(a.den,b.num)};};
  const addR=(a,b,sign=1)=>({num:addP(mulP(a.num,b.den),mulP(b.num,a.den),sign),den:mulP(a.den,b.den)});
  function powR(a,n){if(n<0)return powR({num:a.den,den:a.num},-n);let result=R(one());for(let i=0;i<n;i++)result=mulR(result,a);return result;}
  function monomial(p){
    if(!p.size)return new Map();let common=null;
    for(const k of p.keys()){
      const powers=new Map(JSON.parse(k));if(common===null)common=powers;
      else for(const [name,n]of common){const power=Math.min(n,powers.get(name)||0);if(power)common.set(name,power);else common.delete(name);}
    }return common;
  }
  function removeMonomial(p,common){return new Map([...p].map(([k,c])=>[JSON.stringify(JSON.parse(k).map(([name,n])=>[name,n-(common.get(name)||0)]).filter(([,n])=>n)),c]));}
  function univariate(p){return [...p.keys()].every(k=>JSON.parse(k).every(([name])=>name==='x'));}
  function divideLinear(p,root){
    if(!p.size||!univariate(p))return null;
    const degree=Math.max(...[...p.keys()].map(k=>(JSON.parse(k)[0]||['x',0])[1]));if(!degree)return null;
    const values=Array.from({length:degree+1},()=>[0,1]);for(const[k,c]of p)values[(JSON.parse(k)[0]||['x',0])[1]]=c;
    const out=Array.from({length:degree},()=>[0,1]);out[degree-1]=values[degree];
    for(let i=degree-2;i>=0;i--)out[i]=addC(values[i+1],mulC(root,out[i+1]));
    if(addC(values[0],mulC(root,out[0]))[0])return null;
    return new Map(out.map((c,n)=>[n?JSON.stringify([['x',n]]):'[]',c]).filter(([,c])=>c[0]));
  }
  function normalise(value){
    let {num,den}=value;if(!num.size)return {num,den:one()};
    const nc=monomial(num),dc=monomial(den),common=new Map();for(const[name,n]of nc){const power=Math.min(n,dc.get(name)||0);if(power)common.set(name,power);}
    num=removeMonomial(num,common);den=removeMonomial(den,common);
    if(univariate(num)&&univariate(den)){
      const roots=[];for(let d=1;d<=3;d++)for(let n=-9;n<=9;n++)if(n&&gcd(n,d)===1)roots.push(rat(n,d));
      for(const root of roots){while(true){const a=divideLinear(num,root),b=divideLinear(den,root);if(!a||!b)break;num=a;den=b;}}
    }
    // Clear fractional coefficients, then reduce the common numerical factor.
    let lcm=1;for(const[,c]of [...num,...den])lcm=lcm*c[1]/gcd(lcm,c[1]);
    num=scale(num,[lcm,1]);den=scale(den,[lcm,1]);
    let commonNumber=0;for(const[,c]of [...num,...den])commonNumber=gcd(commonNumber,c[0]);
    const leading=[...den].sort(([a],[b])=>degree(b)-degree(a))[0][1][0];
    const divisor=commonNumber*(leading<0?-1:1);num=scale(num,[1,divisor]);den=scale(den,[1,divisor]);return {num,den};
  }
  function degree(k){return JSON.parse(k).reduce((sum,[,n])=>sum+n,0);}
  function signature(r){r=normalise(r);return JSON.stringify([...[r.num,r.den].map(p=>[...p].sort(([a],[b])=>a.localeCompare(b)))]);}
  function fn(name,arg){
    arg=normalise(arg);
    if(name==='exp'&&arg.num.size===1&&arg.den.size===1&&arg.den.has('[]')){
      const [k,c]=[...arg.num][0],factors=JSON.parse(k),den=arg.den.get('[]');
      const multiplier=rat(c[0]*den[1],c[1]*den[0]);
      if(factors.length===1&&factors[0][1]===1&&multiplier[1]===1){
        const entry=atoms.get(factors[0][0]);if(entry?.name==='ln')return powR(entry.arg,multiplier[0]);
      }
    }
    if(name==='sin'||name==='cos'){
      const first=[...arg.num].sort(([a],[b])=>degree(b)-degree(a))[0];
      if(first&&first[1][0]<0){const positive={num:scale(arg.num,[-1,1]),den:arg.den};const result=fn(name,positive);return name==='sin'?{num:scale(result.num,[-1,1]),den:result.den}:result;}
    }
    const id=name+':'+signature(arg);atoms.set(id,{name,arg});return R(atom(id));
  }
  function build(ast){
    if(ast.type==='number')return R(constant(ast.value));
    if(ast.type==='x')return R(atom('x'));
    if(ast.type==='unary'){const v=build(ast.arg);return ast.sign==='-'?{num:scale(v.num,[-1,1]),den:v.den}:v;}
    if(ast.type==='function')return fn(ast.name,build(ast.arg));
    if(ast.type==='^'){
      if(ast.left.type==='e')return fn('exp',build(ast.right));
      const power=build(ast.right),p=normalise(power);
      if(p.num.size!==1||!p.num.has('[]')||p.den.size!==1||!p.den.has('[]'))throw Error('Nonconstant power');
      const n=p.num.get('[]')[0]/p.num.get('[]')[1]/(p.den.get('[]')[0]/p.den.get('[]')[1]);return powR(build(ast.left),n);
    }
    const a=build(ast.left),b=build(ast.right);
    return ast.type==='+'?addR(a,b):ast.type==='-'?addR(a,b,-1):ast.type==='*'?mulR(a,b):divR(a,b);
  }
  const ratTex=c=>c[1]===1?String(c[0]):'\\frac{'+c[0]+'}{'+c[1]+'}';
  function factorsTex(factors){
    return [...factors].sort(([a],[b])=>a==='x'?-1:b==='x'?1:a.localeCompare(b)).map(([id,power])=>{
      if(id==='x')return power===1?'x':'x^{'+power+'}';
      const entry=atoms.get(id);
      if(entry.name==='exp')return 'e^{'+formatR({num:scale(entry.arg.num,[power,1]),den:entry.arg.den})+'}';
      return '\\'+entry.name+(power===1?'':'^{'+power+'}')+'\\left('+formatR(entry.arg)+'\\right)';
    }).join('\\,');
  }
  function sumTex(poly){
    return [...poly].sort(([a],[b])=>degree(b)-degree(a)||a.localeCompare(b)).map(([k,c],index)=>{
      const sign=c[0]<0?'-':index?'+':'',magnitude=[Math.abs(c[0]),c[1]],basis=factorsTex(JSON.parse(k));
      return sign+(basis&&magnitude[0]===magnitude[1]?'':ratTex(magnitude))+basis;
    }).join('')||'0';
  }
  function polynomialTex(poly){
    if(poly.size<2)return sumTex(poly);
    const common=monomial(poly);let factor=0,den=1;
    for(const[,c]of poly){factor=gcd(factor,c[0]);den=den*c[1]/gcd(den,c[1]);}
    // Extract integer content and common variables/functions to keep the answer compact.
    if(den!==1)factor=1;
    if(!common.size&&factor===1)return sumTex(poly);
    const remainder=scale(removeMonomial(poly,common),[1,factor]);
    return (factor===1?'':factor)+factorsTex(common)+'\\left('+sumTex(remainder)+'\\right)';
  }

  function dividePolynomial(poly,divisor){
    if(!univariate(poly)||!univariate(divisor)||!divisor.size)return null;
    const leading=p=>[...p].sort(([a],[b])=>degree(b)-degree(a))[0];
    const [dk,dc]=leading(divisor),d=degree(dk);if(!d)return null;
    let remainder=new Map(poly),quotient=new Map();
    while(remainder.size){
      const [rk,rc]=leading(remainder),power=degree(rk)-d;if(power<0)return null;
      const coefficient=rat(rc[0]*dc[1],rc[1]*dc[0]);
      const term=new Map([[power?JSON.stringify([['x',power]]):'[]',coefficient]]);
      quotient=addP(quotient,term);remainder=addP(remainder,mulP(term,divisor),-1);
    }
    return quotient;
  }
  function denominatorTex(poly){
    // Retain the squared denominator from the quotient rule when it survives cancellation.
    if(rule!=='quotient'||!q.v||!univariate(poly))return polynomialTex(poly);
    const candidate=normalise(build(parse(q.v.expression).ast));
    if(!univariate(candidate.num)||candidate.den.size!==1||!candidate.den.has('[]'))return polynomialTex(poly);
    let content=0;for(const[,c]of candidate.num)content=gcd(content,c[0]);
    const primitive=scale(candidate.num,[1,content||1]);
    const common=monomial(poly);let remaining=removeMonomial(poly,common),count=0;
    while(true){const quotient=dividePolynomial(remaining,primitive);if(!quotient)break;remaining=quotient;count++;}
    if(!count)return polynomialTex(poly);
    const coefficient=remaining.size===1&&remaining.has('[]')?ratTex(remaining.get('[]')):null;
    const prefix=(coefficient==='1'?'':coefficient??'\\left('+polynomialTex(remaining)+'\\right)')+factorsTex(common);
    return prefix+'\\left('+sumTex(primitive)+'\\right)'+(count===1?'':'^{'+count+'}');
  }
  function formatR(r){r=normalise(r);if(r.den.size===1&&r.den.has('[]')&&r.den.get('[]')[0]===r.den.get('[]')[1])return polynomialTex(r.num);return '\\frac{'+polynomialTex(r.num)+'}{'+denominatorTex(r.den)+'}';}

  // Preserve a power of a polynomial rather than expanding a long chain-rule answer.
  if(q.kind==='power'&&q.inner?.kind==='polynomial'){
    const {a,b,power}=q.inner,g=gcd(a,b),inner=linear(a/g,b/g,power===1?'x':'x^2');
    const coefficient=q.n*a*power*g**(q.n-1),xFactor=power===2?'x':'';
    return coefficient+xFactor+'\\left('+tex(inner)+'\\right)'+(q.n===2?'':'^{'+(q.n-1)+'}');
  }
  return formatR(build(parse(q.answer).ast));
}

const samplePoints=[.17,.29,.43,.61,.79,.97,1.13,1.31,1.49,1.71,1.93,2.17,2.41,2.63,-.23,-.67,-1.19,-1.83];
function assess(text,q){
  let actual;try{actual=parse(text);}catch(error){return ['input',error.message];}
  const expected=parse(q.answer);let checked=0,mismatches=0,invalid=0;
  for(const x of samplePoints){
    const wanted=expected.evaluate(x);if(!Number.isFinite(wanted))continue;
    const given=actual.evaluate(x);if(!Number.isFinite(given)){invalid++;continue;}
    checked++;if(Math.abs(given-wanted)>1e-8*Math.max(1,Math.abs(wanted)))mismatches++;
  }
  if(checked>=8&&mismatches===0&&invalid<=1)return ['good','Correct!'];
  const feedback={product:'Not quite. Multiply the derivative of the first factor by the second factor, then add the first factor multiplied by the derivative of the second.',quotient:'Not quite. Multiply the derivative of the numerator by the denominator, then subtract the numerator multiplied by the derivative of the denominator. Divide by the square of the denominator.',chain:'Not quite. Differentiate the outer function with respect to u, then multiply by the derivative of u with respect to x.'};
  return ['bad',feedback[rule]];
}
function render(target,latex,plain=latex){if(window.katex)window.katex.render(latex,target,{throwOnError:false});else target.textContent=plain;}
function tex(expression){return parse(expression).tex;}
function previewTex(expression){
  return tex(expression).replace(/\\times\s+/g,(match,offset,whole)=>{
    const before=whole.slice(0,offset).trimEnd(),after=whole.slice(offset+match.length);
    return /[0-9}]$/.test(before)&&/^[0-9]/.test(after)?match:'';
  });
}
function newQuestion(){
  let q=generateQuestion();while(q.signature===current?.signature)q=generateQuestion();current=q;
  render(byId('question'),'y='+tex(q.expression).replace(/\\times /g,''));
  byId('answer').value='';byId('preview').textContent='';byId('feedback').textContent='';byId('solution').hidden=true;byId('show-solution').setAttribute('aria-expanded','false');
}
function showSolution(){
  const q=current,target=byId('solution');target.replaceChildren();
  function heading(text){const h=document.createElement('strong');h.className='final-heading';
    for(const [index,part]of text.split(/\b([uvxy])\b/).entries()){if(index%2===0)h.append(part);else{const span=document.createElement('span');render(span,part);h.append(span);}}target.append(h);}
  function math(latex){const p=document.createElement('p');render(p,'\\displaystyle '+latex);target.append(p);}
  if(rule==='chain'){
    heading('Choose u');math('u='+tex(q.inner.expression));
    heading('Write y in terms of u');
    const outerU=q.kind==='power'?'u^{'+q.n+'}':q.kind==='exp'?'e^u':'\\'+q.kind+'(u)';
    math('y='+outerU);
    heading('Differentiate with respect to u');
    const derivativeU=q.kind==='power'?q.n+'u^{'+(q.n-1)+'}':q.kind==='sin'?'\\cos(u)':q.kind==='cos'?'-\\sin(u)':q.kind==='ln'?'\\frac{1}{u}':'e^u';
    math('\\frac{dy}{du}='+derivativeU);
    heading('Differentiate u with respect to x');math('\\frac{du}{dx}='+tex(q.inner.derivative));
    heading('Apply the chain rule');math('\\frac{dy}{dx}=\\frac{dy}{du}\\times\\frac{du}{dx}');
    math('\\frac{dy}{dx}=\\left('+derivativeU+'\\right)\\times\\left('+tex(q.inner.derivative)+'\\right)');
    heading('Substitute u back in terms of x');
  }else{
    heading('Choose u and v');math('u='+tex(q.u.expression));math('v='+tex(q.v.expression));
    heading('Differentiate each basic function');math('\\frac{du}{dx}='+tex(q.u.derivative));math('\\frac{dv}{dx}='+tex(q.v.derivative));
    heading(rule==='product'?'Apply the product rule':'Apply the quotient rule');
    math(rule==='product'?'\\frac{dy}{dx}=\\frac{du}{dx}v+u\\frac{dv}{dx}':'\\frac{dy}{dx}=\\frac{\\frac{du}{dx}v-u\\frac{dv}{dx}}{v^2}');
    heading('Substitute the functions and their derivatives');
  }
  math('\\frac{dy}{dx}='+tex(q.answer));
  const finalAnswer=simplified(q);
  heading('Simplify');math('\\frac{dy}{dx}='+finalAnswer);
  heading('Final answer');math('\\frac{dy}{dx}='+finalAnswer);
  target.hidden=false;byId('show-solution').setAttribute('aria-expanded','true');
}
document.addEventListener('DOMContentLoaded',()=>{
  render(byId('derivative-notation'),'\\frac{dy}{dx}');
  byId('answer').addEventListener('input',()=>{try{render(byId('preview'),previewTex(byId('answer').value));}catch{byId('preview').textContent='';}});
  byId('form').addEventListener('submit',event=>{event.preventDefault();const [kind,message]=assess(byId('answer').value,current);byId('feedback').className='feedback '+kind;byId('feedback').textContent=message;});
  byId('next').addEventListener('click',()=>{newQuestion();byId('answer').focus();});
  byId('show-solution').addEventListener('click',showSolution);newQuestion();
});
})();
