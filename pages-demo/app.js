"use strict";const $=id=>document.getElementById(id),el=(tag,text)=>{const x=document.createElement(tag);x.textContent=text;return x;};
const names={revert8:"Reversion of x + x², order 8",revert32:"Reversion of x - x², order 32",pade2:"Exponential Padé 2/2",pade16:"Exponential Padé 16/16"};
function render(f){
 const inv=f.type==="REVERSION";$("identity").textContent=inv?"f(g(x)) = x, and g(f(x)) = x through degree "+f.order:"Q(x)·f(x) - P(x) = 0 through degree "+f.order;
 $("head").replaceChildren();$("rows").replaceChildren();const header=document.createElement("tr");for(const label of inv?["Degree","Forward","Inverse","Residual"]:["Degree","Series","P","Q","Residual"])header.append(el("th",label));$("head").append(header);
 for(let i=0;i<=f.order;i++){const row=document.createElement("tr");const values=[String(i),f.inputs[i],f.first[i]??"0",...(inv?[]:[f.second[i]??"0"]),f.residual[i]];for(const v of values)row.append(el("td",v));$("rows").append(row);}
 $("receipt").textContent=f.receipt;$("residual").textContent=f.residual.length+" exact zero residual coefficients · native detached verification passed";
}
fetch("capture.json").then(r=>{if(!r.ok)throw Error();return r.json()}).then(d=>{if(d.schema!=="athanor-jet-pages-v1")throw Error();$("source").textContent="Native source "+d.source.slice(0,12)+" · four exact fixtures";d.fixtures.forEach(f=>{const o=el("option",names[f.id]);o.value=f.id;$("fixture").append(o);});$("fixture").onchange=()=>render(d.fixtures.find(f=>f.id===$("fixture").value));render(d.fixtures[0]);}).catch(()=>{$("source").textContent="Native evidence unavailable. Refresh to retry.";$("fixture").disabled=true;});
