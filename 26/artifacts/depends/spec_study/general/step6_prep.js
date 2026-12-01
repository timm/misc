const fs=require('fs');
const N=JSON.parse(fs.readFileSync('step3_normalized.json'));
const A=JSON.parse(fs.readFileSync('reg_approaches.json')).approaches;
N.forEach(r=>{ r.approach=A[r.technique]; });
const g=new Map(); N.forEach(r=>{const k=[r.approach,r.subjectRole,r.family].join(' | '); if(!g.has(k)) g.set(k,[]); g.get(k).push(r);});
const stems=[...g.entries()].map(([k,v])=>{const ps=new Set(v.map(x=>x.paper)); const byDir={}; v.forEach(x=>{(byDir[x.normDir]=byDir[x.normDir]||[]).push(x)});
  return {stem:k, approach:v[0].approach, papers:[...ps], areas:[...new Set(v.map(x=>x.area))], directions:Object.fromEntries(Object.entries(byDir).map(([d,xs])=>[d,{papers:[...new Set(xs.map(x=>x.paper))].length, n:xs.length}])),
   instances:v.map(x=>({id:x.id, area:x.area, technique:x.technique, dir:x.normDir, measure:x.canonical, object:x.objectClass, raw:x.raw, loci:x.loci, gloss:x.gloss, hedged:x.hedged, conflict:x.conflict, because:x.because.map(b=>(b.hedged?'~ ':'')+b.links.join(' → ')), unless:x.unless.map(u=>u.join(' → ')), assume:x.assume.map(u=>u.join(' → ')), stat:x.stat}))};})
 .filter(s=>s.papers.length>=3).sort((a,b)=>b.papers.length-a.papers.length);
const groups={}; stems.forEach(s=>{(groups[s.approach]=groups[s.approach]||[]).push(s)});
for(const [a,ss] of Object.entries(groups)){ fs.writeFileSync(`in_step6_${a}.json`, JSON.stringify(ss,null,1)); console.log(a, 'stems', ss.length, 'instances', ss.reduce((t,s)=>t+s.instances.length,0), ss.map(s=>s.stem.split(' | ').slice(1).join('/')+':'+s.papers.length+'p').join(', ')); }
console.log('total stems', stems.length, 'papers', new Set(stems.flatMap(s=>s.papers)).size);
