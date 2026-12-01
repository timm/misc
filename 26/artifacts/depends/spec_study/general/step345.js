// Steps 3-5: apply registry (genus), normalize direction (contraries), keep claims with >=2 independent papers (example/induction).
const fs=require('fs');
const C=JSON.parse(fs.readFileSync('step12_conclusions.json'));
const RM=JSON.parse(fs.readFileSync('reg_measures.json')).measures;
const RO=JSON.parse(fs.readFileSync('reg_objects.json')).objects;
const RS=JSON.parse(fs.readFileSync('reg_systems.json')).systems;
const miss={m:new Set(),o:new Set(),s:new Set()};
function norm(r){
  const m=RM[r.measure]||(miss.m.add(r.measure),{canonical:r.measure,family:'unmapped',polarity:'neutral'});
  const obj=r.args[0]||''; let o=RO[obj]??(miss.o.add(obj),'unmapped');
  if(obj==='selection' && r.paper.startsWith('on_llms_internal_represen')) o='outputs'; // registry override: probe selects generated code, not team members
  let s=r.system?(RS[r.system]||(miss.s.add(r.system),{class:'unmapped',role:'?'})):{class:'none',role:'none'};
  if(r.system==='GPT35' && r.paper.startsWith('on_the_effectiveness_of_llm_as')) s={class:'llm-as-judge',role:'subject-model'}; // same name, different role per paper
  const d=r.direction; let dir;
  if(d==='up'||d==='down'){ if(m.polarity==='neutral') dir = d==='up'?'more':'less'; else dir = ((d==='up')===(m.polarity==='higher-better'))?'better':'worse'; }
  else if(d==='goal-up'||d==='goal-down') dir='better';
  else if(d==='goal-bound') dir='bounded';
  else dir=d; // assoc, null, parity, asserted
  return {...r, canonical:m.canonical, family:m.family, polarity:m.polarity, objectClass:o, technique:s.class, subjectRole:s.role, normDir:dir};
}
const N=C.map(norm);
const group=(key)=>{const g=new Map(); N.forEach(r=>{const k=key(r); if(!g.has(k)) g.set(k,[]); g.get(k).push(r);}); return g;};
const papers=v=>new Set(v.map(x=>x.paper)); const areas=v=>new Set(v.map(x=>x.area));
const L={
 step3_genus: r=>[r.technique,r.subjectRole,r.objectClass,r.canonical,r.direction].join(' | '),
 step4_contraries: r=>[r.technique,r.subjectRole,r.objectClass,r.family,r.normDir].join(' | '),
};
const report={conclusions:N.length, unmapped:{measures:[...miss.m],objects:[...miss.o],systems:[...miss.s]}};
for(const [k,fn] of Object.entries(L)){ const g=group(fn); const sh=[...g.values()].filter(v=>papers(v).size>1);
  report[k]={distinct:g.size, sharedBy2Papers:sh.length, sharedBy2Areas:sh.filter(v=>areas(v).size>1).length, instancesCovered:sh.reduce((s,v)=>s+v.length,0)}; }
// step 5: induction at the step-4 grain; contraries: same key minus direction, opposite directions across papers
const g4=group(L.step4_contraries);
const general=[...g4.entries()].filter(([k,v])=>papers(v).size>=2).map(([k,v])=>{
  const [technique,subjectRole,objectClass,family,normDir]=k.split(' | ');
  return {key:k, technique, subjectRole, objectClass, family, direction:normDir, papers:[...papers(v)], areas:[...areas(v)], nInstances:v.length,
    measures:[...new Set(v.map(x=>x.canonical))],
    instances:v.map(x=>({id:x.id, raw:x.raw, loci:x.loci, gloss:x.gloss, hedged:x.hedged, conflict:x.conflict, because:x.because, unless:x.unless, assume:x.assume, stat:x.stat, signs:x.signs.length}))};
}).sort((a,b)=>b.papers.length-a.papers.length||b.nInstances-a.nInstances);
const opp={better:'worse',worse:'better',more:'less',less:'more'};
const byStem=new Map(); N.forEach(r=>{const st=[r.technique,r.subjectRole,r.objectClass,r.family].join(' | '); if(!byStem.has(st)) byStem.set(st,new Map()); const m=byStem.get(st); if(!m.has(r.normDir)) m.set(r.normDir,new Set()); m.get(r.normDir).add(r.paper);});
const contraries=[]; for(const [st,m] of byStem){ for(const [d,ps] of m){ if(opp[d] && d<opp[d] && m.has(opp[d])){ const qs=m.get(opp[d]); const cross=[...ps].some(p=>[...qs].some(q=>q!==p)); if(cross) contraries.push({stem:st, [d]:[...ps], [opp[d]]:[...qs]}); } } }
report.step5_induction={generalClaims:general.length, spanning2Areas:general.filter(x=>x.areas.length>1).length, papersContributing:new Set(general.flatMap(x=>x.papers)).size, instancesCovered:general.reduce((s,x)=>s+x.nInstances,0), withAnyBecause:general.filter(x=>x.instances.some(i=>i.because.length)).length};
report.contraries=contraries.length;
fs.writeFileSync('step3_normalized.json', JSON.stringify(N,null,1));
fs.writeFileSync('step5_general.json', JSON.stringify(general,null,1));
fs.writeFileSync('step4_contraries.json', JSON.stringify(contraries,null,1));
console.log(JSON.stringify(report,null,1));
