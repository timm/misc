// Step 3 applied twice (genus of genus), then steps 4-5 at that grain.
const fs=require('fs');
const N=JSON.parse(fs.readFileSync('step3_normalized.json'));
const A=JSON.parse(fs.readFileSync('reg_approaches.json')).approaches;
N.forEach(r=>{ r.approach=A[r.technique]||'unmapped'; });
const papers=v=>new Set(v.map(x=>x.paper)), areas=v=>new Set(v.map(x=>x.area));
const rungs={
 'technique|role|object|family|dir': r=>[r.technique,r.subjectRole,r.objectClass,r.family,r.normDir],
 'technique|role|family|dir': r=>[r.technique,r.subjectRole,r.family,r.normDir],
 'approach|role|object|family|dir': r=>[r.approach,r.subjectRole,r.objectClass,r.family,r.normDir],
 'approach|role|family|dir': r=>[r.approach,r.subjectRole,r.family,r.normDir],
 'approach|family|dir': r=>[r.approach,r.family,r.normDir],
};
const table={}; let chosen;
for(const [name,fn] of Object.entries(rungs)){
  const g=new Map(); N.forEach(r=>{const k=fn(r).join(' | '); if(!g.has(k)) g.set(k,[]); g.get(k).push(r);});
  const sh=[...g.values()].filter(v=>papers(v).size>=2);
  table[name]={distinct:g.size, general:sh.length, cross_area:sh.filter(v=>areas(v).size>1).length, papers:new Set(sh.flatMap(v=>[...papers(v)])).size, instances:sh.reduce((s,v)=>s+v.length,0)};
  if(name==='approach|role|family|dir') chosen=g;
}
console.table(table);
const general=[...chosen.entries()].filter(([k,v])=>papers(v).size>=2).map(([k,v])=>{const [approach,subjectRole,family,direction]=k.split(' | ');
  return {key:k, approach, subjectRole, family, direction, papers:[...papers(v)], areas:[...areas(v)], techniques:[...new Set(v.map(x=>x.technique))], measures:[...new Set(v.map(x=>x.canonical))], objects:[...new Set(v.map(x=>x.objectClass))], nInstances:v.length,
    instances:v.map(x=>({id:x.id, raw:x.raw, loci:x.loci, gloss:x.gloss, hedged:x.hedged, conflict:x.conflict, because:x.because, unless:x.unless, assume:x.assume, stat:x.stat, signs:x.signs.length}))};})
 .sort((a,b)=>b.papers.length-a.papers.length||b.nInstances-a.nInstances);
fs.writeFileSync('step5_general_approach.json', JSON.stringify(general,null,1));
general.forEach(g=>console.log(g.papers.length+'p', g.areas.length+'a', g.nInstances+'i', g.key, '| techs:', g.techniques.join(','), '| because:', g.instances.filter(i=>i.because.length).length));
