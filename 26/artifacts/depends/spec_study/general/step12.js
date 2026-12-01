// Steps 1-2: separate conclusions from signs (bare measurements), drop numbers, keep direction.
const fs=require('fs'), path=require('path');
const D=require(path.resolve('language/dsl_v13.js'));
const areas=['icse26_human','icse26_testing','icse26_ai4se','icse26_formal'];
const walk=(n,fn,anc=[])=>{fn(n,anc); n.children.forEach(c=>walk(c,fn,[...anc,n]));};
const out=[]; const stats={statements:0, goals:0, claims:0, conclusions:0, signs:0, signsAttachedToConclusion:0, signsAttachedToGoalOnly:0, conclusionsFromGoalDirection:0};
function direction(s, anc){
  const rel=s.relation||'?', v=String(s.value??'');
  if(/^(>|≥|increasing-in)$/.test(rel)) return 'up';
  if(/^(<|≤|decreasing-in)$/.test(rel)) return 'down';
  if(/^(no-effect-on|independent-of)$/.test(rel)||v==='ns') return 'null';
  if(/^(correlates-with|predicts|depends-on|∝|mediated-by|moderated-by|saturating-in|peaks-at|updated-by)$/.test(rel)) return 'assoc';
  if(s.baseline){
    if(/^\+/.test(v)) return 'up'; if(/^-/.test(v)) return 'down';
    const f=/^([\d.]+)$/.exec(v); if(f && s.unit==='×'){ const x=+f[1]; if(x>1.05) return 'up'; if(x<0.95) return 'down'; return 'parity'; }
    if(rel==='≈') return 'parity';
    const goal=[...anc].reverse().find(a=>a.statement.kind==='goal');
    if(goal && /^(improve|increase)$/.test(goal.statement.verb)) return 'goal-up';
    if(goal && /^(reduce)$/.test(goal.statement.verb)) return 'goal-down';
    if(goal && /^(bound|preserve)$/.test(goal.statement.verb)) return 'goal-bound';
  }
  return null; // a sign: a bare measurement
}
for(const a of areas) for(const f of fs.readdirSync(a).filter(x=>x.endsWith('.dsl'))){
  const p=D.parse(fs.readFileSync(path.join(a,f),'utf8'), f);
  const names={}; p.header.names.forEach(n=>names[n.name]={role:n.role,gloss:n.gloss});
  const famOf={}; (p.header.families||[]).forEach(F=>F.measures.forEach(m=>famOf[m]=famOf[m]||F.name));
  const concl=new Map();
  p.roots.forEach(r=>walk(r,(n,anc)=>{
    stats.statements++; const s=n.statement;
    if(s.kind==='goal'){stats.goals++; return;}
    if(s.kind!=='quant'&&s.kind!=='unquant') return;
    stats.claims++;
    let d = s.kind==='unquant' ? 'asserted' : direction(s,anc);
    const rec={id:`${a.replace('icse26_','')}/${f.replace('.dsl','')}:${n.line}`, area:a.replace('icse26_',''), paper:f.replace('.dsl',''), line:n.line, raw:s.raw, loci:n.loci.join(' '), gloss:n.gloss||'', conflict:n.conflict, hedged:!!n.hedged,
      measure:s.measure, localFamily:famOf[s.measure]||null, args:(s.args||[]).filter(x=>!/^n=|^pop=/.test(x)), system:s.system||null, systemRole:s.system&&names[s.system]?names[s.system].role:null, systemGloss:s.system&&names[s.system]?names[s.system].gloss:null,
      baseline:s.baseline||null, relation:s.relation||'?', direction:d,
      goal:(([...anc].reverse().find(x=>x.statement.kind==='goal')||{}).statement||{}).raw||null,
      because:n.details.filter(x=>x.kind==='because').map(x=>({hedged:!!x.hedged,links:x.links.map(l=>l.statement.raw)})),
      unless:n.details.filter(x=>x.kind==='unless').map(x=>x.links.map(l=>l.statement.raw)),
      assume:n.details.filter(x=>x.kind==='assume').map(x=>x.links.map(l=>l.statement.raw)),
      stat:n.details.filter(x=>x.kind==='stat').map(x=>x.items.join(' ')), signs:[]};
    if(d){ stats.conclusions++; if(/^goal-/.test(d)) stats.conclusionsFromGoalDirection++; concl.set(n,rec); out.push(rec); }
    else {
      stats.signs++;
      const host=[...anc].reverse().find(x=>concl.has(x));
      const sign={raw:s.raw, loci:n.loci.join(' '), line:n.line};
      if(host){ concl.get(host).signs.push(sign); stats.signsAttachedToConclusion++; }
      else { stats.signsAttachedToGoalOnly++; out.push({id:`${a.replace('icse26_','')}/${f.replace('.dsl','')}:${n.line}`, area:a.replace('icse26_',''), paper:f.replace('.dsl',''), line:n.line, kind:'orphan-sign', raw:s.raw, loci:n.loci.join(' '), goal:(([...anc].reverse().find(x=>x.statement.kind==='goal')||{}).statement||{}).raw||null}); }
    }
  }));
}
// step 2: drop numbers -> signature
const concls=out.filter(r=>!r.kind);
concls.forEach(r=>{ r.step2=`${r.measure}(${r.args.join(', ')}${r.system?', '+r.system:''}) ${r.direction}`; });
stats.step2_distinct=new Set(concls.map(r=>r.step2)).size;
const dirs={}; concls.forEach(r=>dirs[r.direction]=(dirs[r.direction]||0)+1); stats.directions=dirs;
fs.writeFileSync('general/step12_conclusions.json', JSON.stringify(concls,null,1));
fs.writeFileSync('general/step12_orphan_signs.json', JSON.stringify(out.filter(r=>r.kind),null,1));
const ms=new Set(concls.map(r=>r.measure)), ob=new Set(concls.map(r=>r.args[0]||'')), sy=new Set(concls.filter(r=>r.system).map(r=>r.system));
stats.distinct_measures=ms.size; stats.distinct_objects=ob.size; stats.distinct_systems=sy.size;
console.log(JSON.stringify(stats,null,1));
