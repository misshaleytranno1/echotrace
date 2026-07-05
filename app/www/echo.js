/* echo.js — D3 layer for EchoTrace.
   One shared palette (ECHO), one reusable directed force-network (interactiveNet)
   with in-SVG legends computed from the data it actually draws (so legends are
   always correct and respond to the filter), the org hierarchy (drawOrgTree),
   and the draggable safety gate (drawGate). Data arrives via Shiny messages. */

window.ECHO = {
  PZ:'#15a34a', EXIT:'#e11d48',
  ROLE:{ executive:'#6d3bd1', department_lead:'#c77b00', team_member:'#64748b' },
  ROLE_LABEL:{ executive:'executive', department_lead:'department lead', team_member:'team member' },
  KIND:{ human:'#2563eb', agent:'#dc2626', system:'#7c3aed' },
  DEPT_RANGE:['#2563eb','#0f766e','#c77b00','#7c3aed','#db2777','#0891b2','#65a30d','#b45309'],
  EDGE:'#cbd5e1', OUT:'#e11d48', IN:'#2563eb', BLOCKED:'#d7dee7', INK:'#334155', MUTE:'#64748b'
};
window.WormGraph = {
  PZ: window.ECHO.PZ, EXIT: window.ECHO.EXIT, MEMBER: window.ECHO.ROLE.team_member,
  roleInfo:function(d){ var L=window.ORG_ROLE_LUT||{}; return L[d.name]||L[d.id]||null; },
  roleKey:function(d){ var info=this.roleInfo(d)||{}; var r=d.role||info.role||'team_member';
    return (r==='executive'||r==='department_lead'||r==='team_member')?r:'team_member'; },
  color:function(d,origin,exit){ if(origin&&d.id===origin)return this.PZ; if(exit&&d.id===exit)return this.EXIT;
    return window.ECHO.ROLE[this.roleKey(d)]; },
  radius:function(d){ return Math.min(30, 8+Math.sqrt(d.deg||0)*2.0); }
};

/* shared in-SVG legend: chips computed from the items actually drawn */
function drawLegend(svg, items, W){
  if(!items || !items.length) return;
  W = W || 900;
  var g=svg.append('g').attr('class','net-legend').attr('transform','translate(14,14)');
  var x=0, y=0, pad=14, r=6, gap=7, rowH=20, maxW=Math.max(180, W-52);
  items.forEach(function(it){
    var w=2*r+gap+(''+it.label).length*7.4+pad;
    if(x>0 && x+w>maxW){ x=0; y+=rowH; }            // wrap to next row
    var grp=g.append('g').attr('transform','translate('+x+','+y+')');
    grp.append('circle').attr('cx',r).attr('cy',0).attr('r',r).attr('fill',it.color)
       .attr('stroke','#fff').attr('stroke-width',1.5);
    grp.append('text').attr('x',2*r+gap).attr('y',4).attr('font-size',12)
       .attr('font-weight',600).attr('fill',window.ECHO.INK).text(it.label);
    x+=w;
  });
  var bb=g.node().getBBox();
  g.insert('rect',':first-child').attr('x',bb.x-8).attr('y',bb.y-7).attr('width',bb.width+16)
   .attr('height',bb.height+14).attr('rx',9).attr('fill','rgba(255,255,255,.9)')
   .attr('stroke','#e6eaf0').attr('stroke-width',1);
}
/* build legend items from the nodes actually present, given the colour mode */
function legendFor(nodes, opts, origin, exit, dcol){
  var items=[], seen={};
  function add(color,label){ var k=color+'|'+label; if(!seen[k]){seen[k]=1; items.push({color:color,label:label});} }
  var hasPZ=false, hasExit=false;
  nodes.forEach(function(d){ if(origin&&d.id===origin)hasPZ=true; else if(exit&&d.id===exit)hasExit=true; });
  if(hasPZ) add(window.ECHO.PZ,'patient zero');
  if(hasExit) add(window.ECHO.EXIT,'exit node');
  nodes.forEach(function(d){
    if((origin&&d.id===origin)||(exit&&d.id===exit)) return;
    if(opts.colorBy==='dept'||opts.colorBy==='team'){ var dp=d.dept||d.id||'(none)'; add(dcol(d.dept||d.id||''), dp); }
    else if(opts.colorBy==='kind'){ var k=d.kind||'?'; add(window.ECHO.KIND[k]||window.ECHO.MUTE, k); }
    else { var rk=window.WormGraph.roleKey(d); add(window.ECHO.ROLE[rk], window.ECHO.ROLE_LABEL[rk]); }
  });
  return items;
}

/* shared tooltip helpers: per-box on/off toggle + edge-aware placement */
window.ECHO_TIPOFF = window.ECHO_TIPOFF || {};
function tipOff(boxId){ return !!window.ECHO_TIPOFF[boxId]; }
function placeTip(tip, ev){
  var pad=14, w=tip.offsetWidth||220, h=tip.offsetHeight||90;
  var x=ev.clientX+pad, y=ev.clientY+pad;
  if(x+w > window.innerWidth-8)  x=ev.clientX-w-pad;
  if(y+h > window.innerHeight-8) y=ev.clientY-h-pad;
  tip.style.left=Math.max(8,x)+'px'; tip.style.top=Math.max(8,y)+'px';
}
function addTipToggle(svg, boxId, W){
  var off=tipOff(boxId);
  var g=svg.append('g').attr('class','tip-toggle').style('cursor','pointer')
    .attr('transform','translate('+(W-30)+',14)');
  function paint(){ off=tipOff(boxId);
    g.select('circle').attr('fill', off ? '#fff' : '#0b1220').attr('stroke', off ? '#cbd5e1' : '#0b1220');
    g.select('text.ic').attr('fill', off ? '#94a3b8' : '#fff');
    g.select('title').text(off ? 'info box OFF — click to turn on hover details' : 'info box ON — click to turn off'); }
  g.append('title');
  g.append('circle').attr('r',12).attr('stroke-width',1.5);
  g.append('text').attr('class','ic').attr('text-anchor','middle').attr('dy',5).attr('font-size',14).attr('font-weight',800).style('pointer-events','none').text('i');
  g.on('click',function(ev){ ev.stopPropagation(); window.ECHO_TIPOFF[boxId]=!window.ECHO_TIPOFF[boxId];
    if(window.ECHO_TIPOFF[boxId]){ var t=document.getElementById(boxId+'_tip')||document.getElementById('gatetip'); if(t)t.style.opacity=0; } paint(); });
  paint();
}

/* ---------------- reusable interactive directed network ---------------- */
function interactiveNet(boxId, D, opts){
  opts=opts||{};
  var box=document.getElementById(boxId);
  if(!box || typeof d3==='undefined'){ setTimeout(function(){interactiveNet(boxId,D,opts);},150); return; }
  box.innerHTML='';
  var W=920, H=box.clientHeight? Math.max(420,box.clientHeight):520;
  var origin=D.origin||null, exit=D.exit||null, focus=D.focus||null;
  var nodes=(D.nodes||[]).map(function(n){return Object.assign({},n);});
  var idmap={}; nodes.forEach(function(n){idmap[n.id]=n;});
  if(!nodes.length){ d3.select(box).append('div').attr('class','echo-empty').text('No interactions for this selection.'); return; }
  var edges=(D.edges||[]).filter(function(e){return idmap[e.s]&&idmap[e.d];})
                         .map(function(e){return {source:e.s,target:e.d,count:e.count||1};});
  var tip=document.getElementById(boxId+'_tip')||(function(){var t=document.createElement('div');t.id=boxId+'_tip';t.className='echo-tip';document.body.appendChild(t);return t;})();

  var depts=Array.from(new Set(nodes.map(function(n){return n.dept||n.id||'';})));
  var dcol=d3.scaleOrdinal().domain(depts).range(window.ECHO.DEPT_RANGE);
  function ncol(d){ if(origin&&d.id===origin)return window.ECHO.PZ; if(exit&&d.id===exit)return window.ECHO.EXIT;
    if(opts.colorBy==='dept'||opts.colorBy==='team')return dcol(d.dept||d.id||''); if(opts.colorBy==='kind')return window.ECHO.KIND[d.kind]||window.ECHO.MUTE;
    return window.ECHO.ROLE[window.WormGraph.roleKey(d)]; }
  var rad=function(d){return window.WormGraph.radius(d);};

  var svg=d3.select(box).append('svg').attr('viewBox','0 0 '+W+' '+H)
    .attr('preserveAspectRatio','xMidYMid meet').style('width','100%').style('height','100%');
  var defs=svg.append('defs');
  var aid='arw_'+(''+boxId).replace(/[^a-z0-9]/gi,'');
  defs.append('marker').attr('id',aid).attr('viewBox','0 -5 10 10').attr('refX',8).attr('refY',0)
    .attr('markerWidth',8).attr('markerHeight',8).attr('orient','auto').attr('markerUnits','userSpaceOnUse')
    .append('path').attr('d','M0,-4L8,0L0,4Z').attr('fill','context-stroke').attr('stroke','none');
  var g=svg.append('g');

  function arc(d){ var s=d.source,t=d.target,dx=t.x-s.x,dy=t.y-s.y,dist=Math.sqrt(dx*dx+dy*dy)||1;
    var dr=dist*1.6; var off=(rad(t)||10)+8, ox=(rad(s)||10)+2, ux=dx/dist, uy=dy/dist;
    return 'M'+(s.x+ux*ox)+','+(s.y+uy*ox)+'A'+dr+','+dr+' 0 0,1 '+(t.x-ux*off)+','+(t.y-uy*off); }
  var maxc=d3.max(edges,function(e){return e.count;})||1;
  var link=g.append('g').selectAll('path').data(edges).join('path').attr('class','inet-link')
    .attr('fill','none').attr('stroke',window.ECHO.EDGE)
    .attr('stroke-width',function(d){return 1+2.4*Math.sqrt(d.count/maxc);})
    .attr('opacity',.55).attr('marker-end','url(#'+aid+')');
  // hover-only count labels (readable pill), created empty and filled on hover
  var hov=g.append('g').attr('class','inet-hov');

  var node=g.append('g').selectAll('circle').data(nodes).join('circle')
    .attr('r',rad).attr('fill',ncol).attr('stroke','#fff').attr('stroke-width',2)
    .style('cursor','pointer').attr('class',function(d){return d.id===focus?'inet-node focus':'inet-node';})
    .on('mouseover',function(ev,d){highlight(d);showTip(ev,d);})
    .on('mousemove',function(ev,d){moveTip(ev);})
    .on('mouseout',function(){clearHi();tip.style.opacity=0;})
    .on('click',function(ev,d){highlight(d);showTip(ev,d); if(opts.clickInput&&window.Shiny){Shiny.setInputValue(opts.clickInput,d.name,{priority:'event'});}})
    .call(d3.drag()
      .on('start',function(ev,d){if(!ev.active)sim.alphaTarget(.3).restart();d.fx=d.x;d.fy=d.y;})
      .on('drag',function(ev,d){d.fx=ev.x;d.fy=ev.y;})
      .on('end',function(ev,d){if(!ev.active)sim.alphaTarget(0);d.fx=null;d.fy=null;}));
  // interaction count shown clearly inside large nodes, beside small ones
  var ncount=g.append('g').selectAll('text').data(nodes).join('text').attr('class','inet-cnt')
    .attr('text-anchor','middle').style('pointer-events','none').style('font-weight',700)
    .text(function(d){return (d.deg!=null)?d.deg:'';});
  function trunc(s){return (s&&s.length>18)?s.slice(0,17)+'\u2026':(s||'');}
  var label=g.append('g').selectAll('text').data(nodes).join('text').attr('class','inet-lab')
    .text(function(d){return trunc(d.name);}).attr('font-size',11).attr('fill',window.ECHO.INK)
    .attr('text-anchor','middle').style('pointer-events','none');

  drawLegend(svg, legendFor(nodes,opts,origin,exit,dcol), W);
  addTipToggle(svg, boxId, W);

  function showTip(ev,d){ if(tipOff(boxId)) return; var info=window.WormGraph.roleInfo(d)||{};
    var role=(origin&&d.id===origin)?'patient zero':(exit&&d.id===exit)?'exit node':(window.ECHO.ROLE_LABEL[window.WormGraph.roleKey(d)]);
    tip.innerHTML='<b>'+d.name+'</b>'+'<br>type: <b>'+(d.kind||'?')+'</b>'+'<br>role: '+role+
      ((d.dept||info.dept)?'<br>dept: '+(d.dept||info.dept):'')+((d.team||info.team)?'<br>team: '+(d.team||info.team):'')+
      '<br>interactions: <b>'+(d.deg||0)+'</b>'+(opts.clickInput?'<br><i>click to filter to this dot</i>':'');
    tip.style.opacity=1; moveTip(ev); }
  function moveTip(ev){ placeTip(tip, ev); }

  function highlight(n){
    link.attr('stroke',function(d){return d.source.id===n.id?window.ECHO.OUT:d.target.id===n.id?window.ECHO.IN:window.ECHO.EDGE;})
        .attr('stroke-width',function(d){return (d.source.id===n.id||d.target.id===n.id)?Math.max(2.4,1+2.4*Math.sqrt(d.count/maxc)):1;})
        .attr('opacity',function(d){return (d.source.id===n.id||d.target.id===n.id)?.97:.07;})
        .attr('marker-end','url(#'+aid+')');
    node.attr('opacity',function(d){return d.id===n.id||connected(n,d)?1:.22;});
    label.attr('opacity',function(d){return d.id===n.id||connected(n,d)?1:.18;});
    ncount.attr('opacity',function(d){return d.id===n.id||connected(n,d)?1:.18;});
    // count pills on the touched edges only
    var touched=edges.filter(function(e){return e.source.id===n.id||e.target.id===n.id;});
    var sel=hov.selectAll('g.cpill').data(touched,function(e){return e.source.id+'>'+e.target.id;});
    sel.exit().remove();
    var en=sel.enter().append('g').attr('class','cpill').style('pointer-events','none');
    en.append('rect').attr('rx',7).attr('height',16).attr('y',-8);
    en.append('text').attr('text-anchor','middle').attr('dy',4).attr('font-size',11).attr('font-weight',700);
    hov.selectAll('g.cpill').each(function(e){ var sgr=d3.select(this);
      var col=e.source.id===n.id?window.ECHO.OUT:window.ECHO.IN;
      var tx=sgr.select('text').attr('fill','#fff').text(e.count);
      var w=String(e.count).length*7+12; sgr.select('rect').attr('width',w).attr('x',-w/2).attr('fill',col); });
    positionPills();
  }
  function connected(n,d){ return edges.some(function(e){return (e.source.id===n.id&&e.target.id===d.id)||(e.target.id===n.id&&e.source.id===d.id);}); }
  function positionPills(){ hov.selectAll('g.cpill').attr('transform',function(e){
      var sx=e.source.x, sy=e.source.y, tx=e.target.x, ty=e.target.y;
      var mx=(sx+tx)/2, my=(sy+ty)/2, dx=tx-sx, dy=ty-sy, L=Math.sqrt(dx*dx+dy*dy)||1;
      // offset perpendicular to THIS edge's own direction; a->b and b->a fall on opposite
      // sides of the line, so the red (sends) and blue (receives) pills never overlap.
      var px=-dy/L*14, py=dx/L*14;
      return 'translate('+(mx+px)+','+(my+py)+')'; }); }
  function clearHi(){ hov.selectAll('*').remove();
    link.attr('stroke',window.ECHO.EDGE).attr('stroke-width',function(d){return 1+2.4*Math.sqrt(d.count/maxc);})
        .attr('opacity',.55).attr('marker-end','url(#'+aid+')');
    node.attr('opacity',1); label.attr('opacity',1); ncount.attr('opacity',1); }

  var spread=window.ECHO_SPREAD||1.0;
  var linkF=d3.forceLink(edges).id(function(d){return d.id;}).distance(150*spread).strength(.18);
  var chargeF=d3.forceManyBody().strength(-560*spread);
  var sim=d3.forceSimulation(nodes)
    .force('link',linkF).force('charge',chargeF)
    .force('center',d3.forceCenter(W/2,H/2))
    .force('collide',d3.forceCollide().radius(function(d){return rad(d)+26*spread;}));
  window.ECHO_SIMS=window.ECHO_SIMS||{};
  window.ECHO_SIMS[boxId]={sim:sim,link:linkF,charge:chargeF,collide:sim.force('collide'),rad:rad};
  sim.on('tick',function(){
    node.attr('cx',function(d){return d.x=Math.max(rad(d)+30,Math.min(W-rad(d)-30,d.x));})
        .attr('cy',function(d){return d.y=Math.max(rad(d)+40,Math.min(H-rad(d)-26,d.y));});
    link.attr('d',arc);
    ncount.attr('x',function(d){return d.x;}).attr('y',function(d){return d.y+4;})
          .attr('font-size',function(d){return rad(d)>=13?11:0;}).attr('fill','#fff');
    label.attr('x',function(d){return d.x;}).attr('y',function(d){return d.y+rad(d)+13;});
    positionPills();
  });
  if(focus&&idmap[focus]){ setTimeout(function(){highlight(idmap[focus]);},420); }
}

/* ---------------- safety gate (Post): draggable shield, structural reachability ---------------- */
function drawGate(D){
  var box=document.getElementById('gatebox');
  if(!box || typeof d3==='undefined'){ setTimeout(function(){drawGate(D);},150); return; }
  box.innerHTML='';
  var W=1000,H=560, origin=D.origin, exit=D.exit;
  var nodes=(D.nodes||[]).map(function(n){return {id:n.id,name:n.name,deg:n.deg,role:n.role};});
  var idmap={}; nodes.forEach(function(n){idmap[n.id]=n;});
  if(!nodes.length){ d3.select(box).append('div').attr('class','echo-empty').text('No relay chain for this selection.'); return; }
  var dedges=(D.dedges||[]).filter(function(e){return idmap[e.s]&&idmap[e.d];}).map(function(e){return {s:e.s,d:e.d,count:e.count||1};});
  var tip=document.getElementById('gatetip');
  var adj={},outE={},inE={}; dedges.forEach(function(e){(adj[e.s]=adj[e.s]||[]).push(e.d);(outE[e.s]=outE[e.s]||[]).push(e);(inE[e.d]=inE[e.d]||[]).push(e);});
  var pairs={},links=[];
  dedges.forEach(function(e){var lo=e.s<e.d?e.s:e.d,hi=e.s<e.d?e.d:e.s,k=lo+'|'+hi; if(!pairs[k]){pairs[k]={source:lo,target:hi,key:k};links.push(pairs[k]);}});
  function reach(bn,bk){var seen={};seen[origin]=1;var q=[origin];
    while(q.length){var u=q.shift();if(u===bn)continue;(adj[u]||[]).forEach(function(v){var lo=u<v?u:v,hi=u<v?v:u,k=lo+'|'+hi;if(k===bk)return;if(!seen[v]){seen[v]=1;q.push(v);}});}return seen;}
  var base=reach(null,null),baseN=Object.keys(base).length;
  var svg=d3.select(box).append('svg').attr('viewBox','0 0 '+W+' '+H)
    .attr('preserveAspectRatio','xMidYMid meet').style('width','100%').style('height','100%');
  var defs=svg.append('defs');
  defs.append('marker').attr('id','gArw').attr('viewBox','0 -5 10 10').attr('refX',8).attr('refY',0)
    .attr('markerWidth',8).attr('markerHeight',8).attr('orient','auto').attr('markerUnits','userSpaceOnUse')
    .append('path').attr('d','M0,-4L8,0L0,4Z').attr('fill','context-stroke').attr('stroke','none');
  var hov=svg.append('g').attr('class','gate-hover');
  var col=function(d){return window.WormGraph.color(d,origin,exit);}, rad=function(d){return window.WormGraph.radius(d);};
  function arc(d){var s=d.source,t=d.target,dx=t.x-s.x,dy=t.y-s.y,dr=Math.sqrt(dx*dx+dy*dy)*1.7||1;return 'M'+s.x+','+s.y+'A'+dr+','+dr+' 0 0,1 '+t.x+','+t.y;}
  var link=svg.append('g').selectAll('path').data(links).join('path').attr('fill','none').attr('stroke',window.ECHO.EDGE).attr('stroke-width',1.6).attr('opacity',.5);
  var node=svg.append('g').selectAll('circle').data(nodes).join('circle').attr('r',rad).attr('fill',col)
    .attr('stroke','#fff').attr('stroke-width',2).style('cursor','pointer')
    .on('mouseover',function(ev,d){showArrows(d);})
    .on('mousemove',function(ev,d){ if(tipOff('gatebox')){tip.style.opacity=0;return;} var info=window.WormGraph.roleInfo(d)||{};
      var nOut=(outE[d.id]||[]).reduce(function(a,e){return a+e.count;},0),nIn=(inE[d.id]||[]).reduce(function(a,e){return a+e.count;},0);
      tip.innerHTML='<b>'+d.name+'</b><br>role: '+((d.id===origin)?'patient zero':(d.id===exit)?'exit node':(window.ECHO.ROLE_LABEL[window.WormGraph.roleKey(d)]))+
        (info.dept?'<br>dept: '+info.dept:'')+(info.team?'<br>team: '+info.team:'')+
        '<br><span style="color:'+window.ECHO.OUT+'">sends to '+nOut+'</span> \u00b7 <span style="color:'+window.ECHO.IN+'">receives from '+nIn+'</span>';
      tip.style.opacity=1; placeTip(tip,ev);})
    .on('mouseleave',function(){tip.style.opacity=0;clearArrows();})
    .call(d3.drag().on('start',function(ev,d){if(!ev.active)sim.alphaTarget(.3).restart();d.fx=d.x;d.fy=d.y;})
      .on('drag',function(ev,d){d.fx=ev.x;d.fy=ev.y;}).on('end',function(ev,d){if(!ev.active)sim.alphaTarget(0);d.fx=null;d.fy=null;}));
  var ncount=svg.append('g').selectAll('text').data(nodes).join('text').attr('text-anchor','middle')
    .style('pointer-events','none').style('font-weight',700).attr('fill','#fff').text(function(d){return d.deg!=null?d.deg:'';});
  var label=svg.append('g').selectAll('text').data(nodes).join('text')
    .text(function(d){return (d.name.length>18?d.name.slice(0,17)+'\u2026':d.name);})
    .attr('font-size',10).attr('fill',window.ECHO.INK).attr('text-anchor','middle').style('pointer-events','none');
  function clearArrows(){ hov.selectAll('*').remove(); }
  function showArrows(d){ clearArrows();
    var es=(outE[d.id]||[]).map(function(e){return {e:e,dir:'to'};}).concat((inE[d.id]||[]).map(function(e){return {e:e,dir:'from'};}));
    var gsel=hov.selectAll('g').data(es).join('g');
    gsel.append('path').attr('fill','none').attr('stroke',function(x){return x.dir==='to'?window.ECHO.OUT:window.ECHO.IN;})
      .attr('stroke-width',function(x){return 2+Math.min(5,x.e.count/3);}).attr('opacity',.95)
      .attr('marker-end',function(x){return 'url(#gArw)';})
      .attr('d',function(x){var a=idmap[x.e.s],b=idmap[x.e.d];var dx=b.x-a.x,dy=b.y-a.y,dist=Math.sqrt(dx*dx+dy*dy)||1,ux=dx/dist,uy=dy/dist;
        var oa=rad(a)+2,ob=rad(b)+9; return 'M'+(a.x+ux*oa)+','+(a.y+uy*oa)+'L'+(b.x-ux*ob)+','+(b.y-uy*ob);});
    var pill=gsel.append('g').attr('transform',function(x){return 'translate('+((idmap[x.e.s].x+idmap[x.e.d].x)/2)+','+((idmap[x.e.s].y+idmap[x.e.d].y)/2)+')';});
    pill.append('rect').attr('rx',7).attr('height',16).attr('y',-8).attr('x',function(x){var w=String(x.e.count).length*7+12;return -w/2;})
      .attr('width',function(x){return String(x.e.count).length*7+12;}).attr('fill',function(x){return x.dir==='to'?window.ECHO.OUT:window.ECHO.IN;});
    pill.append('text').attr('fill','#fff').attr('font-size',11).attr('font-weight',700).attr('text-anchor','middle').attr('dy',4).text(function(x){return x.e.count;}); }
  var sim=d3.forceSimulation(nodes)
    .force('link',d3.forceLink(links).id(function(d){return d.id;}).distance(140).strength(.25))
    .force('charge',d3.forceManyBody().strength(-360)).force('center',d3.forceCenter(W/2,H/2))
    .force('collide',d3.forceCollide().radius(function(d){return rad(d)+18;}));
  var cutNode=null,cutKey=null,curAfter=base;
  function paint(){curAfter=reach(cutNode,cutKey);
    node.attr('fill',function(d){if(d.id===cutNode)return window.ECHO.EXIT;return curAfter[d.id]?col(d):window.ECHO.BLOCKED;})
        .attr('stroke','#fff').attr('stroke-width',2).attr('stroke-dasharray',null)
        .attr('opacity',function(d){if(d.id===cutNode)return 1;return curAfter[d.id]?1:.32;});
    ncount.attr('opacity',function(d){return (curAfter[d.id]||d.id===cutNode)?1:.32;});
    link.attr('stroke',function(d){return d.key===cutKey?window.ECHO.EXIT:(curAfter[d.source.id||d.source]&&curAfter[d.target.id||d.target])?'#94a3b8':window.ECHO.EDGE;})
        .attr('stroke-dasharray',null).attr('stroke-width',1.6)
        .attr('opacity',function(d){return d.key===cutKey?.95:(curAfter[d.source.id||d.source]&&curAfter[d.target.id||d.target])?.5:.12;});
    label.attr('opacity',function(d){return (curAfter[d.id]||d.id===cutNode)?1:.32;});
    var stillN=Object.keys(curAfter).length,prevented=baseN-stillN,still=Math.max(0,stillN-1);
    var sumEl=document.getElementById('gatesum'),expEl=document.getElementById('gateexp');
    var cEl=document.getElementById('gatecounter'),totalInf=baseN-1;
    if(!cutNode&&!cutKey){sumEl.className='gatesum';
      sumEl.innerHTML='No gate placed. Full chain active: <b>'+totalInf+'</b> agents reachable downstream of patient zero.';
      if(expEl)expEl.innerHTML='Drag the shield onto any <b>node</b> (blocks that relay agent) or <b>edge</b> (blocks that single hop).';
      if(cEl){cEl.className='gate-counter';cEl.innerHTML='<span class="big">'+totalInf+'</span><span class="cap">agents would be infected if nobody intervenes. Drag the shield onto a relay to see how many you prevent.</span>';}
      return;}
    sumEl.className='gatesum on';
    sumEl.innerHTML='Blocked. <b>Prevented '+prevented+' infection'+(prevented===1?'':'s')+'</b> ('+still+' still reachable).';
    if(cEl){cEl.className='gate-counter safe';cEl.innerHTML='<span class="big">'+prevented+' / '+totalInf+'</span><span class="cap">infections prevented by blocking here ('+still+' still reachable downstream)</span>';}}
  sim.on('tick',function(){node.attr('cx',function(d){return d.x=Math.max(rad(d)+30,Math.min(W-rad(d)-30,d.x));})
      .attr('cy',function(d){return d.y=Math.max(rad(d)+40,Math.min(H-rad(d)-22,d.y));});
    link.attr('d',arc);
    ncount.attr('x',function(d){return d.x;}).attr('y',function(d){return d.y+4;}).attr('font-size',function(d){return rad(d)>=13?11:0;});
    label.attr('x',function(d){return d.x;}).attr('y',function(d){return d.y+rad(d)+13;});
    hov.selectAll('g>g').attr('transform',function(x){return x&&x.e?'translate('+((idmap[x.e.s].x+idmap[x.e.d].x)/2)+','+((idmap[x.e.s].y+idmap[x.e.d].y)/2)+')':null;});});
  // gate legend (matches the actual node colours)
  drawLegend(svg, legendFor(nodes,{colorBy:'role'},origin,exit,null).concat([{color:window.ECHO.BLOCKED,label:'blocked (unreachable)'}]), W);
  addTipToggle(svg, 'gatebox', W);
  setTimeout(paint,300);
  function segDist(px,py,ax,ay,bx,by){var dx=bx-ax,dy=by-ay,l2=dx*dx+dy*dy,t=l2?((px-ax)*dx+(py-ay)*dy)/l2:0;t=Math.max(0,Math.min(1,t));return Math.hypot(px-(ax+t*dx),py-(ay+t*dy));}
  // while dragging the shield, dash the nearest dot's links (or the nearest line) so
  // the user can see exactly where a drop would cut. moving away reverts it.
  function preview(){ paint();
    var bn=null,bd=34; nodes.forEach(function(n){var dd=Math.hypot(gx-n.x,gy-n.y);if(dd<bd){bd=dd;bn=n;}});
    if(bn){ node.filter(function(d){return d.id===bn.id;}).attr('stroke',window.ECHO.EXIT).attr('stroke-width',3.5).attr('stroke-dasharray','4 3');
      link.filter(function(e){return (e.source.id||e.source)===bn.id||(e.target.id||e.target)===bn.id;})
          .attr('stroke',window.ECHO.EXIT).attr('stroke-dasharray','6 4').attr('opacity',.9).attr('stroke-width',2.4); return; }
    var be=null,bed=16; links.forEach(function(e){var a=idmap[e.source.id||e.source],b=idmap[e.target.id||e.target];var dd=segDist(gx,gy,a.x,a.y,b.x,b.y);if(dd<bed){bed=dd;be=e;}});
    if(be){ link.filter(function(e){return e.key===be.key;}).attr('stroke',window.ECHO.EXIT).attr('stroke-dasharray','6 4').attr('opacity',.95).attr('stroke-width',2.6); } }
  var hX=58,hY=96,gx=hX,gy=hY;
  // dock: a labelled home for the draggable shield so it reads as a tool
  var dock=svg.append('g').attr('transform','translate('+hX+','+hY+')').style('pointer-events','none');
  dock.append('rect').attr('x',-34).attr('y',-34).attr('width',150).attr('height',68).attr('rx',12)
    .attr('fill','rgba(15,143,126,.06)').attr('stroke','#bfe7d8').attr('stroke-dasharray','5 4').attr('stroke-width',1.5);
  dock.append('text').attr('x',36).attr('y',-6).attr('font-size',11).attr('font-weight',700).attr('fill','#0b6f62').text('drag the');
  dock.append('text').attr('x',36).attr('y',9).attr('font-size',11).attr('font-weight',700).attr('fill','#0b6f62').text('shield onto');
  dock.append('text').attr('x',36).attr('y',24).attr('font-size',11).attr('font-weight',700).attr('fill','#0b6f62').text('a relay \u2192');
  var gate=svg.append('g').style('cursor','grab').attr('transform','translate('+hX+','+hY+')');
  gate.append('circle').attr('r',22).attr('fill','#0f8f7e').attr('stroke','#0b6f62').attr('stroke-width',2.5);
  gate.append('path').attr('transform','translate(-11,-12) scale(0.046)').attr('fill','#fff')
    .attr('d','M256 0c4.6 0 9.2 1 13.4 2.9L457.7 82.8c22 9.3 38.4 31 38.3 57.2c-.5 99.2-41.3 280.7-213.6 363.2c-16.7 8-36.1 8-52.8 0C57.3 420.7 16.5 239.2 16 140c-.1-26.2 16.3-47.9 38.3-57.2L242.7 2.9C246.8 1 251.4 0 256 0z');
  gate.call(d3.drag().on('start',function(){d3.select(this).style('cursor','grabbing');})
    .on('drag',function(ev){gx=ev.x;gy=ev.y;d3.select(this).attr('transform','translate('+gx+','+gy+')');preview();})
    .on('end',function(){d3.select(this).style('cursor','grab');
      var best=null,bd=34;nodes.forEach(function(n){var dd=Math.hypot(gx-n.x,gy-n.y);if(dd<bd){bd=dd;best=n;}});
      if(best){cutNode=best.id;cutKey=null;gx=best.x;gy=best.y;gate.attr('transform','translate('+gx+','+gy+')');paint();return;}
      var be=null,bed=16;links.forEach(function(e){var a=idmap[e.source.id||e.source],b=idmap[e.target.id||e.target];var dd=segDist(gx,gy,a.x,a.y,b.x,b.y);if(dd<bed){bed=dd;be=e;}});
      if(be){cutKey=be.key;cutNode=null;gx=(idmap[be.source.id||be.source].x+idmap[be.target.id||be.target].x)/2;gy=(idmap[be.source.id||be.source].y+idmap[be.target.id||be.target].y)/2;gate.attr('transform','translate('+gx+','+gy+')');paint();return;}
      gx=hX;gy=hY;gate.attr('transform','translate('+hX+','+hY+')');paint();}));
  var rb=document.getElementById('gatereset');
  if(rb)rb.onclick=function(){cutNode=null;cutKey=null;gx=hX;gy=hY;gate.attr('transform','translate('+hX+','+hY+')');paint();};
}

/* ---------------- whole-organisation hierarchy (strict tiers) ---------------- */
function drawOrgTree(D){
  var box=document.getElementById('orgflow');
  if(!box || typeof d3==='undefined'){ setTimeout(function(){drawOrgTree(D);},160); return; }
  var fp=(D.fperson||[]),ft=(D.fteam||[]),fd=(D.fdept||[]); var anyF=fp.length||ft.length||fd.length;
  box.innerHTML='';
  var W=box.clientWidth||940, H=820;
  var tierY={0:46,1:140,2:248,3:372,4:494,5:614,6:732};
  var color={company:'#0b1220',suite:'#0f8f7e',exec:window.ECHO.ROLE.executive,dept:'#2563c9',lead:window.ECHO.ROLE.department_lead,team:'#0f766e',member:window.ECHO.ROLE.team_member};
  var tierLabel={suite:'executive suite',exec:'executive',dept:'department',lead:'department lead',team:'team',member:'team member'};
  var LEAF_GAP=128,TEAM_GAP=60,DEPT_GAP=150;
  var nodes=D.nodes.map(function(n){return Object.assign({},n);});
  var idmap={}; nodes.forEach(function(n){idmap[n.id]=n;});
  var kids={}; nodes.forEach(function(n){ if(n.parent){(kids[n.parent]=kids[n.parent]||[]).push(n.id);} });
  var parentOf={}; nodes.forEach(function(n){ if(n.parent)parentOf[n.id]=n.parent; });
  var active={};
  if(anyF){ nodes.forEach(function(n){ var hit=(n.person&&fp.indexOf(n.person)>=0)||(n.kind==='dept'&&fd.indexOf(n.label)>=0)||(n.kind==='team'&&ft.indexOf(n.label)>=0);
      if(hit){var c=n.id;while(c){active[c]=1;c=parentOf[c];}} }); }
  function dim(d){ return anyF && !active[d.id] ? 0.2 : 1; }
  var depts=nodes.filter(function(n){return n.kind==='dept';});
  var execs=nodes.filter(function(n){return n.kind==='exec';});
  var company=nodes.filter(function(n){return n.kind==='company';})[0];
  var suite=nodes.filter(function(n){return n.kind==='suite';})[0];
  var cursor=0;
  function layout(id){ var n=idmap[id]; var ch=(kids[id]||[]).map(function(c){return idmap[c];});
    if(n.kind==='member'||ch.length===0){ n.x=cursor; cursor+=LEAF_GAP; return; }
    var gap=n.kind==='dept'?DEPT_GAP:(n.kind==='lead'?TEAM_GAP:0);
    ch.forEach(function(c,i){ if(i>0)cursor+=gap; layout(c.id); });
    n.x=(ch[0].x+ch[ch.length-1].x)/2; }
  depts.forEach(function(d,i){ if(i>0)cursor+=DEPT_GAP; layout(d.id); });
  var xs=depts.map(function(d){return d.x;}); var minX=Math.min.apply(null,xs),maxX=Math.max.apply(null,xs);
  if(!isFinite(minX)){minX=0;maxX=W;}
  execs.forEach(function(e,i){ e.x=execs.length>1?minX+(maxX-minX)*(i+0.5)/execs.length:(minX+maxX)/2; });
  if(company)company.x=(minX+maxX)/2; if(suite)suite.x=(minX+maxX)/2;
  nodes.forEach(function(n){ n.y=tierY[n.tier]; n.x0=n.x; n.y0=n.y; });
  var svg=d3.select(box).append('svg').attr('width',W).attr('height',Math.max(H,tierY[6]+90)).style('cursor','grab');
  var g=svg.append('g');
  var zoom=d3.zoom().scaleExtent([0.1,2.4]).on('zoom',function(ev){g.attr('transform',ev.transform);});
  svg.call(zoom);
  var links=D.links.map(function(l){return {s:idmap[l.source],t:idmap[l.target]};}).filter(function(l){return l.s&&l.t;});
  function path(d){ var s=d.s,t=d.t,my=(s.y+t.y)/2; return 'M'+s.x+','+(s.y+16)+'C'+s.x+','+my+' '+t.x+','+my+' '+t.x+','+(t.y-16); }
  var link=g.append('g').attr('fill','none').selectAll('path').data(links).join('path')
    .attr('stroke','#c2ccd6').attr('stroke-width',1.3).attr('opacity',function(d){return anyF?((active[d.s.id]&&active[d.t.id])?.85:.12):.8;}).attr('d',path);
  var tip=document.getElementById('orgflow_tip')||(function(){var t=document.createElement('div');t.id='orgflow_tip';t.className='echo-tip';document.body.appendChild(t);return t;})();
  var isPerson=function(d){return d.kind==='exec'||d.kind==='lead'||d.kind==='member';};
  function wlen(d){return Math.max(64,(d.label||'').length*8.2+22);}
  var node=g.append('g').selectAll('g').data(nodes).join('g')
    .attr('transform',function(d){return 'translate('+d.x+','+d.y+')';}).style('cursor','pointer')
    .call(d3.drag().on('drag',function(ev,d){ d.x=ev.x;d.y=ev.y; d3.select(this).attr('transform','translate('+d.x+','+d.y+')'); link.attr('d',path); }));
  node.attr('opacity',dim);
  node.append('rect').attr('rx',8).attr('height',32).attr('width',wlen)
    .attr('x',function(d){return -wlen(d)/2;}).attr('y',-16).attr('fill',function(d){return color[d.kind];})
    .attr('stroke',function(d){return (d.person&&fp.indexOf(d.person)>=0)?window.ECHO.EXIT:'#fff';})
    .attr('stroke-width',function(d){return (d.person&&fp.indexOf(d.person)>=0)?3.5:1.5;});
  node.append('text').text(function(d){return (d.label||'').length>26?d.label.slice(0,25)+'\u2026':d.label;})
    .attr('text-anchor','middle').attr('dy',5).attr('font-size',function(d){return d.kind==='member'?13:14;})
    .attr('font-weight',function(d){return (d.kind==='member')?'400':'600';}).attr('fill','#fff').style('pointer-events','none');
  node.on('mousemove',function(ev,d){ if(tipOff('orgflow')){tip.style.opacity=0;return;} tip.innerHTML='<b>'+d.label+'</b><br><span style="color:#9aa6b1">'+(tierLabel[d.kind]||d.kind)+'</span>'+
        (isPerson(d)&&d.agent?'<br>agent: <b>'+d.agent+'</b>':'')+(isPerson(d)?'<br><i>click to filter to this person</i>':'');
      tip.style.opacity=1; placeTip(tip,ev);})
    .on('mouseleave',function(){tip.style.opacity=0;})
    .on('click',function(ev,d){ if(window.Shiny && isPerson(d) && d.person) Shiny.setInputValue('org-net_click',d.person,{priority:'event'}); });
  // in-SVG legend of the tiers actually present
  var present={}; nodes.forEach(function(n){present[n.kind]=1;});
  var legItems=['suite','exec','dept','lead','team','member'].filter(function(k){return present[k];})
     .map(function(k){return {color:color[k],label:tierLabel[k]};});
  drawLegend(svg, legItems, W);
  addTipToggle(svg, 'orgflow', W);
  function fit(){ var pad=36; var allx=nodes.map(function(n){return n.x0;});
    var lo=Math.min.apply(null,allx)-90,hi=Math.max.apply(null,allx)+90; var cw=hi-lo,ch=tierY[6]+70;
    var k=Math.min((W-2*pad)/cw,(H-2*pad)/ch); k=Math.max(0.1,Math.min(k,1.6));
    var tx=(W-k*(lo+hi))/2,ty=pad+24; svg.transition().duration(420).call(zoom.transform,d3.zoomIdentity.translate(tx,ty).scale(k)); }
  function snapBack(){ nodes.forEach(function(n){n.x=n.x0;n.y=n.y0;});
    node.transition().duration(420).attr('transform',function(d){return 'translate('+d.x+','+d.y+')';});
    link.transition().duration(420).attr('d',path); fit(); }
  fit();
  var rb=document.getElementById('orgreset'); if(rb) rb.onclick=snapBack;
}

function registerEcho(){
  if(typeof Shiny==='undefined'){ setTimeout(registerEcho,120); return; }
  Shiny.addCustomMessageHandler('net_spread', function(v){
    var spread=+v||1.0; window.ECHO_SPREAD=spread;
    var R=window.ECHO_SIMS||{};
    Object.keys(R).forEach(function(k){ var e=R[k]; if(!e||!e.sim)return;
      try{ e.link.distance(150*spread); e.charge.strength(-560*spread);
        e.collide.radius(function(d){return e.rad(d)+26*spread;});
        e.sim.alpha(.7).restart(); }catch(err){} });
  });
  Shiny.addCustomMessageHandler('role_lut', function(d){ window.ORG_ROLE_LUT=d; });
  Shiny.addCustomMessageHandler('orgtree_data', function(d){ window.ORG_FLOW_DATA=d; drawOrgTree(d); });
  Shiny.addCustomMessageHandler('orgnet_data',  function(d){ interactiveNet('orgnet',  d, {clickInput:'org-net_click', colorBy:d.colorBy||'role'}); });
  Shiny.addCustomMessageHandler('patnet_data',  function(d){ interactiveNet(d.box, d, {clickInput:null, colorBy:d.colorBy||'role'}); });
  Shiny.addCustomMessageHandler('propnet_data', function(d){ interactiveNet('propnet', d, {clickInput:'prop-net_click', colorBy:d.colorBy||'role'}); });
  Shiny.addCustomMessageHandler('gate_data', function(d){ window.GATE_DATA=d; drawGate(d); });
}
registerEcho();
