/* One annotation palette controller, leased separately by Graph and Figure. */
(function () {
  'use strict';
  function install(isGraph) {
  var rootSelector=isGraph?'.plot-follow[data-graph-annotation]':'.figure-preview-shell';
  var layerSelector=isGraph?'.graph-canvas-annotation-layer':'.figure-canvas-annotation-layer';
  var SVG_NS = 'http://www.w3.org/2000/svg';
  var opened = false;
  var tool = 'select';
  var selectedId = '';
  var activeDrag = null;
  var canvasCache = new WeakMap();
  var palettePos = null;
  var counter = 0;
  var owner = '';

  function root() { return document.querySelector(rootSelector); }
  function inRoot(node) { return root() && root().contains(node); }
  function palette() { var r = root(); return r && r.querySelector('.figure-annotation-palette'); }
  function overlay() { var r = root(); return r && r.querySelector(layerSelector); }
  function clamp(x, lo, hi) { return Math.min(hi, Math.max(lo, x)); }
  function finite(x, fallback) { var v = Number(x); return Number.isFinite(v) ? v : fallback; }
  function createSvg(tag, attrs) {
    var el = document.createElementNS(SVG_NS, tag);
    Object.keys(attrs || {}).forEach(function(k) { el.setAttribute(k, String(attrs[k])); });
    return el;
  }
  function elt(cl, scope) { return (scope || palette()) && (scope || palette()).querySelector(cl); }
  function hint(msg) { var node = elt('.figure-annotation-hint'); if (node) node.textContent = msg; }
  function send(action, data) {
    if (isGraph) {
      var st = state(overlay());
      var lease = window.ggplotGuiBrowserPatchPoc;
      if (st && lease && lease.ready && owner === lease.graphId) {
        window.ggplotGuiBrowserPatchQueue('graph_annotations',
          st.items.map(function(a) { return Object.assign({}, a); }));
      }
      return;
    }
    if (!window.Shiny || !Shiny.setInputValue) return;
    Shiny.setInputValue('figure_annotation_event', Object.assign({action:action,nonce:Date.now()+'_'+(++counter)},data || {}), {priority:'event'});
  }
  function isBracket(type) { return type==='bracket_h' || type==='bracket_v'; }
  function normalize(item, geometry) {
    if (!item || !/^fa_[a-zA-Z0-9_-]{1,55}$/.test(String(item.id||''))) return null;
    if (['line','bracket_h','bracket_v','text'].indexOf(item.type) < 0) return null;
    var rec = {
      id:String(item.id), type:item.type,
      x:clamp(finite(item.x,100),-10000,10000), y:clamp(finite(item.y,100),-10000,10000),
      x2:clamp(finite(item.x2,200),-10000,10000),y2:clamp(finite(item.y2,100),-10000,10000),
      color:/^#[0-9a-fA-F]{6}$/.test(item.color||'')?String(item.color).toUpperCase():'#222222',
      stroke:clamp(finite(item.stroke,2),0.5,15),
      font_size:clamp(finite(item.font_size,22),5,120),
      text:String(item.text || '').slice(0,120)
    };
    if (isBracket(rec.type)) {
      var foot=geometry.bracketFoot;
      rec.foot_length=clamp(finite(item.foot_length == null ? foot.default : item.foot_length,foot.default),foot.min,foot.max);
    }
    return rec;
  }
  function state(svg) {
    if (!svg) return null;
    var old = canvasCache.get(svg);
    if (old) return old;
    var data = [];
    if (isGraph) {
      var lease=window.ggplotGuiBrowserPatchPoc;
      data=(lease && lease.working.graph_annotations) || [];
    } else {
      try { data = JSON.parse(svg.getAttribute('data-annotations') || '[]'); } catch (e) { data = []; }
    }
    if (!Array.isArray(data)) data = [];
    // Geometry is supplied by the Figure server from the shared spec. If it
    // is missing, keep the server-rendered SVG rather than drawing a fallback.
    var geometry;
    try { geometry = JSON.parse(svg.getAttribute('data-annotation-geometry') || 'null'); }
    catch (e) { return null; }
    if (!geometry || !geometry.bracketFoot) return null;
    var items = data.map(function(item){return normalize(item,geometry);}).filter(Boolean).slice(0,100);
    var st = {items:items, geometry:geometry};
    canvasCache.set(svg,st);
    return st;
  }
  function getItem(st, id) { return st && st.items.find(function(a) { return a.id === id; }); }
  function svgCoords(svg, evt) {
    var rect = svg.getBoundingClientRect();
    var vb = svg.viewBox.baseVal;
    var w = (vb && vb.width) || finite(svg.getAttribute('width'),1);
    var h = (vb && vb.height) || finite(svg.getAttribute('height'),1);
    return {
      x:clamp((evt.clientX - rect.left)*w/Math.max(1,rect.width),0,w),
      y:clamp((evt.clientY - rect.top)*h/Math.max(1,rect.height),0,h), w:w, h:h
    };
  }
  function xyFormat(n) { return (Math.round(n*100)/100).toString(); }
  function addLine(parent,x1,y1,x2,y2,a) {
    var coords = {x1:xyFormat(x1),y1:xyFormat(y1),x2:xyFormat(x2),y2:xyFormat(y2)};
    var visible = createSvg('line',Object.assign({stroke:a.color,'stroke-width':a.stroke,'stroke-linecap':'square'},coords));
    parent.appendChild(visible);
    var hit = createSvg('line',Object.assign({stroke:'transparent','stroke-width':Math.max(a.stroke+11,14), 'pointer-events':'stroke',class:'figure-ann-hit'},coords));
    parent.appendChild(hit);
  }
  function addPath(parent,d,a) {
    parent.appendChild(createSvg('path',{d:d,fill:'none',stroke:a.color,'stroke-width':a.stroke,'stroke-linecap':'square','stroke-linejoin':'miter'}));
    parent.appendChild(createSvg('path',{d:d,fill:'none',stroke:'transparent','stroke-width':Math.max(14,a.stroke+11),'pointer-events':'stroke',class:'figure-ann-hit'}));
  }
  function addText(parent,x,y,txt,a,anchor) {
    if (!txt) return;
    var t = createSvg('text',{x:xyFormat(x),y:xyFormat(y),'font-size':a.font_size,'font-family':'Arial, sans-serif',
      'text-anchor':anchor||'middle','dominant-baseline':'middle',fill:a.color});
    t.textContent = txt; parent.appendChild(t);
  }
  function handles(svg,a) {
    var coords=[];
    if (a.type==='line') coords=[['start',a.x,a.y],['end',a.x2,a.y2]];
    if (a.type==='bracket_h') coords=[['start',a.x,a.y],['end',a.x2,a.y]];
    if (a.type==='bracket_v') coords=[['start',a.x,a.y],['end',a.x,a.y2]];
    coords.forEach(function(h){
      var circle=createSvg('circle',{cx:xyFormat(h[1]),cy:xyFormat(h[2]),r:7,
        class:'figure-ann-handle','data-ann-id':a.id,'data-ann-handle':h[0],
        fill:'#fff',stroke:'#2563eb','stroke-width':2});
      svg.appendChild(circle);
    });
  }
  function viewGeometry(spec,a) {
    var v = {x:a.x, y:a.y, x2:a.x2, y2:a.y2,
      left:Math.min(a.x,a.x2), right:Math.max(a.x,a.x2),
      top:Math.min(a.y,a.y2), bottom:Math.max(a.y,a.y2),
      midX:(a.x+a.x2)/2, midY:(a.y+a.y2)/2};
    function offset(z){return z==='foot'?a.foot_length:z;}
    function point(rule) { return [v[rule[0]]+offset(rule[1]),v[rule[2]]+offset(rule[3])]; }
    return {points:spec.points.map(point),
      label:spec.label && {point:point(spec.label.point),anchor:spec.label.anchor}};
  }
  function render(svg) {
    var st=state(svg); if (!st) return;
    // Rebuild the annotation SVG only. The Figure/Graph DOM is not re-rendered.
    while (svg.firstChild) svg.removeChild(svg.firstChild);
    // Hit surface for drawing in empty Figure space; SVG roots otherwise
    // dispatch pointer events only for painted shapes on some browsers.
    var vb=svg.viewBox.baseVal;
    svg.appendChild(createSvg('rect', {x:0,y:0,width:vb.width,height:vb.height,
      fill:'transparent',stroke:'none','pointer-events':'all',class:'figure-ann-hit-surface'}));
    st.items.forEach(function(a){
      var g=createSvg('g',{'class':'figure-annotation-item'+(a.id===selectedId?' selected':''), 'data-ann-id':a.id});
      var spec=st.geometry[a.type];
      if (!spec) return;
      var geom=viewGeometry(spec,a), pts=geom.points;
      if (pts.length === 2) addLine(g,pts[0][0],pts[0][1],pts[1][0],pts[1][1],a);
      else if (pts.length) {
        var path=pts.map(function(p,i) {
          return (i===0?'M ':'L ')+xyFormat(p[0])+' '+xyFormat(p[1]);
        }).join(' ');
        addPath(g,path,a);
      }
      if (geom.label) addText(g,geom.label.point[0],geom.label.point[1],a.text,a,geom.label.anchor);
      svg.appendChild(g);
    });
    var selected=getItem(st,selectedId);
    if(selected && opened) handles(svg,selected);
  }
  function currentDefaults() {
    var p=palette();
    return {color:elt('.figure-ann-color',p)?elt('.figure-ann-color',p).value:'#222222',
      stroke:finite(elt('.figure-ann-stroke',p)?elt('.figure-ann-stroke',p).value:2,2),
      font_size:finite(elt('.figure-ann-font',p)?elt('.figure-ann-font',p).value:22,22),
      text:elt('.figure-ann-text',p)?elt('.figure-ann-text',p).value:'*'};
  }
  function updateInspector(svg) {
    var st=state(svg), rec=getItem(st,selectedId),p=palette();
    if(!p)return;
    var del=elt('.figure-ann-delete',p), rot=elt('.figure-ann-rotate',p);
    if(del)del.disabled=!rec;
    if(rot)rot.disabled=!rec || (rec.type!=='line' && !isBracket(rec.type));
    var foot=elt('.figure-ann-foot-row',p);
    if(foot)foot.hidden=!rec || !isBracket(rec.type);
    if(!rec)return;
    if(foot && !foot.hidden) elt('.figure-ann-foot',foot).value=String(rec.foot_length);
    var input=elt('.figure-ann-text',p); if(input)input.value=rec.text;
    input=elt('.figure-ann-color',p); if(input)input.value=rec.color.toLowerCase();
    input=elt('.figure-ann-stroke',p); if(input)input.value=String(rec.stroke);
    input=elt('.figure-ann-font',p); if(input)input.value=String(rec.font_size);
  }
  function select(svg,id){selectedId=id || '';render(svg);updateInspector(svg);}
  function commit(a) { if(a) send('upsert',{item:Object.assign({},a)}); }
  function deleteSelected() {
    var svg=overlay(), st=state(svg), item=getItem(st,selectedId);
    if (!item) return false;
    st.items=st.items.filter(function(a){return a.id!==item.id;});
    send('delete',{id:item.id});
    select(svg,'');
    return true;
  }
  function newItem(typ,pt,geometry) {
    var opts=currentDefaults();
    var realType=typ==='star'?'text':typ;
    return normalize({id:'fa_'+Date.now()+'_'+(++counter),type:realType,
      x:pt.x,y:pt.y,x2:pt.x+90,y2:pt.y+90,
      color:opts.color,stroke:opts.stroke,font_size:opts.font_size,
      text: realType==='line'?'':(typ==='star'?'*':opts.text||'*')},geometry);
  }
  function applyActive() {
    var svg=overlay(), p=palette();
    if(svg) {
      if(isGraph) svg.classList.toggle('figure-ann-active',opened);
      else svg.classList.toggle('figure-ann-drawing',opened && tool!=='select');
      // Figure shapes are hit targets even when the palette is collapsed.
      // Only explicit drawing mode owns the otherwise transparent canvas.
      render(svg);updateInspector(svg);
    }
    if(p) {
      var body=elt('.figure-annotation-palette-body',p), toggle=elt('.figure-annotation-toggle',p);
      if(body) body.style.display=opened?'':'none';
      if(toggle){toggle.textContent=opened?'× 閉じる':'✎ 注釈';toggle.setAttribute('aria-expanded',opened?'true':'false');}
      p.querySelectorAll('[data-ann-tool]').forEach(function(b){
        var key=b.getAttribute('data-ann-tool');
        b.classList.toggle('active',opened && (key===tool || (tool==='text' && key==='star')));
        b.setAttribute('aria-pressed',opened && key===tool?'true':'false');
      });
      if(!isGraph && opened && tool==='select') {
        hint('クリックで注釈またはパネルを選択。追加するときだけ描画ツールを選びます。');
      }
      if(palettePos) {
        p.style.left=palettePos.left+'px';p.style.top=palettePos.top+'px';p.style.right='auto';
      }
    }
  }
  function turnOn(val) { opened=!!val; if(!opened) {activeDrag=null;selectedId='';tool='select';} applyActive(); }
  function moveItem(a,dx,dy) {
    a.x+=dx;a.y+=dy;a.x2+=dx;a.y2+=dy;
  }
  function snapLineEndpoint(x,y,pt) {
    var dx=pt.x-x,dy=pt.y-y,step=Math.PI/4;
    var angle=Math.round(Math.atan2(dy,dx)/step)*step;
    var ux=Math.cos(angle),uy=Math.sin(angle);
    if(Math.abs(ux)<1e-12)ux=0;
    if(Math.abs(uy)<1e-12)uy=0;
    var limitX=ux>0?(pt.w-x)/ux:ux<0?-x/ux:Infinity;
    var limitY=uy>0?(pt.h-y)/uy:uy<0?-y/uy:Infinity;
    var length=Math.max(0,Math.min(dx*ux+dy*uy,limitX,limitY));
    return {x:x+length*ux,y:y+length*uy};
  }
  function dragUpdate(drag,pt,shift) {
    var a=drag.item, q=drag.original;
    if (a.type==='line' && (drag.mode==='draw'||drag.mode==='handle')) {
      var start=drag.handle==='start';
      var to=shift?snapLineEndpoint(start?q.x2:q.x,start?q.y2:q.y,pt):pt;
      if(start){a.x=to.x;a.y=to.y;}
      else{a.x2=to.x;a.y2=to.y;}
      return;
    }
    if(drag.mode==='draw') {
      if(a.type==='bracket_h'){a.x2=pt.x;a.y2=a.y;}
      if(a.type==='bracket_v'){a.x2=a.x;a.y2=pt.y;}
    } else if(drag.mode==='move') {
      Object.assign(a,q);moveItem(a,pt.x-drag.start.x,pt.y-drag.start.y);
    } else if(drag.mode==='handle') {
      Object.assign(a,q);
      if(drag.handle==='start') {a.x=pt.x;a.y=pt.y;}
      else {a.x2=pt.x;a.y2=pt.y;}
      if(a.type==='bracket_h'){a.y2=a.y;}
      if(a.type==='bracket_v'){a.x2=a.x;}
    }
  }

  document.addEventListener('click',function(e){
    var p=e.target.closest('.figure-annotation-palette');
    if(!p || !inRoot(p))return;
    var togg=e.target.closest('.figure-annotation-toggle');
    if(togg){e.preventDefault();turnOn(!opened);return;}
    var b=e.target.closest('[data-ann-tool]');
    if(b){e.preventDefault();opened=true;tool=b.getAttribute('data-ann-tool');selectedId='';applyActive();
      hint(tool==='line'?'ドラッグで直線。Shiftを押しながら引くと45°ずつ固定。':
        tool==='select'?(isGraph?'図形をクリックして選択。ブラケットの足の長さは選択後に変更できます。':
        'クリックで注釈またはパネルを選択。追加するときだけ描画ツールを選びます。'):
        'Preview上で'+(tool==='text'||tool==='star'?'クリック':'ドラッグ')+'して追加します。');return;}
    if(e.target.closest('.figure-ann-delete')){deleteSelected();return;}
    if(e.target.closest('.figure-ann-rotate')){
      var svg=overlay(),st=state(svg),a=getItem(st,selectedId);if(!a)return;
      var cx=(a.x+a.x2)/2,cy=(a.y+a.y2)/2,dx=(a.x2-a.x)/2,dy=(a.y2-a.y)/2;
      // A single 90-degree rotation rotates both the bracket orientation and endpoints.
      a.x=cx-dy;a.y=cy+dx;a.x2=cx+dy;a.y2=cy-dx;
      if(a.type==='bracket_h'){a.type='bracket_v';a.x2=a.x;}
      else if(a.type==='bracket_v'){a.type='bracket_h';a.y2=a.y;}
      render(svg);commit(a);updateInspector(svg);
    }
  });
  function editInspector(e){
    var el=e.target;
    if(!inRoot(el) || !el.closest('.figure-annotation-palette') ||
       !el.matches('.figure-ann-color,.figure-ann-stroke,.figure-ann-font,.figure-ann-text,.figure-ann-foot'))return;
    var svg=overlay(),st=state(svg),a=getItem(st,selectedId);
    if(!a)return;
    if(el.matches('.figure-ann-foot')){
      if(!isBracket(a.type))return;
      var foot=st.geometry.bracketFoot;
      if(el.value!=='')a.foot_length=clamp(finite(el.value,a.foot_length),foot.min,foot.max);
      if(e.type==='change')el.value=String(a.foot_length);
    } else {
      var v=currentDefaults();a.color=v.color;a.stroke=clamp(v.stroke,0.5,15);a.font_size=clamp(v.font_size,5,120);a.text=v.text.slice(0,120);
    }
    render(svg);
    if(e.type==='change')commit(a);
  }
  document.addEventListener('input',editInspector);
  document.addEventListener('change',editInspector);
  // Palette handle is independent from the canvas draw/move transaction.
  var paletteDrag=null;
  document.addEventListener('pointerdown',function(e){
    var handle=e.target.closest('.figure-annotation-palette-grip');
    if(!handle || !inRoot(handle))return;
    var p=palette(), r=root();if(!p||!r)return;
    var box=p.getBoundingClientRect(),parent=r.getBoundingClientRect();
    paletteDrag={id:e.pointerId,startX:e.clientX,startY:e.clientY,left:box.left-parent.left,top:box.top-parent.top};
    e.preventDefault();e.stopPropagation();
  },true);
  document.addEventListener('pointermove',function(e){
    if(!paletteDrag || paletteDrag.id!==e.pointerId)return;
    var p=palette(),r=root();if(!p||!r)return;
    var dx=e.clientX-paletteDrag.startX,dy=e.clientY-paletteDrag.startY;
    palettePos={
      left:clamp(paletteDrag.left+dx,0,Math.max(0,r.clientWidth-p.offsetWidth)),
      top:clamp(paletteDrag.top+dy,0,Math.max(0,r.clientHeight-35))
    };
    p.style.left=palettePos.left+'px';p.style.top=palettePos.top+'px';p.style.right='auto';
    e.preventDefault();
  },true);
  document.addEventListener('pointerup',function(e){if(paletteDrag&&paletteDrag.id===e.pointerId)paletteDrag=null;},true);
  document.addEventListener('pointercancel',function(e){if(paletteDrag&&paletteDrag.id===e.pointerId)paletteDrag=null;},true);

  document.addEventListener('pointerdown',function(e){
    var svg=e.target.closest(layerSelector);
    if(e.button!==0)return;
    if(!svg || !inRoot(svg)){
      // Let the existing Figure panel click route run. Clear the annotation
      // selection so Delete cannot act on a previously selected annotation.
      if(!isGraph && selectedId && inRoot(e.target) && e.target.closest('.figure-grid-cell')) {
        select(overlay(),'');
      }
      return;
    }
    if(isGraph && (!opened || !(window.ggplotGuiBrowserPatchPoc || {}).ready))return;
    var st=state(svg);if(!st)return;
    var pt=svgCoords(svg,e), hg=e.target.closest('.figure-ann-handle');
    var grp=e.target.closest('.figure-annotation-item');
    var hitId=(hg||grp)?(hg||grp).getAttribute('data-ann-id'):'';
    var rec=getItem(st,hitId);
    if(!isGraph && !opened) {
      if(!rec)return;
      opened=true;
      selectedId=rec.id;
      applyActive();
    }
    if(hg && rec){
      select(svg,rec.id);
      activeDrag={svg:svg,id:e.pointerId,mode:'handle',handle:hg.getAttribute('data-ann-handle'),start:pt,item:rec,original:Object.assign({},rec),moved:false};
    } else if((tool==='select'||(grp&&rec))&&rec){
      select(svg,rec.id);
      activeDrag={svg:svg,id:e.pointerId,mode:'move',start:pt,item:rec,original:Object.assign({},rec),moved:false};
    } else if(tool==='select'){
      select(svg,'');
    } else {
      if(st.items.length>=100){hint('注釈は最大100個です。');return;}
      var item=newItem(tool,pt,st.geometry);if(!item)return;
      if(tool==='line'){item.x2=item.x;item.y2=item.y;}
      if(tool==='bracket_h')item.y2=item.y;
      if(tool==='bracket_v')item.x2=item.x;
      st.items.push(item);select(svg,item.id);
      if(tool==='text'||tool==='star'){
        commit(item);tool='select';applyActive();
      } else {
        activeDrag={svg:svg,id:e.pointerId,mode:'draw',start:pt,item:item,original:Object.assign({},item),moved:false};
      }
    }
    if(activeDrag){try{svg.setPointerCapture(e.pointerId);}catch(err){}}
    e.preventDefault();e.stopPropagation();
  },true);
  document.addEventListener('pointermove',function(e){
    var d=activeDrag;if(!d || d.id!==e.pointerId)return;
    var pt=svgCoords(d.svg,e),dist=Math.abs(pt.x-d.start.x)+Math.abs(pt.y-d.start.y);
    if(dist>0.6)d.moved=true;
    d.lastPoint=pt;dragUpdate(d,pt,e.shiftKey);render(d.svg);
    e.preventDefault();e.stopPropagation();
  },true);
  function endDrag(e) {
    var d=activeDrag;if(!d || d.id!==e.pointerId)return;
    activeDrag=null;
    if(!isGraph && e.type==='pointercancel'){
      cancelFigureDrag(d);
      return;
    }
    if(e.type==='pointerup'){
      var pt=svgCoords(d.svg,e);
      if(Math.abs(pt.x-d.start.x)+Math.abs(pt.y-d.start.y)>0.6)d.moved=true;
      if(d.moved)dragUpdate(d,pt,e.shiftKey);
    }
    if(d.mode==='draw'&&!d.moved){
      if(d.item.type==='line'){d.item.x2=d.item.x+80;d.item.y2=d.item.y;}
      if(d.item.type==='bracket_h')d.item.x2=d.item.x+90;
      if(d.item.type==='bracket_v')d.item.y2=d.item.y+90;
    }
    if(d.mode==='draw'||d.moved)commit(d.item);
    render(d.svg);
    if(d.mode==='draw'){tool='select';applyActive();}
    updateInspector(d.svg);
  }
  function cancelFigureDrag(d) {
    if(d && d.mode==='draw'){
      var st=state(d.svg);
      if(st) st.items=st.items.filter(function(a){return a.id!==d.item.id;});
      selectedId='';
    } else if(d) Object.assign(d.item,d.original);
    tool='select';
    applyActive();
  }
  document.addEventListener('pointerup',endDrag,true);
  document.addEventListener('pointercancel',endDrag,true);
  function resnapWhileDragging(e){
    var d=activeDrag;
    if(e.key!=='Shift'||e.repeat||!d||!d.moved||!d.lastPoint||d.item.type!=='line'||d.mode==='move')return;
    dragUpdate(d,d.lastPoint,e.shiftKey);render(d.svg);
  }
  document.addEventListener('keyup',resnapWhileDragging);
  document.addEventListener('keydown',function(e){
    resnapWhileDragging(e);
    if(!opened || !root() || !root().getClientRects().length)return;
    var focused=e.target;
    if(focused&&focused.closest&&focused.closest('input,textarea,select,[contenteditable="true"]'))return;
    if(e.key==='Escape'){
      if(!isGraph && (activeDrag || tool!=='select')){
        var d=activeDrag;
        activeDrag=null;
        cancelFigureDrag(d);
      } else turnOn(false);
      return;
    }
    if ((e.key==='Delete'||e.key==='Backspace') && deleteSelected()) e.preventDefault();
  });
  // Restore the toolbar's edit state after Shiny regenerates the Figure preview.
  var scheduled=false;
  function scheduleSync(){
    if(scheduled)return;scheduled=true;
    window.requestAnimationFrame(function(){
      scheduled=false;
      var p=palette(),svg=overlay();
      if (isGraph && svg) {
        var lease=window.ggplotGuiBrowserPatchPoc, r=root();
        var mod=r && r.closest('.graph-module');
        var graphId=lease && lease.ready ? lease.graphId : '';
        if (owner !== graphId) {
          owner=graphId; opened=false; selectedId=''; tool='select'; activeDrag=null;
        }
        if (mod) {
          var w=Number(mod.getAttribute('data-device-width'));
          var h=Number(mod.getAttribute('data-device-height'));
          if (w>0 && h>0) svg.setAttribute('viewBox','0 0 '+w+' '+h);
        }
        if (!activeDrag) {
          canvasCache.delete(svg);
          if (selectedId && !getItem(state(svg), selectedId)) selectedId='';
          applyActive();
        }
      } else {
        if(p && !p.__figureAnnReady){p.__figureAnnReady=true;applyActive();}
        if(svg && !svg.__figureAnnReady){svg.__figureAnnReady=true;applyActive();}
      }
    });
  }
  var mo=new MutationObserver(function(muts){
    // avoid loops from per-item SVG refresh; watch added nodes for outer Preview shell.
    for(var i=0;i<muts.length;i++){
      var nodes=muts[i].addedNodes;
      for(var j=0;j<nodes.length;j++){
        var n=nodes[j];
        if(n.nodeType===1 && (n.matches(rootSelector+','+layerSelector+',.figure-annotation-palette') ||
          (n.querySelector && n.querySelector(rootSelector+','+layerSelector)))){
            scheduleSync();return;
          }
      }
    }
  });
  mo.observe(document.documentElement,{childList:true,subtree:true});
  if (isGraph) window.addEventListener('graph-annotations-sync', scheduleSync);
  scheduleSync();
  }
  install(false);
  install(true);
})();
