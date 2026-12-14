// Using AI assistance
// Add a filter box in the reference page and allows searching using keywords, title
document.addEventListener("DOMContentLoaded", function(){
   var main = document.querySelector("main"); 
   var h1 = main && main.querySelector("h1");
   // Only in the Reference index page
   var isIndex = /\/reference\/((index|index-datasets)\.html)?$/.test(location.pathname);
   if (!h1 || !isIndex) return;
   if (document.getElementById("obj-filter")) return;
   
   // var PER_GROUP = /dataset/i; //Only header topics that coontains 'datasets'
   var MIN_ENTRY = 10; // Header topics with at least 10 entries
   
   var box = document.createElement("input"); 
   box.id = "obj-filter";
   box.type = "search"; 
   box.placeholder = "Filter by name, title, keywords, ...."; 
   box.style.cssText = "width:100%;padding:6px;margin:10px 0 4px";
   var status = document.createElement("div");
   status.style.cssText = "margin:0 0 10px;font-size:0.9em;color:#666";
   var none = document.createElement("p");
   none.style.cssText = "display:none;font-style:italic";
   none.textContent = "No objects match your filter.";
   h1.after(box, status, none);
   // h1.parentNode.insertBefore(box, h1.nextSibling);
   // box.parentNode.insertBefore(status, box.nextSibling);
   //status.parentNode.insertBefore(none, status.nextSibling);
   
   // Helpers ----
   // Ignore plural ending
   function norm(s) {
     return s.toLowerCase().replace(/(\w{3,})s\b/g, "$1");
   }
   // Insert additional keywords
   function topicOf(el) {
     var a = el.querySelector("a[href]");
     return a
    ? a.getAttribute("href")
       .replace(/^.*\//, "")
       .replace(/\.html.*$/, "")
    : "";
   }

// Add optional keywords to the searchable text.
    function textOf(el) {
      var keywords =
      typeof window.OBJ_KEYWORDS !== "undefined"
      ? window.OBJ_KEYWORDS
      : {};
      var kw = keywords[topicOf(el)] || "";
      return el.textContent + " " + kw;
    }

//   function textOf(el){
//      var a = el.querySelector("a[href]");
//      var topic = a ? a.getAttribute("href").replace(/^.*\//, "").replace(/\.html.*$/, "") : "";
//   }
  
//   function textOf(el){
//     var kw = (typeof window.OBJ_KEYWORDS !== "undefined" ? window.OBJ_KEYWORDS: {})[topicOf(el)] || "";
//     return el.textContent + " " + kw;
//   }
   
   var groups = []; 
   var curHead = null;
   main.querySelectorAll("h1, h2, h3, dl, table").forEach(function (el){
      if (/^H[1-3]$/.test(el.tagName)) {curHead = el; return; }
      
      var entries = [];
      if (el.tagName === "DL"){
         var cur = null;
         Array.prototype.forEach.call(el.children, function (c) {
            if (c.tagName === "DT") {
              if (!cur || cur.hasDd) {cur = { els: [], hasDd: false}; entries.push(cur);}
              cur.els.push(c);
            } else if (c.tagName === "DD") {
              if (!cur) {cur = {els: [], hasDd: false}; entries.push(cur);}
              cur.els.push(c); 
              cur.hasDd = true;
            }
            //if (c.tagName === "DT") {
            // if (!cur || curHead) {cur = {els: [], hasDd: false}; entries.push(cur); }
            //   cur.els.push(c);
            // } else if (c.tagName === "DD") {
            //   if (!cur) {cur = { els: [], hasDd: false }; entries.push(cur); }
            //   cur.els.push(c); cur.hasDd = true;
            // }
         });
      } else {
         el.querySelectorAll("tbody tr").forEach(function (tr) {
            entries.push({ els: [tr], hasDd: true });
         });
      }
      
      if (!entries.length) return;
      
      entries.forEach(function (e) {
         e.text = norm(e.els.map(textOf).join(" "));
      });
      // elements hidden together with empty group
      var heads = []; 
      if (curHead) {
         heads.push(curHead); 
         var s = curHead.nextElementSibling; 
         while (s && s !== el && !s.contains(el)) { heads.push(s); s = s.nextElementSibling;}
      }
      groups.push({
         list: el, 
         entries: entries, 
         heads: heads,
         headEl: curHead,
         headText: curHead ? norm(curHead.textContent) : "" 
      });
   });
   
   var groupBoxes = [];
   
   function apply(except) {
      var terms = norm(box.value).split(/\s+/).filter(Boolean);
      var shown = 0, total = 0;
      
      groups.forEach(function (G) {
         var visible = 0; 
         G.entries.forEach(function (e) {
            total++;
            var hay = e.text + " " + G.headText; 
            var hit = terms.every(function (t) {return hay.indexOf(t) !== -1; });
            e.els.forEach(function (el) {el.style.display = hit ? "": "none"; });
            if (hit) {visible++; shown++;}
            });
         var keep = visible > 0; 
         G.list.style.display = keep ? "": "none";
         G.heads.forEach(function(h) {h.style.display = keep ? "" : "none"}); 
      });
      
      groupBoxes.forEach(function (g){
         if( g.input !== except) {g.input.value = ""; g.note.style.display = "none";}
      });
      none.style.display = shown === 0 ? "" : "none";
      status.textContent = terms.length ? shown + " of " + total + " objects": "";
    }
      
   box.addEventListener("input", function () {apply(); });
   
   groups.forEach(function (G){
      // if (!G.headEl || !PER_GROUP.test(G.headText)) return; // 
      if (!G.headEl || G.entries.length <= MIN_ENTRY) return; 
      
      var input = document.createElement("input");
      input.type = "search"; 
      input.placeholder = "Search in " + G.headEl.textContent.trim() + "..."; 
      input.style.cssText = "width:100%;padding:6px;margin:8px 0";
      var note = document.createElement("p");
      note.style.cssText = "display:none;font-style:italic";
      note.textContent = "Nothing matches in this group.";
      
      G.list.before(input, note);
      // G.list.parentNode.insertBefore(input, G.list);
      // G.list.parentNode.insertBefore(note, G.list);
      
      input.addEventListener("input", function(){
         box.value = "";
         apply(input); 
         var terms = norm(input.value).split(/\s+/).filter(Boolean);
         var visible = 0;
         G.entries.forEach(function (e){
            var hit = terms.every(function (t) {return e.text.indexOf(t) !== -1;});
            e.els.forEach(function (el) {el.style.display = hit ? "": "none"; });
            if (hit) visible++;
         });
         note.style.display = terms.length && !visible ? "": "none";
      });
      groupBoxes.push({input: input, note: note});
   });
  
  // Rename default summary button from 'Hide/Code' into 'Hide Code/Show Code'
  document.querySelectorAll("details.chunk-details").forEach(function (details) {
    const button = details.querySelector(":scope > summary");

    if (!button) return;

    function updateLabel() {
      button.textContent = details.open ? "Hide Code" : "Show Code";
    }

    updateLabel();
    details.addEventListener("toggle", updateLabel);
  });
});
