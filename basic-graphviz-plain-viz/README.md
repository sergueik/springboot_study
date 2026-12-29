### Info

__Copilot__ and equivalent __AI__ prone to produce voluminous [Mermaid](https://en.wikipedia.org/wiki/Mermaid_(software)) or [Graphviz](https://graphviz.org/Gallery) [DOT](https://en.wikipedia.org/wiki/DOT_(graph_description_language)) *flowchart-like* markdown that is technically correct but mentally expensive to parse.
This lightweight __DOT__ renderer is for air-gapped and constrained environments
for machine-generated flow descriptions. Confirm by trying the samples from [graphviz gallery](https://graphviz.org/gallery/)

```graphviz

digraph graphviz {
fontname="Helvetica,Arial,sans-serif"
node [fontname="Helvetica,Arial,sans-serif"]
edge [fontname="Helvetica,Arial,sans-serif"]
rankdir="TB"
node [fontsize=10, shape=box, height=0.25]
edge [fontsize=10]
"J1" [label="viz.js
(distribution)", shape=box3d]
"viz2" [label="viz-global.js
(distribution)", shape=box3d]
"J3" [label="viz.js
(application)", shape=box3d]
"P" [label = "page.html"]
"J3" -> "P" [label=" &lt;script&gt; "]
"J" [label="jar", shape=folder]
"J1" -> "J" [arrowhead=none, style=dotted]
"viz2" -> "J" [arrowhead=none]
"J" -> "J3"[ label = "maven" ]
"P" -> "B" [label="file:///..."]
"B" [label="Browser", shape=component]
"A" [label="Ultra Basic
DOT Renderer", shape=invhouse ]
"G" [label="Dot Content", shape=parallelogram]
"G" -> "A" [style=dotted]
"B" -> "A" [label="renders DOT"]
}

```
![Build Flow](screenshots/graphviz-flow.png)

An AI asissted engineer can:

* copy/paste/render Mermaid/DOT-like structures
* instantly reduce cognitive load
* inspect loops, fanout, dead ends
* reason visually

do it even on isolated systems without exposing the subject infomation to official __Graphviz__ [Playground](https://magjac.com/graphviz-visual-editor)

* zero external dependencies
* no web fonts
* no CDN Bootstrap assumptions (bootstrap-free)
* no icons from libraries
* everything relative-path local
* strong “runs from a USB stick or shared folder” nostalgia
* behaves well in Explorer / Finder / Thunar / Dolphin / Nautilus

### Usage

* run local
```sh
start /c/Program\ Files/Google/Chrome/Application/chrome.exe local/page.html
```
or with full path in URI form e.g.
```cmd
"c:\Program Files\Google\Chrome\Application\chrome.exe" file:///c:/developer/sergueik/springboot_study/basic-graphviz-plain-viz/local/page.html
```
![Launch](screenshots/capture-launch.png)
> NOTE:
Double-click index.html from:

  * Windows __Explorer__
  * __Finder__
  * __Thunar__
  * __Dolphin__
  * __Nautilus__

…and it *works*

>NOTE it will be rendere entirely locally

![Render Local](screenshots/capture-local.png)


> NOTE: use zoom buttons to fit the graph to div

* run as static page  on top of __Spring Boot__ or other runtime
```cmd
pushd static
mvn -DskipTests package
java -jar target\example.static_page.jar
```
```sh
mvn -DskipTests spring-boot:run
```
```sh
start /c/Program\ Files/Google/Chrome/Application/chrome.exe http://localhost:7070/application
```
![Render Static](screenshots/capture-static.png)

#### Updating to Latest (Optional)

store files locally. Replace URL with your enterprise artifactory or CDN

```sh
curl -skLO https://cdn.jsdelivr.net/npm/viz.js@2.1.2/viz.js
curl -skLO https://cdn.jsdelivr.net/npm/viz.js@2.1.2/full.render.js
```

### Background


### Unrelated Tool Comparison

The [Viz.js](https://visjs.org/) is a sharply purposed hierarchical acyclic dependency flowchart decision tree graph layout driver
much higher abstraction level than the other canonical library


[D3.js](https://d3js.org/) is a somewhat low-level data driven dom svg canvas manipulation driver offering complete control over layout animation interaction and high flexibility with a steep learning curve tag

`word`  → literal meaning
✌️word ✌️ → sarcastic (opposite) meaning
# Heavyweight IDEs vs Lightweight, Text-Centric Tools

Heavyweight, terse, gesture-driven, obscure Cascading Menu–ToolBar–Dialog–Configuration–Wizard–spoiled IDEs (AutoCAD-style UI), such as:

- Visual Studio (classic and modern pseudo-light VS Code)
- IntelliJ
- Eclipse

are rapidly losing cultural dominance to tools that are more **text-centric, composable, and scriptable**.

---

## Main Challenges of the AutoCAD Approach

Over time, these IDEs became:

- Discoverable (users develop click-around muscle memory)
- Bloated and mentally expensive
- Feature-evolving proprietary project formats
- Praised for mouse-centric workflows

As a result, developers end up wasting cycles on:

- *Where* something lives in the UI
- How to apply trivial command options through IDE’s Tools → Options → Preferences dialog chains
- Instead of *what* the operation actually is

This is **IDE choreography** rather than domain knowledge.

---

### Mouse-Driven Workflows Fail When Tasks Are:

- Repetitive
- To be documented
- To be reproduced
- To be automated
- To engage under CI/CD pipelines

You cannot adequately record actions like “click here, then drag that, then press this button.”

**Anti-Champions:** Visual Studio (classic flavor), IntelliJ, XCode
**Subtle Twist:** 100% DIY = Visual Studio Code

> **Note:** VS Code claims to be not really a “heavy IDE,” but a sophisticated text editor with plugins and a command palette.

Key differences:

- Keyboard-first
- Command-driven (`Ctrl+Shift+P`)
- JSON configuration with no hidden option
- Deeply integrates terminal
- UI treated as **optional sugar**, not mandatory ritual

---

### AutoCAD Analogy

AutoCAD (and similar CAD tools) became infamous for:

- Cryptic gestures
- Icon forests
- Ancient commands mixed with modern UI
- Ultra-steep learning curves

Professionals often discover **command mode inside AutoCAD** as a faster and more reliable workflow.

---

### Still Dangerous

Heavy IDEs are **not dying soon enough to relax**, but are becoming:

- Secondary
- Optional
- Front-ends to CLI tools
- Code browsers more than code drivers

Classic IDEs (IntelliJ, Eclipse, Visual Studio heavy mode) assume:

1. Open one project
2. Load all metadata
3. Index everything
4. Build one universe

In contrast, **text-based / lightweight tools** scale horizontally and allow:

- Side-by-side reasoning
- Mental comparison
- Experimentation
- Branch archaeology
- Fast switching

---

### IDE Features Are Valuable — When Freed from Monoliths

IDE features like pretty-print, auto-indent, and structured editing are valuable — but only when they **don’t imprison the workflow inside a single heavy project universe**.

Nobody seriously wants to go back to:

- Manual indentation
- Raw Notepad editing
- Visually broken code

Code is better understood when **pretty-printed**. This feature is a **core productivity tool**, but one also needs:

- Multiple independent IDE instances
- Ability to open the **same project or even the same file in several instances**
- Syntax highlighting, auto-indent, refactoring help, pretty-print — **without ceremony**

Using the **Windows or macOS clipboard** across IDE instances is often all that’s needed to adapt existing working code into a new context.

---

### VS Code’s Single-Project Limitation

VS Code can run multiple windows, but it **quietly enforces a single-project ownership model** when trying to open the same project twice. Instead of giving two independent instances, it often:

- Redirects the second launch to the already-open window
- Reuses the same workspace state
- Blocks the attempt entirely depending on settings and platform

Learning how to brute-force VS Code behavior changes is **extremely complex**.

> So while VS Code looks lightweight, it still inherits a **core assumption from heavy IDEs**: one project = one authoritative workspace.


####

Spring in general already feels closer to the age of steam engines than modern lightweight machinery: immense utility, formidable complexity, and an alarming number of moving parts.

Spring Batch takes this aesthetic even further — so monumental that one can barely breathe near it, with a design philosophy that feels almost aggressively anti-agile and proudly non-reactive.


one who had always felt there was something distinctly vintage about the Spring Framework.
Google eventually confirmed it by tracing spring technology back to 1493.


Google tracing spring technology back to 1493 merely confirmed the architectural direction.

The idea of storing mechanical energy in a compact spring so a device could be shorter, more controllable, and operable with one hand was genuinely advanced engineering thinking for the time. [Leonardo da Vinci](https://en.wikipedia.org/wiki/Leonardo_da_Vinci) studied spiral and steel springs extensively in the Madrid Codices.

One may imagine that when Leonardo da Vinci was asked to solve the difficult problem of firing a 15th-century pistol with one hand, he thought for a while and finally declared:

*You can use Spring*.


Legend says that when  [Leonardo da Vinci](https://en.wikipedia.org/wiki/Leonardo_da_Vinci) was asked how to fire a 15th-century innovated [MatchLock](https://en.wikipedia.org/wiki/Matchlock) pistol - a decisive improvement over the older [Hand Cannon](https://en.wikipedia.org/wiki/Hand_cannon) - with *one hand* -
, he studied the matter long and hard then allegedly summarizes the solution in one line:

* *"Use Spring"*

Five centuries later, software engineers are still recovering from that architectural decision.
```dot
digraph ci-pipeline {
  rankdir=LR;
  node [shape=none];

  Trigger [label=<
    <svg width="64" height="64" xmlns="http://www.w3.org/2000/svg">
      <rect x="8" y="12" width="48" height="40" fill="#ddd" stroke="#333" stroke-width="2"/>
      <line x1="8" y1="24" x2="56" y2="24" stroke="#333" stroke-width="2"/>
      <line x1="20" y1="6" x2="20" y2="18" stroke="#333" stroke-width="3"/>
      <line x1="44" y1="6" x2="44" y2="18" stroke="#333" stroke-width="3"/>
    </svg>
  >, labelloc=b];

  Approve [label=<
    <svg width="64" height="64" xmlns="http://www.w3.org/2000/svg">
      <circle cx="32" cy="20" r="10" fill="#ddd" stroke="#333" stroke-width="2"/>
      <rect x="18" y="34" width="28" height="18" fill="#ddd" stroke="#333" stroke-width="2"/>
    </svg>
  >, labelloc=b];

  Publish [label=<
    <svg width="64" height="64" xmlns="http://www.w3.org/2000/svg">
      <rect x="10" y="34" width="44" height="18" fill="#ddd" stroke="#333" stroke-width="2"/>
      <line x1="32" y1="10" x2="32" y2="40" stroke="#333" stroke-width="3"/>
      <polygon points="24,20 32,10 40,20" fill="#333"/>
    </svg>
  >, labelloc=b];

  Trigger -> Approve -> Publish;
}
```
leads to
```text
DOT render error:
in label of node Publish
```
the
```dot
digraph ci-pipeline {
  rankdir=LR;
  node [shape=none];

  Publish [image="data:image/svg+xml;base64,PHN2ZyB4bWxucz0iLi4uIiB3aWR0aD0iNjQiIGhlaWdodD0iNjQiPjxyZWN0ICB4PSIxMCIgeT0iMzQiIHdpZHRoPSI0NCIgaGVpZ2h0PSIxOCIgc3R5bGU9ImZpbGw6I2RkZDsiIC8+PC9zdmc+", labelloc=b];

}

```
leads to
```text
DOT render error:
renderer for svg is unavailable
```

the

```dot

digraph test {
  node [shape=none];
  A [image="data:image/svg+xml;base64,PHN2ZyB4bWxucz0iLi4uIiB3aWR0aD0iNjQiIGhlaWdodD0iNjQiPjxyZWN0ICB4PSIxMCIgeT0iMzQiIHdpZHRoPSI0NCIgaGVpZ2h0PSIxOCIgc3R5bGU9ImZpbGw6I2RkZDsiIC8+PC9zdmc+"];
}
```

leads to

```text
DOT render error:
undefined
```
The raw `<svg>...</svg>` inside `label=<...>` is __NOT__ supported

What Graphviz calls HTML-like labels is not real HTML/XML. It supports a small subset like:

  * `<TABLE>`
  * `<TR>`
  * `<TD>`
  * `<BR/>`
  * `<FONT>`
  * `<IMG/>`

…but not arbitrary `<svg>` tag

### Design vs. Publish
```dot
digraph ci-pipeline {
  rankdir=LR;

  // draft mode
  Trigger [shape=box, label="Schedule"];
  // Trigger [shape=none, image="schedule.png", label="schedule", labelloc=b];

  Approve [shape=diamond, label="Review"];
  // Approve [shape=none, image="approval.png", label="Review", labelloc=b];

  Publish [shape=box3d, label="Publish"];
  // Publish [shape=none, image="upload.png", label="Publish", labelloc=b];

  Trigger -> Approve -> Publish;
}

```
design can be viewed via `viz.js`:


![CI Pipeline Design](screenshots/ci-pipeline-design.png)


once design is finished the final version can be produced via `dot.exe` [download](https://graphviz.org/download/):

```cmd
dot.exe -Tpng -o screenshots/ci-pipeline.png  ci-pipeline.dot
```
![CI Pipeline Publish](screenshots/ci-pipeline-publish.png)
> NOTE cannot include `svg` art this way due to missing plugin:
```cmd
dot.exe -Tpng -o ci-pipeline-svg.png  ci-pipeline-svg.dot
```
```text
Warning: No loadimage plugin for "svg:cairo"
```
![CI Pipeline Design](screenshots/ci-pipeline-svg.png)


### Troubleshooting

With initial resolution, the SVG exported with [sharonchoong/svg-exportJS](https://github.com/sharonchoong/svg-exportJS) is clipped, apparently because of some error in calculating the `viewBox` dimensions.


while the original object size is:

```XML
<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" viewBox="0.00 0.00 530.54 216.37" style="width: 150%; height: auto;">
```
one needs to zoom in and magnify to at least 160% before the exported SVG becomes fully visible (every zoom in reduced truncation):

The Browser console log shows:

```text
[ZOOM] after applyZoom scale=1.6000000000000005 cssTransform="scale(1.6)" viewBox="0.00 0.00 530.54 216.37" viewBox=0,0,530.5399780273438,216.3699951171875 rect=306.57,84.00,1908.34x778.27
page.html:255 original: 0.00 0.00 530.54 216.37 normalized: 0 0 531 216
```

 - fully visible

<kbd>
  <img src="screenshots/svg_visible.png" alt="svg exported at 160% zoom -  fully visible">
</kbd>

The exported SVG raw XML header fragment shows:

```xml
<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" viewBox="0 0 530.544921875 292.8571472167969" style="transform: scale(1.6); transform-origin: 0px 0px;" width="530.544921875" height="292.8571472167969" preserveAspectRatio="none">
```


If one zooms back to a `100%`, and exports, the Browser console log:
``` text
 [ZOOM] after applyZoom scale=1 cssTransform="scale(1)" viewBox="0.00 0.00 530.54 216.37" viewBox=0,0,530.5399780273438,216.3699951171875 rect=306.57,84.00,1215.00x495.51
```
NOTE: the SVG is truncated severily

<kbd>
  <img src="screenshots/svg_truncated_100.png" alt="svg exported at 100% zoom">
</kbd>

The exported svg raw XML - note the height change.

```xml
<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" viewBox="0 0 530.544921875 183.0357208251953" style="transform: scale(1); transform-origin: 0px 0px;" width="530.544921875" height="183.0357208251953" preserveAspectRatio="none">
```

If one continues to zoom out and downscaled to 50%, the exported SVG is truncated worse:

<kbd>
  <img src="screenshots/svg_truncated_50.png" alt="svg exported at 50% zoom">
</kbd>

and raw XML is:
```xml
<svg xmlns="http://www.w3.org/2000/svg" xmlns:xlink="http://www.w3.org/1999/xlink" viewBox="0 0 530.544921875 91.51786041259766" style="transform: scale(0.5); transform-origin: 0px 0px;" width="530.544921875" height="91.51786041259766" preserveAspectRatio="none">
```

NOTE: the PNG images are truncated too, but in a different way - e.g. the png counterpart of the 160% scaled SVG (which export appears non not damaged) - is shaven badly.

### Latest
use the github link shown on `https://viz-js.com/`:

```sh
curl -skLo viz.js https://github.com/mdaines/viz-js/releases/download/release-viz-3.32.0/viz-global.js

```
```sh
 head -2 viz.js
```
```text
/*!
Viz.js 3.32.0
```
```sh


curl -skLo viz.js https://github.com/mdaines/viz-js/releases/download/release-viz-3.27.0/viz-global.js
```
```sh
 head -2 viz.js
```
```text/*!
Viz.js 3.27.0
```

### NPM packages as Maven dependencies

```sh
mvn generate-resources
```
> NOTE: `viz.js` and `viz-global.js` are two different JavaScript distribution formats, not merely two differently minified versions of the same file

The differences are substantial:
Notably, the
- Supports browser global, AMD and CommonJS environments.
- Exposes Viz globally.
- Can be loaded using an ordinary script element.
while
- Uses native JavaScript module exports.
- Uses import.meta.url to locate resources relative to the module.
- Requires module-aware loading.

> When I'm playing it and I stop at a certain point...  you're going to think I've forgotten the music.
> But I didn't forget the music.
> There's just no music written for that part.


### Background

__ESM__ (__ECMAScript Modules__) is the official, modern JavaScript standard (import/export),
while
__UMD__ (__Universal Module Definition__) is an older wrapper pattern designed to make a single script work across legacy environments (browsers, Node.js, and AMD loaders)


#### Key Differences


|Feature|UMD|ES/ESM|
|-------|----------------------------------|-----------------------|
|Syntax|Wrapped in an `if/else` factory function checking for `define`, `module.exports`, or `window`|Standard `import` and `export` keywords|
|How to Load in HTML|`<script src="lib.umd.js"></script>` (attaches to global window)|`<script type="module" src="lib.js"></script>`|
|Tree-Shaking|_No_ (evaluated dynamically at runtime)|_Yes_ (statically analyzed, so bundlers drop unused code)|
|Primary Purpose|Backwards-compatible fallback for older browsers, CDNs, and legacy `node.js`|Modern web apps, frameworks, and newer `node.js` projects|

__UMD__ wraps subject code in environment checks so it runs anywhere, often exposing a global variable if no module loader is found:

```javascript
(function (root, factory) {
  if (typeof define === 'function' && define.amd) {
    define([], factory); // AMD (RequireJS)
  } else if (typeof exports === 'object') {
    module.exports = factory(); // CommonJS (Node.js)
  } else {
    root.MyLib = factory(); // Browser global (window.MyLib)
  }
}(this, function () {
  return { hello: () => console.log('Hi') };
}));


```

on the contrary
__ESM__ uses clean, *native* JavaScript syntax without boilerplate wrappers:


Exporting `myLib.js`
```javascript
export const hello = () => console.log('Hi');
```
Importing `app.js`:
```javascript
import { hello } from './myLib.js';
```

### See Also

  * [graphviz Node Shapes](https://graphviz.org/doc/info/shapes.html)
  * [forum discussion](https://qna.habr.com/q/734991)(in Russian)
  * [sharonchoong/svg-exportJS](https://github.com/sharonchoong/svg-exportJS)
  * [gallery](https://graphviz.org/gallery/)
  * [NPM packages as Maven dependencies](https://mvnpm.org/)
---
### Author
[Serguei Kouzmine](kouzmine_serguei@yahoo.com)


Ultra Basic<br/>DOT Renderer