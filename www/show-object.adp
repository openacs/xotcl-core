<master>
<property name="doc(title)">@title;literal@</property>
<property name="context">@context;literal@</property>
<property name="head">
<style>
pre.code {
        font-size: 80%;
        font-family: courier, monospace;
        padding-right: 10px;
        padding-left: 10px;
        padding-bottom: 10px;
        padding-top: 10px;
        border: #cccccc 1px solid;
        background-color: #eeeeee;
        margin-bottom: 15px;
}
pre em {
        font-family: cursive;
        color: #888888;
}
pre tt {
        font-family: helvetica;
        font-weight: 900;
}
pre it {
        font-style: italic;
        color: green;
}
/* Keep class labels readable instead of scaling a tall diagram to fit. */
div.inner.xotcl-d2 {
        max-width: 100%;
        overflow-x: auto;
}
div.inner.xotcl-d2 > svg {
        display: block;
        max-width: none;
        margin: 0 auto;
}
.xotcl-object-controls {
        display: flex;
        flex-wrap: wrap;
        align-items: flex-end;
        justify-content: space-between;
        gap: 1em;
        font-size: 70%;
}
.xotcl-engine-control {
        margin-left: auto;
}
.xotcl-object-layout {
        display: grid;
        grid-template-columns: minmax(0, 1fr) minmax(0, 1fr);
        gap: 2em;
        align-items: start;
}
.xotcl-object-text, .xotcl-object-diagram {
        min-width: 0;
        overflow-wrap: anywhere;
}
.xotcl-object-text pre {
        overflow-x: auto;
}
.xotcl-object-diagram {
        overflow-x: auto;
}
.xotcl-object-diagram > img {
        max-width: 100%;
        height: auto;
}
@media (max-width: 991px) {
        .xotcl-object-layout {
                grid-template-columns: minmax(0, 1fr);
        }
}
/* Keep site link decorations out of the SVG's own text palette. */
div.inner.xotcl-d2 svg a:link, div.inner.xotcl-d2 svg a:visited {
        text-decoration: none;
}
dd {margin-left: 2em;}
</style>
</property>

<div class="xotcl-object-controls">
<div>
@dimensional_slider;noquote@
</div>
<if @engine_slider@ not nil>
<div class="xotcl-engine-control">
@engine_slider;noquote@
</div>
</if>
</div>
<hr>

<if @class_hierarchy@ not nil>
<div class="xotcl-object-layout">
<div class="xotcl-object-text">
@output;literal@
</div>
<div class="xotcl-object-diagram">
<if @diagram_error@ not nil>
<p>@diagram_error@</p>
</if>
<else>
<if @svg@ not nil>
@svg;literal@
</if>
<else>
<img src='@class_graph_url@' alt="Class diagram">
</else>
<if @engine@ eq "d2">
<p class="xotcl-diagram-link"><small><a href="@class_graph_url@">Full-size D2 diagram</a></small></p>
</if>
</else>
</div>
</div>
</if>
<else>
@output;literal@
</else>

<hr>
<div style='font-size: 70%'>
@dimensional_slider;noquote@
</div>
