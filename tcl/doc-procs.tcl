xo::library doc {
    Generic doc procs

    @creation-date 2015-04-30
    @author Gustaf Neumann
    @cvs-id $Id$
}

namespace eval ::xo {

    ad_proc -private dotquote {e} {
      Wrap a value in double quotes for DOT output.
      @param e Value to quote.
    } {
        return \"$e\"
    }

    ad_proc -private dotquotel {l} {
      Wrap each list element in double quotes for DOT output.
      @param l List of elements to quote.
      @return List of quoted elements.
    } {
        set result [list]
        foreach e $l { lappend result \"$e\" }
        return $result
    }

    ad_proc -private dot_append_method {{-documented_methods 1} e methods_ref kind} {
    } {
        upvar $methods_ref methods
        set infokind $kind
        if {$kind eq "instproc"} {append infokind s}
        ::xo::api scope_from_object_reference scope e
        if {$kind eq "proc"} {set prefix "&rarr; "} {set prefix ""}
        foreach methodName [apidoc::get_object_property $e $kind] {
            if {$documented_methods} {
                set proc_index [::xo::api proc_index $scope $e $kind $methodName]
                #:msg "check $methodName => [nsv_exists api_proc_doc $proc_index]"
                if {[nsv_exists api_proc_doc $proc_index]} {
                    lappend methods $prefix$methodName
                }
            } else {
                lappend methods $prefix$methodName
            }
        }
    }

    ad_proc -private dotclass {{-is_focus 0} {-hide_methods 1} {-documented_methods 1} e} {
        Render a class as a linked DOT table with name, slots and methods.
        HTML-like labels avoid Graphviz record-shape failures on labeled
        mixin edges between nodes on the same rank.

        @param is_focus Highlight the current class.
        @param hide_methods Omit the methods compartment contents.
        @param documented_methods Include only documented methods.
        @param e Class to render.
        @return DOT node definition.
    } {
        set table_style {COLOR="black" BORDER="1"}
        if {$is_focus} {
            set table_style {COLOR="bisque4" BGCOLOR="beige" BORDER="2"}
        }
        set url [export_vars -base show-object {{object $e}}]
        set definition "[dotquote $e] \[shape=plain,URL=\"$url\",label=<"
        append definition "<TABLE CELLBORDER=\"0\" CELLSPACING=\"0\" CELLPADDING=\"3\" $table_style>"
        append definition "<TR><TD>[ns_quotehtml $e]</TD></TR><HR/>"
        set slots ""
        foreach slot [$e info slots] {
            set name ""
            catch {set name [$slot name]}
            if {$name ne ""} {
                append slots "[ns_quotehtml $name]<BR ALIGN=\"LEFT\"/>"
            }
        }
        if {$slots eq ""} {
            set slots " "
        }
        append definition "<TR><TD ALIGN=\"LEFT\">$slots</TD></TR><HR/>"
        ::xo::api scope_from_object_reference scope e
        set methods [list]
        if {!$hide_methods} {
            dot_append_method -documented_methods $documented_methods $e methods proc
            dot_append_method -documented_methods $documented_methods $e methods instproc
            dot_append_method -documented_methods $documented_methods $e methods instforward
        }
        set method_lines ""
        foreach method [lsort $methods] {
            if {[string match {&rarr; *} $method]} {
                set method "\u2192 [string range $method 7 end]"
            }
            append method_lines "[ns_quotehtml $method]<BR ALIGN=\"LEFT\"/>"
        }
        if {$method_lines eq ""} {
            set method_lines " "
        }
        append definition "<TR><TD ALIGN=\"LEFT\">$method_lines</TD></TR></TABLE>>\];\n"
        return $definition
    }

    ad_proc -private dotobject {e} {
    } {
        set url [export_vars -base show-object {{object $e}}]
        set definition "[dotquote $e] \[URL=\"$url\"\];\n";
    }

    ad_proc -private dotcode {
        {-with_children 0}
        {-with_instance_relations 0}
        {-omit_base_classes 1}
        {-documented_methods 1}
        {-hide_methods 1}
        {-current_object ""}
        {-dpi 96}
        things
    } {
    } {
        set classes {}
        set objects {}
        set iclasses {}
        set mclasses {}

        foreach e $things {
            if {![::nsf::is object $e]
                || ($omit_base_classes && [::nsf::is baseclass $e])
            } continue
            lappend [expr {[::nsf::is class $e] ? "classes" : "objects"}] $e
        }
        set instances ""
        if {$with_instance_relations} {
            foreach e $things {
                if {![::nsf::is object $e]
                    || ($omit_base_classes && [::nsf::is baseclass $e])
                } continue
                set c [$e info class]
                if {$omit_base_classes && [::nsf::is baseclass $c]} continue
                if {$c ni $things} {lappend iclasses $c}
                append instances "[dotquote $e]->[dotquote $c];\n"
            }
        }
        set superclasses ""
        set drawn ""
        foreach e $classes {
            if {![::nsf::is object $e]} continue
            set reduced_sc [list]
            foreach sc [::apidoc::get_object_property $e superclass] {
                if {$omit_base_classes && [::nsf::is baseclass $sc]} continue
                lappend reduced_sc $sc
            }
            if {$reduced_sc eq {}} {
                continue
            }
            foreach sc $reduced_sc {
                #
                # Draw always the superclass of the object of
                # interest, which might in the case of multiple
                # inheritance not in the "things" variable.  This
                # might leave out the superclass of the superclass.
                #
                if {$sc in $things || $sc ne "::nx::Object"} {
                    if {![dict exists $drawn $e-$sc]} {
                        append superclasses "[dotquote $e]->[dotquotel $sc];\n"
                        dict set drawn $e-$sc 1
                    }
                }
            }
        }
        set children ""
        set mixins ""
        foreach e $things {
            if {![::nsf::is object $e] || ($omit_base_classes && [::nsf::is baseclass $e])} continue
            if {$with_children} {
                foreach c [$e info children] {
                    if {$c ni $things} continue
                    append children "[dotquote $c]->[dotquote $e];\n"
                }
            }
            set m [apidoc::get_object_property $e mixin]
            #puts "-- $e mixin $m"
            if {$m eq ""} continue
            foreach mixin $m {
                if {$mixin ni $things} {lappend mclasses $m}
                append mixins "[dotquote $e]->[dotquotel $mixin];\n"
            }
        }
        set tclasses ""
        set instmixins ""
        foreach e $classes {
            set m [apidoc::get_object_property $e instmixin]
            #puts "-- $e instmixin $m"
            if {$m eq ""} continue
            #foreach mixin $m {
            #  append tclasses [dotclass -documented_methods $documented_methods $mixin]
            #}

            foreach mixin $m {
                if {$mixin ni $things} {lappend mclasses $mixin}
                append instmixins "[dotquote $e]->[dotquotel $mixin];\n"
            }
        }

        foreach e $classes {
            append tclasses [dotclass \
                                 -is_focus [expr {$e eq $current_object}] \
                                 -hide_methods $hide_methods \
                                 -documented_methods $documented_methods \
                                 $e]
        }
        set tobjects {}
        foreach e $objects {
            append tobjects [dotobject $e]
        }
        set tmclasses {}
        foreach e $mclasses {
            append tmclasses [dotobject $e]
        }
        set ticlasses {}
        foreach e $iclasses {
            append ticlasses [dotobject $e]
        }

        #label = \".\\n.\\nObject relations of [self]\"
        #edge \[dir=back, constraint=0\] \"::Decorate_Action\" -> \"::Action\";
        set objects  [join [dotquotel $objects] {; }]
        #set classes  [join [dotquotel $classes] {; }]
        set imcolor hotpink4

        set font "fontname = \"Helvetica\",fontsize = 8,"
        #set font "fontname = \"Bitstream Vera Sans\",fontsize = 8,"
        # rankdir = BT; labeldistance = 20;
        return "digraph {
   dpi = $dpi;
   rankdir = BT;
   node \[$font shape=box\]; $tclasses
   edge \[arrowhead=empty\]; $superclasses
   node \[fontcolor=$imcolor, color=$imcolor, style=filled, fillcolor=bisque\]; $tmclasses
   node \[fontcolor=blue, color=blue, style=filled, fillcolor=darkslategray2\]; $ticlasses
   node \[color=Green,shape=ellipse,fontcolor=Blue, style=filled, fillcolor=darkseagreen1\]; $tobjects
   edge \[color=Blue,style=dotted,arrowhead=normal,label=\"instance of\",fontsize=10\]; $instances
   edge \[color=pink,arrowhead=diamond, style=dotted\]; $children
   edge \[label=instmixin,fontsize=10,color=$imcolor,fontcolor=$imcolor,arrowhead=none,arrowtail=vee,style=dashed,dir=back,constraint=0\]; $instmixins
   edge \[label=mixin,fontsize=10,color=$imcolor,fontcolor=$imcolor,arrowhead=none,arrowtail=vee,style=dashed,dir=back,constraint=0\]; $mixins

}"
    }

    ad_proc -private d2quote {value} {
        Quote a literal D2 identifier or label, including namespace separators.
    } {
        return \"[string map {\\ \\\\ \" \\\" \n \\n \r \\r \t \\t} $value]\"
    }

    ad_proc -private d2code {
        {-with_children 0}
        {-with_instance_relations 0}
        {-omit_base_classes 1}
        {-documented_methods 1}
        {-hide_methods 1}
        {-current_object ""}
        things
    } {
        Generate D2 for the same object relationships and method filters as
        dotcode. Synthetic node identifiers keep Tcl names out of D2 paths.
        Class links retain engine=d2. The table shape uses less row padding than
        the class shape; method names retain parentheses. Empty row types avoid
        inventing static types for Tcl attributes and methods.
    } {
        set selected {}
        set nodes {}
        set edges {}
        foreach e [lsort -unique $things] {
            if {![::nsf::is object $e] || ($omit_base_classes && [::nsf::is baseclass $e])} {continue}
            lappend selected $e
            dict set nodes $e 1
        }
        foreach e $selected {
            if {[::nsf::is class $e]} {
                foreach sc [::apidoc::get_object_property $e superclass] {
                    if {$omit_base_classes && [::nsf::is baseclass $sc]} {continue}
                    if {$sc in $selected || $sc ne "::nx::Object"} {
                        dict set nodes $sc 1
                        dict set edges [list inheritance $e $sc] 1
                    }
                }
                foreach mixin [::apidoc::get_object_property $e instmixin] {
                    dict set nodes $mixin 1
                    dict set edges [list instmixin $mixin $e] 1
                }
            }
            foreach mixin [::apidoc::get_object_property $e mixin] {
                dict set nodes $mixin 1
                dict set edges [list mixin $mixin $e] 1
            }
            if {$with_children} {
                foreach child [$e info children] {
                    if {$child in $selected} {dict set edges [list child $child $e] 1}
                }
            }
            if {$with_instance_relations} {
                set class [$e info class]
                if {!$omit_base_classes || ![::nsf::is baseclass $class]} {
                    dict set nodes $class 1
                    dict set edges [list instance $e $class] 1
                }
            }
        }
        set ids {}
        # Table member text is theme-controlled, not style.font-color.
        set result "direction: up\nvars: \{d2-config: \{theme-overrides: \{B2: \"#253247\"\}\}\}\n"
        foreach e [lsort [dict keys $nodes]] {
            set id n[dict size $ids]
            dict set ids $e $id
            set url [export_vars -base show-object {{object $e} {engine d2}}]
            append result "$id: [d2quote $e] \{\n  link: [d2quote $url]\n  style.font-size: 12\n"
            if {[::nsf::is class $e]} {
                # D2 table shapes use fill for the header/border and stroke
                # for the body background. Keep both text regions readable.
                append result "  shape: sql-table\n  style.fill: \"#e8edf2\"\n  style.stroke: \"#ffffff\"\n  style.font-color: \"#20252b\"\n"
                if {$e in $selected} {
                    foreach slot [$e info slots] {
                        set name ""
                        catch {set name [$slot name]}
                        if {$name ne ""} {append result "  [d2quote $name]: \"\"\n"}
                    }
                    if {!$hide_methods} {
                        set methods {}
                        dot_append_method -documented_methods $documented_methods $e methods proc
                        dot_append_method -documented_methods $documented_methods $e methods instproc
                        dot_append_method -documented_methods $documented_methods $e methods instforward
                        foreach method [lsort -unique $methods] {
                            if {[string match {&rarr; *} $method]} {
                                set method "\u2192 [string range $method 7 end]"
                            }
                            append result "  [d2quote ${method}()]: \"\"\n"
                        }
                    }
                }
            } else {
                append result "  shape: oval\n"
            }
            if {$e eq $current_object} {
                append result "  style.fill: \"#fff8dc\"\n  style.stroke: \"#fffef9\"\n  style.font-color: \"#4a3d2c\"\n  style.stroke-width: 2\n"
            }
            append result "\}\n"
        }
        foreach edge [dict keys $edges] {
            lassign $edge kind from to
            append result "[dict get $ids $from] -> [dict get $ids $to]: \{\n"
            switch -- $kind {
                inheritance {
                    append result "  target-arrowhead.shape: triangle\n  target-arrowhead.style.filled: false\n"
                }
                instmixin - mixin {
                    append result "  label: $kind\n  style.stroke: \"#8b2252\"\n  style.stroke-dash: 5\n  target-arrowhead.shape: arrow\n"
                }
                child {
                    append result "  style.stroke: pink\n  style.stroke-dash: 3\n  target-arrowhead.shape: diamond\n"
                }
                instance {
                    append result "  label: \"instance of\"\n  style.stroke: blue\n  style.stroke-dash: 3\n"
                }
            }
            append result "\}\n"
        }
        return $result
    }

}

::xo::library source_dependent
#
# Local variables:
#    mode: tcl
#    tcl-indent-level: 4
#    indent-tabs-mode: nil
# End:
