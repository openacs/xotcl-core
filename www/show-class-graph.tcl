ad_page_contract {
  Show an XOTcl class or object

  @author Gustaf Neumann
  @cvs-id $Id$
} -query {
  {classes:token,notnull}
  {documented_only:boolean,notnull 1}
  {with_children:boolean,notnull 0}
  {dpi:integer,notnull 96}
  {format:word,notnull png}
  {engine:oneof(dot|d2),notnull dot}
  {hide_methods:boolean,notnull 1}
  {with_instance_relations:boolean,notnull 0}
  {current_object:nohtml,trim ""}
}


# SVG delivery shares the common cache; legacy DOT raster formats remain below.
if {$engine eq "d2" || $format eq "svg"} {
  if {$engine eq "d2" && $format ne "svg"} {
    ad_return_complaint 1 "D2 class graphs support format=svg."
    ad_script_abort
  }
  if {[catch {
    if {$engine eq "d2"} {
      set source [::xo::d2code -with_children $with_children \
                      -with_instance_relations $with_instance_relations \
                      -omit_base_classes 0 -current_object $current_object \
                      -documented_methods $documented_only -hide_methods $hide_methods $classes]
      set artifact [util::diagram::render -engine d2 -layout elk $source]
    } else {
      set source [::xo::dotcode -dpi $dpi -with_children $with_children \
                      -with_instance_relations $with_instance_relations \
                      -current_object $current_object -documented_methods $documented_only \
                      -hide_methods $hide_methods $classes]
      set artifact [util::diagram::render -engine dot $source]
    }
  } message]} {
    ns_log warning "show-class-graph: $engine SVG rendering failed: $message"
    ns_return 500 text/plain "The class diagram could not be rendered."
  } else {
    ns_return 200 image/svg+xml [dict get $artifact svg]
  }
  ad_script_abort
}


set dot_code [::xo::dotcode -dpi $dpi \
                  -with_children $with_children -documented_methods $documented_only \
                  -hide_methods $hide_methods -with_instance_relations $with_instance_relations \
                  -current_object $current_object \
                  $classes]
set dot [::util::which dot]

if {$dot eq ""} {
  ns_return 404 plain/text "dot not found"
  ad_script_abort
}


try {
  set F [ad_opentmpfile dotfile dot]
  puts $F $dot_code
  close $F

  exec $dot -T$format -O $dotfile
  set outfile $dotfile.$format

} on error {errorMsg} {
  catch {close $F}
  ns_log warning "show-class-graph: dot returned $errorMsg"
  ad_return_error "dot error" $errorMsg
} on ok {result} {
  ns_returnfile 200 [ns_guesstype $outfile] $outfile
  file delete -- $outfile
} finally {
  file delete -- $dotfile
}

#
# Local variables:
#    mode: tcl
#    tcl-indent-level: 2
#    indent-tabs-mode: nil
# End:
