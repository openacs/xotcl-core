ad_library {

    Test xotcl-core documentation generation.

}


aa_register_case -cats {
  api smoke
} -procs {
    "::xo::api proc update_object_doc"
    "::xo::api proc update_nx_docs"
} xo_update_object_doc {

    Test rebuilding object documentation in relevant corner cases.

} {
    namespace eval ::__test_xo {
        nx::Class create AClass {
            :public method "blueprint get info" {} {
                #
                # A method with a cornercase name meant to potentially
                # collide with other "special words" in nsf.
                #
            }
        }
    }

    try {
        ::xo::api update_nx_docs
    } on ok {d} {
        set failed_p false
    } on error {errmsg} {
        set failed_p true
        aa_log "Regenerating the docs reports: $errmsg"
    }

    aa_false "Updating the docs works" $failed_p
}


aa_register_case -cats {api} -procs {xo::d2code xo::d2quote} xo_d2_class_diagram {
    D2 graphs preserve class links, slots, method filters and mixin relationships.
} {
    namespace eval ::__test_d2doc {}
    set directory [ad_mktmpdir]
    set key ""
    try {
        ::xotcl::Class create ::__test_d2doc::Parent -parameter {item_id}
        ::xotcl::Class create ::__test_d2doc::Child -superclass ::__test_d2doc::Parent
        ::xotcl::Class create ::__test_d2doc::Mixin
        ::__test_d2doc::Child instmixin ::__test_d2doc::Mixin
        ::__test_d2doc::Child instproc documented {} {return yes}
        ::__test_d2doc::Child instproc undocumented {} {return no}
        ::__test_d2doc::Child proc factory {} {return yes}
        set key [::xo::api proc_index "" ::__test_d2doc::Child instproc documented]
        nsv_set api_proc_doc $key fixture
        set things {::__test_d2doc::Parent ::__test_d2doc::Child ::__test_d2doc::Mixin}
        set all [::xo::d2code -hide_methods 0 -documented_methods 0 \
                     -current_object ::__test_d2doc::Child $things]
        aa_true "All methods are included when requested" \
            {[string first {documented()} $all] >= 0 && [string first {undocumented()} $all] >= 0}
        aa_true "Classes use compact D2 tables" {[string first {shape: sql-table} $all] >= 0}
        aa_true "Tables use a light body and dark member text" {
            [string first {style.stroke: "#ffffff"} $all] >= 0
            && [string first {B2: "#253247"} $all] >= 0
        }
        aa_true "Class slots are included" {[string first {item_id} $all] >= 0}
        aa_true "Object methods retain their arrow prefix" {[string first "\u2192 factory()" $all] >= 0}
        aa_true "Links preserve D2 selection" {[string first {engine=d2} $all] >= 0}
        aa_true "Inheritance uses an unfilled triangle" {[string first {target-arrowhead.style.filled: false} $all] >= 0}
        aa_true "Mixin relationship is labeled" {[string first {label: instmixin} $all] >= 0}
        aa_true "Current class is highlighted" {[string first {#fff8dc} $all] >= 0}
        set filtered [::xo::d2code -hide_methods 0 $things]
        aa_true "Documentation filter excludes undocumented methods" \
            {[string first {documented()} $filtered] >= 0 && [string first {undocumented()} $filtered] < 0}
        set hidden [::xo::d2code -hide_methods 1 $things]
        aa_true "Hidden methods are omitted" {[string first {documented()} $hidden] < 0}
        ::nx::Class create ::__test_d2doc::NX {
            :property value
            :public method hello {} {return yes}
        }
        set nxsource [::xo::d2code -hide_methods 0 -documented_methods 0 {::__test_d2doc::NX}]
        aa_true "NX methods are included" {[string first {hello()} $nxsource] >= 0}
        if {[util::which d2] ne ""} {
            foreach source [list $all $filtered $hidden $nxsource] {
                set artifact [util::diagram::render -engine d2 -layout elk -cache_dir $directory $source]
                aa_true "Native D2 accepts the generated source" {[string first {<svg} [dict get $artifact svg]] >= 0}
            }
        } else {
            aa_log "Skipping native D2 compilation; executable not installed"
        }
    } finally {
        if {$key ne ""} {nsv_unset -nocomplain api_proc_doc $key}
        foreach object {::__test_d2doc::Child ::__test_d2doc::Parent ::__test_d2doc::Mixin ::__test_d2doc::NX} {
            if {[::nsf::is object $object]} {$object destroy}
        }
        namespace delete ::__test_d2doc
        file delete -force -- $directory
    }
}
