set_param general.maxThreads 12
lassign $argv checkpoint rawReport
set handle [open $rawReport]
set targets {}
while {[gets $handle line] >= 0} {
    set fields [split $line |]
    if {[llength $fields] ni {9 11}} {continue}
    set fanout [string trim [lindex $fields 2]]
    set clocks [string trim [lindex $fields end-1]]
    if {[string is integer -strict $fanout] && $fanout > 4000 && $clocks eq "0"} {
        lappend targets [list [string trim [lindex $fields 1]] $fanout]
    }
}
close $handle
if {[llength $targets] == 0} {error "No non-clock nets found in Vivado report"}
open_checkpoint $checkpoint
set index 0
set protected [list {u_kmh/u_core/core_with_l2/core/backend/inner_ctrlBlock/rob/deqPtrGenModule/robEntries_112_valid_i_12} {u_kmh/u_core/core_with_l2/core/backend/inner_ctrlBlock/rob/deqPtrGenModule/robEntries_116_valid_i_10} {u_kmh/u_core/core_with_l2/core/backend/inner_ctrlBlock/rob/deqPtrGenModule/robEntries_120_valid_i_12} {u_kmh/u_core/core_with_l2/core/backend/inner_ctrlBlock/rob/deqPtrGenModule/robEntries_124_valid_i_13} {u_kmh/u_core/core_with_l2/core/backend/inner_ctrlBlock/rob/deqPtrGenModule/robEntries_80_valid_i_12} {u_kmh/u_core/core_with_l2/core/backend/inner_ctrlBlock/rob/deqPtrGenModule/robEntries_84_valid_i_10} {u_kmh/u_core/core_with_l2/core/backend/inner_ctrlBlock/rob/deqPtrGenModule/robEntries_88_valid_i_12} {u_kmh/u_core/core_with_l2/core/backend/inner_ctrlBlock/rob/deqPtrGenModule/robEntries_92_valid_i_13}]
set ordered {}
foreach target $targets {
    if {[string match {u_board/*/reset_sync/*} [lindex $target 0]]} {
        set ordered [linsert $ordered 0 $target]
    } else {
        lappend ordered $target
    }
}
foreach target $ordered {
    lassign $target name fanout
    set net [get_nets -quiet -hierarchical -filter [format {NAME == "%s"} $name]]
    if {[llength $net] != 1} {error "Expected one net named $name"}
    puts "Inspecting $name"; flush stdout
    set pins [lsort -unique [get_pins -quiet -leaf -of_objects $net -filter {DIRECTION == IN}]]
    if {[llength $pins] != $fanout} {error "Unexpected leaf pin count on $name: [llength $pins] vs $fanout"}
    set drivers [get_pins -quiet -leaf -of_objects $net -filter {DIRECTION == OUT}]
    if {[llength $drivers] != 1} {error "Expected one driver on $name"}
    set protectShell [dict create]
    set restore {}
    if {[string match {u_board/*/reset_sync/*} $name]} {
        set owner [string range $name 0 [string last / $name]]
        set candidates [get_cells -quiet -hierarchical -filter {NAME =~ u_board/* && DONT_TOUCH == 1 && IS_PRIMITIVE == 0}]
        set protectedShellRoots [dict create]
        if {[llength $candidates]} {
            foreach root [get_property NAME $candidates] {dict set protectedShellRoots $root 1}
        }
        foreach pin $pins {
            set root [file dirname $pin]
            while {$root ne "." && $root ne ""} {
                if {[dict exists $protectedShellRoots $root] && [string first "$root/" $owner] != 0} {
                    dict set protectShell $pin 1
                    break
                }
                set root [file dirname $root]
            }
        }
        puts "Shell reset protected leaf loads [dict size $protectShell]"
        if {[dict size $protectShell] > 3998} {
            error "Cannot lower the Shell reset fanout with current protected IP boundaries"
        }
    }
    set movable {}
    set retained {}
    foreach pin $pins {
        set skip [regexp {/(?:LUTCY[0-9]+_INST|LUT[0-9]+_INST|CARRY[0-9]+_INST)/} $pin]
        if {!$skip && [string match {*deqPtrGenModule/*} $pin]} {
            foreach root $protected {
                if {[string first "$root/" $pin] == 0} {set skip 1; break}
            }
        }
        if {!$skip && [string match {*deqPtrGenModule/robEntries_*_valid_i_*/*} $pin]} {
            set skip 1
        }
        if {[dict exists $protectShell $pin]} {set skip 1}
        if {$skip} {
            lappend retained $pin
        } else {
            lappend movable $pin
        }
    }
    set parent [string range $name 0 [string last / $name]]
    set count [llength $movable]
    set branches [expr {int(ceil($count / 3500.0))}]
    if {[llength $retained] + $branches > 4000 || $branches == 0} {
        error "Cannot meet fanout on $name while preserving [llength $retained] macro pins"
    }
    set size [expr {($count + $branches - 1) / $branches}]
    set inputs {}
    for {set offset 0} {$offset < $count} {incr offset $size} {
        set group [lrange $movable $offset [expr {$offset + $size - 1}]]
        set id [format {%sfanout_split_%04d} $parent [incr index]]
        set cell [create_cell -reference LUT1 $id]
        set branch [create_net [format {%s_o} $id]]
        set_property INIT 2'h2 $cell
        set input [get_pins $id/I0]
        lappend inputs $input
        connect_net -net $net -objects $input
        catch {disconnect_net -objects $group}
        if {[catch {connect_net -hierarchical -net $branch -objects $group} reason]} {
            set upstream [dict create]
            foreach pin [get_property NAME [get_pins -quiet -leaf -of_objects $net -filter {DIRECTION == IN}]] {
                dict set upstream $pin 1
            }
            set downstream [dict create]
            set attached [get_pins -quiet -leaf -of_objects $branch -filter {DIRECTION == IN}]
            if {[llength $attached]} {
                foreach pin [get_property NAME $attached] {dict set downstream $pin 1}
            }
            set expected {}
            set detached {}
            foreach pin $group {
                if {[dict exists $upstream $pin]} {
                    lappend retained $pin
                } else {
                    lappend expected $pin
                    if {![dict exists $downstream $pin]} {lappend detached $pin}
                }
            }
            if {[llength $detached]} {
                connect_net -hierarchical -net $branch -objects $detached
            }
            set group $expected
            puts "Protected loads remain on $name"
        }
        connect_net -net $branch -objects [get_pins $id/O]
        set_property DONT_TOUCH true $cell
        set actual [lsort -unique [get_pins -quiet -leaf -of_objects $branch -filter {DIRECTION == IN}]]
        if {$actual ne $group} {error "Branch loads differ on $id"}
    }
    set actual [lsort -unique [get_pins -quiet -leaf -of_objects $net -filter {DIRECTION == IN}]]
    if {$actual ne [lsort -unique [concat $retained $inputs]]} {error "Source loads differ on $name"}
    if {[llength $restore]} {set_property DONT_TOUCH true $restore}
    puts "SPLIT $fanout -> [llength $actual] source loads, maximum branch $size, retained [llength $retained]: $name"
    flush stdout
}
report_high_fanout_nets -fanout_greater_than 4000 -load_types -max_nets 10000 -file split-fanout-final.rpt
set handle [open split-fanout-final.rpt]
set contents [read $handle]
close $handle
foreach line [split $contents "\n"] {
    set fields [split $line |]
    if {[llength $fields] != 9} {continue}
    set fanout [string trim [lindex $fields 2]]
    if {[string is integer -strict $fanout] && $fanout > 4000 && [string trim [lindex $fields 7]] eq "0"} {
        error "Remaining over-limit net: $line"
    }
}
write_checkpoint split-fanout-final.dcp
report_timing_summary -file split-fanout-final-timing.rpt
