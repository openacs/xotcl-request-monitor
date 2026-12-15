ad_page_contract {
    Displays last n lines of long-calls log

    @author Gustaf Neumann

    @cvs-id $Id$
} -query {
    {lines:naturalnum,notnull 20}
    {readsize:naturalnum,notnull 100000}
    {pool:word,multiple ""}
    {by_starttime:boolean,notnull 0}
    {order:word ""}
} -properties {
    title:onevalue
    context:onevalue
}

proc ::xo::userid_link {uid} {
    if {![string is integer -strict $uid]} {
        set userinfo 0
    } else {
        set user_info [xo::request_monitor_user_info $uid]
        set user_url [dict get $user_info url]
        set userinfo "<a href='[ns_quotehtml $user_url]'>$uid</a>"
    }
    return $userinfo
}
proc ::xo::regsub_eval {re string cmd {prefix ""}} {
    set map { \" \\\" \[ \\[ \] \\] \$ \\$ \\ \\\\}
    return [uplevel [list subst [regsub -all -- $re [string map $map $string] "\[$cmd\]"]]]
}
proc ::xo::subst_user_link {prefix uid} {
    return $prefix[::xo::userid_link $uid]
}

nsf::proc ::xo::colorize_slow_calls {-fast:required -warning:required -danger:required value} {
    if {$value > $danger} {
        return "danger bg-danger bg-opacity-10 w3-pale-red w3-opacity-min"
    } elseif {$value > $warning} {
        return "warning bg-warning bg-opacity-10 w3-pale-yellow w3-opacity-min"
    } elseif {$value > $fast} {
        return "info bg-info bg-opacity-10 w3-pale-blue w3-opacity-min"
    } else {
        return "success bg-success bg-opacity-10 w3-pale-green w3-opacity-min"
    }
}

# Parse a private long-calls record or a native nslog record for the
# Long Calls page. Return an empty list for an incomplete or invalid record.
proc ::xo::request_monitor_slow_log_record {line native timingIndex} {
    if {!$native} {
        if {[catch {lassign $line wday mon day hours tz year dash url time uid ip contentType pool}]
            || $dash ne "--"
            || [catch {clock scan "$year $mon $day $hours $tz" -format "%Y %b %d %H:%M:%S %z"} end]} {
            return {}
        }
        if {![string is double -strict $time]} {
            if {[catch {dict get $time queuetime} queue]
                || [catch {dict get $time filtertime} filter]
                || [catch {dict get $time runtime} run]} {
                return {}
            }
            foreach value [list $queue $filter $run] {
                if {![string is double -strict $value]} {return {}}
            }
        }
        return [list $url $time $uid $ip $pool $end]
    }

    if {![regexp {^(\S+) (\S+) ("[^"]*"|\S+) \[([^\]]+)\] "((?:[^"\\]|\\.)*)" [0-9]{3} [0-9]+(?: (.*))?$} \
              $line . ip identifier uid stamp request tail] || $request eq ""} {
        return {}
    }
    if {[string is wideinteger -strict $stamp]} {
        set end $stamp
    } elseif {[catch {clock scan $stamp -format "%d/%b/%Y:%H:%M:%S %z"} end]} {
        return {}
    }
    set pool unknown
    if {[regexp {^-conn:[^:]+:([^:]*):[0-9]+:[0-9]+-$} $identifier . name]} {
        set pool [expr {$name eq "default" ? "" : $name}]
    }
    set url $request
    regexp {^\S+ (.+) HTTP/[0-9.]+$} $request . url
    set query [string first ? $url]
    if {$query >= 0 && [string length $url] - $query > 80} {
        set url [string range $url 0 [expr {$query + 78}]]...
    }

    set time ""
    if {$timingIndex >= 0} {
        # The timing field follows any combined-log and elapsed-time fields.
        # Extra headers can follow it and may themselves contain numbers.
        set fields [regexp -all -inline {"(?:[^"\\]|\\.)*"|[^[:space:]"]+} $tail]
        set partial [lindex $fields $timingIndex]
        if {[regexp {^"([0-9]+(?:\.[0-9]+)?) [0-9]+(?:\.[0-9]+)? ([0-9]+(?:\.[0-9]+)?) ([0-9]+(?:\.[0-9]+)?) ([0-9]+(?:\.[0-9]+)?)"$} \
                  $partial . start queue filter run]} {
            set time [dict create start $start queuetime $queue filtertime $filter runtime $run]
        }
    }
    return [list $url $time $uid $ip $pool $end]
}

# Read complete records from the current log and recent NaviServer rotations.
# Use a shared byte budget across the files, newest first.
proc ::xo::request_monitor_recent_slow_calls {path lines readsize native timingIndex rollfmt} {
    set candidates {}
    if {$native} {
        set prefix [file tail $path].
        foreach file [glob -nocomplain -types f -directory [file dirname $path] *] {
            set name [file tail $file]
            if {[string first $prefix $name] != 0} {continue}
            set suffix [string range $name [string length $prefix] end]
            if {[regexp {^[0-9]+$} $suffix]} {
                # NaviServer's numbered rotations use zero-padded suffixes.
                scan $suffix %d number
                if {[catch {file mtime $file} modified]} {continue}
                lappend candidates [list $modified [expr {-$number}] $file]
            } elseif {$rollfmt ne "" && ![catch {clock scan $suffix -format $rollfmt} date]} {
                if {[catch {file mtime $file} modified]} {continue}
                lappend candidates [list $modified $date $file]
            }
        }
        set candidates [lsort -integer -decreasing -index 0 \
                            [lsort -integer -decreasing -index 1 $candidates]]
    }
    set remaining 16777216
    set chunkSize [expr {max(4096, min($readsize, 2097152))}]
    set records {}
    foreach file [linsert [lmap candidate $candidates {lindex $candidate 2}] 0 $path] {
        if {[llength $records] >= $lines || $remaining <= 0} {break}
        if {[catch {open $file rb} channel]} {continue}
        try {
            seek $channel 0 end
            set offset [tell $channel]
            set leading ""
            while {$offset > 0 && $remaining > 0 && [llength $records] < $lines} {
                set length [expr {min($chunkSize, $offset, $remaining)}]
                incr offset -$length
                seek $channel $offset start
                set data [read $channel $length]
                incr remaining -$length
                if {[string length $data] != $length} {break}

                # Carry a record split at the start of this block into the
                # next block. Drop the trailing fragment at the live EOF.
                set parts [split $data$leading \n]
                if {[llength $parts] == 1} {continue}
                set leading [lindex $parts 0]\n
                foreach line [lreverse [lrange $parts [expr {$offset > 0}] end-1]] {
                    set record [::xo::request_monitor_slow_log_record \
                                    [encoding convertfrom utf-8 $line] $native $timingIndex]
                    if {$record ne ""} {
                        lappend records $record
                        if {[llength $records] >= $lines} {break}
                    }
                }
            }
        } on error {} {
            continue
        } finally {
            close $channel
        }
    }
    return $records
}

set section ns/server/[ns_info server]/module/nslog
set slowLog [ns_config $section slowlogfile ""]
set native [expr {$slowLog ne ""}]
foreach {count size} {2000 500000 5000 1000000 10000 2000000} {
    set readsize_$count [expr {$native ? "" : "&amp;readsize=$size"}]
}
set timingIndex -1
set rollfmt ""
if {$native} {
    set long_calls_file [file join [ns_server logdir] $slowLog]
    set rollfmt [ns_config $section rollfmt ""]
    if {[ns_config -bool $section logpartialtimes false]} {
        set timingIndex [expr {([ns_config -bool $section logcombined true] ? 2 : 0)
                              + ([ns_config -bool $section logreqtime false] ? 1 : 0)}]
    }
} else {
    set long_calls_file [file dirname [ns_info log]]/long-calls.log
}
set records [::xo::request_monitor_recent_slow_calls $long_calls_file $lines $readsize \
                 $native $timingIndex $rollfmt]

set foundPoolsDict ""
foreach record $records {
    dict set foundPoolsDict [lindex $record 4] 1
}
#
# Remember pool settings for the number-of-lines filter
#
set filterQuery &[export_vars {pool:multiple lines by_starttime}]
#ns_log notice "filterQuery = '$filterQuery'"

set toggle_request_start [expr {!$by_starttime}]
set toggle_request_start_url [export_vars -base long-calls {pool:multiple lines {by_starttime $toggle_request_start}}]
set toggle_request_time_title [expr {$by_starttime ? "Click to order by endtime" : "Click to order by starttime"}]
set base_sort_url [export_vars -base long-calls {pool:multiple lines}]

#
# Map in the found pools empty to "default"
#
set foundPools [lmap p [lsort [dict keys $foundPoolsDict]] {
    expr {$p eq "" ? "default" : $p}
}]

#
# In case, no "pool" filter value was provided, show all found pools.
#
if {$pool eq ""} {
    set pool $foundPools
    set filterQuery ""
}
set inputPools $pool

#
# Create a multirow to let templating make some work
#
template::multirow create  poolcheckboxes name checked
foreach name $foundPools {
    template::multirow append poolcheckboxes $name [expr {$name in $inputPools ? "checked" : ""}]
}

#
# Provide the reverse mapping for "default" to "" avoid doing the test
# in the loop.
#
set pools  [lmap p $inputPools {expr {$p eq "default" ? "" : $p}}]
set now [clock seconds]

template::head::add_style -style {
    .daydiff {
        font-size: 6pt;
        vertical-align: super;
    }
}

set rows ""
foreach record $records {
    lassign $record url durations uid ip pool logged_end
    if {$pool ni $pools} {
        continue
    }
    set userinfo [::xo::userid_link $uid]
    set iplink [subst {<a href="[export_vars -base ip-info {ip}]">[ns_quotehtml $ip]</a>}]
    set timestamp_end $logged_end
    lassign {"" "" "" ""} queuetime filtertime runtime totaltime
    array set color {queuetime "" filtertime "" runtime "" totaltime ""}
    if {[llength $durations] > 1} {
        set queuetime  [dict get $durations queuetime]
        set filtertime [dict get $durations filtertime]
        set runtime    [dict get $durations runtime]
        set totaltime  [format %.6f [expr {$queuetime + $filtertime + $runtime}]]
        if {[dict exists $durations start]} {
            set timestamp_start [ns_time format [dict get $durations start]]
            if {!$native} {
                set timestamp_end [expr {$timestamp_start + $totaltime}]
            }
        } else {
            set timestamp_start [expr {$timestamp_end - $totaltime}]
        }

        set color(queuetime)  [::xo::colorize_slow_calls -fast 0.001 -warning 0.50 -danger 1.00 $queuetime]
        set color(filtertime) [::xo::colorize_slow_calls -fast 0.010 -warning 1.00 -danger 2.00 $filtertime]
        set color(runtime)    [::xo::colorize_slow_calls -fast 0.010 -warning 5.00 -danger 10.00 $runtime]
    } elseif {$durations ne ""} {
        set totaltime $durations
        set timestamp_start [expr {$timestamp_end - $totaltime}]
    } else {
        set timestamp_start ""
    }
    if {$totaltime ne ""} {
        set color(totaltime) [::xo::colorize_slow_calls -fast 0.010 -warning 5.00 -danger 10.00 $totaltime]
    }
    set end_secs [ns_time seconds $timestamp_end]
    set end [clock format $end_secs -format "%H:%M:%S"]
    if {!$native} {
        append end .[format %06d [ns_time microseconds $timestamp_end]]
    }
    set request_time_title [clock format $end_secs -format "%Y %b %d\n%H:%M:%S"]
    if {$timestamp_start ne ""} {
        set start_secs [ns_time seconds $timestamp_start]
        set start [clock format $start_secs -format "%H:%M:%S"].[format %06d [ns_time microseconds $timestamp_start]]
        set request_time_title "[clock format $start_secs -format {%Y %b %d}] $start - $end"
    }
    set request [ns_quotehtml $url]
    set request [::xo::regsub_eval {user_id=([0-9]+)} $request {::xo::subst_user_link user_id= \1} user_id=]
    #ns_log notice "start $start [string length $start] end $end [string length $end]"
    if {$by_starttime && $timestamp_start eq ""} {
        set time "—"
    } elseif {$by_starttime} {
        set daydiff [expr {[clock format $start_secs -format %J] - [clock format $now -format %J]}]
        set prefix [expr {$daydiff == 0 ? "" : "<span class='daydiff'>${daydiff}d </span>"}]
        set time $prefix$start
    } else {
        set daydiff [expr {[clock format $end_secs -format %J] - [clock format $now -format %J]}]
        set prefix [expr {$daydiff == 0 ? "" : "<span class='daydiff'>${daydiff}d </span>"}]
        set time $prefix$end
    }
    set row [subst {<tr class=''>
        <td class='text-right text-end $color(totaltime)' style='white-space: nowrap;'><span class='info' title='$request_time_title'>$time</span></td>
        <td class='text-right text-end $color(queuetime)'><span class='info'>$queuetime</span></td>
        <td class='text-right text-end $color(filtertime)'>$filtertime</td>
        <td class='text-right text-end $color(runtime)'>$runtime</td>
        <td class='text-right text-end $color(totaltime)'><strong>$totaltime</strong></td>
        <td class='text-right text-end $color(totaltime)'>$userinfo</td>
        <td class='$color(totaltime)'>$iplink</td>
        <td class='$color(totaltime)'>[ns_quotehtml $pool]</td>
        <td class='$color(totaltime)'>$request</td>
        </tr>
    }]
    if {$by_starttime} {
        set sort_time [expr {$timestamp_start eq "" ? 0 : $timestamp_start}]
        append order_start($sort_time) $row \n
    } elseif {$order in {queuetime filtertime runtime totaltime}} {
        set sort_time [expr {[set $order] eq "" ? -1 : [set $order]}]
        append order_${order}($sort_time) $row \n
    } else {
        append rows $row
    }
}

set request_time_label "Request End"
if {$by_starttime} {
    set order ""
    foreach start_time [lsort -real -decreasing [array names order_start]] {
        append rows $order_start($start_time)
    }
    set request_time_label "Request Start"
} elseif {$order in {queuetime filtertime runtime totaltime}} {
    set ordersign_$order "↓"
    foreach t [lsort -real -decreasing [array names order_${order}]] {
        append rows [set order_${order}($t)]
    }
} else {
    # rows are already in the order of end time
}

#
# The table coloring is dependent on classes from CSS frameworks. The
# markup in the .adp file is supposed to render reasonably for
# Bootstrap 3, Bootstrap 5 and W3.CSS.
#

set doc(title) "Long Calls"
set context [list $doc(title)]

# Local variables:
#    mode: tcl
#    tcl-indent-level: 4
#    indent-tabs-mode: nil
# End:
