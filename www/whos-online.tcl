ad_page_contract {
  Displays who's currently online

  @author Gustaf Neumann (adapted for interaction with controlling thread)

  @cvs-id $Id$
} -query {
  {orderby:token,optional "activity,desc"}
  {all:boolean,notnull 0}
} -properties {
  title:onevalue
  context:onevalue
}

#  {orderby:optional "name,asc"}

set title "Who's online?"
set context [list "Who's online"]

set admin [acs_user::site_wide_admin_p]
#set admin 0
set peer_summary ""
if {$admin} {
  set peer_cache request-monitor:peer-dns
  if {![ns_cache_exists $peer_cache]} {
    ns_cache_create -maxentry 1024 $peer_cache 2097152
  }
  set peer_groups [parameter::get -parameter peer-groups \
                       -default {*wlan* *dsl* *.com *.net *.org}]
  set peer_counts {}
  set resolved_peers 0
  set missing_peers {}
}

set label(0) "Authenticated only"
set tooltip(0) "Show authenticated users only"
set label(1) all
set tooltip(1) "Show all users"
set all [expr {!$all}]
set url [export_vars -base [ad_conn url] {request_key all}]

TableWidget create t1 \
    -actions [subst {
      Action new -CSSclass "double-click-prevention btn" -label "$label($all)" -url $url -tooltip "$tooltip($all)"
    }] \
    -columns [subst {
      AnchorField name  -label "User" -orderby name
      Field online_time -label "Last Activity" -html { align right } \
          -orderby online_time
      Field vpm       -label "Views per min" -html { align center } -orderby vpm
      if {$admin} {
        Field activity -label "Activity" -html { align right } -orderby activity
        AnchorField hits -label "Hits" -orderby hits
        Field switches  -label "Switches" -html { align center } -orderby switches
        AnchorField peer_address -label "Peer" -orderby peer_address
      }
    }] \
    -no_data "no registered users online"


#ns_log notice USERS=[throttle users active -full]
set users [list]
foreach element [throttle users active -full] {
  lassign $element user_id pa timestamp hits smooth switches

  set user_info [xo::request_monitor_user_info $user_id]
  set user_label [dict get $user_info label]
  set user_url   [dict get $user_info url]
  if {![nsf::is integer $user_id] && $all} {
    # it was an IP address
    continue
  }
  set timestamp [lindex $smooth 2]
  set last_request_minutes [expr {[clock seconds]/60 - $timestamp}]

  set peer_label $pa
  if {$admin && $pa ne ""} {
    # A cache miss here must never resolve an address in the request thread.
    if {[ns_cache_get $peer_cache $pa hostname]} {
      if {$hostname ne ""} {
        set peer_label "$hostname ($pa)"
        incr resolved_peers
        set group others
        foreach pattern $peer_groups {
          if {[string match $pattern $hostname]} {
            set group $pattern
            break
          }
        }
        dict incr peer_counts $group
      }
    } elseif {[dict size $missing_peers] < 128 && [ns_ip valid $pa]} {
      dict set missing_peers $pa 1
    }
  }

  set loadparam "1m=[lindex $smooth 3], 10m=$hits"
  set detail_url "last-requests?request_key=$user_id"

  lappend users [list $user_label \
                     $user_url \
                     $last_request_minutes "$last_request_minutes minutes ago" \
                     [format %.2f [lindex $smooth 0]] \
                     $hits $loadparam $detail_url \
                     $switches \
                     $pa \
                     $user_id \
                     [throttle views_per_minute $user_id] \
                     $peer_label \
                    ]
}

lassign [split $orderby ,] att order
set order [ad_decode $order desc decreasing asc increasing increasing]
set type [ad_decode $att activity integer switches integer vpm real dictionary]

ns_log notice "ORDERBY $orderby -> [list t1 orderby -order $order -type $type $att]"
t1 orderby -order $order -type $type $att

set displayed_users [llength $users]
if {$admin} {
  set peer_summary "Cached hostnames for $resolved_peers of $displayed_users users."
  if {$resolved_peers > 0} {
    set breakdown {}
    foreach group [concat $peer_groups others] {
      if {[dict exists $peer_counts $group]} {
        set percent [expr {100.0 * [dict get $peer_counts $group] / $resolved_peers}]
        lappend breakdown "$group [format %.2f $percent]%"
      }
    }
    append peer_summary " Among resolved peers: " [join $breakdown ", "] "."
  }

  set job_id request-monitor-peer-dns:[ns_info server]
  if {[dict size $missing_peers] > 0 && ![ns_job exists async-cmd $job_id]} {
    # One detached batch per server. Leave unfinished work for a later visit.
    set lookup [list apply {{cache peers} {
      set timed_lookup [::acs::icanuse "ns_hostbyaddr -timeout"]
      set deadline [expr {[clock clicks -microseconds] + 2000000}]
      foreach ip $peers {
        set remaining [expr {$deadline - [clock clicks -microseconds]}]
        if {$remaining <= 0} {
          break
        }
        if {[ns_cache_get $cache $ip hostname]} {
          continue
        }
        set options {}
        if {$timed_lookup} {
          set options [list -timeout [expr {min($remaining, 1000000)}]us]
        }
        if {[catch {ns_hostbyaddr {*}$options $ip} hostname details]} {
          set hostname ""
          # A timed-out system call may still populate NaviServer's cache.
          set ttl [expr {[dict get $details -errorcode] eq {NS_DNS TIMEOUT} ? 15 : 300}]
        } else {
          set hostname [string tolower $hostname]
          set ttl 3600
        }
        ns_cache_eval -expires $ttl -- $cache $ip [list string cat $hostname]
      }
    }} $peer_cache [dict keys $missing_peers]]
    try {
      ns_job queue -detached -jobid $job_id async-cmd $lookup
    } on error {message} {
      # Another request may have queued the batch since the exists check.
      if {$message ne "Job $job_id already exists"} {
        ns_log Warning "request-monitor: could not queue peer DNS lookups: $message"
      }
    }
  }
}

foreach e $users {
  if {$admin} {
    set ip [lindex $e 9]
    set peer_url [expr {$ip ne "" ? [export_vars -base ip-info {ip}] : ""}]
    t1 add      -name         [lindex $e 0] \
                -name.href    [lindex $e 1] \
                -online_time  [lindex $e 3] \
                -activity     [lindex $e 4] \
                -hits         [lindex $e 6] \
                -hits.href    [lindex $e 7] \
                -switches     [lindex $e 8] \
                -vpm          [format %.2f [lindex $e 11]] \
                -peer_address [lindex $e 12] \
                -peer_address.href $peer_url
  } else {
    t1 add      -name         [lindex $e 0] \
                -name.href    [lindex $e 1] \
                -online_time  [lindex $e 3] \
                -vpm          [format %.2f [lindex $e 11]]
  }
}

set t1 [t1 asHTML]

# Local variables:
#    mode: tcl
#    tcl-indent-level: 2
#    indent-tabs-mode: nil
# End:
