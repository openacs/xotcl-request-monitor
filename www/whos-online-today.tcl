ad_page_contract {
  Displays who was online today

  @author Gustaf Neumann

  @cvs-id $Id$
} -query {
  {orderby:token,optional "date,desc"}
  {all:boolean,optional,notnull 0}
  {page:naturalnum,optional,notnull 1}
} -properties {
  title:onevalue
  context:onevalue
}

set title "Who was online today?"
set context [list "Who was online today"]

set admin [acs_user::site_wide_admin_p]
set actions {}
set rows {}
set page_count ""
set previous_url ""
set next_url ""
set index_notice ""
set base_url [ad_conn url]

if {!$admin} {
  set counts [throttle users nr_users_per_day]
} elseif {$all} {
  set result [throttle users all_users_per_day_page $page]
  set counts [dict get $result counts]
  set rows [dict get $result rows]
  set page [dict get $result page]
  set page_count [dict get $result pageCount]
  if {$page > 1} {
    set previous_url [export_vars -base $base_url {all orderby {page {[expr {$page - 1}]}}}]
  }
  if {$page < $page_count} {
    set next_url [export_vars -base $base_url {all orderby {page {[expr {$page + 1}]}}}]
  }
  set actions [list Action new -label "Authenticated only" -url [export_vars -base $base_url {orderby}]]
} else {
  set result [throttle users authenticated_users_per_day]
  set counts [dict get $result counts]
  set rows [dict get $result rows]
  if {![dict get $result indexed]} {
    set index_notice "The authenticated-user list is being rebuilt. The counts are current."
  }
  set actions [list Action new -label "All users" -url [export_vars -base $base_url {{all 1} orderby}]]
}

TableWidget create t1 \
    -actions $actions \
    -columns [subst {
      AnchorField name  -label "User" -orderby name
      HiddenField date
      Field last -label "Last Activity" -html { align right } \
          -orderby date
      }] \
    -no_data "No users to display"

lassign $counts ip auth
set summary "We noticed [expr {$ip + $auth}] users in total, including $auth authenticated users."
set xowiki_p [expr {[namespace which ::xowiki::utility] ne ""}]

foreach element $rows {
  lassign $element user_id timestamp
  set user_info [xo::request_monitor_user_info $user_id]

  set last_activity [expr {$xowiki_p ?
                           [::xowiki::utility pretty_age -timestamp $timestamp] :
                           [lc_clock_to_ansi $timestamp]
                         }]
  t1 add -name      [dict get $user_info label] \
      -name.href    [dict get $user_info url] \
      -date         $timestamp \
      -last         $last_activity
}

lassign [split $orderby ,] att order
t1 orderby \
    -order [ad_decode $order desc decreasing asc increasing increasing] \
    -type [ad_decode $att date integer dictionary] \
    $att

set t1 [t1 asHTML]

# Local variables:
#    mode: tcl
#    tcl-indent-level: 2
#    indent-tabs-mode: nil
# End:
