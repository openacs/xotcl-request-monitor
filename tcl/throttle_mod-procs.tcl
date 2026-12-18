#############################################################################
# Main procs of Request Monitor
#
# Create a separate thread (named "throttle") to act as a monitor of
# the incoming requests. The monitor blocks repeated requests,
# throttles over-eager users and provides a wide set of statistics.
#############################################################################

if {"async-cmd" ni [ns_job queues]} {
  ns_job create async-cmd 4
  #ns_job configure -jobsperthread 10000
}

::xotcl::THREAD create throttle {
  package require nx
  set throttleInitStart [clock clicks -microseconds]
  set throttleInitMode [expr {[::nsf::is class ::Users] ? "reload" : "startup"}]
  set preserveUsers [expr {$throttleInitMode eq "reload"
                          && [::nsf::is object,type=::nx::Class ::Users]
                          && [::Users exists peer_count]
                          && [::nsf::is class ::throttle_mod::State]}]
  set preservedMinutes 0

  # Install this body on the old NX class during reload as well, so the
  # first reload after deployment can measure the instances it retires.
  set throttleUsersDestroyBody {
    if {[info exists :heartbeat]} {after cancel ${:heartbeat}}
    set class [current class]
    set retirementStarted ""
    if {[info exists ::throttle_mod::timing_depth] && $::throttle_mod::timing_depth > 0} {
      set retirementStarted [clock clicks -microseconds]
    }
    if {[Users exists last_mkey] && [Users set last_mkey] eq [current object]} {
      Users set last_mkey ""
    }
    set retired 0
    if {[info exists :active]} {
      set now [clock seconds]
      set retired [dict size ${:active}]
      set measureReload [info exists ::throttle_mod::reload_destroy_work]
      if {$measureReload} {
        set refCountCalls $retired
        set started [clock clicks -microseconds]
      }
      if {$measureReload && [array exists ::throttle_mod::reload_destroy_batch]} {
        upvar #0 ::throttle_mod::reload_destroy_batch batch
        ::nsf::var::import $class {user_records users}
        dict for {key hits} ${:active} {
          if {[info exists batch($key)]} {
            lassign $batch($key) remaining refs totalHits
            incr totalHits $hits
            if {[incr remaining -1] == 0} {
              $class decrRefCount $key $totalHits $now $refs
              unset batch($key)
            } else {
              set batch($key) [list $remaining $refs $totalHits]
              incr refCountCalls -1
            }
          } elseif {[info exists users($key)]
                    && [set refs [lindex $users($key) 1]] ne "" && $refs > 1} {
            # Complete accounting at the original final visit so logout
            # and activity tracking run in the same order.
            set batch($key) [list [expr {$refs - 1}] $refs $hits]
            incr refCountCalls -1
          } else {
            $class decrRefCount $key $hits $now
          }
        }
      } else {
        dict for {key hits} ${:active} {
          $class decrRefCount $key $hits $now
        }
      }
      if {$measureReload} {
        set elapsed [expr {[clock clicks -microseconds] - $started}]
        lassign $::throttle_mod::reload_destroy_work keys elapsedUs calls
        set ::throttle_mod::reload_destroy_work \
            [list [expr {$keys + $retired}] [expr {$elapsedUs + $elapsed}] \
                 [expr {$calls + $refCountCalls}]]
      }
    }
    try {
      next
    } finally {
      if {$retirementStarted ne ""} {
        lappend ::throttle_mod::timing_retirement $retired \
            [expr {[clock clicks -microseconds] - $retirementStarted}] 1
      }
    }
  }

  set throttleDecrRefCountArgs {key hitcount now {retiredRefs 1}}
  set throttleDecrRefCountBody {
    lassign [:user_record $key] peer references smooth switches data
    if {$references eq ""} {
      ns_log notice "no refcount for $key available, probably explicit logout"
      return
    }

    incr :hits($key) -$hitcount
    if {$references > $retiredRefs} {
      lset :user_records($key) 1 [expr {$references - $retiredRefs}]
      return
    }

    set isIp [::xo::is_ip $key]
    set pa [expr {$isIp ? $key : $peer eq "" ? "unknown" : $peer}]
    if {$data ne ""} {
      :left_community $key $pa $now [dict get $data community_id] $data inactive
      :left_system $key $pa $now $data inactive
    } else {
      :left_system $key $pa $now {} inactive
      if {!$isIp} {
        set peerAddress [lindex [:user_record $pa] 0]
        set address [expr {$peerAddress eq "" ? "" : "peer address $peerAddress"}]
        ns_log warning "no community info for $key available $address"
      }
    }
  }

  # Remove our old execution traces before retiring and recreating objects.
  if {[info exists ::throttle_mod::timed_commands]} {
    foreach {command isObject} $::throttle_mod::timed_commands {
      if {[info commands $command] ne ""} {
        trace remove execution $command {enter leave} \
            [list ::throttle_mod::worker_timing $command $isObject]
      }
    }
    unset command isObject
  }
  set throttleTraceRemovalDone [clock clicks -microseconds]
  set throttleRetirementDrainDone $throttleTraceRemovalDone
  set throttleDestroyObjects 0
  set throttleDestroyWork {}

  # Retire populated per-minute Users instances before recreating the
  # worker classes. Each destructor calls Users decrRefCount to update
  # shared accounting and may finalize activity tracking. XOTcl can
  # remove the old class methods before invoking the old destructors
  # during class recreation, so decrRefCount must still be available.
  #
  # Normal expiration and shutdown already destroy the instances while
  # Users is intact. Counter and AsyncLogFile destructors only cancel
  # their timer or close their handle, so they do not depend on methods
  # or shared accounting on the class being recreated.
  if {$preserveUsers} {
    # Keep the class, minute objects, and queued retirement timer together.
    set preservedMinutes [llength [::Users info instances]]
    set savedTimeWindow [throttler timeWindow]
  } elseif {$throttleInitMode eq "reload"} {
    if {[::Users exists retirement_queue]} {
      ::Users finish_retirements
    }
    set throttleRetirementDrainDone [clock clicks -microseconds]
    # Older XOTcl workers use their original destructors on migration.
    set measureDestroy [::nsf::is object,type=::nx::Class ::Users]
    if {$measureDestroy} {
      ::Users public method destroy {} $throttleUsersDestroyBody
      ::Users public object method decrRefCount $throttleDecrRefCountArgs $throttleDecrRefCountBody
      set ::throttle_mod::reload_destroy_work {0 0 0}
    }
    try {
      set minuteObjects [::Users info instances]
      set throttleDestroyObjects [llength $minuteObjects]
      if {$measureDestroy && $throttleDestroyObjects > 1} {
        array set ::throttle_mod::reload_destroy_batch {}
      }
      foreach obj $minuteObjects {
        $obj destroy
      }
      if {$measureDestroy} {
        set throttleDestroyWork $::throttle_mod::reload_destroy_work
        if {[array size ::throttle_mod::reload_destroy_batch] > 0} {
          # A surviving user has references outside the destroyed minutes.
          # Settle the retired references before saving the live snapshot.
          set throttleDestroyWork [::apply {{work} {
            upvar #0 ::throttle_mod::reload_destroy_batch batch
            set started [clock clicks -microseconds]
            set now [clock seconds]
            foreach {key entry} [array get batch] {
              lassign $entry remaining refs hits
              ::Users decrRefCount $key $hits $now [expr {$refs - $remaining}]
            }
            lassign $work keys elapsedUs calls
            return [list $keys [expr {$elapsedUs + [clock clicks -microseconds] - $started}] \
                         [expr {$calls + [array size batch]}]]
          }} $throttleDestroyWork]
        }
      }
    } finally {
      unset -nocomplain obj minuteObjects measureDestroy \
          ::throttle_mod::reload_destroy_work ::throttle_mod::reload_destroy_batch
    }
  }
  set throttleRetireDone [clock clicks -microseconds]

  # On reload, carry over the live state after retiring the old Users
  # buckets. Keep it as Tcl values. The initializer recreates the objects
  # and their timers, so retain statistics rather than timer handles or
  # configuration parameters.
  if {$throttleInitMode eq "reload"} {
    if {$preserveUsers} {
      set savedUsers {}
    } elseif {[::Users exists peer_count]} {
      set savedUsers [dump collect -live true]
    } else {
      set savedUsers [dump collect]
    }
    set throttleUserCopyDone [clock clicks -microseconds]
    set savedCounters {}
    set savedUrlEpoch [UrlCounter set seconds]
    foreach counter [Counter info instances -closure] {
      foreach var {c t stats trend last} {
        if {[$counter exists $var]} {
          dict lappend savedCounters $counter [list set $var [$counter set $var]]
        }
      }
      foreach var {stat cnt last100} {
        if {[$counter array exists $var]} {
          dict lappend savedCounters $counter [list array set $var [$counter array get $var]]
        }
      }
    }
    unset -nocomplain counter var
    set throttleCounterCopyDone [clock clicks -microseconds]
  }
  # Destroy the old worker objects after collecting their state. The first
  # reload can encounter XOTcl instances, whose destructors must run while
  # their own classes and dependencies are still intact.
  if {$throttleInitMode eq "reload"} {
    foreach class {::Value ::Counter ::Throttle ::ThrottleStat ::AsyncLogFile ::package_parameter} {
      foreach obj [$class info instances -closure] {
        $obj destroy
      }
    }
    foreach obj {
      ::dump ::UrlCounter ::AvgCounter ::MaxCounter ::Counter ::Value ::Users
      ::Throttle ::ThrottleStat ::ThrottleTrace ::BanUser
      ::TraceLongCalls ::AsyncLogFile ::package_parameter ::throttle_mod::State
    } {
      if {$preserveUsers && $obj in {::Users ::throttle_mod::State}} {
        continue
      }
      if {[::nsf::is object $obj]} {
        $obj destroy
      }
    }
    unset -nocomplain obj class
  }
  set throttleSnapshotDone [clock clicks -microseconds]
  set throttleSnapshotTimings {}
  if {$throttleInitMode eq "reload"} {
    set throttleSnapshotTimings [list \
        snapshot_users_us [expr {$throttleUserCopyDone - $throttleRetireDone}] \
        snapshot_counters_us [expr {$throttleCounterCopyDone - $throttleUserCopyDone}] \
        snapshot_destroy_us [expr {$throttleSnapshotDone - $throttleCounterCopyDone}]]
    unset throttleUserCopyDone throttleCounterCopyDone
  }

  namespace eval ::throttle_mod {}
  set stateDefinition {
    # These commands are also used by existing dump files and the controller.
    :public alias set -frame object ::set
    :public alias unset -frame object ::unset
    :public alias array -frame object ::array
    :public alias incr -frame object ::incr
    :public alias append -frame object ::append
    :public method exists {name} {
      info exists :$name
    }
    :public method log args {
      ns_log notice "[current object]: [join $args]"
    }
  }
  if {$preserveUsers} {
    ::throttle_mod::State eval $stateDefinition
  } else {
    ::nx::Class create ::throttle_mod::State $stateDefinition
  }
  unset stateDefinition

  #
  # Never block the following provided Sec-Fetch-Dest values.
  #
  # set ::never_blocked_fetchDest {image script}
  set ::never_blocked_fetchDest {image iframe script}
  set ::monitor_urls {/ /register/ /dotlrn/}

  #
  # MCP clients issue concurrent calls to the same endpoint. Exempt the
  # configured endpoint from repeated-request blocking when nsmcp is enabled.
  #
  set ::mcp_path ""
  set mcpSection ns/server/[ns_info server]/module/nsmcp
  if {[ns_config ns/server/[ns_info server]/modules nsmcp ""] ne ""
      && [ns_config -bool $mcpSection enableHttp false]} {
    set ::mcp_path [ns_config $mcpSection path /mcp]
  }
  unset mcpSection

  set ::verbose_blocking 0

  #
  # A simple helper class to provide a faster an easier-to-use
  # interface to package parameters. Eventually, this will move in a
  # more general way into xotcl-core.
  #
  ::nx::Class create package_parameter -superclass ::throttle_mod::State {
    :property {default ""}
    :public method defaultmethod {} {return ${:value}}
    :public method update {value} {set :value $value}
    :method init {} {
      set name [namespace tail [current object]]
      set :value [parameter::get_from_package_key \
                      -package_key xotcl-request-monitor \
                      -parameter $name \
                      -default ${:default}]
      next
    }
  }

  set defaultLogDir [file dirname [file rootname [ns_config ns/parameters ServerLog]]]
  if {$defaultLogDir eq "."} {
    set defaultLogDir [ns_config ns/parameters logdir]
  }
  package_parameter create log-dir \
      -default $defaultLogDir

  package_parameter create do_double_click_prevention -default on
  package_parameter create do_slowdown_overactive     -default off
  package_parameter create do_throttle                -default on
  package_parameter create do_track_activity          -default off
  package_parameter create max-stats-elements         -default 5
  package_parameter create max-url-stats              -default 500
  package_parameter create monitor_urls               -default "/ /register/ /dotlrn/"
  package_parameter create time-window                -default 10
  package_parameter create trend-elements             -default 48
  package_parameter create map-slow-pool-duration     -default [expr {[ns_baseunit -time 12h]*1000}]

  #
  # When updates happen on
  #   - max-stats-elements or
  #   - trend-elements
  # Propagate changes of values to all instances of
  # counters.
  #
  max-stats-elements public object method update {value} {
    next
    Counter set_in_all_instances nr_stats_elements $value
  }
  trend-elements public object method update {value} {
    next
    Counter set_in_all_instances nr_trend_elements $value
  }
  do_throttle public object method update {value} {
    next
    throttler set do_throttle $value
  }
  do_double_click_prevention public object method update {value} {
    next
    throttler set do_double_click_prevention $value
  }
  monitor_urls public object method update {value} {
    next
    set ::monitor_urls $value
  }

  # get the value from the logdir parameter
  set ::logdir [log-dir]
  if {![ad_file isdirectory $logdir]} {file mkdir $logdir}

  #
  # Create AsyncLogFile class
  #
  ::nx::Class create AsyncLogFile -superclass ::throttle_mod::State {
    :property filename
    :property {mode a}
  }

  AsyncLogFile public method init {} {
    try {
      if {![info exists :filename]} {
        set :filename $::logdir/[namespace tail [current object]]
      }
      :open
    } on error {errorMsg} {
      ns_log Error opening async log lead to: '$errorMsg'
    }
  }

  if {[acs::icanuse ns_asynclogfile]} {
    #
    # Use NaviServer builtin async disk writer.
    #
    ns_log notice "... AsyncLogFile uses NaviServer ns_asynclogfile"

    AsyncLogFile public method open {} {
      #
      # The open "append" mode is the default mode, we use nothing
      # else here.
      #
      set :handle [ns_asynclogfile open ${:filename}]
    }

    AsyncLogFile public method write {{-sanitize 0} msg} {
      ns_asynclogfile write -sanitize $sanitize ${:handle} $msg\n
    }

    AsyncLogFile public method destroy {} {
      if {[info exists :handle]} {ns_asynclogfile close ${:handle}}
      next
    }

  } else {
    #
    # Make AsyncLogFile a client of the
    # AsyncDiskWriter in bgdelivery.
    #
    ns_log notice "... AsyncLogFile uses bgdelivery"

    AsyncLogFile public method open {} {
      set :handle [bgdelivery do AsyncDiskWriter new -autoflush true]
      bgdelivery do ${:handle} open -filename ${:filename} -mode ${:mode}
    }

    AsyncLogFile public method write {{-sanitize 0} msg} {
      bgdelivery do ${:handle} async_write $msg\n
    }

    AsyncLogFile public method destroy {} {
      if {[info exists :handle]} {catch {bgdelivery do ${:handle} close}}
      next
    }

  }

  # open the used log-files
  AsyncLogFile create counter.log
  # nslog already records slow requests when configured. Keep the
  # counters and pool remapping, and avoid a second write from this worker.
  set ::native_slow_log [expr {
    [ns_config ns/server/[ns_info server]/module/nslog slowlogfile ""] ne ""
  }]
  if {!$::native_slow_log} {
    AsyncLogFile create long-calls.log
  } elseif {[::nsf::is object ::long-calls.log]} {
    ::long-calls.log destroy
  }
  AsyncLogFile create switches.log

  #
  # A class to keep simple statistics
  #
  ::nx::Class create ThrottleStat -superclass ::throttle_mod::State {
    foreach field {type requester timestamp ip_address url} {
      :property $field
      :public method $field {} [format {return ${:%s}} $field]
    }
  }

  #
  # class for throtteling eager requesters or to block duplicate requests
  #
  ::nx::Class create Throttle -superclass ::throttle_mod::State {
    :property {timeWindow 10}
    :property {timeoutMs 2000}
    :property {startThrottle 11}
    :property {toMuch 10}
    :property {alerts 0}
    :property {throttles 0}
    :property {rejects 0}
    :property {repeats 0}

    :public method timeWindow {{value:optional}} {
      if {[info exists value]} {
        set :timeWindow $value
      }
      return ${:timeWindow}
    }
    :public method destroy {} {
      foreach {key timerData} [array get :active] {
        after cancel [lindex $timerData 0]
      }
      next
    }
  }

  Throttle public method init {} {
    set :do_throttle [do_throttle]
    set :do_double_click_prevention [do_double_click_prevention]
    ::nx::Object create [current object]::stats
    ::nx::Object create [current object]::users
    next
  }

  Throttle public method add_statistics { type requester ip_address url query } {
    #set furl [expr {$query ne "" ? "$url?$query" : $url}]
    incr :${type}s
    # :log "++++ add_statistics   -type $type -user_id $requester "
    set entry [ThrottleStat new -childof [current object]::stats \
                   -type $type -requester $requester \
                   -timestamp [clock seconds] \
                   -ip_address $ip_address -url $url]
  }

  Throttle public method url_statistics {{-flush 0}} {
    set data [[current object]::stats info children]
    if { [llength $data] == 0} {
      return $data
    } elseif {$flush} {
      foreach c $data {$c destroy}
      return ""
    } else {
      foreach stat $data {
        lappend output [list [$stat type] [$stat requester] \
                            [$stat timestamp] [$stat ip_address] [$stat url]]
      }
      return $output
    }
  }

  Throttle public method call_statistics {} {
    set l [list]
    foreach t {seconds minutes hours} {
      lappend l [list $t [$t set last] [$t set trend] [$t set stats]]
    }
    return $l
  }

  Throttle public method register_access {requestKey pa url community_id is_embedded_request} {
    #ns_log notice "register_access $requestKey $pa $url "
    set obj [Users current_object]
    $obj addKey $requestKey $pa $url $community_id $is_embedded_request
    Users expSmooth [$obj point_in_time] $requestKey
  }

  Throttle public method running {} {
    array get :running_url
  }

  #
  # Global variables in the thread to calculate thread
  # statistics of the server
  #
  set ::threads_busy 0
  set ::threads_current 0
  set ::threads_datapoints 0 ;# make sure, we never divide by 0

  if {[ns_info name] eq "NaviServer"} {
    Throttle public method server_threads {} {ns_server threads}
  } else {
    Throttle public method server_threads {} {
      # flatten the list
      return [concat {*}[ns_server threads]]
    }
  }
  Throttle public method update_threads_state {} {
    array set threadInfo [:server_threads]
    incr ::threads_busy [expr {$threadInfo(current) - $threadInfo(idle)}]
    incr ::threads_current $threadInfo(current)
    incr ::threads_datapoints
  }

  Throttle public method thread_avgs {} {
    return [list \
                busy [format %.2f [expr {1.0 * $::threads_busy / $::threads_datapoints}]] \
                current [format %.2f [expr {1.0 * $::threads_current / $::threads_datapoints}]]]
  }

  Throttle public method throttle_check {requestKey pa url conn_time content_type community_id {context ""}} {
    #
    # Return: toMuch ms repeat
    #
    #set t0 [clock milliseconds]
    #ns_log notice "throttle_check context <$context>"

    seconds ++
    :update_threads_state

    set fetchDest [expr {[dict exists $context Sec-Fetch-Dest]   ? [dict get $context Sec-Fetch-Dest] : "document"}]
    set range     [expr {[dict exists $context Range]            ? [dict get $context Range]          : ""}]
    set ajax_p    [expr {[dict get $context X-Requested-With] eq "XMLHttpRequest"}]

    #
    # Check whether all request monitor performance tracking is turned
    # off. If so, it does not even track the number of active users.
    #
    if {!${:do_throttle}} {
      return [list 0 0 0]
    }

    set var :running_url($requestKey,$url)
    set overactive ov($requestKey,$url)

    #
    # Never block certain requests, such as embedded requests, range
    # requests, system requests, requests from the fast pool, ...
    #
    if {
        $fetchDest in $::never_blocked_fetchDest
        || $range ne ""
        || [dict get $context pool] eq "fast"
        || $ajax_p
        || [string match "image/*" $content_type]
        || [string match "video/*" $content_type]
        || $content_type in {
          application/vnd.apple.mpegurl
          text/css
          application/javascript
          application/x-javascript
        }
        || [string match "/SYSTEM/*" $url]
        || [string match "/shared/*" $url]
        || "/proctoring/upload" eq $url
        || ($::mcp_path ne "" && $url eq $::mcp_path)
      } {

      if {$::verbose_blocking && [info exists $var]} {
        ns_log notice "request not blocked although apparently running: fetchDest $fetchDest $requestKey $url"
      }
      set $var $conn_time

      return [list 0 0 0]
    }

    #
    # Check whether the same user has already the same request issued;
    # if yes, block this request. Caveat: some html-pages use the same
    # image in many places, so we can't block it, but this is already
    # covered above.
    #
    if {${:do_double_click_prevention} && [info exists $var]} {
      #
      # Request already running
      #
      # Keep value in per-minute counter
      minutes incr $overactive
      #
      #ns_log notice  "### block $var overactive [minutes set $overactive]"
      return [list 0 0 1]
    } elseif {$::verbose_blocking && [info exists $var]} {
      ns_log notice "would block: fetchDest $fetchDest $requestKey $url"
    }

    #
    # Check, if have blocked (429) this URL already 15 times for this
    # user in this minute.  If so, block this URL for this user, until
    # the minute is over.
    #
    if {[minutes exists $overactive] && [minutes set $overactive] > 15} {
      ns_log notice  "### request $overactive blocked since user has issued in this minute too many repeated requests"
      return [list 0 0 2]
    }

    set $var $conn_time
    #ns_log notice  "### new $var"
    #set t1 [clock milliseconds]

    :register_access $requestKey $pa $url $community_id 0 ;# $is_embedded_request
    #set t2 [clock milliseconds]

    if {[do_slowdown_overactive]} {
      #
      # Check, whether the last request from a user was within
      # the minimum time interval. We are not keeping a full table
      # of all request keys, but use a timeout triggered mechanism
      # to keep only the active request keys in an associative array.
      #
      incr :alerts
      if {[info exists :active($requestKey)]} {
        #
        # If more than one request for this key is already active,
        # return blocking time.
        #
        lassign [set :active($requestKey)] to cnt
        set retMs [expr {$cnt > ${:startThrottle} ? 500 : 0}]
        # cancel the timeout
        after cancel $to
      } else {
        set retMs 0
        set cnt 0
      }
      incr cnt
      # establish a new timeout
      set to [after ${:timeoutMs} [list [current object] cancel $requestKey]]
      set :active($requestKey) [list $to $cnt]
      if {$cnt <= ${:toMuch}} {
        set cnt 0
      }
      return [list $cnt $retMs 0]
    }

    return [list 0 0 0]
  }

  Throttle public method statistics {} {
    return "<table>
        <tr><td>Number of alerts:</td><td>${:alerts}</td></tr>
        <tr><td>Number of throttles:</td><td>${:throttles}</td></tr>
        <tr><td>Number of rejects:</td><td>${:rejects}</td></tr>
        <tr><td>Number of repeats:</td><td>${:repeats}</td></tr>
        </table>\n"
  }

  Throttle public method cancel {requestKey} {
    # cancel a timeout and clean up active request table for this key
    if {[info exists :active($requestKey)]} {
      after cancel [lindex [set :active($requestKey)] 0]
      unset :active($requestKey)
      # :log "+++ Cancel $requestKey block"
    } else {
      :log "+++ Cancel for $requestKey failed !!!"
    }
  }

  Throttle public method active { } {
    # return the currently active requests (for debugging and introspection)
    return [array get :active]
  }

  Throttle public method add_url_stat {method url partialtimes key pa content_type pool} {
    #ns_log notice "Throttle.add_url_stat($method,$url,$partialtimes,$key,$pa,$content_type)"
    unset -nocomplain :running_url($key,$url)
    # :log "### unset running_url($key,$url) $errmsg"
    if {[string match "text/html*" $content_type]} {
      [Users current_object] add_view $key
    }
    response_time_minutes add_url_stat $url [dict get $partialtimes ms] $key
  }
  Throttle public method timed_add_url_stat {submitted args} {
    set started [clock clicks -microseconds]
    :add_url_stat {*}$args
    set finished [clock clicks -microseconds]

    return [list $started $finished]
  }

  Throttle public forward report_url_stats response_time_minutes %proc
  Throttle public forward flush_url_stats  response_time_minutes %proc
  Throttle public forward last100          response_time_minutes %proc
  Throttle create throttler

  ::nx::Class create ThrottleTrace
  ThrottleTrace public method log {msg} {
    if {![info exists :traceFile]} {
      set file $::logdir/calls
      set :traceFile [open $file a]
      set :traceCounter 0
    }
    puts ${:traceFile} $msg
  }
  ThrottleTrace public method throttle_check args {
    incr :traceCounter
    :log "CALL ${:traceCounter} [current args]"
    next
  }
  ThrottleTrace public method add_url_stat args {
    catch {:log "END ${:traceCounter} [current args]"}
    next
  }

  # throttle do throttler mixin ThrottleTrace

  ::nx::Class create TraceLongCalls
  TraceLongCalls object mixins set ::throttle_mod::State
  TraceLongCalls set count 0
  TraceLongCalls public method log {msg} {
    set entry "[clock format [clock seconds]] -- $msg"
    long-calls.log write $entry
    [current class] append log "$entry\n"
    [current class] incr count
  }

  TraceLongCalls public method add_url_stat {method url partialtimes key pa content_type pool} {
    regexp {^([^?]+)[?]?(.*)$} $url . url query
    #
    # conntime: time spent in connection thread in ms, not including queuing times
    # totaltime: time since start of the request
    #
    set conntime [expr {int(([dict get $partialtimes runtime] + [dict get $partialtimes filtertime]) * 1000)}]
    set totaltime [dict get $partialtimes ms]

    #ns_log notice "conntime $conntime totaltime $totaltime url=<$url>"
    if { $url in $::monitor_urls } {
      #
      # Calculate for certain URLs separate statistics.  These can be
      # used via munin with the responsetime plugin, configured e.g. as
      #
      # [naviserver_production_responsetime]
      #    env.urls / /register/ /dotlrn/
      #
      incr ::agg_time($url) $totaltime
      incr ::count(calls:$url)
    }

    ::xo::remap_pool -runtime [dict get $partialtimes runtime] $method $url

    #
    # Handling of longcalls counter
    #
    if {$conntime > 3000
        || [dict get $partialtimes filtertime] > 1.0
        || [dict get $partialtimes queuetime] > 0.5
      } {
      if {$url eq "/register/"} {
        set color unexpected
      } elseif {$conntime > 7000} {
        set color red
      } elseif {$conntime > 5000} {
        set color orange
      } else {
        set color yellow
      }
      incr ::count(longcalls:$color)

      if {!$::native_slow_log} {
        #
        # Add query to URL, truncate in case it is not too long.
        #
        set ql [string length $query]
        if {$ql > 0} {
          if {$ql < 80} {
            set loggedUrl $url?$query
          } else {
            set loggedUrl $url?[string range $query 0 77]...
          }
        } else {
          set loggedUrl $url
        }

        #
        # Log to log/long-calls.log. Append the connection thread name,
        # which is also the request identifier used in the access log.
        # Keep the existing fields in place for readers of older records.
        #
        if {[catch {:log [list $loggedUrl $partialtimes $key $pa $content_type $pool [ns_thread name]]} errorMsg]} {
          ns_log error "long-call error: $errorMsg"
        }
      }

    }
    next
  }

  #
  # Simple means for banning users, e.g. performing too eager
  # requests.  Requests from banned users receive a "duplicate
  # request" reply.
  #
  ::nx::Class create BanUser
  # BanUser instproc throttle_check {requestKey pa url conn_time content_type community_id {context ""}} {
  #   #if {$requestKey eq 37958315} {return [list 0 0 1]}
  #   #if {[string match "155.69.25.*" $pa]} {return [list 0 0 1]}
  #   next
  # }

  # Initialization already runs in this thread. A synchronous self-send
  # would dispatch queued requests before the classes below are ready.
  throttler object mixins set {BanUser TraceLongCalls}

  ############################
  # A simple counter class, which is able to aggregate values in some
  # higher level counters (report_to) and to keep statistics in form
  # of a trend and max values)
  # Retain these class definitions for API Browser source and doc refreshes.
  set createDocumentedClass {{class definition} {
    set keepcmds [::nsf::configure keepcmds]
    ::nsf::configure keepcmds 1
    try {
      ::nx::Class create $class -superclass ::throttle_mod::State $definition
    } finally {
      ::nsf::configure keepcmds $keepcmds
    }
  }}

  ::apply $createDocumentedClass ::Counter {
    # This class holds the counted statistics so they do not have to be computed
    # all the time from the list of requests.
    #
    # The statistics holding objects are instances of this class and initialized and called after
    # the timeoutMS
    #
    # @param report Report type of the instance. This could e.g. be hours and minutes
    # @param timeoutMS How often are the statistics for this report computed
    # @param stats stats keeps nr_stats_elements highest values with timestamp.
    # These hold a list of lists of the actual stats in the form {time value}.
    # Time is given like "Thu Sep 13 09:17:30 CEST 2007".
    # This is used for displaying the maximum values
    # @param trend  trend keeps nr_trend_elements most recent values. This is used for displaying the graphics
    # @param c counter
    # @param logging If set to 1 the instance current value is logged to the counter.log file
    # @param nr_trend_elements Number of data points that are used for the trend calculation. The default of 48 translates into "48 minutes" for the Views per minute or 48 hours for the views per hour.
    # @param nr_stats_elements Number of data points for the stats values. The default of 5 will give you the highest datapoints over the whole period.
    # @script packages/xotcl-request-monitor/tcl/throttle_mod-procs.tcl

    :property report
    :property timeoutMs
    :property {stats ""}
    :property {last ""}
    :property {trend ""}
    :property {c 0}
    :property {logging 0}
    :property nr_trend_elements
    :property nr_stats_elements
  }

  Counter public object method set_in_all_instances {var value} {
    # A helper function to set in all (direct or indirect) instances
    # an instance variable to the same value. This is used here
    # in combination with changing parameters
    # @script packages/xotcl-request-monitor/tcl/throttle_mod-procs.tcl
    foreach object [:info instances -closure] {
      $object set $var $value
    }
  }

  Counter public method ++ {} {
    incr :c
  }
  Counter public method end {} {
    if {[info exists :report]} {
      ${:report} incr c ${:c}
    }
    :finalize ${:c}
    set :c 0
  }


  Counter public method log_to_file {timestamp label value} {
    set server [ns_info server]
    counter.log write "$timestamp -- $server $label $value"
  }

  Counter public method add_value {timestamp n} {
    #
    # trend keeps nr_trend_elements most recent values
    #
    lappend :trend $n
    set lt [llength ${:trend}]
    if {$lt > ${:nr_trend_elements}} {
      set :trend [lrange ${:trend} $lt-${:nr_trend_elements} end]
    }
    #
    # stats keeps nr_stats_elements highest values with timestamp
    #
    lappend :stats [list $timestamp $n]
    set :stats [lrange [lsort -real -decreasing -index 1 ${:stats}] 0 ${:nr_stats_elements}-1]
  }
  Counter public method finalize {n} {
    if {[info exists :to]} {
      after cancel ${:to}
      #
      # update statistics
      #
      set now [clock format [clock seconds]]
      :add_value $now $n
      #
      # log if necessary
      #
      catch {if {${:logging}} {:log_to_file $now [current object] $n}}
      #
    } else {
      ns_log notice "request-monitor: [current object] has no timeout defined"
    }
    set :to [after ${:timeoutMs} [list [current object] end]]
  }

  Counter public method init {} {
    if {![info exists :nr_trend_elements]} {set :nr_trend_elements [trend-elements]}
    if {![info exists :nr_stats_elements]} {set :nr_stats_elements [max-stats-elements]}
    set :to [after ${:timeoutMs} [list [current object] end]]
    next
  }
  Counter public method destroy {} {
    if {[info exists :to]} {after cancel ${:to}}
    next
  }

  Counter create hours -timeoutMs [expr {60000*60}] -logging 1
  Counter create minutes -timeoutMs 60000 -report hours -logging 1
  Counter create seconds -timeoutMs 1000 -report minutes

  minutes public object method end {} {
    #
    # Delete overactive counters.
    #
    unset -nocomplain :ov
    next
  }

  # The counter user_count_day just records the number of active user
  # per day. It differs from other counters by keeping track of a pair
  # of values (authenticated and non-authenticated).

  Counter create user_count_day -timeoutMs [expr {71000*60}] -logging 1
  user_count_day public object method end {} {
    lassign [throttle users nr_users_per_day] ip auth
    set now [clock format [clock seconds]]
    #
    # The counter logs its intrinsic value (:c) anyhow, which are the
    # authenticated users. We also want to record the number of
    # unauthenticated users, and do this here manually.
    #
    :log_to_file $now [current object]-non-auth $ip
    set :c $auth
    #
    # Perform as well bookkeeping (per default once per hour)
    #
    Users perDayCleanup
    next
  }

  ::nx::Class create MaxCounter -superclass Counter {
    :property {metric nr_active}
  }
  MaxCounter public method end {} {
        set :c [Users ${:metric}]
        if {[info exists :report]} {
          if {[${:report} set c] < ${:c}} {
            ${:report} set c ${:c}
          }
        }
        :finalize ${:c}
        set :c 0
      }

  MaxCounter create user_count_hours -timeoutMs [expr {60000*60}] -logging 1
  MaxCounter create user_count_minutes -timeoutMs 60000 -report user_count_hours -logging 1

  MaxCounter create authenticated_count_hours   -metric nr_authenticated -timeoutMs [expr {60000*60}] -logging 1
  MaxCounter create authenticated_count_minutes -metric nr_authenticated -timeoutMs 60000 \
      -report authenticated_count_hours -logging 1

  ::nx::Class create AvgCounter -superclass Counter {
    :property {t 0}
    :property {atleast 1}
  }
  AvgCounter public method end {} {
        if {${:c} > 0} {
          set avg [expr {int(${:t} * 1.0 / ${:c})}]
        } else {
          set avg 0
        }
        if {[info exists :report]} {
          ${:report} incr c ${:c}
          ${:report} incr t ${:t}
        }
        :finalize $avg
        set :c 0
        set :t 0
      }

  ::nx::Class create UrlCounter -superclass AvgCounter {
    :property {truncate_check 10}
    :property {max_urls 0}
  }
  UrlCounter object mixins set ::throttle_mod::State
  UrlCounter set seconds [clock seconds]

  UrlCounter public method add_url_stat {url ms requester} {
    #ns_log notice "UrlCounter.add_url_stat($url,$ms,$requester)"
    :++
    # :log "[self proc] $url /$ms/ $requester (${:c})"
    incr :t $ms
    #
    # Set up a value for the right ordering in last 100.  We take the
    # difference in seconds since start, multiply by 10000 (there
    # should be no overflow); there should be less than this number
    # requests per minute.
    #
    set now [clock seconds]
    set order [expr {($now - [[current class] set seconds]) * 10000 + ${:c}}]
    set :last100([expr {$order%99}]) [list $now $order $url $ms $requester]

    set has_param [regexp {^(.*)[?]} $url _ url]
    if {$has_param} {set url $url?...}

    ### Add statistics
    incr :stat($url) $ms
    incr :cnt($url)
  }

  UrlCounter public method last100  {} {
    array get :last100
  }
  UrlCounter public method flush_url_stats {} {
    :log "flush_url_stats"
    unset -nocomplain :stat
    unset -nocomplain :cnt
  }
  UrlCounter public method url_stats {} {
    set result [list]
    foreach url [array names :stat] {
      lappend result [list $url [set :stat($url)] [set :cnt($url)]]
    }
    set result [lsort -real -decreasing -index 1 $result]
    return $result
  }
  UrlCounter public method check_truncate_stats {} {
    #
    # Truncate statistics if necessary.
    #
    set max [max-url-stats]
    if {$max>1} {
      set result [:url_stats]
      set l [llength $result]
      for {set i $max} {$i < $l} {incr i} {
        set url [lindex $result $i 0]
        unset :stat($url) :cnt($url)
      }
      set result [lrange $result 0 $max-1]
      return $result
    }
    return ""
  }
  UrlCounter public method cleanup_stats {} {
    #
    # We use the timer to check other parameters as well here.
    #
    set time_window [time-window]
    if {$time_window != [throttler timeWindow]} {
      throttler timeWindow $time_window
      after 0 [list Users purge_access_stats]
    }
    return ""
  }
  UrlCounter public method report_url_stats {} {
    set stats [:check_truncate_stats]
    if {$stats eq ""} {
      set stats [:url_stats]
    }
    return $stats
  }
  UrlCounter public method finalize args {
    next
    #
    # Each time the timer runs out, perform the cleanup.
    #
    if {[info exists :cleanup_timer]} {after cancel ${:cleanup_timer}}
    set :cleanup_timer [after 0 [list [current object] cleanup_stats]]
  }
  UrlCounter public method destroy {} {
    if {[info exists :cleanup_timer]} {after cancel ${:cleanup_timer}}
    next
  }

  #
  # Create UrlCounter instances
  #
  UrlCounter create response_time_hours \
      -timeoutMs [expr {60000*60}] \
      -atleast 500 \
      -logging 1
  UrlCounter create response_time_minutes \
      -timeoutMs 60000 \
      -report response_time_hours \
      -atleast 100 \
      -logging 1

  #
  # Class for the user tracking

  set usersDefinition {
    # This class is responsible for the user tracking and is defined only
    # in a separate Tcl thread named <code>throttle</code>.
    # For each minute within the specified <code>time-window</code> an instance
    # of this class exists keeping various statistics.
    # When a minute ends the instance dropping out of the
    # time window is destroyed. The procs of this class can be
    # used to obtain various kinds of information.
    #
    # @author Gustaf Neumann
    # @cvs-id $Id$
    # @script packages/xotcl-request-monitor/tcl/throttle_mod-procs.tcl

    :property point_in_time
    :public method point_in_time {} {return ${:point_in_time}}
  }
  if {$preserveUsers} {
    ::Users eval $usersDefinition
    ::nsf::var::set ::Users __cmd(__initblock) $usersDefinition
  } else {
    ::apply $createDocumentedClass ::Users $usersDefinition
  }
  unset usersDefinition
  unset createDocumentedClass
  set usersInitBlock [::nsf::var::set ::Users __cmd(__initblock)]
  Users object mixins set ::throttle_mod::State

  #
  # Make sure to always provide initialized aggregated values in case
  # that "dump read" fails to initialized these.
  #
  if {!$preserveUsers} {
    Users set ip24 0
    Users set auth24 0
    Users set peer_count 0
    Users set retirement_queue {}
    Users set retirement_serial 0
  }

  Users public object method active {-full:switch}  {
    # Return a list of lists containing information about current
    # users. If the switch 'full' is used this list contains these users
    # who have used the server within the monitoring time window (per
    # default: 10 minutes). Otherwise, just a list of requesters
    # (user_ids or peer addresses for unauthenticated requests) is
    # returned.
    #
    # If "-full" is used for each requester the last peer address, the
    # last timestamp, the number of hits, a list of values for the
    # activity calculations and the number of ip-switches the user is
    # returned.
    #
    # The activity calculations are performed on base of an exponential
    # smoothing algorithm which is calculated through an aggregated
    # value, a timestamp (in minutes) and the number of hits in the
    # monitored time window.
    #
    # @return list with detailed user info
    # @script packages/xotcl-request-monitor/tcl/throttle_mod-procs.tcl
    set inactive [:inactive_retirements]
    set result {}
    set retiring [expr {[array size ::throttle_mod::minute_retirements] > 0}]
    foreach key [array names :user_records] {
      lassign [set :user_records($key)] peer references smooth switches
      if {$peer eq "" || ($inactive ne {} && [dict exists $inactive $key])} {
        continue
      }
      if {$full} {
        set hits [expr {[info exists :hits($key)] ? [set :hits($key)] : 0}]
        if {$retiring && $references ne ""} {
          incr hits -[:pending_retired_hits $key]
        }
        lappend result [list $key $peer \
                            [expr {[info exists :timestamp($key)] ? [set :timestamp($key)] : 0}] \
                            $hits [expr {$smooth eq "" ? 0 : $smooth}] \
                            [expr {$switches eq "" ? 0 : $switches}]]
      } else {
        lappend result $key
      }
    }
    return $result
  }
  Users public object method unknown { obj args } {
    :log "unknown called with $obj $args"
  }
  Users public object method nr_active {} {
    # @return number of active users (in time window)
    # @script packages/xotcl-request-monitor/tcl/throttle_mod-procs.tcl
    return [expr {${:peer_count} - [dict size [:inactive_retirements]]}]
  }
  Users public object method nr_authenticated {} {
    # @return number of authenticated users (in time window)
    # @script packages/xotcl-request-monitor/tcl/throttle_mod-procs.tcl
    return [lindex [:nr_users_time_window] 1]
  }

  # Users ad_proc nr_users_time_window {} {
  #   @return number of different IP addresses and authenticated users (in time window)
  # } {
  #   set ip 0; set auth 0
  #   foreach i [array names :pa] {
  #     if {[::xo::is_ip $i]} {incr ip} {incr auth}
  #   }
  #   return [list $ip $auth]
  # }

  Users public object method nr_users_time_window {} {
    # @return number of different IP addresses and authenticated users (in time window)
    # @script packages/xotcl-request-monitor/tcl/throttle_mod-procs.tcl
    set ip 0; set auth 0; set reverseAuthDict {}; set ipDict {}
    #
    # Build the authenticated peer lookup used to avoid counting the
    # same peer again as anonymous.
    #
    set inactive [:inactive_retirements]
    foreach {k record} [array get :user_records] {
      set v [lindex $record 0]
      if {$v eq "" || ($inactive ne {} && [dict exists $inactive $k])} {
        continue
      }
      if {[::xo::is_ip $k]} {
        lappend ipDict $k $v
      } else {
        lappend reverseAuthDict $v $k
        incr auth
      }
    }
    #
    # Don't count cases from the ipDict which are already counted in
    # for the auth cases. This assumes that from one IP address, there
    # is never a person connected authenticated and not authenticated
    # at the same time in the give time window. If it is, it is
    # ignored in the statistics.
    #
    foreach {k v} $ipDict {
      if {![dict exists $reverseAuthDict $v]} {
        incr ip
      }
    }
    return [list $ip $auth]
  }

  Users public object method user_is_active {uid} {
    # @param uid Request key
    # @return Boolean indicating whether the user is active.
    # @script packages/xotcl-request-monitor/tcl/throttle_mod-procs.tcl
    :settle_retired_user $uid
    return [expr {[lindex [:user_record $uid] 0] ne ""}]
  }

  Users public object method hits {uid} {
    # @param uid request key
    # @return Number of hits by this user (in time window)
    # @script packages/xotcl-request-monitor/tcl/throttle_mod-procs.tcl
    :settle_retired_user $uid
    if {[info exists :hits($uid)]} {
      return [set :hits($uid)]
    } else {
      return 0
    }
  }
  Users public object method last_pa {uid} {
    # @param uid request key
    # @return last peer address of the specified users
    # @script packages/xotcl-request-monitor/tcl/throttle_mod-procs.tcl
    :settle_retired_user $uid
    return [lindex [:user_record $uid] 0]
  }
  # Keep the timestamp shards outside Users so that a hot reload can
  # recreate the class without copying the large last-seen table.
  namespace eval ::throttle_mod::timestamps {}
  array set ::throttle_mod::minute_retirements {}

  Users public object method last_click {uid} {
    upvar #0 ::throttle_mod::timestamps::shard[expr {[zlib crc32 $uid] & 255}] entries
    return [expr {[info exists entries($uid)] ? $entries($uid) : 0}]
  }

  Users public object method record_click {key when} {
    upvar #0 ::throttle_mod::timestamps::shard[expr {[zlib crc32 $key] & 255}] entries
    if {![info exists entries($key)]} {
      if {[::xo::is_ip $key]} {
        incr :ip24
      } else {
        incr :auth24
        set ::throttle_mod::timestamps::authenticated($key) 1
      }
    }
    set entries($key) $when
  }

  Users public object method forget_click {key} {
    upvar #0 ::throttle_mod::timestamps::shard[expr {[zlib crc32 $key] & 255}] entries
    if {[info exists entries($key)]} {
      unset entries($key)
      if {[::xo::is_ip $key]} {
        incr :ip24 -1
      } else {
        incr :auth24 -1
        unset -nocomplain ::throttle_mod::timestamps::authenticated($key)
      }
    }
  }

  Users public object method timestamp_count {} {
    set count 0
    for {set shard 0} {$shard < 256} {incr shard} {
      incr count [array size ::throttle_mod::timestamps::shard$shard]
    }
    return $count
  }

  Users public object method last_requests {uid} {
    :settle_retired_user $uid
    set urls {}
    if {[lindex [:user_record $uid] 0] ne ""} {
      foreach i [Users info instances] {
        if {[$i exists urls($uid)]} {
          foreach u [$i set urls($uid)] { lappend urls $u }
        }
      }
      set urls [lsort -index 0 $urls]
    }
    return $urls
  }

  Users public object method active_communities {} {
    foreach i [Users info instances] {
      lappend communities \
          [list [$i point_in_time] [$i array names in_community]]
      foreach {c names} [$i array get in_community] {
        lappend community($c) $names
      }
    }
    return [array get community]
  }

  Users public object method nr_active_communities {} {
    foreach i [Users info instances] {
      foreach c [$i array names in_community] {
        set community($c) 1
      }
    }
    set n [array size community]
    return [incr n -1];   # subtract "non-community" with empty string id
  }

  Users public object method in_community {community_id} {
    set users [list]
    foreach i [Users info instances] {
      if {[$i exists in_community($community_id)]} {
        set time [$i point_in_time]
        foreach u [$i set in_community($community_id)] {
          lappend users [list $time $u]
        }
      }
    }
    return $users
  }

  Users public object method current_object {} {
    set now   [clock seconds]
    set mkey  [expr { ($now / 60) % [throttler timeWindow]}]
    set obj   [current object]::users::$mkey

    if {$mkey ne ${:last_mkey}} {
      if {${:last_mkey} ne ""} {:purge_access_stats}
      # create or recreate the container object for that minute
      if {[nsf::is object $obj]} {
        :retire_minute $obj $now
      }
      Users create $obj -point_in_time $now
      set :last_mkey $mkey
    }
    return $obj
  }

  Users public object method purge_access_stats {} {
    set time [clock seconds]
    # purge stale entries (for low traffic)
    set secs [expr {[throttler timeWindow] * 60}]
    if { [info commands [current object]::users::${:last_mkey}] ne ""
         && $time - [[current object]::users::${:last_mkey} point_in_time] > $secs
       } {
      # No requests for a while. All existing minutes have expired.
      foreach element [[current object]::users info children] {
        :retire_minute $element $time
      }
    } else {
      foreach element [[current object]::users info children] {
        if {[$element point_in_time] < $time - $secs} {
          :retire_minute $element $time
        }
      }
    }
  }

  Users public object method retire_minute {obj now} {
    # Release the expired minute's URL and community data immediately.
    # Retain only the hit counts needed to settle its references.
    if {[$obj exists active]} {
      set id [incr :retirement_serial]
      set ::throttle_mod::minute_retirements($id) [$obj set active]
      set :retirement_at($id) $now
      lappend :retirement_queue $id
      if {![info exists :retirement_timer]} {
        set :retirement_timer [after 1 {::Users retirement_slice}]
      }
    }
    $obj unset -nocomplain active
    $obj destroy
  }

  Users public object method settle_retired_user {key} {
    upvar #0 ::throttle_mod::minute_retirements pending
    foreach id ${:retirement_queue} {
      if {[dict exists $pending($id) $key]} {
        set hits [dict get $pending($id) $key]
        dict unset pending($id) $key
        :decrRefCount $key $hits [set :retirement_at($id)]
      }
    }
  }

  Users public object method pending_retired_hits {key} {
    upvar #0 ::throttle_mod::minute_retirements pending
    set total 0
    foreach id ${:retirement_queue} {
      if {[dict exists $pending($id) $key]} {
        incr total [dict get $pending($id) $key]
      }
    }
    return $total
  }

  Users public object method inactive_retirements {} {
    # Account for expired references even when an aggregate is read between
    # slices. Peers with no refcount follow decrRefCount's logout behavior.
    upvar #0 ::throttle_mod::minute_retirements pending
    set inactive {}
    set counts {}
    foreach id ${:retirement_queue} {
      dict for {key hits} $pending($id) {
        lassign [:user_record $key] peer references
        if {$peer ne "" && $references ne ""} {
          dict incr counts $key
          if {[dict get $counts $key] >= $references} {
            dict set inactive $key 1
          }
        }
      }
    }
    return $inactive
  }

  Users public object method retirement_slice {} {
    unset :retirement_timer
    upvar #0 ::throttle_mod::minute_retirements pending
    set start [clock clicks -microseconds]
    set id [lindex ${:retirement_queue} 0]
    set when [set :retirement_at($id)]
    set keys {}
    dict for {key hits} $pending($id) {
      lappend keys $key
      if {[llength $keys] == 64} {break}
    }
    set processed 0
    try {
      foreach key $keys {
        set hits [dict get $pending($id) $key]
        dict unset pending($id) $key
        incr processed
        :decrRefCount $key $hits $when
        if {[clock clicks -microseconds] - $start >= 2000} {break}
      }
    } finally {
      if {[dict size $pending($id)] == 0} {
        unset pending($id) :retirement_at($id)
        set :retirement_queue [lrange ${:retirement_queue} 1 end]
      }
      if {${:retirement_queue} ne {}} {
        set :retirement_timer [after 1 {::Users retirement_slice}]
      }
      if {$processed > 0} {
        lappend ::throttle_mod::timing_retirement $processed \
            [expr {[clock clicks -microseconds] - $start}] 0
      }
    }
  }

  Users public object method finish_retirements {} {
    # Snapshot, reload and shutdown need fully settled accounting.
    set started [clock clicks -microseconds]
    if {[info exists :retirement_timer]} {
      after cancel ${:retirement_timer}
      unset :retirement_timer
    }
    upvar #0 ::throttle_mod::minute_retirements pending
    set keys 0
    foreach id ${:retirement_queue} {
      set when [set :retirement_at($id)]
      incr keys [dict size $pending($id)]
      dict for {key hits} $pending($id) {
        :decrRefCount $key $hits $when
      }
      unset pending($id) :retirement_at($id)
    }
    set :retirement_queue {}
    if {$keys > 0} {
      # The minute objects were already destroyed when queued for retirement.
      lappend ::throttle_mod::timing_retirement $keys \
          [expr {[clock clicks -microseconds] - $started}] 0
    }
    return {}
  }

  Users public object method community_access {requester pa community_id} {
    set obj [:current_object]
    :settle_retired_user $requester
    $obj community_access $requester $pa $community_id
  }

  # A record stores peer, minute references, smoothing, peer switches, and
  # community data in that order. Hits and daily timestamps keep their
  # independent lifetimes.
  Users public object method user_record {key} {
    return [expr {[info exists :user_records($key)] ? [set :user_records($key)] : {{} {} {} {} {}}}]
  }

  Users public object method store_user_record {key record} {
    lassign $record peer
    set oldPeer [lindex [:user_record $key] 0]
    incr :peer_count [expr {($peer ne "") - ($oldPeer ne "")}]
    if {$record eq {{} {} {} {} {}}} {
      unset -nocomplain :user_records($key)
    } else {
      set :user_records($key) $record
    }
  }

  Users public object method set_community {key data} {
    if {![info exists :user_records($key)]} {
      set :user_records($key) {{} {} {} {} {}}
    }
    lset :user_records($key) 4 $data
  }

  Users public object method entered_community {key now community_id data reason} {
    #ns_log notice "=== user $key entered community $community_id at $now reason $reason"
    :set_community $key [dict replace $data \
                            community_id $community_id \
                            community_clicks 1 \
                            community_start $now]
  }

  Users public object method left_community {key pa now community_id data reason} {
    set seconds [expr {$now - [dict get $data community_start]}]
    set clicks [dict get $data community_clicks]
    dict unset data community_start
    dict unset data community_clicks
    dict unset data community_id
    :set_community $key $data
    #ns_log notice "=== user $key left community $community_id at $now reason $reason after $seconds seconds clicks $clicks"
    if {[do_track_activity] && $seconds > 0} {
      xo::job_enqueue [list ::xo::request_monitor_record_community_activity $key $pa $community_id $seconds $clicks $reason]
    }
  }

  Users public object method left_system {key pa now data reason} {
    if {[dict exists $data start]} {
      set seconds [expr {$now - [dict get $data start]}]
      set clicks [dict get $data clicks]
    } else {
      set last [:last_click $key]
      if {$last != 0} {
        set seconds [expr {$now - $last}]
        set clicks 0
      } else {
        ns_log warning "could not determine online duration <$key> <$pa> data <$data>"
        set seconds -1
        set clicks -1
      }
    }
    #ns_log notice "=== user $key left system at $now reason $reason after $seconds seconds clicks $clicks"
    if {[do_track_activity] && $seconds > 0} {
      xo::job_enqueue [list ::xo::request_monitor_record_activity $key $pa $seconds $clicks $reason]
    }
    if {[info exists :user_records($key)]} {
      if {[lindex [set :user_records($key)] 0] ne ""} {
        incr :peer_count -1
      }
      unset :user_records($key)
    }
  }

  Users public method init {} {
    next
    #
    # The following event is a heart-beat just necessary for idle
    # systems. It makes sure that per-minute objects don't hang
    # around much longer than required (maximum 1 second), but that at
    # the same time that last_mkey never points to an invalid object.
    #
    set ms [expr {([time-window] * 60000) + 1000}]
    set :heartbeat [after $ms [list [current class] current_object]]
  }

  Users public method community_access {key pa community_id} {
    set class [current class]
    set now [clock seconds]
    set data [lindex [$class user_record $key] 4]

    if {$data ne ""} {
      #
      # The user was already in a community.
      #
      if {[$class last_click $key] == $now} {
        #
        # ignore clicks less than one-second interval (probably embedded content)
        #
        return
      }
      set old_community_id [dict get $data community_id]
      if {$old_community_id != $community_id} {
        #
        # The user was in a different community.
        #
        Users left_community $key $pa $now $old_community_id $data switch
        dict incr data clicks
        Users entered_community $key $now $community_id $data switch
      } else {
        dict incr data clicks
        dict incr data community_clicks
        $class set_community $key $data
      }
    } else {
      #
      # The user was in no community before.
      #
      set data [list start $now clicks 1]
      Users entered_community $key $now $community_id $data new
    }

    #
    # Keep the currently active users in the per-minute objects.
    #
    set var :user_in_community($key,$community_id)
    if {![info exists $var]} {
      set $var 1
      lappend :in_community($community_id) $key
    }
  }

  Users public method check_pa_change {key pa url} {
    set class [current class]
    set record [$class user_record $key]
    lassign $record oldPeer references smooth switches
    if {$oldPeer ne ""} {
      if {$oldPeer ne $pa} {
        lset record 3 [expr {$switches eq "" ? 1 : $switches + 1}]
        $class store_user_record $key $record
        set timestamp [clock format [clock seconds]]
        switches.log write "$timestamp -- switch -- $key from $oldPeer to $pa $url"
      }
    } else {
      set anonymous [$class user_record $pa]
      if {[lindex $anonymous 0] ne ""} {
        set last [$class last_click $pa]
        if {$last != 0 && [clock seconds] - $last < 60} {
          # Transfer the peer and community while preserving the anonymous
          # minute references until their buckets expire.
          lset record 0 [lindex $anonymous 0]
          if {[lindex $anonymous 4] ne ""} {
            lset record 4 [lindex $anonymous 4]
          }
          $class store_user_record $key $record
          $class record_click $key $last
          lset anonymous 0 {}
          $class store_user_record $pa $anonymous
          $class forget_click $pa
          ns_log notice "UNSET timestamp($pa) turned into timestamp($key)"
        }
      }
    }
  }

  Users public method addKey {key pa url community_id is_embedded_request} {
    #ns_log notice "=== [current object] addKey $key $pa $url '$community_id' $is_embedded_request"
    #
    # This method stores information about the current request partly
    # in the round-robin objects of the specified time windows, and
    # keeps global information in the class objects.
    #
    # key: either user_id or peer address
    # pa:  peer address
    #
    set class [current class]

    # A busy peer can return before its expired minute is drained.
    # Close its old activity before recording the new request.
    if {[array size ::throttle_mod::minute_retirements] > 0} {
      $class settle_retired_user $key
      if {$key ne $pa} {
        $class settle_retired_user $pa
      }
    }
    if {$key ne $pa} {
      :check_pa_change $key $pa $url
    }

    #
    # Increase the number of requests that were issued from the user
    # in the current minute.
    #
    if {[dict get [dict incr :active $key] $key] == 1} {
      #
      # On the first occurrence in the current minute, increment the
      # global reference count
      #
      $class incrRefCount $key $pa
    }

    if {!$is_embedded_request} {
      set blacklisted_url [expr {[string match "/RrdGraphJS/public/*" $url]
                                 || [string match "/munin/*" $url]
                               }]
      #ns_log notice "=== $url black $blacklisted_url, community_access $key $pa $community_id"
      if {!$blacklisted_url} {
        #
        # Register the fact that the user is doing something in the community
        #
        :community_access $key $pa $community_id
      }

      #
      # Handle logout
      #
      if {[string match "*/logout" $url]} {
        set now [clock seconds]
        set data [lindex [$class user_record $key] 4]
        if {[dict exists $data community_id]} {
          Users left_community $key $pa $now [dict get $data community_id] $data logout
        }
        #
        # Logout from the system
        #
        Users left_system $key $pa $now $data logout
      }
    }

    #
    # The array "urls" keeps triples of timestamps, URLs and peer
    # addresses per user.
    #
    lappend :urls($key) [list ${:point_in_time} $url $pa]

    #
    # The global array "hits" keeps overall activity of the user.
    #
    $class incr hits($key)
    $class record_click $key [clock seconds]
    #ns_log notice "[current object] addKey ENDS  $class timestamp($key) [$class set timestamp($key)] counter $counter value [set $counter]"
  }

  Users public method add_view {uid} {
    # :log "#### add_view $uid"
    incr :views($uid)
  }
  Users public object method views_per_minute {uid} {
    set mins 0
    set views 0
    set key views($uid)
    foreach i [Users info instances] {
      if {[$i exists $key]} {
        incr mins
        incr views [$i set $key]
      }
    }
    if {$mins > 0} {
      return [expr {$views*1.0/$mins}]
    }
    return 0
  }

  Users public method destroy {} $throttleUsersDestroyBody
  unset throttleUsersDestroyBody
  Users public object method expSmooth {ts key} {
    set mins [expr {$ts/60}]
    if {![info exists :user_records($key)]} {
      set :user_records($key) {{} {} {} {} {}}
    }
    set smooth [lindex [set :user_records($key)] 2]
    if {$smooth ne ""} {
      lassign $smooth _ aggval lastmins hits
      set mindiff [expr {$mins-$lastmins}]
      if {$mindiff == 0} {
        incr hits
        set retval [expr {$aggval*0.3 + $hits*0.7}]
      } else {
        set aggval [expr {$aggval*pow(0.3,$mindiff) + $hits*0.7}]
        set hits 1
      }
    } else {
      set hits 1
      set aggval 1.0
    }
    if {![info exists retval]} {set retval $aggval}
    lset :user_records($key) 2 [list $retval $aggval $mins $hits]
    return $retval
  }

  Users public object method incrRefCount {key pa} {
    #
    # This method is called whenever the user (key) was seen the first
    # time in the current minute.
    #
    if {![info exists :user_records($key)]} {
      set :user_records($key) {{} {} {} {} {}}
    }
    lassign [set :user_records($key)] peer references
    incr :peer_count [expr {($pa ne "") - ($peer ne "")}]
    lset :user_records($key) 0 $pa
    lset :user_records($key) 1 [expr {$references eq "" ? 1 : $references + 1}]
  }

  Users public object method decrRefCount $throttleDecrRefCountArgs $throttleDecrRefCountBody
  unset throttleDecrRefCountArgs throttleDecrRefCountBody

  Users public object method forget_community {community_id} {
    #
    # Forget all the data about users in a community, meant to be
    # called when a community is being deleted, so that we stop its
    # tracking.
    #
    :finish_retirements
    foreach {key record} [array get :user_records] {
      set data [lindex $record 4]
      if {$data ne "" && [dict get $data community_id] == $community_id} {
        lset record 4 {}
        :store_user_record $key $record
      }
    }
    foreach i [Users info instances] {
      $i unset -nocomplain in_community($community_id)
    }
  }

  Users public object method import_user_records {} {
    # Old checkpoints and the first reload expose each field as an array.
    foreach field {pa refcount expSmooth switches user_in_community} index {0 1 2 3 4} {
      if {[array exists :$field]} {
        foreach {key value} [array get :$field] {
          set record [:user_record $key]
          lset record $index $value
          :store_user_record $key $record
        }
        unset :$field
      }
    }
  }

  Users public object method user_record_checkpoint {} {
    # Keep disk checkpoints compatible with the previous worker layout.
    set started [clock clicks -microseconds]
    set count [array size :user_records]
    set fields {pa {} refcount {} expSmooth {} switches {} user_in_community {}}
    foreach {key record} [array get :user_records] {
      foreach field {pa refcount expSmooth switches user_in_community} value $record {
        if {$value ne ""} {
          dict lappend fields $field $key $value
        }
      }
    }
    set commands {}
    dict for {field entries} $fields {
      if {$entries ne {}} {
        lappend commands [list ::Users array set $field $entries]
      }
    }
    lappend ::throttle_mod::timing_maintenance checkpoint_user_records $count \
        checkpoint_user_records_us [expr {[clock clicks -microseconds] - $started}]
    return $commands
  }

  Users public object method discard_communities {} {
    foreach {key record} [array get :user_records] {
      lset record 4 {}
      :store_user_record $key $record
    }
  }

  Users public object method import_timestamps {} {
    # Old dumps and the first upgrade reload supply an unsharded array.
    if {[array exists :timestamp]} {
      foreach key [array names :timestamp] {
        set when [set :timestamp($key)]
        unset :timestamp($key)
        :record_click $key $when
      }
      unset :timestamp
      return true
    }
    return false
  }

  Users public object method compute_nr_users_per_day {} {
    set :ip24 0
    set :auth24 0
    upvar #0 ::throttle_mod::timestamps::authenticated authenticated
    array unset authenticated
    array set authenticated {}
    for {set shard 0} {$shard < 256} {incr shard} {
      upvar #0 ::throttle_mod::timestamps::shard$shard entries
      foreach key [array names entries] {
        if {[::xo::is_ip $key]} {
          incr :ip24
        } else {
          incr :auth24
          set authenticated($key) 1
        }
      }
    }
    unset -nocomplain ::throttle_mod::timestamps::index_remaining
  }

  Users public object method nr_users_per_day {} {
    return [list ${:ip24} ${:auth24}]
  }

  Users public object method authenticated_users_per_day {} {
    set rows {}
    foreach key [array names ::throttle_mod::timestamps::authenticated] {
      lappend rows [list $key [:last_click $key]]
    }
    return [dict create counts [:nr_users_per_day] rows $rows \
                indexed [expr {![info exists ::throttle_mod::timestamps::index_remaining]}]]
  }

  Users public object method all_users_per_day_page {page} {
    set pageSize 100
    set pageCount [expr {max(1, (${:ip24} + ${:auth24} + $pageSize - 1) / $pageSize)}]
    set page [expr {min(max(1, $page), $pageCount)}]
    set offset [expr {($page - 1) * $pageSize}]
    set rows {}

    # Skip preceding shards by size. Sort keys only in shards that supply
    # rows for this page, in a fixed order independent of array iteration.
    for {set shard 0} {$shard < 256 && [llength $rows] < $pageSize} {incr shard} {
      upvar #0 ::throttle_mod::timestamps::shard$shard entries
      set size [array size entries]
      if {$offset >= $size} {
        incr offset -$size
        continue
      }
      set last [expr {$offset + $pageSize - [llength $rows] - 1}]
      foreach key [lrange [lsort -ascii [array names entries]] $offset $last] {
        lappend rows [list $key $entries($key)]
      }
      set offset 0
    }

    return [dict create counts [:nr_users_per_day] rows $rows page $page pageCount $pageCount]
  }

  Users public object method users_per_day {} {
    set ip {}; set auth {}
    for {set shard 0} {$shard < 256} {incr shard} {
      upvar #0 ::throttle_mod::timestamps::shard$shard entries
      foreach key [array names entries] {
        if {[::xo::is_ip $key]} {
          lappend ip [list $key $entries($key)]
        } else {
          lappend auth [list $key $entries($key)]
        }
      }
    }
    return [list $ip $auth]
  }

  Users public object method time_window_cleanup {} {
    #
    # Purge stale entries (maintenance only)
    #

    set started [clock clicks -microseconds]
    :finish_retirements
    set retired [clock clicks -microseconds]
    set now [clock seconds]
    set maxdiff [expr {[throttler timeWindow] * 60}]

    set snapshotStarted [clock clicks -microseconds]
    set records [array get :user_records]
    set scanStarted [clock clicks -microseconds]
    set scanned [expr {[llength $records] / 2}]
    set lookups 0
    set stale 0
    foreach {key record} $records {
      lassign $record peer references smooth switches data
      if {$peer eq ""} {
        if {$references ne ""} {
          lset record 1 {}
          :store_user_record $key $record
        }
      } else {
        incr lookups
        set last [:last_click $key]
        if {$last == 0 || $now - $last > $maxdiff} {
          incr stale
          :store_user_record $key [list {} {} {} {} $data]
        }
      }
    }
    unset records
    lappend ::throttle_mod::timing_maintenance \
        window_retire_us [expr {$retired - $started}] \
        window_snapshot_us [expr {$scanStarted - $snapshotStarted}] \
        window_scan_us [expr {[clock clicks -microseconds] - $scanStarted}] \
        window_user_records_scanned $scanned window_timestamp_lookups $lookups \
        window_stale_user_records $stale
    return
  }

  Users public object method expire_timestamp_shard {shard cutoff} {
    upvar #0 ::throttle_mod::timestamps::shard$shard entries
    upvar #0 ::throttle_mod::timestamps::authenticated authenticated
    upvar #0 ::throttle_mod::timestamps::index_remaining indexRemaining
    set buildIndex [info exists indexRemaining]
    set scanned [array size entries]
    foreach key [array names entries] {
      if {$entries($key) < $cutoff} {
        unset entries($key)
        if {[::xo::is_ip $key]} {
          incr :ip24 -1
        } else {
          incr :auth24 -1
          unset -nocomplain authenticated($key)
        }
      } elseif {$buildIndex && ![::xo::is_ip $key]} {
        set authenticated($key) 1
      }
    }
    if {$buildIndex && [incr indexRemaining -1] == 0} {
      unset indexRemaining
    }
    lappend ::throttle_mod::timing_maintenance timestamp_shard $shard \
        timestamp_keys_scanned $scanned \
        timestamp_keys_expired [expr {$scanned - [array size entries]}]
    return
  }

  Users public object method expire_next_timestamp_shard {shard} {
    :expire_timestamp_shard $shard [expr {[clock seconds] - 86400}]
    # Yield between shards. A full pass takes about 64 seconds plus
    # time spent on other worker events.
    after 250 [list ::Users expire_next_timestamp_shard [expr {($shard + 1) & 255}]]
  }

  Users public object method perDayCleanup {} {
    # Daily timestamp expiry is handled by the separate shard timer.
    :time_window_cleanup
    set started [clock clicks -microseconds]
    set result [dump write]
    lappend ::throttle_mod::timing_maintenance daily_checkpoint_us \
        [expr {[clock clicks -microseconds] - $started}]
    return $result
  }

  namespace eval throttle_mod {}

  ad_proc -private ::throttle_mod::unmap_pool {
    {-pool slow}
    {-ms}
    method
    url
  } {
    Function within throttle monitor thread for registering pool
    unmapping requests after a specified time. This function has to run
    in this thread to be able to use "::after".
  } {
    if {![info exists ms]} {
      set ms [::map-slow-pool-duration]
    }
    after $ms [list ::xo::unmap_pool -pool $pool $method $url]
    ns_log notice "slow request: mapping of '$url' moved to '$pool' connection pool will be canceled in $ms ms"
  }

  ::throttle_mod::State create dump
  dump set file ${logdir}/throttle-data.dump
  # With no configured key/value pool, keep the file checkpoint.
  set checkpointPool [ns_config ns/server/[ns_info server]/acs/xotcl-request-monitor checkpointpool ""]
  if {$checkpointPool ne "" && [catch {
    if {[info commands ns_db] eq "" || $checkpointPool ni [ns_db pools]} {
      error "pool unavailable"
    }
    set checkpointDb [ns_db gethandle -timeout 1 $checkpointPool]
    if {$checkpointDb eq ""} {
      error "no database handle available"
    }
    try {
      if {[catch {ns_db bindinfo $checkpointDb -types} checkpointTypes] || "scalar" ni $checkpointTypes} {
        error "NaviServer and the database driver must support scalar bindvars"
      }
    } finally {
      ns_db releasehandle $checkpointDb
    }
  } checkpointError]} {
    ns_log warning "request-monitor: using the file checkpoint because pool '$checkpointPool' failed validation ($checkpointError)"
    set checkpointPool ""
  }
  dump set pool $checkpointPool
  unset -nocomplain checkpointPool checkpointDb checkpointTypes checkpointError

  dump object method read_database {} {
    set prefix "throttle-[ns_md5 ${:file}]"
    set db [ns_db gethandle -timeout 1 ${:pool}]
    if {$db eq ""} {error "checkpoint pool has no available handle"}
    try {
      set row [ns_db 0or1row $db "GET $prefix-active"]
      if {$row eq ""} {
        return 0
      }
      lassign [ns_set get $row data] format bank timestamp
      ns_set free $row
      if {$format ne "1" || $bank ni {0 1} || ![string is wideinteger -strict $timestamp] || $timestamp <= 0} {
        error "invalid checkpoint manifest"
      }

      # Read every chunk before changing live state. The file checkpoint
      # can still be used if the database snapshot is incomplete.
      set shards {}
      for {set shard 0} {$shard < 256} {incr shard} {
        set row [ns_db 1row $db "GET $prefix-$bank-$shard"]
        set chunk [ns_set get $row data]
        ns_set free $row
        set entries [lindex $chunk end]
        if {[lrange $entries 0 2] ne [list array set ::throttle_mod::timestamps::shard$shard]
            || [llength $entries] != 4 || [llength [lindex $entries 3]] % 2 != 0
            || ($shard != 0 && [llength $chunk] != 1)} {
          error "invalid checkpoint shard $shard"
        }
        lappend shards [lindex $entries 3]
        if {$shard == 0} {
          set userState [lrange $chunk 0 end-1]
        }
      }
    } finally {
      ns_db releasehandle $db
    }

    foreach command $userState {
      if {([lrange $command 0 1] eq {::Users set} && [llength $command] == 4)
          || ([lrange $command 0 2] eq {::Users array set} && [llength $command] == 5
              && [llength [lindex $command 4]] % 2 == 0)} {
        continue
      }
      error "invalid checkpoint user state"
    }
    foreach command $userState {
      {*}$command
    }
    set shard 0
    foreach entries $shards {
      array set ::throttle_mod::timestamps::shard$shard $entries
      incr shard
    }
    return $timestamp
  }

  dump public object method read {} {
    set timestamp 0
    if {${:pool} ne "" && [catch {set timestamp [:read_database]} errorMsg]} {
      ns_log warning "request-monitor: could not read database checkpoint: $errorMsg"
    }
    if {$timestamp == 0 && [ad_file readable ${:file}]} {
      set timestamp [ad_file mtime ${:file}]
      # in case of disk-full, the file might be damaged, so make sure,
      # we can continue
      if {[catch {source ${:file}} errorMsg]} {
        ns_log error "during source of ${:file}:\n$errorMsg"
      }
    }
    # The dump file data is merged with maybe preexisting data
    # make sure to adjust the counters and timings.
    Users import_user_records
    Users import_timestamps
    Users time_window_cleanup
    Users compute_nr_users_per_day
    #
    # When old data is restored, don't trust user-info unless it is
    # very recent (e.g. younger than 3 munutes)
    #
    if {$timestamp > 0 && [clock seconds] - $timestamp > 180} {
      Users discard_communities
    }
  }
  dump public object method collect {{-live false}} {
    Users finish_retirements
    set cmds [expr {$live ? {} : [Users user_record_checkpoint]}]
    #
    # Dump most variables of the object ::Users
    #
    set o ::Users
    foreach var [$o info vars] {
      #
      # No need to preserve "last_mkey" (just for internal purposes)
      # and "hits" (might be large). __cmd holds class definition metadata,
      # which must come from the current code.
      #
      if {$var in {__cmd last_mkey hits retirement_queue retirement_serial retirement_at retirement_timer}
          || (!$live && $var in {user_records peer_count})} {
        continue
      }

      #
      # The remainder are primarily run time statistics
      #
      if {[$o array exists $var]} {
        lappend cmds [list $o array set $var [$o array get $var]]
      } else {
        lappend cmds [list $o set $var [$o set $var]]
      }
    }
    return $cmds
  }

  dump object method write_chunk {temporary path shard cmds {pool ""}} {
    if {$pool ne ""} {
      set state request-monitor:dump-state
      set bankKey [list $temporary bank]
      set prefix "throttle-[ns_md5 $path]"
      set db [ns_db gethandle -timeout 1 $pool]
      if {$db eq ""} {
        error "checkpoint pool has no available handle"
      }
      try {
        if {$shard == 0} {
          set bank 0
          set row [ns_db 0or1row $db "GET $prefix-active"]
          if {$row ne ""} {
            set bank [expr {[lindex [ns_set get $row data] 1] eq "0" ? 1 : 0}]
            ns_set free $row
          }
          nsv_set $state $bankKey $bank
        } else {
          set bank [nsv_get $state $bankKey]
        }
        set records [list $prefix-$bank-$shard $cmds]
        if {$shard == 255} {
          # Publish only after all chunks have been written.
          lappend records $prefix-active [list 1 $bank [clock seconds]]
        }
        foreach {key data} $records {
          ns_db dml $db -bindvars {PUT :key :data}
        }
      } finally {
        ns_db releasehandle $db
      }
      return
    }
    set mode [expr {$shard == 0 ? {WRONLY CREAT EXCL} : {WRONLY APPEND}}]
    set out [open $temporary $mode 0600]
    try {
      foreach cmd $cmds {
        puts $out $cmd
      }
    } finally {
      close $out
    }
    if {$shard == 255} {
      file rename -force -- $temporary $path
    }
  }

  dump public object method checkpoint_chunk {path temporary shard {pool ""}} {
    set state request-monitor:dump-state
    set pending request-monitor:dump-pending
    if {$shard > 0} {
      if {![nsv_get $state $temporary status]} {return}
      if {$status eq "writing"} {
        after 10 [list ::dump checkpoint_chunk $path $temporary $shard $pool]
        return
      }
    }
    try {
      set started [clock clicks -microseconds]
      set cmds [expr {$shard == 0 ? [:collect] : {}}]
      set var ::throttle_mod::timestamps::shard$shard
      set count [array size $var]
      set copyStarted [clock clicks -microseconds]
      lappend cmds [list array set $var [array get $var]]
      set copyDone [clock clicks -microseconds]
      # Copy this procedure body into the job. The job interpreter need
      # not have the worker's objects and owns all normal file I/O.
      set command [list apply [list {temporary path shard cmds pool} [:info object method body write_chunk]] \
                       $temporary $path $shard $cmds $pool]
      nsv_set $state $temporary writing
      ns_job queue -detached async-cmd [list apply {{command state pending temporary path shard} {
        set keepGoing false
        try {
          {*}$command
          set keepGoing [expr {$shard < 255}]
        } on error {message} {
          ns_log warning "request-monitor: could not write throttle dump: $message"
        } finally {
          if {$keepGoing} {
            nsv_set $state $temporary ready
          } else {
            catch {file delete -- $temporary}
            nsv_unset -nocomplain $state $temporary
            nsv_unset -nocomplain $state [list $temporary bank]
            nsv_incr $pending $path -1
          }
        }
      }} $command $state $pending $temporary $path $shard]
      lappend ::throttle_mod::timing_maintenance \
          checkpoint_shard $shard checkpoint_timestamp_keys $count \
          checkpoint_collect_us [expr {$copyStarted - $started}] \
          checkpoint_copy_us [expr {$copyDone - $copyStarted}] \
          checkpoint_enqueue_us [expr {[clock clicks -microseconds] - $copyDone}]
      if {$shard < 255} {
        after 10 [list ::dump checkpoint_chunk $path $temporary [expr {$shard + 1}] $pool]
      }
    } on error {message} {
      catch {file delete -- $temporary}
      nsv_unset -nocomplain $state $temporary
      nsv_unset -nocomplain $state [list $temporary bank]
      nsv_incr $pending $path -1
      ns_log warning "request-monitor: could not queue throttle dump: $message"
    }
  }

  dump public object method write {{-sync false}} {
    set path ${:file}
    set pending request-monitor:dump-pending
    # Keep one snapshot in flight per file. A shutdown dump can be
    # skipped if an earlier best-effort snapshot is still being written.
    if {[nsv_incr $pending $path] != 1} {
      nsv_incr $pending $path -1
      return
    }

    set temporary $path.[ns_uuid].tmp
    if {!$sync} {
      :checkpoint_chunk $path $temporary 0 ${:pool}
      return
    }
    try {
      for {set shard 0} {$shard < 256} {incr shard} {
        set cmds [expr {$shard == 0 ? [:collect] : {}}]
        set var ::throttle_mod::timestamps::shard$shard
        lappend cmds [list array set $var [array get $var]]
        :write_chunk $temporary $path $shard $cmds ${:pool}
      }
    } on error {message} {
      ns_log warning "request-monitor: could not save throttle dump: $message"
    } finally {
      catch {file delete -- $temporary}
      nsv_unset -nocomplain request-monitor:dump-state [list $temporary bank]
      nsv_incr $pending $path -1
    }
  }

  # initialization of Users class object
  #Users perDayCleanup
  if {$preserveUsers} {
    throttler timeWindow $savedTimeWindow
    unset savedTimeWindow
  } else {
    ::nx::Object create Users::users
    Users set last_mkey ""
  }

  # for debugging purposes: return all running timers
  proc showTimers {} {
    set _ ""
    foreach t [after info] { append _ "$t [after info $t]\n" }
    return $_
  }

  #
  # define a class value, which refreshes itself all "refresh" ms.
  #
  ::nx::Class create Value -superclass ::throttle_mod::State {
    :property {value ""}
    :property {refresh 10000}
    :public method value {} {return ${:value}}
    :public method destroy {} {
      if {[info exists :handle]} {after cancel ${:handle}}
      next
    }
  }
  Value public method updateValue {} {set :handle [after ${:refresh} [list [current object] updateValue]]}

  #
  # Define an object loadAvg.
  #
  # query with: "throttle do loadAvg value"
  #
  Value create loadAvg
  loadAvg public object method updateValue {} {
    set procloadavg /proc/loadavg
    if {[ad_file readable $procloadavg]} {
      set f [open $procloadavg];
      set :value [lrange [read $f] 0 2]
      close $f
    }
    next
  }
  loadAvg updateValue

  set throttleRebuildDone [clock clicks -microseconds]
  if {$throttleInitMode eq "reload"} {
    UrlCounter set seconds $savedUrlEpoch
    foreach counter [Counter info instances -closure] {
      if {[dict exists $savedCounters $counter]} {
        foreach command [dict get $savedCounters $counter] {
          $counter {*}$command
        }
      }
    }
    unset -nocomplain savedCounters savedUrlEpoch counter command
  } else {
    set tail [::util::which tail]
    if {[ad_file readable ${logdir}/counter.log] && $tail ne ""} {
      #
      # Populate the counters from log file
      #
      ns_log notice "+++ request-monitor: initialize counters"

      # Create the file to load. This is per hour = 60*3 + 2 lines
      set number_of_lines [expr {182 * [trend-elements]}]

      try {
        exec $tail -n $number_of_lines ${logdir}/counter.log >${logdir}/counter-new.log
        set f [open $logdir/counter-new.log]
        while {-1 != [gets $f line]} {
          regexp {(.*) -- (.*) ::(.*) (.*)} $line match timestamp server counter value
          #ns_log notice "$counter add_value $timestamp $value"
          if {[nsf::is object $counter]} {
            $counter add_value $timestamp $value
          } elseif {![info exists complain($counter)]} {
            ns_log notice "request-monitor: ignore reload of value $value for counter $counter"
            set complain($counter) 1
          }
        }
      } on error {errorMsg} {
        ns_log Warning "+++ request-monitor: error initializing counters: $errorMsg"
      } finally {
        if {[info exists f]} {
          close $f
          unset f
        }
      }
    }

  }

  set throttleCountersDone [clock clicks -microseconds]
  if {$throttleInitMode eq "reload"} {
    foreach command $savedUsers {
      {*}$command
    }
    unset -nocomplain savedUsers command
    if {!$preserveUsers} {
      Users import_user_records
    }
    if {!$preserveUsers && [Users import_timestamps]} {
      Users compute_nr_users_per_day
    } elseif {![array exists ::throttle_mod::timestamps::authenticated]} {
      # On upgrade, index the existing shards during the regular expiry
      # sweep so the reload can finish without a full scan.
      array set ::throttle_mod::timestamps::authenticated {}
      set ::throttle_mod::timestamps::index_remaining 256
    }
  } else {
    dump read
  }
  # An older checkpoint may still contain the previous class definition.
  ::nsf::var::set ::Users __cmd(__initblock) $usersInitBlock
  unset usersInitBlock

  # This timer belongs to the persistent worker and survives a reload.
  if {$throttleInitMode eq "startup" || ![info exists ::throttle_mod::expiry_started]} {
    after 250 [list ::Users expire_next_timestamp_shard 0]
    set ::throttle_mod::expiry_started true
  }
  set throttleDumpDone [clock clicks -microseconds]

  #
  # Add an exit handler to write out the dump, when this thread goes
  # down.
  #
  ::xotcl::Object setExitHandler {
    ns_log notice "::throttle: shutting down"
    Users finish_retirements
    dump write -sync true
    #
    # Delete all users objects, that will flush all activity data to
    # the tables if configured
    #
    foreach obj [Users info instances] {$obj destroy}

    ns_log notice "::throttle: shutdown complete"
  }

  # These execution traces run in the throttle worker. They see the
  # object calls made by both synchronous sends and the monitor's timers.
  # Accumulate retirement and maintenance details in the outermost call
  # so that nested cleanup and checkpoint steps produce one diagnostic.
  proc ::throttle_mod::worker_timing {target isObject command args} {
    variable timing_depth
    variable timing_started
    variable timing_retirement
    variable timing_maintenance
    variable timing_window
    variable timing_count

    if {[lindex $args end] eq "enter"} {
      if {[incr timing_depth] == 1} {
        set timing_started [clock clicks -microseconds]
        set timing_retirement {}
        set timing_maintenance {}
      }
      return
    }
    if {[incr timing_depth -1] != 0} {
      return
    }

    set finished [clock clicks -microseconds]
    set durationUs [expr {$finished - $timing_started}]
    if {$durationUs < 5000} {
      return
    }
    set now [clock microseconds]
    set window [expr {$now / 5000000}]
    if {$window != $timing_window} {
      set timing_window $window
      set timing_count 0
    }
    if {$timing_count >= 16} {
      return
    }
    incr timing_count

    # Log the registered command and method only, never callback arguments.
    set operation $target
    if {$isObject && ![catch {lindex $command 1} method]
        && [regexp {^[[:alnum:]_:-]{1,48}$} $method]} {
      lappend operation $method
    }
    set fields [list \
        operation $operation started_at_us [expr {$now - $durationUs}] \
        duration_us $durationUs code [lindex $args 0]]
    if {$timing_retirement ne ""} {
      set retiredKeys 0
      set retiredObjects 0
      set retirementUs 0
      foreach {keys elapsedUs objects} $timing_retirement {
        incr retiredKeys $keys
        incr retiredObjects $objects
        incr retirementUs $elapsedUs
      }
      lappend fields retirement_us $retirementUs retired_objects $retiredObjects \
          retired_keys $retiredKeys
    }
    lappend fields {*}$timing_maintenance
    ns_log notice "request-monitor: slow throttle worker $fields"
  }

  set ::throttle_mod::timing_depth 0
  set ::throttle_mod::timing_window -1
  set ::throttle_mod::timed_commands {}
  foreach command {
    ::throttler ::Users ::dump ::loadAvg ::seconds ::minutes ::hours
    ::response_time_minutes ::response_time_hours
    ::user_count_minutes ::user_count_hours
    ::authenticated_count_minutes ::authenticated_count_hours
    ::xo::unmap_pool ::throttle_mod::unmap_pool
  } {
    if {[info commands $command] eq ""} {
      continue
    }
    set isObject [::nsf::is object $command]
    trace add execution $command {enter leave} \
        [list ::throttle_mod::worker_timing $command $isObject]
    lappend ::throttle_mod::timed_commands $command $isObject
  }
  unset command isObject

  # Publish the scoped class and method entries once per initialization.
  set scope [::xo::api scope]
  ::xo::api update_object_doc $scope ::Counter ""
  ::xo::api update_object_doc $scope ::Users ""
  unset scope

  set throttleInitDone [clock clicks -microseconds]
  set throttleRetireTimings {}
  if {$throttleInitMode eq "reload"} {
    set destroyUs [expr {$throttleRetireDone - $throttleRetirementDrainDone}]
    set throttleRetireTimings [list \
        retire_traces_us [expr {$throttleTraceRemovalDone - $throttleInitStart}] \
        retire_drain_us [expr {$throttleRetirementDrainDone - $throttleTraceRemovalDone}] \
        retire_destroy_us $destroyUs retire_destroy_objects $throttleDestroyObjects]
    if {$throttleDestroyWork ne {}} {
      lassign $throttleDestroyWork destroyKeys refCountUs refCountCalls
      lappend throttleRetireTimings retire_destroy_refcount_us $refCountUs \
          retire_destroy_teardown_us [expr {$destroyUs - $refCountUs}] \
          retire_destroy_keys $destroyKeys retire_destroy_refcount_calls $refCountCalls
      unset destroyKeys refCountUs refCountCalls
    }
    unset destroyUs
  }
  ns_log notice "request-monitor: throttle initialization [list \
      mode $throttleInitMode \
      minute_buckets_preserved $preservedMinutes \
      retire_us [expr {$throttleRetireDone - $throttleInitStart}] \
      {*}$throttleRetireTimings \
      snapshot_us [expr {$throttleSnapshotDone - $throttleRetireDone}] \
      {*}$throttleSnapshotTimings \
      rebuild_us [expr {$throttleRebuildDone - $throttleSnapshotDone}] \
      counters_us [expr {$throttleCountersDone - $throttleRebuildDone}] \
      dump_us [expr {$throttleDumpDone - $throttleCountersDone}] \
      finalize_us [expr {$throttleInitDone - $throttleDumpDone}] \
      total_us [expr {$throttleInitDone - $throttleInitStart}]]"
  unset throttleInitMode preserveUsers preservedMinutes throttleInitStart throttleTraceRemovalDone throttleRetirementDrainDone \
      throttleRetireDone throttleRetireTimings throttleDestroyObjects throttleDestroyWork \
      throttleSnapshotDone throttleSnapshotTimings \
      throttleRebuildDone throttleCountersDone throttleDumpDone throttleInitDone

  #ns_log notice "============== Thread initialized ===================="

} -persistent 1 -ad_doc {
  This is a small request-throttle application that handles simple
  DoS-attacks on the server.  A user (request key) is identified
  via ipAddr or some other key, such as an authenticated userid.
  <p>
  XOTcl Parameters for Class <a
  href='/xotcl/show-object?object=%3a%3athrottle+do+%3a%3aThrottle'>Throttle</a>:
  <ul>
  <li><em>timeWindow:</em>Time window for computing detailed statistics; can
  be configured via OpenACS package parameter <code>time-window</code></li>
  <li><em>timeoutMs:</em> Time window to keep statistics for a user</li>
  <li><em>startThrottle:</em> If user requests more than this #, her
  requests are delayed. When larger than toMuch, the parameter is ignored</li>
  <li><em>toMuch:</em> If user requests more than this #, she is kicked out</li>
  </ul>
  The throttler is defined as a class running in a detached thread.
  See <a href='/api-doc/procs-file-view?path=packages/xotcl-core/tcl/40-thread-mod-procs.tcl'>XOTcl
  API for Thread management</a> for more details.
  It can be subclassed to define e.g. different kinds of throttling policies for
  different kind of request keys. Note that the throttle thread itself
  does not block, only the connection thread blocks if necessary (on throttles).
  <p>
  Live minute buckets and user accounting stay in the throttle worker
  across code reloads. Restart checkpoints use the original dump file by
  default. To use Berkeley DB or LMDB, configure a dedicated writable
  key/value pool without duplicate keys and set <code>checkpointpool</code>
  in <code>ns/server/$server/acs/xotcl-request-monitor</code> to its name.
  Database checkpoints require scalar <code>ns_db dml -bindvars</code> support
  in NaviServer and the driver. If the pool fails this check, the monitor
  uses file checkpoints. A file checkpoint can seed the worker if no
  database checkpoint exists.
  <p>
  The controlling thread contains the classes
  <a href='/xotcl/show-object?object=%3a%3athrottle+do+%3a%3aUsers'>Users</a>,
  <a href='/xotcl/show-object?object=%3a%3athrottle+do+%3a%3aThrottle'>Throttle</a>,
  <a href='/xotcl/show-object?object=%3a%3athrottle+do+%3a%3aCounter'>Counter</a>,
  <a href='/xotcl/show-object?object=%3a%3athrottle+do+%3a%3aMaxCounter'>MaxCounter</a>, ...
  @author Gustaf Neumann
  @cvs-id $Id$
}

# The persistent throttle thread is released by ::xotcl::THREAD's
# at-shutdown callback, after connection workers have drained. Request
# interpreter cleanup must not release this shared service.
throttle proc destroy {} {
  ns_log notice "::throttle: destroying object (shutdownpending [ns_info shutdownpending])"
  next
}

#
# Use the feature of connection pool unmapping to determine, if we can
# use "ns_conn partialtimes". We can't use the latter directly, since
# this file is typically loaded from a non-connection thread.
#
if {![::acs::icanuse "ns_conn partialtimes"]} {
  #
  # Older version of NaviServer or AOLserver
  #
  throttle proc partialtimes {} {
    set s [ns_conn start]
    set t [ns_time diff [ns_time get] $s]
    set ms [expr {[ns_time seconds $t]*1000 + [ns_time microseconds $t]/1000}]
    return [list start $s ms $ms runtime [expr {$ms/1000.0}] filtertime 0 queuetime 0 accepttime 0]
  }
} else {
  #
  # Use variant based on "ns_conn partialtimes"
  #
  throttle proc partialtimes {} {
    set s [ns_conn start]
    set d [ns_conn partialtimes]
    set t [ns_time diff [ns_time get] $s]
    lappend d \
        ms [expr {[ns_time seconds $t]*1000 + [ns_time microseconds $t]/1000}] \
        start $s
    return $d
  }
}
throttle proc ms {-start_time} {
  if {![info exists start_time]} {set start_time [ns_conn start]}
  set t [ns_time diff [ns_time get] $start_time]
  set ms [expr {[ns_time seconds $t]*1000 + [ns_time microseconds $t]/1000}]
  return $ms
}

throttle proc get_context {} {
  # :log "--t [info exists :context_initialized] url=[ns_conn url]"
  if {[info exists :context_initialized]} return

  #
  # In case, the connection got terminated due to e.g. invalid URLs
  # earlier, fall back to URL "/" to avoid hard DB errors resulting
  # from the sitemap lookup of the URL.
  #
  if {[ns_conn isconnected]} {
    set :url [ns_conn url]
    #ns_log notice "URL <${:url}> invalid? [regexp  {[^[:print:]]} ${:url}]"
  } else {
    set :url /
  }
  set :method [ns_conn method]

  set :community_id 0
  if {[info exists ::ad_conn(package_id)]} {
    set :community_id [ad_conn subsite_id]
    # :log "--t we have a package_id"
    # ordinary request, ad_conn is initialized
    set package_id [ad_conn package_id]
    ::xo::ConnectionContext require -package_id $package_id -url ${:url}
    if {[info commands dotlrn_community::get_community_id_from_url] ne ""} {
      set community_id [dotlrn_community::get_community_id_from_url -url ${:url}]
      if {$community_id ne ""} {
        set :community_id $community_id
      }
    }
  } else {
    #
    # Requests for /resources/* land here
    #
    # :log "--t we have no package_id , subsite_id ?[info exists ::ad_conn(subsite_id)] [ns_conn url]"
    ::xo::ConnectionContext require -url ${:url}
  }

  set :requester [::xo::cc requester]
  set :user      [::xo::cc user]
  set :query     [ad_conn query]
  set :pa        [ad_conn peeraddr]
  if {${:query} ne ""} {
    append :url ?${:query}
  }
  #ns_log notice log "### setting url to ${:url} Q=${:query}"
  #xo::show_stack
  set :context_initialized 1
  # :log "--i leaving [ns_conn url] vars=[lsort [info vars]]"
}

throttle ad_proc check {} {

  This method should be called once per request that is monitored.  It
  should be called after authentication such we have already the
  userid if the user is authenticated.

} {
  #set t0 [clock milliseconds]

  :get_context
  # :log "### check"

  #
  # We could as well pass the whole header set via
  #
  #  {*}[ns_set array [ns_conn headers]]
  #
  # but since this code is time critical, just pass the information
  # actually needed.
  #
  set hdrs [ns_conn headers]
  lassign [:throttle_check ${:requester} ${:pa} ${:url} \
               [ns_conn start] [ns_guesstype [ns_conn url]] ${:community_id} \
               [list \
                    pool [ns_conn pool] \
                    Sec-Fetch-Dest [ns_set iget $hdrs Sec-Fetch-Dest] \
                    X-Requested-With [ns_set iget $hdrs X-Requested-With] \
                    Range [ns_set iget $hdrs Range] \
                   ]] \
      toMuch ms repeat

  #set t1 [clock milliseconds]

  #
  # result == 0 OK
  # result < 0 blocked
  # result > 0 This web server is only open for interactive usage
  #

  if {$repeat eq ""} {
    :log "invalid result from throtte thread. Server is probably shutting down"
    set result -1
  } elseif {$repeat > 0} {
    :add_statistics repeat ${:requester} ${:pa} ${:url} ${:query}
    if {$repeat > 1} {
      set result 1
    } else {
      set result -1
    }
  } elseif {$toMuch} {
    :log "*** we have to refuse user ${:requester} with $toMuch requests"
    :add_statistics reject ${:requester} ${:pa} ${:url} ${:query}
    set result $toMuch
  } elseif {$ms} {
    :log "*** we have to block user ${:requester} for $ms ms"
    :add_statistics throttle ${:requester} ${:pa} ${:url} ${:query}
    after $ms
    :log "*** continue for user ${:requester}"
    set result 0
  } else {
    set result 0
  }
  #set tend [clock milliseconds]
  #if {$tend - $t0 > 500} {
  #  ns_log warning "throttle_filter slow, can lead to filter time >1sec: total time [expr {$tend - $t0}], t1 [expr {$t1 - $t0}]"
  #}

  return $result
}
####
# The following procs are forwarder to the monitoring thread
# for convenience.
####
throttle forward statistics              %self do throttler %proc
throttle forward url_statistics          %self do throttler %proc
throttle forward add_url_stat            %self do throttler %proc
throttle forward flush_url_stats         %self do throttler %proc
throttle forward report_url_stats        %self do throttler %proc
throttle forward add_statistics          %self do throttler %proc
throttle forward throttle_check          %self do throttler %proc
throttle forward last100                 %self do throttler %proc
throttle forward thread_avgs             %self do throttler %proc
throttle forward off                     %self do throttler set do_throttle 0
throttle forward on                      %self do throttler set do_throttle 1
throttle forward running                 %self do throttler %proc
throttle forward server_threads          %self do throttler %proc
throttle forward nr_running              %self do throttler array size running_url
throttle forward trend                   %self do %1 set trend
throttle forward max_values              %self do %1 set stats
throttle forward purge_access_stats      %self do Users %proc
throttle forward users                   %self do Users
throttle forward views_per_minute        %self do Users %proc
throttle forward user_is_active          %self do Users %proc

####
# the next procs are for the filters (registered from the -init file)
####
throttle proc postauth args {
  # :log "+++ [self proc] [ad_conn url] auth ms [:partialtimes] [ns_conn isconnected]"
  # :do set ::cookies(${:requester}) [ns_set get [ns_conn headers] Cookie]
  set r [:check]
  if {$r < 0} {
    set url ${:url}

    catch {ns_log notice "blocked request for user ${:user} Sec-Fetch-Dest [ns_set iget [ns_conn headers] Sec-Fetch-Dest] url ${:url}"}
    catch { ns_log notice ".... [ns_set array [ns_conn  headers]]" }

    ns_return 429 text/html "
      <h1>[_ xotcl-request-monitor.repeated_operation]</h1>
      [_ xotcl-request-monitor.operation_blocked]<p>"
    return filter_return
  } elseif {$r > 0} {
    ns_return 429 text/html "
      <h1>Invalid Operation</h1>
      This web server is only open for interactive usage.<br>
      Automated copying and mirroring is not allowed!<p>
      Please slow down your requests...<p>"
    return filter_return
  } else {
    # :log "-- filter_ok"
    return filter_ok
  }
}
throttle proc trace args {
  set entered [clock clicks -microseconds]
  # :log "+++ [self proc] <$args> [ad_conn url] [:partialtimes] [ns_conn isconnected]"
  #
  # OpenACS bypasses for requests to /resources the user filter,
  # therefore, the pre- or postauth are not called in these cases, but
  # only trace.  So we have to make sure we have the needed context
  # here.
  #
  :get_context
  set contextDone [clock clicks -microseconds]

  set pool [ns_conn pool]
  set statArgs [list ${:method} ${:url} [:partialtimes] ${:requester} ${:pa} \
                    [ns_set iget [ns_conn outputheaders] Content-Type] $pool]
  set submitted [clock clicks -microseconds]
  set timing [:do throttler timed_add_url_stat $submitted {*}$statArgs]
  set returned [clock clicks -microseconds]
  unset :context_initialized

  set roundTripUs [expr {$returned - $submitted}]
  set traceUs [expr {$returned - $entered}]
  if {($roundTripUs >= 10000 || $traceUs >= 100000)
      && $contextDone >= $entered && $submitted >= $contextDone
      && $returned >= $submitted} {
    # Share one budget across connection workers. Only slow calls touch
    # the shared counters, and each new bucket removes stale entries.
    set array request-monitor:trace-timing:[ns_info server]
    set bucket [expr {[clock seconds] / 5}]
    set count [nsv_incr $array $bucket]
    if {$count == 1} {
      foreach old [nsv_array names $array] {
        if {$old < $bucket - 1} {
          nsv_unset -nocomplain $array $old
        }
      }
    }
    if {$count <= 16} {
      set operation [expr {$roundTripUs >= 10000 ? "add_url_stat" : "throttle trace"}]
      set submittedAt [expr {[clock microseconds] - ([clock clicks -microseconds] - $submitted)}]
      set fields [list pool [expr {$pool eq "" ? "default" : $pool}] \
                      context_us [expr {$contextDone - $entered}] \
                      prepare_us [expr {$submitted - $contextDone}] \
                      total_us $roundTripUs trace_us $traceUs submitted_at_us $submittedAt]
      lassign $timing started finished
      if {$started ne "" && $started >= $submitted && $finished >= $started && $returned >= $finished} {
        lappend fields wait_us [expr {$started - $submitted}] \
            execution_us [expr {$finished - $started}] return_us [expr {$returned - $finished}]
      }
      ns_log notice "request-monitor: slow $operation $fields"
    }
  }
  return filter_ok
}

throttle proc community_access {community_id} {
  :get_context
  if {${:community_id} eq ""} {
    :users community_access ${:requester} ${:pa} $community_id
  }
}

namespace eval ::xo {

  ad_proc -private ::xo::unmap_pool {
    {-pool slow}
    method
    url
  } {
    ns_server -pool $pool unmap -noinherit [list $method $url]
    ns_log notice "slow request: mapping of ' $method $url' to pool $pool canceled"
  }

  ad_proc -private ::xo::remap_pool {
    {-threshold 3.0}
    {-except {/ /dotlrn/ /dotlrn}}
    {-pool slow}
    -runtime
    method
    url
  } {

    Function for dynamically managing connection pool mappings.  When
    a connection pool "slow", is defined, and the query took longer
    than "threshold" seconds, and the URL is not 'except' list, then
    move this request to the "slow" pool.

  } {
    if {$runtime > $threshold
        && [::acs::icanuse "ns_server unmap"]
        && $pool in [ns_server pools]
        && [ns_server mapped [list $method $url]] eq ""
        && $url ni $except
      } {
      ns_server -pool $pool map -noinherit [list $method $url]
      ns_log notice "slow request: '$url' moved to '$pool' connection pool"

      #
      # In case, we are executing in the throttle monitor thread, call
      # the register unmap function directly, otherwise instruct the
      # monitor thread to do so.
      #
      set prefix [expr {[ns_thread name] eq "::throttle" ? {} : {::throttle do}}]
      {*}$prefix ::throttle_mod::unmap_pool -pool $pool $method $url
    }
  }

  ad_proc -private ::xo::pool_remap_watchdog {{-maxWaiting 50} {-maxRunning 100} {-excludePools bots}} {

    Watchdoc function to ensure liveliness of the server.

    This watchdog checks every minute the running jobs and maps very
    slow requests to the slow pool (if configured) to avoid that the
    default pool is getting filled up with more stuck requests.

    The watchdog is managed via an ad_schedule_proc started from the
    init-procs.

  } {
    foreach s [ns_info servers] {
      #
      # Check default connection pool and remap slow request to the
      # "slow" pool when defined.
      #
      if {"slow" in [ns_server pools]} {
        set reqs [ns_server -server $s -pool "" active]
        foreach req $reqs {
          set runtime [lindex $req end-1]
          if {$runtime >= 3.0} {
            set method [lindex $req 3]
            set url [lindex $req 4]
            ns_log notice "CALL TRY REMAP ::xo::remap_pool -runtime $runtime $method $url"
            ::xo::remap_pool -pool slow -runtime $runtime $method $url
          }
        }
      }
      #
      # Check queueing situation for every connection pool and report
      # to sysadmin when things pile up.
      #
      set message ""
      foreach pool [ns_server -server $s pools] {
        if {$pool in $excludePools} {
          continue
        }
        if {[catch {ns_server -server $s -pool $pool active -timings} reqs]} {
          set reqs [ns_server -server $s -pool $pool active]
        }
        set waiting [ns_server -server $s -pool $pool waiting]
        set running [llength $reqs]
        if {$waiting >= $maxWaiting || $running >= $maxRunning} {
          set threadInfo [ns_server -server $s -pool $pool threads]
          lappend threadInfo waiting $waiting
          set poolName [expr {$pool eq "" ? "default" : "'$pool'"}]
          set observedAt [clock format [clock seconds] -format {%Y-%m-%d %H:%M:%S %z}]
          set requestLines {}
          foreach req $reqs {
            set timings [lindex $req 7]
            set line [lrange $req 0 6]
            if {[dict exists $timings phase]} {
              lappend line phase [dict get $timings phase]
              foreach phase {queue filter run} {
                set value [dict get $timings $phase]
                if {$value eq ""} {
                  set label n/a
                } else {
                  set label 0s
                  foreach {scale unit} {1.0 s 0.001 ms 0.000001 µs} {
                    if {$value >= $scale} {
                      set scaled [format %.2f [expr {$value / $scale}]]
                      set label [string trimright [string trimright $scaled 0] .]$unit
                      break
                    }
                  }
                }
                lappend line $phase $label
              }
            }
            lappend requestLines $line
          }
          set message ""
          append message \
              "Observed at: $observedAt" \n \
              "Server '$s' on [ad_system_name]: " \
              "more than $maxWaiting requests are waiting " \
              "in connection pool $poolName ($threadInfo)" \n \
              "Currently running requests:" \n \
              "   " [join $requestLines "\n   "] \n
        }
      }
      if {$message ne ""} {
        ns_log warning $message
        try {
          #
          # Try to send a mail to the webmaster and include a link to
          # the recommended nsstats location.
          #
          acs_mail_lite::send -send_immediately \
              -to_addr [ad_host_administrator] \
              -from_addr [ad_system_owner] \
              -subject "High load warning on [ad_system_name]" \
              -body "$message\nVisit:  [ad_url]/admin/nsstats"
        } on error {errorMsg} {
          ns_log error "Could not send high-load warning: $errorMsg"
        }
      }
    }
  }

  ad_proc -private is_ip {key} {
    Classify a request monitor key as an IP address when it contains a dot
    or colon. This is a heuristic for keys already collected by the monitor.
    @param key Request monitor key.
    @return Boolean classification.
  } {
    expr { [string match "*.*" $key] || [string match "*:*" $key] }
  }

  #
  # Check, if we have a NaviServer with the atomic ns_set operation
  # with the "-reset" option
  #
  #    "nsv_set ?-default? ?-reset? ?--? array key ?value?"
  #
  # available. If so, implement an async job-queue with little
  # overhead based on it.
  #
  catch {nsv_set} errMsg
  if {[string match *-reset* $errMsg]} {
    #
    # Yes, we have the "-reset" option.
    #
    ad_proc -private job_enqueue {cmd} {
      Queue a request monitor command for asynchronous execution.
      @param cmd Command and its arguments as a Tcl list.
    } {
      nsv_lappend request_monitor jobs $cmd
    }

    proc job_dequeue {} {
      foreach cmd [nsv_set -reset request_monitor jobs {}] {
        {*}$cmd
      }
    }

  } else {
    #
    # Older version of NaviServer, so the classic approach via "ns_job
    # queue -detached async-cmd ...."
    #
    ad_proc -private job_enqueue {cmd} {
      Queue a request monitor command for asynchronous execution.
      @param cmd Command and its arguments as a Tcl list.
    } {
      ns_job queue -detached async-cmd $cmd
    }
  }

  ad_proc -private request_monitor_user_info {key} {
  } {
    if {[nsf::is integer $key]} {
      #
      # It looks like a user_id
      #
      set person [person::get_person_info -person_id $key]
      if {[dict exists $person last_name]} {
        set user_label "[dict get $person last_name], [dict get $person first_names]"
        set user_url [acs_community_member_url -user_id $key]
      } else {
        #
        # Maybe, the user was deleted in the meanwhile
        #
        set user_label "Unknown user_id $key"
        set user_url ""
      }
    } else {
      # it was an IP address
      set user_label $key
      set user_url ""
    }
    return [list label $user_label url $user_url]
  }

  proc request_monitor_record_activity {key pa seconds clicks reason} {
    if {[::xo::is_ip $key]} {
      set user_id -1
    } else {
      set user_id $key
    }
    xo::dc dml add_activity {
      insert into request_monitor_activities (user_id, peer_address, start_time, end_time, clicks, reason)
      values (:user_id, :pa,  now() - :seconds * INTERVAL '1 second', now(), :clicks, :reason)
    }
  }

  proc request_monitor_record_community_activity {key pa community_id seconds clicks reason} {
    if {[::xo::is_ip $key]} {
      set user_id -1
    } else {
      set user_id $key
    }
    xo::dc dml add_community_activity {
      insert into request_monitor_community_activities (user_id, peer_address, community_id, start_time, end_time, clicks, reason)
      values (:user_id, :pa, :community_id, now() - :seconds * INTERVAL '1 second', now(), :clicks, :reason)
    }
  }

  if {[::parameter::get_from_package_key \
           -package_key "xotcl-request-monitor" \
           -parameter "do_track_activity" \
           -default "off"]
    } {
    #
    # Data model for the activity statistics of a full session
    #
    ::xo::db::require table request_monitor_activities {
      user_id      {integer references parties(party_id) on delete cascade}
      peer_address text
      start_time   timestamptz
      end_time     timestamptz
      clicks       integer
      reason       text
    }
    ::xo::db::require index -table request_monitor_activities -col user_id
    ::xo::db::require index -table request_monitor_activities -col start_time -using btree
    ::xo::db::require index -table request_monitor_activities -col end_time -using btree

    #
    # Data model for per-community / per-subsite activity statistics
    #
    # we had previously an FK on community_id to acs_objects:
    #
    #     community_id {integer references acs_objects(object_id) on delete cascade}
    #
    # When a user deletes a community, then also the traces of this
    # activity in the community will be deleted, although the fact
    # that the users did something there will be flushed as well. This
    # can be a problem, when communities are created and deleted
    # frequently. Furthermore, during deletion FK violations might
    # have appeared for the deleting user.
    #
    ::xo::db::require table request_monitor_community_activities {
      user_id      {integer references parties(party_id) on delete cascade}
      peer_address text
      community_id integer
      start_time   timestamptz
      end_time     timestamptz
      clicks       integer
      reason       text
    }
    ::xo::db::require index -table request_monitor_community_activities -col user_id
    ::xo::db::require index -table request_monitor_community_activities -col start_time -using btree
    ::xo::db::require index -table request_monitor_community_activities -col end_time -using btree
    ::xo::db::require index -table request_monitor_community_activities -col community_id
  }
}

# Local variables:
#    mode: tcl
#    tcl-indent-level: 2
#    indent-tabs-mode: nil
# End:
