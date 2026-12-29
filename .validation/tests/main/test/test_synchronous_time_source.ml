open! Core
open! Async_kernel
module Event = Synchronous_time_source.Event

let%expect_test "a periodic event reschedules itself to the present" =
  let time_source = Synchronous_time_source.create ~now:Time_ns.epoch () in
  let runs = ref 0 in
  let event = ref None in
  let callback () =
    incr runs;
    if !runs = 2
    then
      Event.reschedule_at
        time_source
        (Option.value_exn !event)
        (Synchronous_time_source.now time_source)
  in
  event := Some (Event.at_intervals time_source (Time_ns.Span.of_sec 1.) callback);
  for _ = 1 to 4 do
    let result =
      Synchronous_time_source.advance_by_alarms_by time_source (Time_ns.Span.of_sec 1.)
    in
    printf
      "ok: %b, scheduled: %b\n"
      (Or_error.is_ok result)
      (Event.is_scheduled (Option.value_exn !event))
  done;
  [%expect
    {|
    ok: true, scheduled: true
    ok: true, scheduled: true
    ok: true, scheduled: true
    ok: true, scheduled: true
    |}]
;;
