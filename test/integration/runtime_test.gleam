// IMPORTS ---------------------------------------------------------------------

@target(erlang)
import gleam/dict
@target(erlang)
import gleam/dynamic
@target(erlang)
import gleam/erlang/atom.{type Atom}
@target(erlang)
import gleam/erlang/process.{type Pid}
@target(erlang)
import gleam/int
@target(erlang)
import gleam/json
@target(erlang)
import gleam/list
@target(erlang)
import lustre
@target(erlang)
import lustre/component
@target(erlang)
import lustre/effect
@target(erlang)
import lustre/element/html
@target(erlang)
import lustre/event
@target(erlang)
import lustre/internals/mutable_map
@target(erlang)
import lustre/runtime/server/runtime
@target(erlang)
import lustre/runtime/transport
@target(erlang)
import lustre/server_component
@target(erlang)
import lustre/vdom/patch
@target(erlang)
import lustre/vdom/path
@target(erlang)
import lustre_test

// CLIENT INTERACTION TESTS ----------------------------------------------------

@target(erlang)
pub fn client_connect_test() {
  use <- lustre_test.test_filter("client_connect_test")
  use client, _ <- with_erlang_runtime

  assert process.receive_forever(client)
    == transport.mount(
      True,
      True,
      [],
      [],
      [],
      dict.new(),
      view(0),
      mutable_map.new(),
    )
}

@target(erlang)
pub fn client_send_event_test() {
  use <- lustre_test.test_filter("client_send_event_test")
  use client, runtime <- with_erlang_runtime

  // Discard the `Mount` message
  let _ = process.receive_forever(client)

  let click = transport.event_fired(incr, "click", dynamic.nil())

  runtime.ClientDispatchedMessage(click) |> lustre.send(to: runtime)

  let patch =
    patch.new(0, 0, [patch.replace_text("1")], [])
    |> patch.add_parent(1)
    |> patch.add_parent(0)
    |> patch.add_parent(0)

  assert process.receive_forever(client)
    == transport.reconcile(patch, mutable_map.new())
}

@target(erlang)
pub fn client_send_multiple_events_test() {
  use <- lustre_test.test_filter("client_send_multiple_events_test")
  use client, runtime <- with_erlang_runtime

  // Discard the `Mount` message
  let _ = process.receive_forever(client)

  let click = transport.event_fired(incr, "click", dynamic.nil())

  runtime.ClientDispatchedMessage(click) |> lustre.send(to: runtime)
  runtime.ClientDispatchedMessage(click) |> lustre.send(to: runtime)

  // Discard the first `Reconcile` message
  let _ = process.receive_forever(client)

  let patch =
    patch.new(0, 0, [patch.replace_text("2")], [])
    |> patch.add_parent(1)
    |> patch.add_parent(0)
    |> patch.add_parent(0)

  assert process.receive_forever(client)
    == transport.reconcile(patch, mutable_map.new())
}

// EFFECT MESSAGE TESTS --------------------------------------------------------

@target(erlang)
pub fn effect_send_event_test() {
  use <- lustre_test.test_filter("effect_send_event_test")
  use client, runtime <- with_erlang_runtime

  // Discard the `Mount` message
  let _ = process.receive_forever(client)

  runtime.EffectDispatchedMessage(Incr)
  |> lustre.send(to: runtime)

  let patch =
    patch.new(0, 0, [patch.replace_text("1")], [])
    |> patch.add_parent(1)
    |> patch.add_parent(0)
    |> patch.add_parent(0)

  assert process.receive_forever(client)
    == transport.reconcile(patch, mutable_map.new())
}

// SERVER MESSAGE TESTS --------------------------------------------------------

@target(erlang)
pub fn server_emit_event_test() {
  use <- lustre_test.test_filter("server_emit_event_test")
  use client, runtime <- with_erlang_runtime

  // Discard the `Mount` message
  let _ = process.receive_forever(client)

  let click = transport.event_fired(reset, "click", dynamic.nil())

  runtime.ClientDispatchedMessage(click) |> lustre.send(to: runtime)

  // Discard the first `Reconcile` message
  let _ = process.receive_forever(client)

  let emit = transport.emit("reset", json.null())

  assert process.receive_forever(client) == emit
}

// SUBSCRIPTION TESTS ----------------------------------------------------------

@target(erlang)
pub fn deregister_subject_removes_monitor_test() {
  use <- lustre_test.test_filter("deregister_subject_removes_monitor_test")

  let app = lustre.application(init, update, view)
  let assert Ok(runtime) = lustre.start_server_component(app, 0)
  let pid = server_component.pid(runtime)
  let client = process.new_subject()

  let counts = {
    use _ <- list.map([1, 2, 3])

    server_component.register_subject(client) |> lustre.send(to: runtime)
    let registered = count_monitors(pid)

    server_component.deregister_subject(client) |> lustre.send(to: runtime)
    let deregistered = count_monitors(pid)

    #(registered, deregistered)
  }

  lustre.shutdown() |> lustre.send(to: runtime)

  assert counts == [#(1, 0), #(1, 0), #(1, 0)]
}

@target(erlang)
pub fn deregister_unknown_subject_does_nothing_test() {
  use <- lustre_test.test_filter("deregister_unknown_subject_does_nothing_test")

  let disconnected = process.new_subject()
  let update = fn(model, _) {
    process.send(disconnected, Nil)
    #(model, effect.none())
  }

  let app =
    lustre.component(init, update, view, [component.on_disconnect(Reset)])
  let assert Ok(runtime) = lustre.start_server_component(app, 0)
  let client = process.new_subject()

  // This subject was never registered, so `on_disconnect` should not fire.
  server_component.deregister_subject(client) |> lustre.send(to: runtime)
  assert process.receive(disconnected, 50) == Error(Nil)

  // Deregistering twice should only fire `on_disconnect` once.
  server_component.register_subject(client) |> lustre.send(to: runtime)
  server_component.deregister_subject(client) |> lustre.send(to: runtime)
  server_component.deregister_subject(client) |> lustre.send(to: runtime)
  assert process.receive(disconnected, 1000) == Ok(Nil)
  assert process.receive(disconnected, 50) == Error(Nil)

  lustre.shutdown() |> lustre.send(to: runtime)
}

// UTILS -----------------------------------------------------------------------

@target(erlang)
/// Count how many times the given process is monitoring the calling process.
///
fn count_monitors(pid: Pid) -> Int {
  // This is a synchronous call, so any messages we've already sent will have been
  // handled by the time it returns.
  let _ = get_state(pid)
  let #(_, monitors) = process_info(pid, atom.create("monitors"))

  list.count(monitors, fn(monitor) { monitor.1 == process.self() })
}

@target(erlang)
@external(erlang, "sys", "get_state")
fn get_state(pid: Pid) -> dynamic.Dynamic

@target(erlang)
@external(erlang, "erlang", "process_info")
fn process_info(pid: Pid, item: Atom) -> #(Atom, List(#(Atom, Pid)))

@target(erlang)
fn with_erlang_runtime(run_test) {
  let app = lustre.application(init, update, view)
  let assert Ok(runtime) = lustre.start_server_component(app, 0)
  let client = process.new_subject()

  server_component.register_subject(client) |> lustre.send(to: runtime)

  run_test(client, runtime)

  server_component.deregister_subject(client) |> lustre.send(to: runtime)

  lustre.shutdown() |> lustre.send(to: runtime)
}

// COUNTER APP -----------------------------------------------------------------

@target(erlang)
fn init(count) {
  #(count, effect.none())
}

@target(erlang)
type Message {
  Incr
  Decr
  Reset
}

@target(erlang)
fn update(model, message) {
  case message {
    Incr -> #(model + 1, effect.none())
    Decr -> #(model - 1, effect.none())
    Reset -> #(0, event.emit("reset", json.null()))
  }
}

@target(erlang)
const incr = "0" <> path.separator_element <> "2"

@target(erlang)
const reset = "0" <> path.separator_element <> "3"

@target(erlang)
fn view(model) {
  html.div([], [
    html.button([event.on_click(Decr)], [html.text("-")]),
    html.p([], [html.text(int.to_string(model))]),
    html.button([event.on_click(Incr)], [html.text("+")]),
    html.button([event.on_click(Reset)], [html.text("reset")]),
  ])
}
