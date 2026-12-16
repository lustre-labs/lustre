// IMPORTS ---------------------------------------------------------------------

import gleam/dict.{type Dict}
import gleam/dynamic/decode.{type Decoder}
import gleam/erlang/process.{type Monitor, type Selector, type Subject}
import gleam/json.{type Json}
import gleam/set.{type Set}
import lustre/effect.{type Effect}
import lustre/runtime/transport.{type ClientMessage, type ServerMessage}
import lustre/vdom/cache.{type Cache}
import lustre/vdom/vnode.{type Element}

@target(erlang)
import gleam/dynamic.{type Dynamic}
@target(erlang)
import gleam/function
@target(erlang)
import gleam/list
@target(erlang)
import gleam/option.{type Option}
@target(erlang)
import gleam/otp/actor.{type Next, type StartError}
@target(erlang)
import gleam/result
@target(erlang)
import lustre/internals/constants
@target(erlang)
import lustre/vdom/diff.{diff}

@target(javascript)
import gleam/option
@target(javascript)
import gleam/otp/actor.{type StartError}

// STATE -----------------------------------------------------------------------

pub type ServerComponent(message) =
  Subject(Message(message))

pub type State(model, message) {
  State(
    //
    self: Subject(Message(message)),
    selector: Selector(Message(message)),
    base_selector: Selector(Message(message)),
    //
    model: model,
    update: fn(model, message) -> #(model, Effect(message)),
    view: fn(model) -> Element(message),
    config: Config(message),
    //
    vdom: Element(message),
    cache: Cache(message),
    providers: Dict(String, Json),
    //
    subscribers: Dict(Subject(ClientMessage(message)), Monitor),
    callbacks: Set(fn(ClientMessage(message)) -> Nil),
  )
}

pub type Config(message) {
  Config(
    open_shadow_root: Bool,
    adopt_styles: Bool,
    attributes: Dict(String, fn(String) -> Result(message, Nil)),
    properties: Dict(String, Decoder(message)),
    contexts: Dict(String, Decoder(message)),
    on_connect: option.Option(message),
    on_disconnect: option.Option(message),
  )
}

@target(erlang)
pub fn start(
  name: Option(process.Name(Message(message))),
  init: fn(start_args) -> #(model, Effect(message)),
  update: fn(model, message) -> #(model, Effect(message)),
  view: fn(model) -> Element(message),
  config: Config(message),
  start_args: start_args,
) -> Result(actor.Started(Subject(Message(message))), StartError) {
  actor.new_with_initialiser(1000, fn(self) {
    let #(model, effect) = init(start_args)
    let vdom = view(model)
    let cache = cache.from_node(vdom)
    let base_selector =
      process.new_selector()
      |> process.select(self)
      |> process.select_monitors(fn(down) { MonitorReportedDown(down.monitor) })

    let state =
      State(
        self:,
        selector: base_selector,
        base_selector:,
        //
        model:,
        update:,
        view:,
        config:,
        //
        vdom:,
        cache:,
        providers: dict.new(),
        //
        subscribers: dict.new(),
        callbacks: set.new(),
      )

    handle_effect(self, effect)

    actor.initialised(state)
    |> actor.selecting(base_selector)
    |> actor.returning(self)
    |> Ok
  })
  |> actor.on_message(loop)
  |> case name {
    option.Some(name) -> actor.named(_, name)
    option.None -> function.identity
  }
  |> actor.start
}

@target(javascript)
pub fn start(
  _,
  _,
  _,
  _,
  _,
  _,
) -> Result(actor.Started(Subject(Message(message))), StartError) {
  Error(actor.InitFailed("Not Erlang"))
}

// UPDATE ----------------------------------------------------------------------

pub type Message(message) {
  ClientDispatchedMessage(message: ServerMessage)
  ClientRegisteredSubject(client: Subject(ClientMessage(message)))
  ClientDeregisteredSubject(client: Subject(ClientMessage(message)))
  ClientRegisteredCallback(callback: fn(ClientMessage(message)) -> Nil)
  ClientDeregisteredCallback(callback: fn(ClientMessage(message)) -> Nil)
  //
  EffectAddedSelector(selector: Selector(Message(message)))
  EffectDispatchedMessage(message: message)
  EffectEmitEvent(name: String, data: Json)
  EffectProvidedValue(key: String, value: Json)
  EffectRequestedContextSubscription(key: String, decoder: Decoder(message))
  EffectRemovedContextSubscription(key: String)
  //
  MonitorReportedDown(monitor: Monitor)
  //
  SystemRequestedShutdown
}

@target(erlang)
fn loop(
  state: State(model, message),
  message: Message(message),
) -> Next(State(model, message), Message(message)) {
  case message {
    ClientDispatchedMessage(message:) -> {
      let next = handle_client_message(state, message)
      let diff = diff(state.cache, state.vdom, next.vdom)

      let message = transport.reconcile(diff.patch, cache.memos(diff.cache))
      let _ = broadcast(state.subscribers, state.callbacks, message)

      actor.continue(State(..next, cache: diff.cache))
    }

    ClientRegisteredSubject(client:) ->
      case dict.has_key(state.subscribers, client) {
        True -> actor.continue(state)
        False -> {
          case process.subject_owner(client) {
            Error(_) -> actor.continue(state)
            Ok(pid) -> {
              let monitor = process.monitor(pid)
              let subscribers = dict.insert(state.subscribers, client, monitor)

              process.send(
                client,
                transport.mount(
                  open_shadow_root: state.config.open_shadow_root,
                  will_adopt_styles: state.config.adopt_styles,
                  observed_attributes: dict.keys(state.config.attributes),
                  observed_properties: dict.keys(state.config.properties),
                  requested_contexts: dict.keys(state.config.contexts),
                  provided_contexts: state.providers,
                  vdom: state.vdom,
                  memos: cache.memos(state.cache),
                ),
              )

              case state.config.on_connect {
                option.None -> Nil
                option.Some(message) ->
                  process.send(state.self, EffectDispatchedMessage(message:))
              }

              actor.continue(State(..state, subscribers:))
            }
          }
        }
      }

    ClientDeregisteredSubject(client:) ->
      case dict.get(state.subscribers, client) {
        Error(_) -> actor.continue(state)
        Ok(monitor) -> {
          process.demonitor_process(monitor)

          let subscribers = dict.delete(state.subscribers, client)

          case state.config.on_disconnect {
            option.None -> Nil
            option.Some(message) ->
              process.send(state.self, EffectDispatchedMessage(message:))
          }

          actor.continue(State(..state, subscribers:))
        }
      }

    ClientRegisteredCallback(callback:) ->
      case set.contains(state.callbacks, callback) {
        True -> actor.continue(state)
        False -> {
          let callbacks = set.insert(state.callbacks, callback)

          callback(transport.mount(
            open_shadow_root: state.config.open_shadow_root,
            will_adopt_styles: state.config.adopt_styles,
            observed_attributes: dict.keys(state.config.attributes),
            observed_properties: dict.keys(state.config.properties),
            requested_contexts: dict.keys(state.config.contexts),
            provided_contexts: state.providers,
            vdom: state.vdom,
            memos: cache.memos(state.cache),
          ))

          case state.config.on_connect {
            option.None -> Nil
            option.Some(message) ->
              process.send(state.self, EffectDispatchedMessage(message:))
          }

          actor.continue(State(..state, callbacks:))
        }
      }

    ClientDeregisteredCallback(callback:) ->
      case set.contains(state.callbacks, callback) {
        False -> actor.continue(state)
        True -> {
          let callbacks = set.delete(state.callbacks, callback)

          case state.config.on_disconnect {
            option.None -> Nil
            option.Some(message) ->
              process.send(state.self, EffectDispatchedMessage(message:))
          }

          actor.continue(State(..state, callbacks:))
        }
      }

    EffectAddedSelector(selector:) -> {
      let base_selector = process.merge_selector(state.base_selector, selector)
      let selector = process.merge_selector(state.selector, selector)

      actor.continue(State(..state, base_selector:, selector:))
      |> actor.with_selector(selector)
    }

    EffectDispatchedMessage(message:) -> {
      let #(model, effect) = state.update(state.model, message)
      let vdom = state.view(model)
      let diff = diff(state.cache, state.vdom, vdom)

      handle_effect(state.self, effect)

      let message = transport.reconcile(diff.patch, cache.memos(diff.cache))
      let _ = broadcast(state.subscribers, state.callbacks, message)

      actor.continue(State(..state, model:, vdom:, cache: diff.cache))
    }

    EffectEmitEvent(name:, data:) -> {
      let _ =
        broadcast(
          state.subscribers,
          state.callbacks,
          transport.emit(name, data),
        )

      actor.continue(state)
    }

    EffectProvidedValue(key:, value:) -> {
      let providers = case dict.get(state.providers, key) {
        // we do not need to broadcast an update if the provided value is the same.
        Ok(old_value) if old_value == value -> state.providers

        Ok(_) | Error(_) -> {
          let _ =
            broadcast(
              state.subscribers,
              state.callbacks,
              transport.provide(key, value),
            )

          dict.insert(state.providers, key, value)
        }
      }

      actor.continue(State(..state, providers:))
    }

    EffectRequestedContextSubscription(key:, decoder:) -> {
      let message = transport.subscribe(key)
      let _ = broadcast(state.subscribers, state.callbacks, message)

      let config =
        Config(
          ..state.config,
          contexts: dict.insert(state.config.contexts, key, decoder),
        )

      actor.continue(State(..state, config:))
    }

    EffectRemovedContextSubscription(key:) -> {
      let message = transport.unsubscribe(key)
      let _ = broadcast(state.subscribers, state.callbacks, message)

      let config =
        Config(
          ..state.config,
          contexts: dict.delete(state.config.contexts, key),
        )

      actor.continue(State(..state, config:))
    }

    MonitorReportedDown(monitor:) -> {
      let subscribers =
        dict.filter(state.subscribers, fn(_, m) { m != monitor })

      actor.continue(State(..state, subscribers:))
    }

    SystemRequestedShutdown -> {
      let _ =
        dict.each(state.subscribers, fn(_, monitor) {
          process.demonitor_process(monitor)
        })

      actor.stop()
    }
  }
}

@target(erlang)
fn handle_client_message(
  state: State(model, message),
  message: ServerMessage,
) -> State(model, message) {
  case message {
    transport.Batch(messages:, ..) ->
      list.fold(messages, state, handle_client_message)

    transport.AttributeChanged(name:, value:, ..) ->
      case handle_attribute_change(state.config.attributes, name, value) {
        Error(_) -> state
        Ok(message) -> {
          let #(model, effect) = state.update(state.model, message)
          let vdom = state.view(model)

          handle_effect(state.self, effect)

          State(..state, model:, vdom:)
        }
      }

    transport.PropertyChanged(name:, value:, ..) ->
      case handle_property_change(state.config.properties, name, value) {
        Error(_) -> state
        Ok(message) -> {
          let #(model, effect) = state.update(state.model, message)
          let vdom = state.view(model)

          handle_effect(state.self, effect)

          State(..state, model:, vdom:)
        }
      }

    transport.EventFired(path:, name:, event:, ..) ->
      case cache.handle(state.cache, path, name, event) {
        #(cache, Error(_)) -> State(..state, cache:)
        #(cache, Ok(handler)) -> {
          let #(model, effect) = state.update(state.model, handler.message)
          let vdom = state.view(model)

          handle_effect(state.self, effect)

          State(..state, model:, vdom:, cache:)
        }
      }

    transport.ContextProvided(key:, value:, ..) -> {
      case dict.get(state.config.contexts, key) {
        Error(_) -> state
        Ok(decoder) -> {
          case decode.run(value, decoder) {
            Error(_) -> state
            Ok(context) -> {
              let #(model, effect) = state.update(state.model, context)
              let vdom = state.view(model)

              handle_effect(state.self, effect)

              State(..state, model:, vdom:)
            }
          }
        }
      }
    }
  }
}

@target(erlang)
fn handle_attribute_change(
  attributes: Dict(String, fn(String) -> Result(message, Nil)),
  name: String,
  value: String,
) -> Result(message, Nil) {
  case dict.get(attributes, name) {
    Error(_) -> constants.error_nil
    Ok(handler) -> handler(value)
  }
}

@target(erlang)
fn handle_property_change(
  properties: Dict(String, Decoder(message)),
  name: String,
  value: Dynamic,
) -> Result(message, Nil) {
  case dict.get(properties, name) {
    Error(_) -> constants.error_nil
    Ok(decoder) -> decode.run(value, decoder) |> result.replace_error(Nil)
  }
}

@target(erlang)
fn handle_effect(
  self: Subject(Message(message)),
  effect: Effect(message),
) -> Nil {
  let send = process.send(self, _)
  let dispatch = fn(message) { send(EffectDispatchedMessage(message:)) }
  let emit = fn(name, data) { send(EffectEmitEvent(name:, data:)) }
  let provide = fn(key, value) { send(EffectProvidedValue(key:, value:)) }
  let subscribe = fn(key, decoder) {
    send(EffectRequestedContextSubscription(key:, decoder:))
  }
  let unsubscribe = fn(key) { send(EffectRemovedContextSubscription(key:)) }

  let select = fn(selector) {
    selector
    |> process.map_selector(EffectDispatchedMessage)
    |> EffectAddedSelector
    |> send
  }

  let internals = fn() { dynamic.nil() }

  effect.perform(
    effect,
    dispatch,
    emit,
    select,
    internals,
    provide,
    subscribe,
    unsubscribe,
  )
}

@target(erlang)
fn broadcast(
  clients: Dict(Subject(ClientMessage(message)), Monitor),
  callbacks: Set(fn(ClientMessage(message)) -> Nil),
  message: ClientMessage(message),
) -> Nil {
  let _ = dict.each(clients, fn(client, _) { process.send(client, message) })
  let _ = set.each(callbacks, fn(callback) { callback(message) })

  Nil
}
