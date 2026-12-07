// IMPORTS ---------------------------------------------------------------------

// 🚨 These imports need to point to the *build* directory. This module will be
// used as the entry module when running esbuild so we *cant* use imports relative
// to src/.

import { Reconciler } from "../../../../build/dev/javascript/lustre/lustre/vdom/reconciler.ffi.mjs";
import {
  adoptStylesheets,
  ContextRequestEvent,
  LustreEvent,
} from "../../../../build/dev/javascript/lustre/lustre/runtime/client/runtime.ffi.mjs";
import {
  version,
  mount_kind,
  reconcile_kind,
  emit_kind,
  provide_kind,
  subscribe_kind,
  unsubscribe_kind,
  attribute_changed_kind,
  property_changed_kind,
  event_fired_kind,
  batch_kind,
  context_provided_kind,
} from "../../../../build/dev/javascript/lustre/lustre/runtime/transport.mjs";

//

export class ServerComponent extends HTMLElement {
  static get observedAttributes() {
    return ["route", "method", "csrf-token", "provides"];
  }

  #shadowRoot;
  #method = "ws";
  #route = null;
  #csrfToken = null;
  #transport = null;
  #adoptedStyleNodes = [];
  #reconciler;
  #remoteObservedAttributes = new Set();
  #remoteObservedProperties = new Set();
  #connected = false;
  #reportedVersionMismatch = false;
  #contexts = new Map();
  #provided = new Set();
  #contextSubscriptions = new Map();

  #observer = new MutationObserver((mutations) => {
    if (!this.#connected) return;

    const attributes = [];

    for (const mutation of mutations) {
      if (mutation.type !== "attributes") continue;
      const name = mutation.attributeName;

      if (this.#remoteObservedAttributes.has(name)) {
        attributes.push([name, this.getAttribute(name)]);
      }
    }

    if (attributes.length === 1) {
      const [name, value] = attributes[0];
      this.#transport?.send({ kind: attribute_changed_kind, name, value });
    } else if (attributes.length) {
      this.#transport?.send({
        kind: batch_kind,
        messages: attributes.map(([name, value]) => ({
          kind: attribute_changed_kind,
          name,
          value,
        })),
      });
    }
  });

  constructor() {
    super();

    this.internals = this.attachInternals();
    this.#observer.observe(this, {
      attributes: true,
    });

    // Listen for context requests from child elements
    this.addEventListener("context-request", (event) => {
      // Verify this is a valid context request event
      if (!event.context || !event.callback) return;
      if (!this.#contexts.has(event.context)) return;

      event.stopImmediatePropagation();

      const context = this.#contexts.get(event.context);

      if (event.subscribe) {
        const unsubscribe = () => {
          context.subscribers = context.subscribers.filter(([callback, _]) => callback !== event.callback);
        };

        context.subscribers.push([event.callback, unsubscribe]);
        event.callback(context.value, unsubscribe);
      } else {
        event.callback(context.value);
      }
    });
  }

  connectedCallback() {}

  attributeChangedCallback(name, prev, next) {
    switch (name) {
      case prev !== next && "route": {
        this.#route = new URL(next, location.href);
        this.#csrfToken = this.#getCsrfToken();
        this.#route.searchParams.set("csrf-token", this.#csrfToken);

        this.#connect();
        return;
      }

      case "method": {
        const normalised = next.toLowerCase();

        if (normalised == this.#method) return;
        if (["ws", "sse", "polling"].includes(normalised)) {
          this.#method = normalised;

          if (this.#method == "ws") {
            if (this.#route.protocol == "https:") this.#route.protocol = "wss:";
            if (this.#route.protocol == "http:") this.#route.protocol = "ws:";
          }

          this.#connect();
        }

        return;
      }

      case "csrf-token": {
        if (prev !== next && this.#connected) {
          this.#transport?.close();
        }

        this.#csrfToken = this.#getCsrfToken();

        if (this.#route) {
          this.#route.searchParams.set("csrf-token", this.#csrfToken);
        }

        if (this.#connected) {
          this.#connect();
        }

        return;
      }

      case prev !== next && "provides": {
        const prevProvided = this.#provided;
        const nextProvided = next ? new Set(next.split(" ").map((s) => s.trim())) : new Set();

        for (const name of prevProvided) {
          const context = this.#contexts.get(name);

          // If there are no subscribers for this (old) context and it's not
          // still provided in the incoming set, then it's safe to remove it
          // from the context map.
          if (context?.subscribers.length == 0 && !nextProvided.has(name)) {
            this.#contexts.delete(name);
          }
        }

        for (const name of nextProvided) {
          // If the name is new we need to provide it in the context map with a
          // default `null` value. When the server component connects in the
          // future
          if (!this.#contexts.has(name)) {
            this.provide(name, null);
          }
        }

        this.#provided = nextProvided;

        return;
      }
    }
  }

  async messageReceivedCallback(data) {
    switch (data.kind) {
      case mount_kind: {
        this.#checkVersion(data.version);

        this.#shadowRoot ??= this.attachShadow({
          mode: data.open_shadow_root ? "open" : "closed",
        });

        while (this.#shadowRoot.firstChild) {
          this.#shadowRoot.firstChild.remove();
        }

        const decodeEvent = (event, path, name, include) => {
          const data = this.#createServerEvent(event, include ?? []);
          return {
            kind: event_fired_kind,
            path,
            name,
            event: data,
          };
        };

        const dispatch = (event, data) => {
          this.#transport?.send(data);
        };

        this.#reconciler = new Reconciler(this.#shadowRoot, decodeEvent, dispatch);

        // Typically, the `attributeChangedCallback` fired immediately when the
        // custom element is created because thats when the initial attributes are
        // set. For a Lustre component that means you receive all those messages
        // at start up.
        //
        // We can't do that for a server component because there's a network in
        // between things, but we can mimic the behaviour by sending the current
        // value of any observed attributes when the connection is first established.
        this.#remoteObservedAttributes = new Set(data.observed_attributes);
        const messages = Array.from(this.#remoteObservedAttributes).flatMap((name) =>
          this.hasAttribute(name)
            ? [
                {
                  kind: attribute_changed_kind,
                  name,
                  value: this.getAttribute(name),
                },
              ]
            : [],
        );

        this.#remoteObservedProperties = new Set(data.observed_properties);

        for (const name of this.#remoteObservedProperties) {
          Object.defineProperty(this, name, {
            get() {
              return this[`_${name}`];
            },

            set(value) {
              this[`_${name}`] = value;
              this.#transport?.send({
                kind: property_changed_kind,
                name,
                value,
              });
            },
          });
        }

        for (const [key, value] of Object.entries(data.provided_contexts)) {
          this.provide(key, value);
        }

        for (const key of [...new Set(data.requested_contexts)]) {
          this.subscribe(key);
        }

        if (messages.length) {
          this.#transport.send({
            kind: batch_kind,
            messages,
          });
        }

        if (data.will_adopt_styles) {
          await this.#adoptStyleSheets();
        }

        this.#reconciler.mount(data.vdom);

        // Once the component is mounted there is finally something displayed on
        // the screen! Occassionally clients will want to know when this happens
        // so they can kick off other work.
        this.dispatchEvent(new CustomEvent("lustre:mount"));

        break;
      }

      case reconcile_kind: {
        this.#reconciler.push(data.patch);

        break;
      }

      case emit_kind: {
        this.dispatchEvent(new LustreEvent(data.name, data.data));

        break;
      }

      case provide_kind: {
        this.provide(data.key, data.value);
        break;
      }

      case subscribe_kind: {
        this.subscribe(data.key);
        break;
      }

      case unsubscribe_kind: {
        this.unsubscribe(data.key);
        break;
      }
    }
  }

  //

  disconnectedCallback() {
    this.unsubscribeAll();

    // Close the transport connection
    if (this.#transport) {
      this.#transport.close();
      this.#transport = null;
    }
  }

  // Context provider method
  provide(key, value) {
    if (!this.#contexts.has(key)) {
      this.#contexts.set(key, { value, subscribers: [] });
    } else {
      const context = this.#contexts.get(key);

      // we don't have to compare here, since the server runtime only provides us values
      // if they are already different.
      context.value = value;

      for (let i = context.subscribers.length - 1; i >= 0; i--) {
        const [subscriber, unsubscribe] = context.subscribers[i];

        // If the subscriber has been garbage collected, we remove it from the
        // list of subscribers.
        if (!subscriber) {
          context.subscribers.splice(i, 1);
          continue;
        }

        // Otherwise, we call the subscriber with the new value and the
        // unsubscribe function.
        subscriber(value, unsubscribe);
      }
    }
  }

  subscribe(key) {
    if (!key) return;

    this.#contextSubscriptions.get(key)?.();
    this.dispatchEvent(
      new ContextRequestEvent(key, (value, unsubscribe) => {
        this.#transport?.send({
          kind: context_provided_kind,
          key,
          value,
        });

        const previousUnsubscribe = this.#contextSubscriptions.get(key);

        // Call the old unsubscribe callback if it has changed. This probably
        // means we have a new provider.
        if (previousUnsubscribe !== unsubscribe) {
          previousUnsubscribe?.();
        }

        this.#contextSubscriptions.set(key, unsubscribe);
      }),
      true,
    );
  }

  unsubscribe(key) {
    this.#contextSubscriptions.get(key)?.();
    this.#contextSubscriptions.delete(key);
  }

  unsubscribeAll() {
    for (const [_, unsubscribe] of this.#contextSubscriptions) {
      unsubscribe?.();
    }

    this.#contextSubscriptions.clear();
  }

  #getCsrfToken() {
    if (this.hasAttribute("csrf-token")) {
      return this.getAttribute("csrf-token") || null;
    } else {
      const meta = document.querySelector('meta[name="csrf-token"]');
      const token = meta?.getAttribute("content");

      return token || null;
    }
  }

  #connect() {
    if (!this.#route || !this.#method) return;
    if (this.#transport) this.#transport.close();

    const onConnect = () => {
      this.#connected = true;
      this.dispatchEvent(new CustomEvent("lustre:connect"), {
        detail: {
          route: this.#route,
          method: this.#method,
        },
      });
    };

    const onMessage = (data) => {
      this.messageReceivedCallback(data);
    };

    const onClose = () => {
      this.#connected = false;

      for (const [key, { subscribers }] of this.#contexts) {
        // If the server component disconnects, we can remove any contexts from
        // the map that do not currently have any subscribers and have not been
        // declared in the `provides` attribute.
        if (!this.#provided.has(key) && subscribers?.length === 0) {
          this.#contexts.delete(key);
        }
      }

      this.dispatchEvent(
        new CustomEvent("lustre:close", {
          detail: {
            route: this.#route,
            method: this.#method,
          },
        }),
      );
    };

    const options = {
      onConnect,
      onMessage,
      onClose,
      csrfToken: this.#csrfToken,
    };

    switch (this.#method) {
      case "ws":
        this.#transport = new WebsocketTransport(this.#route, options);
        break;

      case "sse":
        this.#transport = new SseTransport(this.#route, options);
        break;

      case "polling":
        this.#transport = new PollingTransport(this.#route, options);
        break;
    }
  }

  //

  /** The messages a server component and this runtime send each other are an
   *  implementation detail of Lustre, and their format can change in any release.
   *  If the server is running a different version of Lustre to the one this
   *  runtime was built from then there's no telling what might break, so we make
   *  sure the developer knows about it.
   *
   */
  #checkVersion(serverVersion) {
    if (serverVersion === version || this.#reportedVersionMismatch) return;

    this.#reportedVersionMismatch = true;

    const route = this.getAttribute("route");
    const server = serverVersion
      ? `Lustre v${serverVersion}`
      : "an older version of Lustre";

    console.error(
      `[lustre] The server component at "${route}" is running ${server} but ` +
        `this client runtime is from Lustre v${version}. They need to be the ` +
        `same version or the component may not work correctly.`,
    );
  }

  async #adoptStyleSheets() {
    this.shadowRoot.adoptedStyleSheets = [];

    while (this.#adoptedStyleNodes.length) {
      this.#adoptedStyleNodes.pop().remove();
    }

    this.#adoptedStyleNodes = await adoptStylesheets(this.#shadowRoot);
  }

  /** Server components send the event data as a JSON object over the network to
   *  the server component runtime. Out of the box this would effectively do nothing
   *  because the event object is not serialisable: almost every property is
   *  non-enumerable.
   *
   *  To counter this, users can provide a list of properties they'd like the runtime
   *  to include in the event data. Each property is a dot-separated string that
   *  represents the traversal path to the desired property.
   *
   */
  #createServerEvent(event, include = []) {
    const data = {};

    // For events emit but other Lustre components, we know it's always safe to
    // include the entire `detail` property as-is.
    if (event.isLustreEvent) {
      include.push("detail");
    }

    // It's overwhelmingly likely that if someone is listening for input or change
    // events that they're interested in the value of the input. Regardless of
    // whether they remember to include it in the event, we'll include it for them.
    if (event.type === "input" || event.type === "change") {
      // The boolean "value" of a checkbox is accessed via the target.checked
      // property.
      if (event.target.type === "checkbox") {
        include.push("target.checked");
      } else {
        include.push("target.value");
      }
    }

    // Similarly, it's overwhelmingly likely that if someone is listening for
    // key-related events that they're interested in the input key.
    if (event.type === "keydown" || event.type === "keyup" || event.type === "keypress") {
      include.push("key");
    }

    // We have non-standard handling of the submit event in Lustre. We automatically
    // extract the form fields into a special `formData` property on the event's
    // `detail` field. This is because we need a way for normal Lustre apps to get
    // at this data without needing to go through FFI to construct a `new FormData`
    // themselves – this would be impossible for server components!
    //
    // If the user is handling a submit event they almost definitely want to know
    // about the form's data, so we always include it.
    if (event.type === "submit") {
      include.push("detail.formData");
    }

    for (const property of include) {
      const path = property.split(".");

      for (let i = 0, input = event, output = data; i < path.length; i++) {
        // If we're at the end of the path we just do a straight assignment. If the
        // value at this path is an object it's likely the properties are still
        // unenumerable, but that's what they asked for!
        if (i === path.length - 1) {
          output[path[i]] = input[path[i]];
          break;
        }

        // For every step, we make sure to insert an empty object if we haven't
        // already visited this particular key in the path.
        output = output[path[i]] ??= {};
        input = input[path[i]];
      }
    }

    return data;
  }
}

// TRANSPORT OPTIONS -----------------------------------------------------------

class WebsocketTransport {
  #url;
  #socket;

  #waitingForResponse = false;
  #queue = [];

  #shouldReconnect = true;
  #reconnectDelay = 500;
  #maxReconnectDelay = 10000;

  #onConnect;
  #onMessage;
  #onClose;

  constructor(url, { onConnect, onMessage, onClose }) {
    this.#url = url;
    this.#onConnect = onConnect;
    this.#onMessage = onMessage;
    this.#onClose = onClose;

    this.#connect();
  }

  #connect() {
    this.#socket = new WebSocket(this.#url);
    this.#shouldReconnect = true;
    this.#queue = [];

    this.#socket.onopen = () => {
      this.#reconnectDelay = 500;
      this.#onConnect();
    };

    this.#socket.onmessage = ({ data }) => {
      try {
        this.#onMessage(JSON.parse(data));
      } finally {
        if (this.#queue.length) {
          this.#socket.send(
            JSON.stringify({
              kind: batch_kind,
              messages: this.#queue,
            }),
          );
        } else {
          this.#waitingForResponse = false;
        }

        this.#queue = [];
      }
    };

    this.#socket.onclose = (event) => {
      this.#onClose();

      if (event.code !== 1000 && this.#shouldReconnect) {
        this.#attemptReconnect();
      }
    };
  }

  #attemptReconnect() {
    const reconnect = () => {
      if (!this.#shouldReconnect) return;

      this.#connect();

      this.#reconnectDelay = Math.min(this.#reconnectDelay * 2, this.#maxReconnectDelay);
    };

    // If the document is hidden, attempt to reconnect as soon as it becomes
    // visible again. If that fails we'll fall into the normal exponential backoff.
    if (document.hidden) {
      const handleVisibilityChange = () => {
        if (!document.hidden && this.#shouldReconnect) {
          document.removeEventListener("visibilitychange", handleVisibilityChange);

          reconnect();
        }
      };

      document.addEventListener("visibilitychange", handleVisibilityChange);
    } else {
      setTimeout(reconnect, this.#reconnectDelay);
    }
  }

  send(data) {
    if (!this.#socket || this.#socket.readyState !== WebSocket.OPEN) return;

    if (this.#waitingForResponse) {
      this.#queue.push(data);
      return;
    } else {
      this.#socket.send(JSON.stringify(data));
      this.#waitingForResponse = true;
    }
  }

  close() {
    this.#shouldReconnect = false;
    this.#socket.close(1000);
    this.#socket = null;
  }
}

class SseTransport {
  #url;
  #eventSource;

  #shouldReconnect = true;
  #reconnectDelay = 500;
  #maxReconnectDelay = 10000;

  #onConnect;
  #onMessage;
  #onClose;

  constructor(url, { onConnect, onMessage, onClose }) {
    this.#url = url;
    this.#onConnect = onConnect;
    this.#onMessage = onMessage;
    this.#onClose = onClose;

    this.#connect();
  }

  #connect() {
    this.#eventSource = new EventSource(this.#url);
    this.#reconnectDelay = 500;
    this.#shouldReconnect = true;

    this.#eventSource.onopen = () => {
      this.#onConnect();
    };

    this.#eventSource.onmessage = ({ data }) => {
      try {
        this.#onMessage(JSON.parse(data));
      } catch {}
    };

    this.#eventSource.onerror = () => {
      this.#eventSource.close();
      this.#onClose();

      if (this.#shouldReconnect) {
        this.#attemptReconnect();
      }
    };
  }

  #attemptReconnect() {
    const reconnect = () => {
      if (!this.#shouldReconnect) return;

      this.#connect();

      this.#reconnectDelay = Math.min(this.#reconnectDelay * 2, this.#maxReconnectDelay);
    };

    // If the document is hidden, attempt to reconnect as soon as it becomes
    // visible again. If that fails we'll fall into the normal exponential backoff.
    if (document.hidden) {
      const handleVisibilityChange = () => {
        if (!document.hidden && this.#shouldReconnect) {
          document.removeEventListener("visibilitychange", handleVisibilityChange);

          reconnect();
        }
      };

      document.addEventListener("visibilitychange", handleVisibilityChange);
    } else {
      setTimeout(reconnect, this.#reconnectDelay);
    }
  }

  send(data) {}

  close() {
    this.#shouldReconnect = false;
    this.#eventSource.close();
    this.#onClose();
  }
}

class PollingTransport {
  #url;
  #csrfToken;
  #interval;
  #timer;

  #onConnect;
  #onMessage;
  #onClose;

  constructor(url, { onConnect, onMessage, onClose, csrfToken, interval }) {
    this.#url = url;
    this.#csrfToken = csrfToken;
    this.#interval = interval ?? 5000;

    this.#onConnect = onConnect;
    this.#onMessage = onMessage;
    this.#onClose = onClose;

    this.#fetch().finally(() => {
      this.#onConnect();
      this.#timer = setInterval(() => this.#fetch(), this.#interval);
    });
  }

  async send(data) {}

  close() {
    clearInterval(this.#timer);
    this.#onClose();
  }

  #fetch() {
    const headers = Object.assign(
      {},
      // If a CSRF token is provided, include it as a request header as checking
      // headers is more common than query param for CSRF protection in traditional
      // HTTP requests.
      this.#csrfToken && { "x-csrf-token": this.#csrfToken },
    );

    return fetch(this.#url, { headers })
      .then((response) => response.json())
      .then(this.#onMessage)
      .catch(console.error);
  }
}

// UTILS -----------------------------------------------------------------------

// It's important that this comes right at the bottom, otherwise the different
// transport classes would be undefined when the custom element is defined!
customElements.define("lustre-server-component", ServerComponent);
