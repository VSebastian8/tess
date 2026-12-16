// elm-watch hot {"version":"1.2.6","targetName":"Main","webSocketPort":45653,"webSocketToken":"58a76f4b-af4c-4e52-b041-91b8c725ed4a"}
"use strict";
(() => {
  // node_modules/tiny-decoders/index.mjs
  var CodecJSON = {
    parse(codec, jsonString) {
      let json;
      try {
        json = JSON.parse(jsonString);
      } catch (unknownError) {
        const error = unknownError;
        return {
          tag: "DecoderError",
          error: {
            tag: "custom",
            message: `${error.name}: ${error.message}`,
            path: []
          }
        };
      }
      return codec.decoder(json);
    },
    stringify(codec, value, space) {
      return JSON.stringify(codec.encoder(value), null, space) ?? "null";
    }
  };
  function identity(value) {
    return value;
  }
  var unknown = {
    decoder: (value) => ({ tag: "Valid", value }),
    encoder: identity
  };
  var boolean = {
    decoder: (value) => typeof value === "boolean" ? { tag: "Valid", value } : {
      tag: "DecoderError",
      error: { tag: "boolean", got: value, path: [] }
    },
    encoder: identity
  };
  var number = {
    decoder: (value) => typeof value === "number" ? { tag: "Valid", value } : {
      tag: "DecoderError",
      error: { tag: "number", got: value, path: [] }
    },
    encoder: identity
  };
  var string = {
    decoder: (value) => typeof value === "string" ? { tag: "Valid", value } : {
      tag: "DecoderError",
      error: { tag: "string", got: value, path: [] }
    },
    encoder: identity
  };
  function primitiveUnion(variants) {
    return {
      decoder: (value) => variants.includes(value) ? { tag: "Valid", value } : {
        tag: "DecoderError",
        error: {
          tag: "unknown primitiveUnion variant",
          knownVariants: variants,
          got: value,
          path: []
        }
      },
      encoder: identity
    };
  }
  function unknownArray(value) {
    return Array.isArray(value) ? { tag: "Valid", value } : {
      tag: "DecoderError",
      error: { tag: "array", got: value, path: [] }
    };
  }
  function unknownRecord(value) {
    return typeof value === "object" && value !== null && !Array.isArray(value) ? { tag: "Valid", value } : {
      tag: "DecoderError",
      error: { tag: "object", got: value, path: [] }
    };
  }
  function array(codec) {
    return {
      decoder: (value) => {
        const arrResult = unknownArray(value);
        if (arrResult.tag === "DecoderError") {
          return arrResult;
        }
        const arr = arrResult.value;
        const result = [];
        for (let index = 0; index < arr.length; index++) {
          const decoderResult = codec.decoder(arr[index]);
          switch (decoderResult.tag) {
            case "DecoderError":
              return {
                tag: "DecoderError",
                error: {
                  ...decoderResult.error,
                  path: [index, ...decoderResult.error.path]
                }
              };
            case "Valid":
              result.push(decoderResult.value);
              break;
          }
        }
        return { tag: "Valid", value: result };
      },
      encoder: (arr) => {
        const result = [];
        for (const item of arr) {
          result.push(codec.encoder(item));
        }
        return result;
      }
    };
  }
  function fields(mapping, { allowExtraFields = true } = {}) {
    return {
      decoder: (value) => {
        const objectResult = unknownRecord(value);
        if (objectResult.tag === "DecoderError") {
          return objectResult;
        }
        const object = objectResult.value;
        const knownFields = /* @__PURE__ */ new Set();
        const result = {};
        for (const [key, fieldOrCodec] of Object.entries(mapping)) {
          if (key === "__proto__") {
            continue;
          }
          const field_ = "codec" in fieldOrCodec ? fieldOrCodec : { codec: fieldOrCodec };
          const { codec: { decoder }, renameFrom: encodedFieldName = key, optional: isOptional = false } = field_;
          if (encodedFieldName === "__proto__") {
            continue;
          }
          knownFields.add(encodedFieldName);
          if (!(encodedFieldName in object)) {
            if (!isOptional) {
              return {
                tag: "DecoderError",
                error: {
                  tag: "missing field",
                  field: encodedFieldName,
                  got: object,
                  path: []
                }
              };
            }
            continue;
          }
          const decoderResult = decoder(object[encodedFieldName]);
          switch (decoderResult.tag) {
            case "DecoderError":
              return {
                tag: "DecoderError",
                error: {
                  ...decoderResult.error,
                  path: [encodedFieldName, ...decoderResult.error.path]
                }
              };
            case "Valid":
              result[key] = decoderResult.value;
              break;
          }
        }
        if (!allowExtraFields) {
          const unknownFields = Object.keys(object).filter((key) => !knownFields.has(key));
          if (unknownFields.length > 0) {
            return {
              tag: "DecoderError",
              error: {
                tag: "exact fields",
                knownFields: Array.from(knownFields),
                got: unknownFields,
                path: []
              }
            };
          }
        }
        return { tag: "Valid", value: result };
      },
      encoder: (object) => {
        const result = {};
        for (const [key, fieldOrCodec] of Object.entries(mapping)) {
          if (key === "__proto__") {
            continue;
          }
          const field_ = "codec" in fieldOrCodec ? fieldOrCodec : { codec: fieldOrCodec };
          const { codec: { encoder }, renameFrom: encodedFieldName = key, optional: isOptional = false } = field_;
          if (encodedFieldName === "__proto__" || isOptional && !(key in object)) {
            continue;
          }
          const value = object[key];
          result[encodedFieldName] = encoder(value);
        }
        return result;
      }
    };
  }
  function field(codec, meta) {
    return {
      codec,
      ...meta
    };
  }
  function taggedUnion(decodedCommonField, variants, { allowExtraFields = true } = {}) {
    if (decodedCommonField === "__proto__") {
      throw new Error("taggedUnion: decoded common field cannot be __proto__");
    }
    const decoderMap = /* @__PURE__ */ new Map();
    const encoderMap = /* @__PURE__ */ new Map();
    let maybeEncodedCommonField = void 0;
    for (const [index, variant] of variants.entries()) {
      const field_ = variant[decodedCommonField];
      const { renameFrom: encodedFieldName = decodedCommonField } = field_;
      if (maybeEncodedCommonField === void 0) {
        maybeEncodedCommonField = encodedFieldName;
      } else if (maybeEncodedCommonField !== encodedFieldName) {
        throw new Error(`taggedUnion: Variant at index ${index}: Key ${JSON.stringify(decodedCommonField)}: Got a different encoded field name (${JSON.stringify(encodedFieldName)}) than before (${JSON.stringify(maybeEncodedCommonField)}).`);
      }
      const fullCodec = fields(variant, { allowExtraFields });
      decoderMap.set(field_.tag.encoded, fullCodec.decoder);
      encoderMap.set(field_.tag.decoded, fullCodec.encoder);
    }
    if (typeof maybeEncodedCommonField !== "string") {
      throw new Error(`taggedUnion: Got unusable encoded common field: ${repr(maybeEncodedCommonField)}`);
    }
    const encodedCommonField = maybeEncodedCommonField;
    return {
      decoder: (value) => {
        const encodedNameResult = fields({
          [encodedCommonField]: unknown
        }).decoder(value);
        if (encodedNameResult.tag === "DecoderError") {
          return encodedNameResult;
        }
        const encodedName = encodedNameResult.value[encodedCommonField];
        const decoder = decoderMap.get(encodedName);
        if (decoder === void 0) {
          return {
            tag: "DecoderError",
            error: {
              tag: "unknown taggedUnion tag",
              knownTags: Array.from(decoderMap.keys()),
              got: encodedName,
              path: [encodedCommonField]
            }
          };
        }
        return decoder(value);
      },
      encoder: (value) => {
        const decodedName = value[decodedCommonField];
        const encoder = encoderMap.get(decodedName);
        if (encoder === void 0) {
          throw new Error(`taggedUnion: Unexpectedly found no encoder for decoded variant name: ${JSON.stringify(decodedName)} at key ${JSON.stringify(decodedCommonField)}`);
        }
        return encoder(value);
      }
    };
  }
  function tag(decoded, options = {}) {
    const encoded = "renameTagFrom" in options ? options.renameTagFrom : decoded;
    return {
      codec: {
        decoder: (value) => value === encoded ? { tag: "Valid", value: decoded } : {
          tag: "DecoderError",
          error: {
            tag: "wrong tag",
            expected: encoded,
            got: value,
            path: []
          }
        },
        encoder: () => encoded
      },
      renameFrom: options.renameFieldFrom,
      tag: { decoded, encoded }
    };
  }
  function flatMap(codec, transform) {
    return {
      decoder: (value) => {
        const decoderResult = codec.decoder(value);
        switch (decoderResult.tag) {
          case "DecoderError":
            return decoderResult;
          case "Valid":
            return transform.decoder(decoderResult.value);
        }
      },
      encoder: (value) => codec.encoder(transform.encoder(value))
    };
  }
  function format(error, options) {
    const path = error.path.map((part) => `[${JSON.stringify(part)}]`).join("");
    const variant = formatDecoderErrorVariant(error, options);
    const orExpected = error.orExpected === void 0 ? "" : `
Or expected: ${error.orExpected}`;
    return `At root${path}:
${variant}${orExpected}`;
  }
  function formatDecoderErrorVariant(variant, options) {
    const formatGot = (value) => {
      const formatted = repr(value, options);
      return options?.sensitive === true ? `${formatted}
(Actual values are hidden in sensitive mode.)` : formatted;
    };
    const removeBrackets = (formatted) => formatted.replace(/^\[|\s*\]$/g, "");
    const primitiveList = (strings) => strings.length === 0 ? " (none)" : removeBrackets(repr(strings, {
      maxLength: Infinity,
      maxArrayChildren: Infinity,
      indent: options?.indent
    }));
    switch (variant.tag) {
      case "boolean":
      case "number":
      case "bigint":
      case "string":
        return `Expected a ${variant.tag}
Got: ${formatGot(variant.got)}`;
      case "array":
      case "object":
        return `Expected an ${variant.tag}
Got: ${formatGot(variant.got)}`;
      case "unknown multi type":
        return `Expected one of these types: ${variant.knownTypes.length === 0 ? "never" : variant.knownTypes.join(", ")}
Got: ${formatGot(variant.got)}`;
      case "unknown taggedUnion tag":
        return `Expected one of these tags:${primitiveList(variant.knownTags)}
Got: ${formatGot(variant.got)}`;
      case "unknown primitiveUnion variant":
        return `Expected one of these variants:${primitiveList(variant.knownVariants)}
Got: ${formatGot(variant.got)}`;
      case "missing field":
        return `Expected an object with a field called: ${JSON.stringify(variant.field)}
Got: ${formatGot(variant.got)}`;
      case "wrong tag":
        return `Expected this string: ${JSON.stringify(variant.expected)}
Got: ${formatGot(variant.got)}`;
      case "exact fields":
        return `Expected only these fields:${primitiveList(variant.knownFields)}
Found extra fields:${removeBrackets(formatGot(variant.got))}`;
      case "tuple size":
        return `Expected ${variant.expected} items
Got: ${variant.got}`;
      case "custom":
        return "got" in variant ? `${variant.message}
Got: ${formatGot(variant.got)}` : variant.message;
    }
  }
  function repr(value, { depth = 0, indent = "  ", maxArrayChildren = 5, maxObjectChildren = 5, maxLength = 100, sensitive = false } = {}) {
    return reprHelper(value, {
      depth,
      maxArrayChildren,
      maxObjectChildren,
      maxLength,
      indent,
      sensitive
    }, 0, []);
  }
  function reprHelper(value, options, level, seen) {
    const { indent, maxLength, sensitive } = options;
    const type = typeof value;
    const toStringType = Object.prototype.toString.call(value).replace(/^\[object\s+(.+)\]$/, "$1");
    try {
      if (value == null || type === "number" || type === "bigint" || type === "boolean" || type === "symbol" || toStringType === "RegExp") {
        return sensitive ? toStringType.toLowerCase() : truncate(String(value) + (type === "bigint" ? "n" : ""), maxLength);
      }
      if (type === "string") {
        return sensitive ? type : truncate(JSON.stringify(value), maxLength);
      }
      if (typeof value === "function") {
        return `function ${truncate(JSON.stringify(value.name), maxLength)}`;
      }
      if (Array.isArray(value)) {
        const arr = value;
        if (arr.length === 0) {
          return "[]";
        }
        if (seen.includes(arr)) {
          return `circular ${toStringType}(${arr.length})`;
        }
        if (options.depth < level) {
          return `${toStringType}(${arr.length})`;
        }
        const lastIndex = arr.length - 1;
        const items = [];
        const end = Math.min(options.maxArrayChildren - 1, lastIndex);
        for (let index = 0; index <= end; index++) {
          const item = index in arr ? reprHelper(arr[index], options, level + 1, [...seen, arr]) : "<empty>";
          items.push(item);
        }
        if (end < lastIndex) {
          items.push(`(${lastIndex - end} more)`);
        }
        return `[
${indent.repeat(level + 1)}${items.join(`,
${indent.repeat(level + 1)}`)}
${indent.repeat(level)}]`;
      }
      if (toStringType === "Object") {
        const object = value;
        const keys = Object.keys(object);
        const { name } = object.constructor;
        const prefix = name === "Object" ? "" : `${name} `;
        if (keys.length === 0) {
          return `${prefix}{}`;
        }
        if (seen.includes(object)) {
          return `circular ${name}(${keys.length})`;
        }
        if (options.depth < level) {
          return `${name}(${keys.length})`;
        }
        const numHidden = Math.max(0, keys.length - options.maxObjectChildren);
        const items = keys.slice(0, options.maxObjectChildren).map((key2) => {
          const truncatedKey = truncate(JSON.stringify(key2), maxLength);
          const valueRepr = reprHelper(object[key2], options, level + 1, [
            ...seen,
            object
          ]);
          const separator = valueRepr.includes("\n") || truncatedKey.length + valueRepr.length + 2 <= maxLength ? " " : `
${indent.repeat(level + 2)}`;
          return `${truncatedKey}:${separator}${valueRepr}`;
        }).concat(numHidden > 0 ? `(${numHidden} more)` : []);
        return `${prefix}{
${indent.repeat(level + 1)}${items.join(`,
${indent.repeat(level + 1)}`)}
${indent.repeat(level)}}`;
      }
      return toStringType;
    } catch (_error) {
      return toStringType;
    }
  }
  function truncate(str, maxLength) {
    const half = Math.floor(maxLength / 2);
    return str.length <= maxLength ? str : `${str.slice(0, half)}\u2026${str.slice(-half)}`;
  }

  // src/Helpers.ts
  function pad(number2) {
    return number2.toString().padStart(2, "0");
  }
  function formatDate(date) {
    return [
      pad(date.getFullYear()),
      pad(date.getMonth() + 1),
      pad(date.getDate())
    ].join("-");
  }
  function formatTime(date) {
    return [
      pad(date.getHours()),
      pad(date.getMinutes()),
      pad(date.getSeconds())
    ].join(":");
  }

  // src/TeaProgram.ts
  async function runTeaProgram(options) {
    return new Promise((resolve, reject) => {
      const [initialModel, initialCmds] = options.init;
      let model = initialModel;
      const msgQueue = [];
      let killed = false;
      const dispatch = (dispatchedMsg) => {
        if (killed) {
          return;
        }
        const alreadyRunning = msgQueue.length > 0;
        msgQueue.push(dispatchedMsg);
        if (alreadyRunning) {
          return;
        }
        for (const msg of msgQueue) {
          const [newModel, cmds] = options.update(msg, model);
          model = newModel;
          runCmds(cmds);
        }
        msgQueue.length = 0;
      };
      const runCmds = (cmds) => {
        for (const cmd of cmds) {
          options.runCmd(
            cmd,
            mutable,
            dispatch,
            (result) => {
              cmds.length = 0;
              killed = true;
              resolve(result);
            },
            /* v8 ignore start */
            (error) => {
              cmds.length = 0;
              killed = true;
              reject(error);
            }
            /* v8 ignore stop */
          );
          if (killed) {
            break;
          }
        }
      };
      const mutable = options.initMutable(
        dispatch,
        (result) => {
          killed = true;
          resolve(result);
        },
        /* v8 ignore start */
        (error) => {
          killed = true;
          reject(error);
        }
        /* v8 ignore stop */
      );
      runCmds(initialCmds);
    });
  }

  // src/Types.ts
  function brand() {
    return string;
  }
  var AbsolutePath = brand();
  var CompilationMode = primitiveUnion([
    "debug",
    "standard",
    "optimize"
  ]);
  var BrowserUiPosition = primitiveUnion([
    "TopLeft",
    "TopRight",
    "BottomLeft",
    "BottomRight"
  ]);
  var TargetName = brand();
  var WebSocketToken = brand();

  // client/WebSocketMessages.ts
  var nonNegativeIntCodec = flatMap(number, {
    decoder: (value) => Number.isInteger(value) && value >= 0 ? { tag: "Valid", value } : {
      tag: "DecoderError",
      error: {
        tag: "custom",
        path: [],
        message: "Expected a non-negative integer",
        got: value
      }
    },
    encoder: (value) => value
  });
  var OpenEditorError = taggedUnion("tag", [
    {
      tag: tag("EnvNotSet")
    },
    {
      tag: tag("InvalidFilePath"),
      message: string
    },
    {
      tag: tag("CommandFailed"),
      message: string
    }
  ]);
  var ErrorLocation = taggedUnion("tag", [
    {
      tag: tag("FileOnly"),
      file: AbsolutePath
    },
    {
      tag: tag("FileWithLineAndColumn"),
      file: AbsolutePath,
      line: number,
      column: number
    },
    {
      tag: tag("Target"),
      targetName: string
    }
  ]);
  var CompileError = fields({
    title: string,
    location: field(ErrorLocation, { optional: true }),
    htmlContent: string
  });
  var StatusChange = taggedUnion("tag", [
    {
      tag: tag("AlreadyUpToDate"),
      compilationMode: CompilationMode,
      browserUiPosition: BrowserUiPosition
    },
    {
      tag: tag("Busy"),
      compilationMode: CompilationMode,
      browserUiPosition: BrowserUiPosition
    },
    {
      tag: tag("CompileError"),
      compilationMode: CompilationMode,
      browserUiPosition: BrowserUiPosition,
      openErrorOverlay: boolean,
      errors: array(CompileError),
      foregroundColor: string,
      backgroundColor: string
    },
    {
      tag: tag("ElmJsonError"),
      error: string
    },
    {
      tag: tag("ClientError"),
      message: string
    }
  ]);
  var SuccessfullyCompiledFields = {
    code: string,
    elmCompiledTimestamp: number,
    compilationMode: CompilationMode,
    browserUiPosition: BrowserUiPosition
  };
  var SuccessfullyCompiled = taggedUnion("tag", [
    {
      tag: tag("SuccessfullyCompiled"),
      ...SuccessfullyCompiledFields
    }
  ]);
  var WebSocketToClientMessage = taggedUnion("tag", [
    {
      tag: tag("FocusedTabAcknowledged")
    },
    {
      tag: tag("OpenEditorFailed"),
      error: OpenEditorError
    },
    {
      tag: tag("StatusChanged"),
      status: StatusChange
    },
    {
      tag: tag("SuccessfullyCompiled"),
      ...SuccessfullyCompiledFields
    },
    {
      tag: tag("SuccessfullyCompiledButRecordFieldsChanged")
    }
  ]);
  var WebSocketToServerMessage = taggedUnion("tag", [
    {
      tag: tag("ChangedCompilationMode"),
      compilationMode: CompilationMode
    },
    {
      tag: tag("ChangedBrowserUiPosition"),
      browserUiPosition: BrowserUiPosition
    },
    {
      tag: tag("ChangedOpenErrorOverlay"),
      openErrorOverlay: boolean
    },
    {
      tag: tag("FocusedTab")
    },
    {
      tag: tag("PressedOpenEditor"),
      file: AbsolutePath,
      // Disallow negative numbers since they might be parsed as command line flags
      // in the user’s command, potentially causing something unwanted.
      line: nonNegativeIntCodec,
      column: nonNegativeIntCodec
    }
  ]);
  function decodeWebSocketToClientMessage(data) {
    const messageResult = string.decoder(data);
    if (messageResult.tag === "DecoderError") {
      return messageResult;
    }
    const message = messageResult.value;
    if (message.startsWith("//")) {
      const newlineIndexRaw = message.indexOf("\n");
      const newlineIndex = newlineIndexRaw === -1 ? message.length : newlineIndexRaw;
      const jsonString = message.slice(2, newlineIndex);
      const parseResult = CodecJSON.parse(SuccessfullyCompiled, jsonString);
      switch (parseResult.tag) {
        case "DecoderError":
          return parseResult;
        case "Valid":
          return { tag: "Valid", value: { ...parseResult.value, code: message } };
      }
    } else {
      return CodecJSON.parse(WebSocketToClientMessage, message);
    }
  }

  // client/client.ts
  var window = globalThis;
  var HAS_WINDOW = window.window !== void 0;
  var RELOAD_MESSAGE_KEY = "__elmWatchReloadMessage";
  var RELOAD_TARGET_NAME_KEY_PREFIX = "__elmWatchReloadTarget__";
  var DEFAULT_ELM_WATCH = {
    MOCKED_TIMINGS: false,
    // In a browser on the same computer, sending a message and receiving a reply
    // takes around 2-4 ms. In iOS Safari via WiFi, I’ve seen it take up to 120 ms.
    // So 1 second should be plenty above the threshold, while not taking too long.
    WEBSOCKET_TIMEOUT: 1e3,
    ON_RENDER: () => {
    },
    ON_REACHED_IDLE_STATE: () => {
    },
    RELOAD_STATUSES: /* @__PURE__ */ new Map(),
    RELOAD_PAGE: (message) => {
      if (message !== void 0) {
        try {
          window.sessionStorage.setItem(RELOAD_MESSAGE_KEY, message);
        } catch {
        }
      }
      if (typeof window.ELM_WATCH_FULL_RELOAD === "function") {
        window.ELM_WATCH_FULL_RELOAD();
      } else if (HAS_WINDOW) {
        window.location.reload();
      } else {
        if (message !== void 0) {
          console.info(message);
        }
        const why = message === void 0 ? "because a hot reload was not possible" : "see above";
        const info = `elm-watch: A full reload or restart of the program running your Elm code is needed (${why}). In a web browser page, I would have reloaded the page. You need to do this manually, or define a \`globalThis.ELM_WATCH_FULL_RELOAD\` function.`;
        console.error(info);
      }
    },
    TARGET_DATA: /* @__PURE__ */ new Map(),
    SOME_TARGET_IS_PROXY: false,
    IS_REGISTERING: true,
    REGISTER: () => {
    },
    HOT_RELOAD: () => {
    },
    SHOULD_SKIP_INIT_CMDS: () => false,
    KILL_MATCHING: () => Promise.resolve(),
    DISCONNECT: () => {
    },
    LOG_DEBUG: (
      // eslint-disable-next-line no-console
      console.debug
    )
  };
  var { __ELM_WATCH } = window;
  if (typeof __ELM_WATCH !== "object" || __ELM_WATCH === null) {
    __ELM_WATCH = {};
    Object.defineProperty(window, "__ELM_WATCH", { value: __ELM_WATCH });
  }
  for (const [key, value] of Object.entries(DEFAULT_ELM_WATCH)) {
    if (__ELM_WATCH[key] === void 0) {
      __ELM_WATCH[key] = value;
    }
  }
  var VERSION = "1.2.6";
  var WEBSOCKET_TOKEN = "58a76f4b-af4c-4e52-b041-91b8c725ed4a";
  var TARGET_NAME = "Main";
  var INITIAL_ELM_COMPILED_TIMESTAMP = Number(
    "1797412156252"
  );
  var ORIGINAL_COMPILATION_MODE = "standard";
  var ORIGINAL_BROWSER_UI_POSITION = "BottomLeft";
  var WEBSOCKET_PORT = "45653";
  var CONTAINER_ID = "elm-watch";
  var DEBUG = String("false") === "true";
  var BROWSER_UI_MOVED_EVENT = "BROWSER_UI_MOVED_EVENT";
  var CLOSE_ALL_ERROR_OVERLAYS_EVENT = "CLOSE_ALL_ERROR_OVERLAYS_EVENT";
  var JUST_CHANGED_BROWSER_UI_POSITION_TIMEOUT = 2e3;
  __ELM_WATCH.SOME_TARGET_IS_PROXY ||= ORIGINAL_COMPILATION_MODE === "proxy";
  __ELM_WATCH.IS_REGISTERING = true;
  var SEND_KEY_DO_NOT_USE_ALL_THE_TIME = Symbol(
    "This value is supposed to only be obtained via `Status`."
  );
  function logDebug(...args) {
    if (DEBUG) {
      __ELM_WATCH.LOG_DEBUG(...args);
    }
  }
  function BrowserUiPositionWithFallback(value) {
    const decoderResult = BrowserUiPosition.decoder(value);
    switch (decoderResult.tag) {
      case "DecoderError":
        return ORIGINAL_BROWSER_UI_POSITION;
      case "Valid":
        return decoderResult.value;
    }
  }
  function run() {
    let elmCompiledTimestampBeforeReload = void 0;
    try {
      const message = window.sessionStorage.getItem(RELOAD_MESSAGE_KEY);
      if (message !== null) {
        console.info(message);
        window.sessionStorage.removeItem(RELOAD_MESSAGE_KEY);
      }
      const key = RELOAD_TARGET_NAME_KEY_PREFIX + TARGET_NAME;
      const previous = window.sessionStorage.getItem(key);
      if (previous !== null) {
        const number2 = Number(previous);
        if (Number.isFinite(number2)) {
          elmCompiledTimestampBeforeReload = number2;
        }
        window.sessionStorage.removeItem(key);
      }
    } catch {
    }
    const elements = HAS_WINDOW ? getOrCreateTargetRoot() : void 0;
    const browserUiPosition = elements === void 0 ? ORIGINAL_BROWSER_UI_POSITION : BrowserUiPositionWithFallback(elements.container.dataset["position"]);
    const getNow = () => /* @__PURE__ */ new Date();
    runTeaProgram({
      initMutable: initMutable(getNow, elements),
      init: init(getNow(), browserUiPosition, elmCompiledTimestampBeforeReload),
      update: (msg, model) => {
        const [updatedModel, cmds] = update(msg, model);
        const modelChanged = updatedModel !== model;
        const reloadTrouble = model.status.tag !== updatedModel.status.tag && updatedModel.status.tag === "WaitingForReload" && updatedModel.elmCompiledTimestamp === updatedModel.elmCompiledTimestampBeforeReload;
        const newModel = modelChanged ? {
          ...updatedModel,
          previousStatusTag: model.status.tag,
          uiExpanded: reloadTrouble ? true : updatedModel.uiExpanded
        } : model;
        const oldErrorOverlay = getErrorOverlay(model.status);
        const newErrorOverlay = getErrorOverlay(newModel.status);
        const allCmds = modelChanged ? [
          ...cmds,
          {
            tag: "UpdateGlobalStatus",
            reloadStatus: statusToReloadStatus(newModel),
            elmCompiledTimestamp: newModel.elmCompiledTimestamp
          },
          // This needs to be done before Render, since it depends on whether
          // the error overlay is visible or not.
          newModel.status.tag === newModel.previousStatusTag && oldErrorOverlay?.openErrorOverlay === newErrorOverlay?.openErrorOverlay ? { tag: "NoCmd" } : {
            tag: "UpdateErrorOverlay",
            errors: (
              // eslint-disable-next-line @typescript-eslint/prefer-optional-chain
              newErrorOverlay === void 0 || !newErrorOverlay.openErrorOverlay ? /* @__PURE__ */ new Map() : newErrorOverlay.errors
            ),
            sendKey: statusToSpecialCaseSendKey(newModel.status)
          },
          {
            tag: "Render",
            model: newModel,
            manageFocus: msg.tag === "UiMsg"
          },
          model.browserUiPosition === newModel.browserUiPosition ? { tag: "NoCmd" } : {
            tag: "SetBrowserUiPosition",
            browserUiPosition: newModel.browserUiPosition
          },
          reloadTrouble ? { tag: "TriggerReachedIdleState", reason: "ReloadTrouble" } : { tag: "NoCmd" }
        ] : cmds;
        logDebug(`${msg.tag} (${TARGET_NAME})`, msg, newModel, allCmds);
        return [newModel, allCmds];
      },
      runCmd: runCmd(getNow, elements)
    }).catch((error) => {
      console.error("elm-watch: Unexpectedly exited with error:", error);
    });
  }
  function getErrorOverlay(status) {
    return "errorOverlay" in status ? status.errorOverlay : void 0;
  }
  function statusToReloadStatus(model) {
    switch (model.status.tag) {
      case "Busy":
      case "Connecting":
        return { tag: "MightWantToReload" };
      case "CompileError":
      case "ElmJsonError":
      case "EvalError":
      case "Idle":
      case "SleepingBeforeReconnect":
      case "UnexpectedError":
        return { tag: "NoReloadWanted" };
      case "WaitingForReload":
        return model.elmCompiledTimestamp === model.elmCompiledTimestampBeforeReload ? { tag: "NoReloadWanted" } : { tag: "ReloadRequested", reasons: model.status.reasons };
    }
  }
  function statusToStatusType(statusTag) {
    switch (statusTag) {
      case "Idle":
        return "Success";
      case "Busy":
      case "Connecting":
      case "SleepingBeforeReconnect":
      case "WaitingForReload":
        return "Waiting";
      case "CompileError":
      case "ElmJsonError":
      case "EvalError":
      case "UnexpectedError":
        return "Error";
    }
  }
  function statusToSpecialCaseSendKey(status) {
    switch (status.tag) {
      case "CompileError":
      case "Idle":
        return status.sendKey;
      // It works well moving the browser UI while already busy.
      // It works well clicking an error location to open it in an editor while busy.
      case "Busy":
        return SEND_KEY_DO_NOT_USE_ALL_THE_TIME;
      // We can’t send messages about anything if we don’t have a connection.
      case "Connecting":
      case "SleepingBeforeReconnect":
      case "WaitingForReload":
      // We can’t really send messages if there are elm.json errors.
      case "ElmJsonError":
      // These two _might_ work, but it’s unclear. They’re not supposed to happen
      // anyway.
      case "EvalError":
      case "UnexpectedError":
        return void 0;
    }
  }
  function getOrCreateContainer() {
    const existing = document.getElementById(CONTAINER_ID);
    if (existing !== null) {
      return existing;
    }
    const container = h(
      typeof HTMLDialogElement === "function" ? HTMLDialogElement : HTMLDivElement,
      { id: CONTAINER_ID }
    );
    container.style.all = "initial";
    const containerInner = h(HTMLDivElement, {});
    containerInner.style.all = "initial";
    containerInner.style.position = "fixed";
    containerInner.style.zIndex = "2147483647";
    containerInner.popover = "manual";
    const shadowRoot = containerInner.attachShadow({ mode: "open" });
    shadowRoot.append(h(HTMLStyleElement, {}, CSS));
    container.append(containerInner);
    document.documentElement.append(container);
    return container;
  }
  function getOrCreateTargetRoot() {
    const container = getOrCreateContainer();
    const containerInner = container.firstElementChild;
    if (containerInner === null) {
      throw new Error(
        `elm-watch: Cannot set up hot reload, because an element with ID ${CONTAINER_ID} exists, but \`.firstElementChild\` is null!`
      );
    }
    const { shadowRoot } = containerInner;
    if (shadowRoot === null) {
      throw new Error(
        `elm-watch: Cannot set up hot reload, because an element with ID ${CONTAINER_ID} exists, but \`.shadowRoot\` is null!`
      );
    }
    let overlay = shadowRoot.querySelector(`.${CLASS.overlay}`);
    if (overlay === null) {
      overlay = h(HTMLDivElement, {
        className: CLASS.overlay,
        attrs: { "data-test-id": "Overlay" },
        hidden: true
      });
      shadowRoot.append(overlay);
    }
    let overlayCloseButton = shadowRoot.querySelector(
      `.${CLASS.overlayCloseButton}`
    );
    if (overlayCloseButton === null) {
      const closeAllErrorOverlays = () => {
        shadowRoot.dispatchEvent(new CustomEvent(CLOSE_ALL_ERROR_OVERLAYS_EVENT));
      };
      overlayCloseButton = h(HTMLButtonElement, {
        className: CLASS.overlayCloseButton,
        attrs: {
          "aria-label": "Close error overlay",
          "data-test-id": "OverlayCloseButton"
        },
        onclick: closeAllErrorOverlays
      });
      shadowRoot.append(overlayCloseButton);
      const overlayNonNull = overlay;
      window.addEventListener(
        "keydown",
        (event) => {
          if (overlayNonNull.hasChildNodes() && event.key === "Escape") {
            event.preventDefault();
            event.stopImmediatePropagation();
            closeAllErrorOverlays();
          }
        },
        true
      );
    }
    let root = shadowRoot.querySelector(`.${CLASS.root}`);
    if (root === null) {
      root = h(HTMLDivElement, { className: CLASS.root });
      shadowRoot.append(root);
    }
    const targetRoot = createTargetRoot(TARGET_NAME);
    root.append(targetRoot);
    const elements = {
      container,
      containerInner,
      shadowRoot,
      overlay,
      overlayCloseButton,
      root,
      targetRoot
    };
    setBrowserUiPosition(ORIGINAL_BROWSER_UI_POSITION, elements);
    return elements;
  }
  function createTargetRoot(targetName) {
    return h(HTMLDivElement, {
      className: CLASS.targetRoot,
      attrs: { "data-target": targetName }
    });
  }
  function browserUiPositionToCss(browserUiPosition) {
    switch (browserUiPosition) {
      case "TopLeft":
        return { top: "-1px", bottom: "auto", left: "-1px", right: "auto" };
      case "TopRight":
        return { top: "-1px", bottom: "auto", left: "auto", right: "-1px" };
      case "BottomLeft":
        return { top: "auto", bottom: "-1px", left: "-1px", right: "auto" };
      case "BottomRight":
        return { top: "auto", bottom: "-1px", left: "auto", right: "-1px" };
    }
  }
  function browserUiPositionToCssForChooser(browserUiPosition) {
    switch (browserUiPosition) {
      case "TopLeft":
        return { top: "auto", bottom: "0", left: "auto", right: "0" };
      case "TopRight":
        return { top: "auto", bottom: "0", left: "0", right: "auto" };
      case "BottomLeft":
        return { top: "0", bottom: "auto", left: "auto", right: "0" };
      case "BottomRight":
        return { top: "0", bottom: "auto", left: "0", right: "auto" };
    }
  }
  function setBrowserUiPosition(browserUiPosition, elements) {
    const isFirstTargetRoot = elements.targetRoot.previousElementSibling === null;
    if (!isFirstTargetRoot) {
      return;
    }
    elements.container.dataset["position"] = browserUiPosition;
    for (const [key, value] of Object.entries(
      browserUiPositionToCss(browserUiPosition)
    )) {
      elements.containerInner.style.setProperty(key, value);
    }
    const isInBottomHalf = browserUiPosition === "BottomLeft" || browserUiPosition === "BottomRight";
    elements.root.classList.toggle(CLASS.rootBottomHalf, isInBottomHalf);
    elements.shadowRoot.dispatchEvent(
      new CustomEvent(BROWSER_UI_MOVED_EVENT, { detail: browserUiPosition })
    );
  }
  function flattenElmExports(elmExports) {
    return flattenElmExportsHelper("Elm", elmExports);
  }
  function flattenElmExportsHelper(moduleName, module) {
    return Object.entries(module).flatMap(
      ([key, value]) => key === "init" ? [[moduleName, module]] : flattenElmExportsHelper(`${moduleName}.${key}`, value)
    );
  }
  var initMutable = (getNow, elements) => (dispatch, resolvePromise) => {
    let removeListeners = [];
    const mutable = {
      shouldSkipInitCmds: true,
      removeListeners: () => {
        for (const removeListener of removeListeners) {
          removeListener();
        }
      },
      webSocket: initWebSocket(
        getNow,
        INITIAL_ELM_COMPILED_TIMESTAMP,
        dispatch
      ),
      webSocketTimeoutId: void 0
    };
    if (elements !== void 0) {
      mutable.webSocket.addEventListener(
        "open",
        () => {
          removeListeners = [
            addEventListener(window, "focus", (event) => {
              if (event instanceof CustomEvent && event.detail !== TARGET_NAME) {
                return;
              }
              dispatch({ tag: "FocusedTab" });
            }),
            addEventListener(window, "visibilitychange", () => {
              if (document.visibilityState === "visible") {
                dispatch({
                  tag: "PageVisibilityChangedToVisible",
                  date: getNow()
                });
              }
            }),
            addEventListener(
              elements.shadowRoot,
              BROWSER_UI_MOVED_EVENT,
              (event) => {
                dispatch({
                  tag: "BrowserUiMoved",
                  browserUiPosition: BrowserUiPositionWithFallback(
                    event.detail
                  )
                });
              }
            ),
            addEventListener(
              elements.shadowRoot,
              CLOSE_ALL_ERROR_OVERLAYS_EVENT,
              () => {
                dispatch({
                  tag: "UiMsg",
                  date: getNow(),
                  msg: {
                    tag: "ChangedOpenErrorOverlay",
                    openErrorOverlay: false
                  }
                });
              }
            )
          ];
        },
        { once: true }
      );
    }
    __ELM_WATCH.RELOAD_STATUSES.set(TARGET_NAME, {
      tag: "MightWantToReload"
    });
    const wrapElmAppInit = (initializedElmApps, moduleName, module, init2) => {
      module.init = (...args) => {
        const app = init2(...args);
        const apps = initializedElmApps.get(moduleName);
        if (apps === void 0) {
          initializedElmApps.set(moduleName, [app]);
        } else {
          apps.push(app);
        }
        dispatch({ tag: "AppInit" });
        return app;
      };
    };
    const originalRegister = __ELM_WATCH.REGISTER;
    __ELM_WATCH.REGISTER = (targetName, elmExports) => {
      originalRegister(targetName, elmExports);
      if (targetName !== TARGET_NAME) {
        return;
      }
      __ELM_WATCH.IS_REGISTERING = false;
      if (__ELM_WATCH.TARGET_DATA.has(TARGET_NAME)) {
        throw new Error(
          `elm-watch: This target is already registered! Maybe a duplicate script is being loaded accidentally? Target: ${TARGET_NAME}`
        );
      }
      const initializedElmApps = /* @__PURE__ */ new Map();
      const flattenedElmExports = flattenElmExports(elmExports);
      for (const [moduleName, module] of flattenedElmExports) {
        wrapElmAppInit(initializedElmApps, moduleName, module, module.init);
      }
      __ELM_WATCH.TARGET_DATA.set(TARGET_NAME, {
        originalFlattenedElmExports: new Map(flattenedElmExports),
        initializedElmApps
      });
    };
    const originalHotReload = __ELM_WATCH.HOT_RELOAD;
    __ELM_WATCH.HOT_RELOAD = (targetName, elmExports) => {
      originalHotReload(targetName, elmExports);
      if (targetName !== TARGET_NAME) {
        return;
      }
      const targetData = __ELM_WATCH.TARGET_DATA.get(TARGET_NAME);
      if (targetData === void 0) {
        return;
      }
      const reloadReasons = [];
      for (const [moduleName, module] of flattenElmExports(elmExports)) {
        const originalElmModule = targetData.originalFlattenedElmExports.get(moduleName);
        if (originalElmModule !== void 0) {
          wrapElmAppInit(
            targetData.initializedElmApps,
            moduleName,
            originalElmModule,
            module.init
          );
        }
        const apps = targetData.initializedElmApps.get(moduleName) ?? [];
        for (const app of apps) {
          const data = module.init(
            "__elmWatchReturnData"
          );
          if (app.__elmWatchProgramType !== data.programType) {
            reloadReasons.push({
              tag: "ProgramTypeChanged",
              previousProgramType: app.__elmWatchProgramType,
              newProgramType: data.programType,
              moduleName
            });
          } else {
            try {
              const innerReasons = app.__elmWatchHotReload(data);
              for (const innerReason of innerReasons) {
                reloadReasons.push({ ...innerReason, moduleName });
              }
            } catch (error) {
              reloadReasons.push({
                tag: "HotReloadCaughtError",
                caughtError: error,
                moduleName
              });
            }
          }
        }
      }
      mutable.shouldSkipInitCmds = false;
      if (reloadReasons.length === 0) {
        dispatch({
          tag: "EvalSucceeded",
          date: getNow()
        });
      } else {
        dispatch({
          tag: "EvalNeedsReload",
          date: getNow(),
          reasons: reloadReasons
        });
      }
    };
    const originalShouldSkipInitCmds = __ELM_WATCH.SHOULD_SKIP_INIT_CMDS;
    __ELM_WATCH.SHOULD_SKIP_INIT_CMDS = (targetName) => originalShouldSkipInitCmds(targetName) || targetName === TARGET_NAME && mutable.shouldSkipInitCmds;
    const originalKillMatching = __ELM_WATCH.KILL_MATCHING;
    __ELM_WATCH.KILL_MATCHING = (targetName) => new Promise((resolve, reject) => {
      if (targetName.test(TARGET_NAME)) {
        const needsToCloseWebSocket = mutable.webSocket.readyState !== WebSocket.CLOSED;
        if (needsToCloseWebSocket) {
          mutable.webSocket.addEventListener("close", () => {
            originalKillMatching(targetName).then(resolve).catch(reject);
          });
          mutable.webSocket.close();
        }
        mutable.removeListeners();
        if (mutable.webSocketTimeoutId !== void 0) {
          clearTimeout(mutable.webSocketTimeoutId);
          mutable.webSocketTimeoutId = void 0;
        }
        elements?.targetRoot.remove();
        resolvePromise(void 0);
        if (!needsToCloseWebSocket) {
          originalKillMatching(targetName).then(resolve).catch(reject);
        }
      } else {
        originalKillMatching(targetName).then(resolve).catch(reject);
      }
    });
    const originalDisconnect = __ELM_WATCH.DISCONNECT;
    __ELM_WATCH.DISCONNECT = (targetName) => {
      if (targetName.test(TARGET_NAME) && mutable.webSocket.readyState !== WebSocket.CLOSED) {
        mutable.webSocket.close();
      } else {
        originalDisconnect(targetName);
      }
    };
    return mutable;
  };
  function addEventListener(target, eventName, listener) {
    target.addEventListener(eventName, listener);
    return () => {
      target.removeEventListener(eventName, listener);
    };
  }
  function initWebSocket(getNow, elmCompiledTimestamp, dispatch) {
    const [hostname, protocol] = (
      // Browser: `window.location` always exists.
      // Web Worker: `window` has been set to `globalThis` at the top, which has `.location`.
      // Node.js: `window.location` does not exist.
      // eslint-disable-next-line @typescript-eslint/no-unnecessary-condition
      window.location === void 0 ? ["localhost", "ws"] : [
        window.location.hostname === "" ? "localhost" : window.location.hostname,
        window.location.protocol === "https:" ? "wss" : "ws"
      ]
    );
    const url = new URL(`${protocol}://${hostname}:${WEBSOCKET_PORT}/elm-watch`);
    url.searchParams.set("elmWatchVersion", VERSION);
    url.searchParams.set("webSocketToken", WEBSOCKET_TOKEN);
    url.searchParams.set("targetName", TARGET_NAME);
    url.searchParams.set("elmCompiledTimestamp", elmCompiledTimestamp.toString());
    const webSocket = new WebSocket(url);
    webSocket.addEventListener("open", () => {
      dispatch({ tag: "WebSocketConnected", date: getNow() });
    });
    webSocket.addEventListener("close", () => {
      dispatch({
        tag: "WebSocketClosed",
        date: getNow()
      });
    });
    webSocket.addEventListener("error", () => {
      dispatch({
        tag: "WebSocketClosed",
        date: getNow()
      });
    });
    webSocket.addEventListener("message", (event) => {
      dispatch({
        tag: "WebSocketMessageReceived",
        date: getNow(),
        data: event.data
      });
    });
    return webSocket;
  }
  var init = (date, browserUiPosition, elmCompiledTimestampBeforeReload) => {
    const model = {
      status: { tag: "Connecting", date, attemptNumber: 1 },
      previousStatusTag: "Idle",
      compilationMode: ORIGINAL_COMPILATION_MODE,
      browserUiPosition,
      lastBrowserUiPositionChangeDate: void 0,
      elmCompiledTimestamp: INITIAL_ELM_COMPILED_TIMESTAMP,
      elmCompiledTimestampBeforeReload,
      uiExpanded: false
    };
    return [model, [{ tag: "Render", model, manageFocus: false }]];
  };
  function update(msg, model) {
    switch (msg.tag) {
      case "AppInit":
        return [{ ...model }, []];
      case "BrowserUiMoved":
        return [{ ...model, browserUiPosition: msg.browserUiPosition }, []];
      case "EvalErrored":
        return [
          {
            ...model,
            status: { tag: "EvalError", date: msg.date },
            uiExpanded: true
          },
          [
            {
              tag: "TriggerReachedIdleState",
              reason: "EvalErrored"
            }
          ]
        ];
      case "EvalNeedsReload":
        return [
          {
            ...model,
            status: {
              tag: "WaitingForReload",
              date: msg.date,
              reasons: Array.from(new Set(msg.reasons.map(reloadReasonToString)))
            }
          },
          []
        ];
      case "EvalSucceeded":
        return [
          {
            ...model,
            status: {
              tag: "Idle",
              date: msg.date,
              sendKey: SEND_KEY_DO_NOT_USE_ALL_THE_TIME
            }
          },
          [
            {
              tag: "TriggerReachedIdleState",
              reason: "EvalSucceeded"
            }
          ]
        ];
      case "FocusedTab":
        return [
          // Force a re-render for the “Error” status type, so that the animation plays again.
          statusToStatusType(model.status.tag) === "Error" ? { ...model } : model,
          // Send these commands regardless of current status: We want to prioritize the target
          // due to the focus no matter what, and after waking up on iOS we need to check the
          // WebSocket connection no matter what as well. For example, it’s possible to lock
          // the phone while Busy, and then we miss the “done” message, which makes us still
          // have the Busy status when unlocking the phone.
          [
            {
              tag: "SendMessage",
              message: { tag: "FocusedTab" },
              sendKey: SEND_KEY_DO_NOT_USE_ALL_THE_TIME
            },
            {
              tag: "WebSocketTimeoutBegin"
            }
          ]
        ];
      case "PageVisibilityChangedToVisible":
        return reconnect(model, msg.date, { force: true });
      case "SleepBeforeReconnectDone":
        return reconnect(model, msg.date, { force: false });
      case "UiMsg":
        return onUiMsg(msg.date, msg.msg, model);
      case "WebSocketClosed":
        if (model.status.tag === "SleepingBeforeReconnect") {
          return [model, []];
        } else {
          const attemptNumber = "attemptNumber" in model.status ? model.status.attemptNumber + 1 : 1;
          return [
            {
              ...model,
              status: {
                tag: "SleepingBeforeReconnect",
                date: msg.date,
                attemptNumber
              }
            },
            [{ tag: "SleepBeforeReconnect", attemptNumber }]
          ];
        }
      case "WebSocketConnected":
        return [
          {
            ...model,
            status: { tag: "Busy", date: msg.date, errorOverlay: void 0 }
          },
          []
        ];
      case "WebSocketMessageReceived": {
        const result = parseWebSocketMessageData(msg.data);
        switch (result.tag) {
          case "Success":
            return onWebSocketToClientMessage(msg.date, result.message, model);
          case "Error":
            return [
              {
                ...model,
                status: {
                  tag: "UnexpectedError",
                  date: msg.date,
                  message: result.message
                },
                uiExpanded: true
              },
              []
            ];
        }
      }
    }
  }
  function onUiMsg(date, msg, model) {
    switch (msg.tag) {
      case "ChangedBrowserUiPosition":
        return [
          {
            ...model,
            browserUiPosition: msg.browserUiPosition,
            lastBrowserUiPositionChangeDate: date
          },
          [
            {
              tag: "SendMessage",
              message: {
                tag: "ChangedBrowserUiPosition",
                browserUiPosition: msg.browserUiPosition
              },
              sendKey: msg.sendKey
            }
          ]
        ];
      case "ChangedCompilationMode":
        return [
          {
            ...model,
            status: {
              tag: "Busy",
              date,
              errorOverlay: getErrorOverlay(model.status)
            },
            compilationMode: msg.compilationMode
          },
          [
            {
              tag: "SendMessage",
              message: {
                tag: "ChangedCompilationMode",
                compilationMode: msg.compilationMode
              },
              sendKey: msg.sendKey
            }
          ]
        ];
      case "ChangedOpenErrorOverlay":
        return "errorOverlay" in model.status && model.status.errorOverlay !== void 0 ? [
          {
            ...model,
            status: {
              ...model.status,
              errorOverlay: {
                ...model.status.errorOverlay,
                openErrorOverlay: msg.openErrorOverlay
              }
            },
            uiExpanded: false
          },
          [
            {
              tag: "SendMessage",
              message: {
                tag: "ChangedOpenErrorOverlay",
                openErrorOverlay: msg.openErrorOverlay
              },
              sendKey: (
                // It works well clicking an error location to open it in an editor while busy.
                model.status.tag === "Busy" ? SEND_KEY_DO_NOT_USE_ALL_THE_TIME : model.status.sendKey
              )
            }
          ]
        ] : [model, []];
      case "PressedChevron":
        return [{ ...model, uiExpanded: !model.uiExpanded }, []];
      case "PressedOpenEditor":
        return [
          model,
          [
            {
              tag: "SendMessage",
              message: {
                tag: "PressedOpenEditor",
                file: msg.file,
                line: msg.line,
                column: msg.column
              },
              sendKey: msg.sendKey
            }
          ]
        ];
      case "PressedReconnectNow":
        return reconnect(model, date, { force: true });
    }
  }
  function onWebSocketToClientMessage(date, msg, model) {
    switch (msg.tag) {
      case "FocusedTabAcknowledged":
        return [model, [{ tag: "WebSocketTimeoutClear" }]];
      case "OpenEditorFailed":
        return [
          model.status.tag === "CompileError" ? {
            ...model,
            status: { ...model.status, openEditorError: msg.error },
            uiExpanded: true
          } : model,
          [
            {
              tag: "TriggerReachedIdleState",
              reason: "OpenEditorFailed"
            }
          ]
        ];
      case "StatusChanged":
        return statusChanged(date, msg.status, model);
      case "SuccessfullyCompiled": {
        const justChangedBrowserUiPosition = model.lastBrowserUiPositionChangeDate !== void 0 && date.getTime() - model.lastBrowserUiPositionChangeDate.getTime() < JUST_CHANGED_BROWSER_UI_POSITION_TIMEOUT;
        return msg.compilationMode !== ORIGINAL_COMPILATION_MODE ? [
          {
            ...model,
            status: {
              tag: "WaitingForReload",
              date,
              reasons: ORIGINAL_COMPILATION_MODE === "proxy" ? [] : [
                `compilation mode changed from ${ORIGINAL_COMPILATION_MODE} to ${msg.compilationMode}.`
              ]
            },
            compilationMode: msg.compilationMode
          },
          []
        ] : [
          {
            ...model,
            compilationMode: msg.compilationMode,
            elmCompiledTimestamp: msg.elmCompiledTimestamp,
            browserUiPosition: msg.browserUiPosition,
            lastBrowserUiPositionChangeDate: void 0
          },
          [
            { tag: "Eval", code: msg.code },
            // This isn’t strictly necessary, but has the side effect of
            // getting rid of the success animation.
            justChangedBrowserUiPosition ? {
              tag: "SetBrowserUiPosition",
              browserUiPosition: msg.browserUiPosition
            } : { tag: "NoCmd" }
          ]
        ];
      }
      case "SuccessfullyCompiledButRecordFieldsChanged":
        return [
          {
            ...model,
            status: {
              tag: "WaitingForReload",
              date,
              reasons: [
                `record field mangling in optimize mode was different than last time.`
              ]
            }
          },
          []
        ];
    }
  }
  function statusChanged(date, status, model) {
    switch (status.tag) {
      case "AlreadyUpToDate":
        return [
          {
            ...model,
            status: {
              tag: "Idle",
              date,
              sendKey: SEND_KEY_DO_NOT_USE_ALL_THE_TIME
            },
            compilationMode: status.compilationMode,
            browserUiPosition: status.browserUiPosition
          },
          [
            {
              tag: "TriggerReachedIdleState",
              reason: "AlreadyUpToDate"
            }
          ]
        ];
      case "Busy":
        return [
          {
            ...model,
            status: {
              tag: "Busy",
              date,
              errorOverlay: getErrorOverlay(model.status)
            },
            compilationMode: status.compilationMode,
            browserUiPosition: status.browserUiPosition
          },
          []
        ];
      case "ClientError":
        return [
          {
            ...model,
            status: { tag: "UnexpectedError", date, message: status.message },
            uiExpanded: true
          },
          [
            {
              tag: "TriggerReachedIdleState",
              reason: "ClientError"
            }
          ]
        ];
      case "CompileError":
        return [
          {
            ...model,
            status: {
              tag: "CompileError",
              date,
              sendKey: SEND_KEY_DO_NOT_USE_ALL_THE_TIME,
              errorOverlay: {
                errors: new Map(
                  status.errors.map((error) => {
                    const overlayError = {
                      title: error.title,
                      location: error.location,
                      htmlContent: error.htmlContent,
                      foregroundColor: status.foregroundColor,
                      backgroundColor: status.backgroundColor
                    };
                    const id = CodecJSON.stringify(unknown, overlayError);
                    return [id, overlayError];
                  })
                ),
                openErrorOverlay: status.openErrorOverlay
              },
              openEditorError: void 0
            },
            compilationMode: status.compilationMode,
            browserUiPosition: status.browserUiPosition
          },
          [
            {
              tag: "TriggerReachedIdleState",
              reason: "CompileError"
            }
          ]
        ];
      case "ElmJsonError":
        return [
          {
            ...model,
            status: { tag: "ElmJsonError", date, error: status.error }
          },
          [
            {
              tag: "TriggerReachedIdleState",
              reason: "ElmJsonError"
            }
          ]
        ];
    }
  }
  function reconnect(model, date, { force }) {
    return model.status.tag === "SleepingBeforeReconnect" && (date.getTime() - model.status.date.getTime() >= retryWaitMs(model.status.attemptNumber) || force) ? [
      {
        ...model,
        status: {
          tag: "Connecting",
          date,
          attemptNumber: model.status.attemptNumber
        }
      },
      [
        {
          tag: "Reconnect",
          elmCompiledTimestamp: model.elmCompiledTimestamp
        }
      ]
    ] : [model, []];
  }
  function retryWaitMs(attemptNumber) {
    return Math.min(1e3 + 10 * attemptNumber ** 2, 1e3 * 60);
  }
  function printRetryWaitMs(attemptNumber) {
    return `${retryWaitMs(attemptNumber) / 1e3} seconds`;
  }
  var runCmd = (getNow, elements) => (cmd, mutable, dispatch, _resolvePromise, rejectPromise) => {
    switch (cmd.tag) {
      case "Eval":
        evalWithBackwardsCompatibility(cmd.code).catch((unknownError) => {
          void Promise.reject(unknownError);
          dispatch({ tag: "EvalErrored", date: getNow() });
        });
        return;
      case "NoCmd":
        return;
      case "Reconnect":
        mutable.webSocket = initWebSocket(
          getNow,
          cmd.elmCompiledTimestamp,
          dispatch
        );
        return;
      case "Render": {
        const { model } = cmd;
        const info = {
          version: VERSION,
          webSocketUrl: new URL(mutable.webSocket.url),
          targetName: TARGET_NAME,
          originalCompilationMode: ORIGINAL_COMPILATION_MODE,
          debugModeToggled: getDebugModeToggled(),
          errorOverlayVisible: elements !== void 0 && !elements.overlay.hidden
        };
        if (elements === void 0) {
          if (model.status.tag !== model.previousStatusTag) {
            const isError = statusToStatusType(model.status.tag) === "Error";
            const isWebWorker = typeof window.WorkerGlobalScope !== "undefined" && !isError;
            const consoleMethodName = (
              // `console.info` looks nicer in the browser console for Web Workers.
              // On Node.js, we want to always print to stderr.
              isError || !isWebWorker ? "error" : "info"
            );
            const consoleMethod = console[consoleMethodName];
            consoleMethod(renderWithoutDomElements(model, info));
          }
        } else {
          const { targetRoot } = elements;
          render(getNow, targetRoot, dispatch, model, info, cmd.manageFocus);
          if (typeof elements.container.close === "function" && typeof elements.container.showModal === "function" && // Support users removing elm-watch’s UI (`.showModal()` throws an error in that case).
          elements.container.isConnected) {
            if (elements.overlay.hidden) {
              elements.container.close();
            } else {
              elements.container.showModal();
            }
          }
          if (typeof elements.containerInner.hidePopover === "function" && typeof elements.containerInner.showPopover === "function" && // Support users removing elm-watch’s UI (`.showPopover()` throws an error in that case).
          elements.containerInner.isConnected) {
            elements.containerInner.hidePopover();
            elements.containerInner.showPopover();
          }
        }
        return;
      }
      case "SendMessage": {
        const json = CodecJSON.stringify(
          WebSocketToServerMessage,
          cmd.message
        );
        try {
          mutable.webSocket.send(json);
        } catch (error) {
          console.error("elm-watch: Failed to send WebSocket message:", error);
        }
        return;
      }
      case "SetBrowserUiPosition":
        if (elements !== void 0) {
          setBrowserUiPosition(cmd.browserUiPosition, elements);
        }
        return;
      case "SleepBeforeReconnect":
        runInitCmds(mutable);
        setTimeout(() => {
          if (typeof document === "undefined" || document.visibilityState === "visible") {
            dispatch({ tag: "SleepBeforeReconnectDone", date: getNow() });
          }
        }, retryWaitMs(cmd.attemptNumber));
        return;
      case "TriggerReachedIdleState":
        runInitCmds(mutable);
        Promise.resolve().then(() => {
          __ELM_WATCH.ON_REACHED_IDLE_STATE(cmd.reason);
        }).catch(rejectPromise);
        return;
      case "UpdateErrorOverlay":
        if (elements !== void 0) {
          updateErrorOverlay(
            TARGET_NAME,
            (msg) => {
              dispatch({ tag: "UiMsg", date: getNow(), msg });
            },
            cmd.sendKey,
            cmd.errors,
            elements.overlay,
            elements.overlayCloseButton
          );
        }
        return;
      case "UpdateGlobalStatus":
        __ELM_WATCH.RELOAD_STATUSES.set(TARGET_NAME, cmd.reloadStatus);
        switch (cmd.reloadStatus.tag) {
          case "NoReloadWanted":
          case "MightWantToReload":
            break;
          case "ReloadRequested":
            try {
              window.sessionStorage.setItem(
                RELOAD_TARGET_NAME_KEY_PREFIX + TARGET_NAME,
                cmd.elmCompiledTimestamp.toString()
              );
            } catch {
            }
        }
        reloadPageIfNeeded();
        return;
      // On iOS, if you lock the phone and wait a couple of seconds, the Web
      // Socket disconnects (check the “web socket connections: X” counter in
      // the terminal). Same thing if you just go to the home screen.  When you
      // go back to the tab, I’ve ended up in a state where the WebSocket
      // appears connected, but you don’t receive any messages and when I tried
      // to switch compilation mode the server never got any message. Apparently
      // “broken connections” is a thing with WebSockets and the way you detect
      // them is by sending a ping-pong pair with a timeout:
      // https://github.com/websockets/ws/tree/975382178f8a9355a5a564bb29cb1566889da9ba#how-to-detect-and-close-broken-connections
      // In our case, the window "focus" event occurs when returning to the page
      // after unlocking the phone, or switching from another tab or app, and we
      // already send a `FocusedTab` message then. That’s the perfect ping, and
      // `FocusedTabAcknowledged` is the pong.
      case "WebSocketTimeoutBegin":
        if (mutable.webSocketTimeoutId === void 0) {
          mutable.webSocketTimeoutId = setTimeout(() => {
            mutable.webSocketTimeoutId = void 0;
            mutable.webSocket.close();
            dispatch({
              tag: "WebSocketClosed",
              date: getNow()
            });
          }, __ELM_WATCH.WEBSOCKET_TIMEOUT);
        }
        return;
      case "WebSocketTimeoutClear":
        if (mutable.webSocketTimeoutId !== void 0) {
          clearTimeout(mutable.webSocketTimeoutId);
          mutable.webSocketTimeoutId = void 0;
        }
        return;
    }
  };
  function runInitCmds(mutable) {
    if (!mutable.shouldSkipInitCmds) {
      return;
    }
    const targetData = __ELM_WATCH.TARGET_DATA.get(TARGET_NAME);
    if (targetData !== void 0) {
      for (const apps of targetData.initializedElmApps.values()) {
        for (const app of apps) {
          app.__elmWatchRunInitCmds();
        }
      }
    }
    mutable.shouldSkipInitCmds = false;
  }
  async function evalAsModuleViaBlob(code) {
    const objectURL = URL.createObjectURL(
      new Blob([code], { type: "text/javascript" })
    );
    await import(objectURL);
    URL.revokeObjectURL(objectURL);
  }
  async function evalAsModuleViaDataUri(code) {
    await import(`data:text/javascript,${encodeURIComponent(code)}`);
  }
  var evalAsModule = evalAsModuleViaDataUri;
  evalAsModuleViaBlob("").then(() => {
    evalAsModule = evalAsModuleViaBlob;
  }).catch(() => {
  });
  var evalWithBackwardsCompatibility = async (code) => {
    let f;
    try {
      f = new Function(code);
    } catch (scriptError) {
      try {
        await evalAsModule(code);
      } catch (moduleError) {
        throw new Error(
          `Error when evaluated as a module:

${unknownErrorToString(moduleError)}

Error when evaluated as a script:

${unknownErrorToString(scriptError)}`
        );
      }
      [evalWithBackwardsCompatibility, evalWithBackwardsCompatibility2] = [
        evalWithBackwardsCompatibility2,
        evalWithBackwardsCompatibility
      ];
      return;
    }
    f();
  };
  var evalWithBackwardsCompatibility2 = async (code) => {
    try {
      await evalAsModule(code);
    } catch (moduleError) {
      try {
        const f = new Function(code);
        f();
      } catch (scriptError) {
        throw new Error(
          `Error when evaluated as a module:

${unknownErrorToString(moduleError)}

Error when evaluated as a script:

${unknownErrorToString(scriptError)}`
        );
      }
      [evalWithBackwardsCompatibility, evalWithBackwardsCompatibility2] = [
        evalWithBackwardsCompatibility2,
        evalWithBackwardsCompatibility
      ];
    }
  };
  function parseWebSocketMessageData(data) {
    const decoderResult = decodeWebSocketToClientMessage(data);
    switch (decoderResult.tag) {
      case "DecoderError":
        return {
          tag: "Error",
          message: `Failed to decode web socket message sent from the server:
${format(
            decoderResult.error
          )}`
        };
      case "Valid":
        return {
          tag: "Success",
          message: decoderResult.value
        };
    }
  }
  function getDebugModeToggled() {
    if (__ELM_WATCH.SOME_TARGET_IS_PROXY) {
      return {
        tag: "Disabled",
        reason: noDebuggerYetReason
      };
    }
    const targetData = __ELM_WATCH.TARGET_DATA.get(TARGET_NAME);
    const programTypes = targetData === void 0 ? [] : Array.from(targetData.initializedElmApps.values()).flatMap(
      (apps) => apps.map((app) => app.__elmWatchProgramType)
    );
    if (programTypes.length === 0) {
      return {
        tag: "Disabled",
        reason: noDebuggerNoAppsReason
      };
    }
    const noDebugger = programTypes.filter((programType) => {
      switch (programType) {
        case "Platform.worker":
        case "Html":
          return true;
        case "Browser.sandbox":
        case "Browser.element":
        case "Browser.document":
        case "Browser.application":
          return false;
      }
    });
    return noDebugger.length === programTypes.length ? {
      tag: "Disabled",
      reason: noDebuggerReason(new Set(noDebugger))
    } : { tag: "Enabled" };
  }
  function reloadPageIfNeeded() {
    let shouldReload = false;
    const reasons = [];
    for (const [
      targetName,
      reloadStatus
    ] of __ELM_WATCH.RELOAD_STATUSES.entries()) {
      switch (reloadStatus.tag) {
        case "MightWantToReload":
          return;
        case "NoReloadWanted":
          break;
        case "ReloadRequested":
          shouldReload = true;
          if (reloadStatus.reasons.length > 0) {
            reasons.push([targetName, reloadStatus.reasons]);
          }
          break;
      }
    }
    if (!shouldReload) {
      return;
    }
    const first = reasons[0];
    const [separator, reasonString] = reasons.length === 1 && first !== void 0 && first[1].length === 1 ? [" ", `${first[1].join("")}
(target: ${first[0]})`] : [
      ":\n\n",
      reasons.map(
        ([targetName, subReasons]) => [
          targetName,
          ...subReasons.map((subReason) => `- ${subReason}`)
        ].join("\n")
      ).join("\n\n")
    ];
    const message = reasons.length === 0 ? void 0 : `elm-watch: I did a full page reload because${separator}${reasonString}`;
    __ELM_WATCH.RELOAD_STATUSES = /* @__PURE__ */ new Map();
    __ELM_WATCH.RELOAD_PAGE(message);
  }
  function h(t, {
    attrs,
    style,
    localName,
    ...props
  }, ...children) {
    const element = document.createElement(
      localName ?? t.name.replace(/^HTML(\w+)Element$/, "$1").replace("Anchor", "a").replace("Paragraph", "p").replace(/^([DOU])List$/, "$1l").toLowerCase()
    );
    Object.assign(element, props);
    if (attrs !== void 0) {
      for (const [key, value] of Object.entries(attrs)) {
        element.setAttribute(key, value);
      }
    }
    if (style !== void 0) {
      for (const [key, value] of Object.entries(style)) {
        element.style[key] = value;
      }
    }
    for (const child of children) {
      if (child !== void 0) {
        element.append(
          typeof child === "string" ? document.createTextNode(child) : child
        );
      }
    }
    return element;
  }
  function renderWithoutDomElements(model, info) {
    const statusData = statusIconAndText(model);
    return `${statusData.icon} elm-watch: ${statusData.status} ${formatTime(
      model.status.date
    )} (${info.targetName})`;
  }
  function render(getNow, targetRoot, dispatch, model, info, manageFocus) {
    targetRoot.replaceChildren(
      view(
        (msg) => {
          dispatch({ tag: "UiMsg", date: getNow(), msg });
        },
        model,
        info,
        manageFocus
      )
    );
    const firstFocusableElement = targetRoot.querySelector(`button, [tabindex]`);
    if (manageFocus && firstFocusableElement instanceof HTMLElement) {
      firstFocusableElement.focus();
    }
    __ELM_WATCH.ON_RENDER(TARGET_NAME);
  }
  var CLASS = {
    browserUiPositionButton: "browserUiPositionButton",
    browserUiPositionChooser: "browserUiPositionChooser",
    chevronButton: "chevronButton",
    compilationModeWithIcon: "compilationModeWithIcon",
    container: "container",
    debugModeIcon: "debugModeIcon",
    envNotSet: "envNotSet",
    errorLocationButton: "errorLocationButton",
    errorTitle: "errorTitle",
    expandedUiContainer: "expandedUiContainer",
    flashError: "flashError",
    flashSuccess: "flashSuccess",
    overlay: "overlay",
    overlayCloseButton: "overlayCloseButton",
    root: "root",
    rootBottomHalf: "rootBottomHalf",
    shortStatusContainer: "shortStatusContainer",
    targetName: "targetName",
    targetRoot: "targetRoot"
  };
  function getStatusClass({
    statusType,
    statusTypeChanged,
    hasReceivedHotReload,
    uiRelatedUpdate,
    errorOverlayVisible
  }) {
    switch (statusType) {
      case "Success":
        return statusTypeChanged && hasReceivedHotReload ? CLASS.flashSuccess : void 0;
      case "Error":
        return errorOverlayVisible ? statusTypeChanged && hasReceivedHotReload ? CLASS.flashError : void 0 : uiRelatedUpdate ? void 0 : CLASS.flashError;
      case "Waiting":
        return void 0;
    }
  }
  var CHEVRON_UP = "\u25B2";
  var CHEVRON_DOWN = "\u25BC";
  var CSS = `
input,
button,
select,
textarea {
  font-family: inherit;
  font-size: inherit;
  font-weight: inherit;
  letter-spacing: inherit;
  line-height: inherit;
  color: inherit;
  margin: 0;
}

fieldset {
  display: grid;
  gap: 0.25em;
  margin: 0;
  border: 1px solid var(--grey);
  padding: 0.25em 0.75em 0.5em;
}

fieldset:disabled {
  color: var(--grey);
}

p,
dd {
  margin: 0;
}

dl {
  display: grid;
  grid-template-columns: auto auto;
  gap: 0.25em 1em;
  margin: 0;
  white-space: nowrap;
}

dt {
  text-align: right;
  color: var(--grey);
}

time {
  display: inline-grid;
  overflow: hidden;
}

time::after {
  content: attr(data-format);
  visibility: hidden;
  height: 0;
}

.${CLASS.overlay} {
  position: fixed;
  z-index: -2;
  inset: 0;
  overflow-y: auto;
  padding: 2ch 0;
  user-select: text;
}

.${CLASS.overlayCloseButton} {
  position: fixed;
  z-index: -1;
  top: 0;
  right: 0;
  appearance: none;
  padding: 1em;
  border: none;
  border-radius: 0;
  background: none;
  cursor: pointer;
  font-size: 1.25em;
  filter: drop-shadow(0 0 0.125em var(--backgroundColor));
}

.${CLASS.overlayCloseButton}::before,
.${CLASS.overlayCloseButton}::after {
  content: "";
  display: block;
  position: absolute;
  top: 50%;
  left: 50%;
  width: 0.125em;
  height: 1em;
  background-color: var(--foregroundColor);
  transform: translate(-50%, -50%) rotate(45deg);
}

.${CLASS.overlayCloseButton}::after {
  transform: translate(-50%, -50%) rotate(-45deg);
}

.${CLASS.overlay},
.${CLASS.overlay} pre {
  font-family: ui-monospace, SFMono-Regular, SF Mono, Menlo, Consolas, Liberation Mono, monospace;
}

.${CLASS.overlay} details {
  --border-thickness: 0.125em;
  border-top: var(--border-thickness) solid;
  margin: 2ch 0;
}

.${CLASS.overlay} summary {
  cursor: pointer;
  pointer-events: none;
  display: flex;
  flex-direction: column;
  align-items: flex-start;
  padding: 0 2ch;
  word-break: break-word;
}

.${CLASS.overlay} summary::-webkit-details-marker {
  display: none;
}

.${CLASS.overlay} summary::marker {
  content: none;
}

.${CLASS.overlay} summary > * {
  pointer-events: auto;
}

.${CLASS.errorTitle} {
  display: inline-block;
  font-weight: bold;
  --padding: 1ch;
  padding: 0 var(--padding);
  transform: translate(calc(var(--padding) * -1), calc(-50% - var(--border-thickness) / 2));
}

.${CLASS.errorTitle}::before {
  content: "${CHEVRON_DOWN}";
  display: inline-block;
  margin-right: 1ch;
  transform: translateY(-0.0625em);
}

details[open] > summary > .${CLASS.errorTitle}::before {
  content: "${CHEVRON_UP}";
}

.${CLASS.errorLocationButton} {
  appearance: none;
  padding: 0;
  border: none;
  border-radius: 0;
  background: none;
  text-align: left;
  text-decoration: underline;
  cursor: pointer;
}

.${CLASS.overlay} pre {
  margin: 0;
  padding: 2ch;
  overflow-x: auto;
}

.${CLASS.root} {
  --grey: #767676;
  display: flex;
  align-items: start;
  overflow: auto;
  max-height: 100vh;
  max-width: 100vw;
  color: black;
  font-family: system-ui;
}

.${CLASS.rootBottomHalf} {
  align-items: end;
}

.${CLASS.targetRoot} + .${CLASS.targetRoot} {
  margin-left: -1px;
}

.${CLASS.targetRoot}:only-of-type .${CLASS.debugModeIcon},
.${CLASS.targetRoot}:only-of-type .${CLASS.targetName} {
  display: none;
}

.${CLASS.container} {
  display: flex;
  flex-direction: column-reverse;
  background-color: white;
  border: 1px solid var(--grey);
}

.${CLASS.rootBottomHalf} .${CLASS.container} {
  flex-direction: column;
}

.${CLASS.envNotSet} {
  display: grid;
  gap: 0.75em;
  margin: 2em 0;
}

.${CLASS.envNotSet},
.${CLASS.root} pre {
  border-left: 0.25em solid var(--grey);
  padding-left: 0.5em;
}

.${CLASS.root} pre {
  margin: 0;
  white-space: pre-wrap;
}

.${CLASS.expandedUiContainer} {
  padding: 1em;
  padding-top: 0.75em;
  display: grid;
  gap: 0.75em;
  outline: none;
  contain: paint;
}

.${CLASS.rootBottomHalf} .${CLASS.expandedUiContainer} {
  padding-bottom: 0.75em;
}

.${CLASS.expandedUiContainer}:is(.length0, .length1) {
  grid-template-columns: min-content;
}

.${CLASS.expandedUiContainer} > dl {
  justify-self: start;
}

.${CLASS.expandedUiContainer} label {
  display: grid;
  grid-template-columns: min-content auto;
  align-items: center;
  gap: 0.25em;
}

.${CLASS.expandedUiContainer} label.Disabled {
  color: var(--grey);
}

.${CLASS.expandedUiContainer} label > small {
  grid-column: 2;
}

.${CLASS.compilationModeWithIcon} {
  display: flex;
  align-items: center;
  gap: 0.25em;
}

.${CLASS.browserUiPositionChooser} {
  position: absolute;
  display: grid;
  grid-template-columns: min-content min-content;
  pointer-events: none;
}

.${CLASS.browserUiPositionButton} {
  appearance: none;
  padding: 0;
  border: none;
  background: none;
  border-radius: none;
  pointer-events: auto;
  width: 1em;
  height: 1em;
  text-align: center;
  line-height: 1em;
}

.${CLASS.browserUiPositionButton}:hover {
  background-color: rgba(0, 0, 0, 0.25);
}

.${CLASS.targetRoot}:not(:first-child) .${CLASS.browserUiPositionChooser} {
  display: none;
}

.${CLASS.shortStatusContainer} {
  line-height: 1;
  padding: 0.25em;
  cursor: pointer;
  user-select: none;
  display: flex;
  align-items: center;
  gap: 0.25em;
}

.${CLASS.flashError}::before,
.${CLASS.flashSuccess}::before {
  content: "";
  position: absolute;
  margin-top: 0.5em;
  margin-left: 0.5em;
  --size: min(500px, 100vmin);
  width: var(--size);
  height: var(--size);
  border-radius: 50%;
  animation: flash 0.7s 0.05s ease-out both;
  pointer-events: none;
}

.${CLASS.flashError}::before {
  background-color: #eb0000;
}

.${CLASS.flashSuccess}::before {
  background-color: #00b600;
}

@keyframes flash {
  from {
    transform: translate(-50%, -50%) scale(0);
    opacity: 0.9;
  }

  to {
    transform: translate(-50%, -50%) scale(1);
    opacity: 0;
  }
}

@keyframes nudge {
  from {
    opacity: 0;
  }

  to {
    opacity: 0.8;
  }
}

@media (prefers-reduced-motion: reduce) {
  .${CLASS.flashError}::before,
  .${CLASS.flashSuccess}::before {
    transform: translate(-50%, -50%);
    width: 2em;
    height: 2em;
    animation: nudge 0.25s ease-in-out 4 alternate forwards;
  }
}

.${CLASS.chevronButton} {
  appearance: none;
  border: none;
  border-radius: 0;
  background: none;
  padding: 0;
  cursor: pointer;
}
`;
  function view(dispatch, passedModel, info, manageFocus) {
    const model = __ELM_WATCH.MOCKED_TIMINGS ? {
      ...passedModel,
      status: {
        ...passedModel.status,
        date: /* @__PURE__ */ new Date("2022-02-05T13:10:05Z")
      }
    } : passedModel;
    const statusData = {
      ...statusIconAndText(model),
      ...viewStatus(dispatch, model, info)
    };
    const statusType = statusToStatusType(model.status.tag);
    const statusTypeChanged = statusType !== statusToStatusType(model.previousStatusTag);
    const statusClass = getStatusClass({
      statusType,
      statusTypeChanged,
      hasReceivedHotReload: model.elmCompiledTimestamp !== INITIAL_ELM_COMPILED_TIMESTAMP,
      uiRelatedUpdate: manageFocus,
      errorOverlayVisible: info.errorOverlayVisible
    });
    return h(
      HTMLDivElement,
      { className: CLASS.container },
      model.uiExpanded ? viewExpandedUi(
        model.status,
        statusData,
        info,
        model.browserUiPosition,
        dispatch
      ) : void 0,
      h(
        HTMLDivElement,
        {
          className: CLASS.shortStatusContainer,
          // Placed on the div to increase clickable area.
          onclick: () => {
            dispatch({ tag: "PressedChevron" });
          }
        },
        h(
          HTMLButtonElement,
          {
            className: CLASS.chevronButton,
            attrs: { "aria-expanded": model.uiExpanded.toString() }
          },
          icon(
            model.uiExpanded ? CHEVRON_UP : CHEVRON_DOWN,
            model.uiExpanded ? "Collapse elm-watch" : "Expand elm-watch"
          )
        ),
        compilationModeIcon(model.compilationMode),
        icon(
          statusData.icon,
          statusData.status,
          statusClass === void 0 ? {} : {
            className: statusClass,
            onanimationend: (event) => {
              if (event.currentTarget instanceof HTMLElement) {
                event.currentTarget.classList.remove(statusClass);
              }
            }
          }
        ),
        h(
          HTMLTimeElement,
          { dateTime: model.status.date.toISOString() },
          formatTime(model.status.date)
        ),
        h(HTMLSpanElement, { className: CLASS.targetName }, TARGET_NAME)
      )
    );
  }
  function icon(emoji, alt, props) {
    return h(
      HTMLSpanElement,
      { attrs: { "aria-label": alt }, ...props },
      h(HTMLSpanElement, { attrs: { "aria-hidden": "true" } }, emoji)
    );
  }
  function viewExpandedUi(status, statusData, info, browserUiPosition, dispatch) {
    const items = [
      ["target", info.targetName],
      ["elm-watch", info.version],
      ["web socket", printWebSocketUrl(info.webSocketUrl)],
      [
        "updated",
        h(
          HTMLTimeElement,
          {
            dateTime: status.date.toISOString(),
            attrs: { "data-format": "2044-04-30 04:44:44" }
          },
          `${formatDate(status.date)} ${formatTime(status.date)}`
        )
      ],
      ["status", statusData.status],
      ...statusData.dl
    ];
    const browserUiPositionSendKey = statusToSpecialCaseSendKey(status);
    return h(
      HTMLDivElement,
      {
        className: `${CLASS.expandedUiContainer} length${statusData.content.length}`,
        attrs: {
          // Using the attribute instead of the property so that it can be
          // selected with `querySelector`.
          tabindex: "-1"
        }
      },
      h(
        HTMLDListElement,
        {},
        ...items.flatMap(([key, value]) => [
          h(HTMLElement, { localName: "dt" }, key),
          h(HTMLElement, { localName: "dd" }, value)
        ])
      ),
      ...statusData.content,
      browserUiPositionSendKey === void 0 ? void 0 : viewBrowserUiPositionChooser(
        browserUiPosition,
        dispatch,
        browserUiPositionSendKey
      )
    );
  }
  var allBrowserUiPositionsInOrder = [
    "TopLeft",
    "TopRight",
    "BottomLeft",
    "BottomRight"
  ];
  function viewBrowserUiPositionChooser(currentPosition, dispatch, sendKey) {
    const arrows = getBrowserUiPositionArrows(currentPosition);
    return h(
      HTMLDivElement,
      {
        className: CLASS.browserUiPositionChooser,
        style: browserUiPositionToCssForChooser(currentPosition)
      },
      ...allBrowserUiPositionsInOrder.map((position) => {
        const arrow = arrows[position];
        return arrow === void 0 ? h(HTMLDivElement, { style: { visibility: "hidden" } }, "\xB7") : h(
          HTMLButtonElement,
          {
            className: CLASS.browserUiPositionButton,
            attrs: { "data-position": position },
            onclick: () => {
              dispatch({
                tag: "ChangedBrowserUiPosition",
                browserUiPosition: position,
                sendKey
              });
            }
          },
          arrow
        );
      })
    );
  }
  var ARROW_UP = "\u2191";
  var ARROW_DOWN = "\u2193";
  var ARROW_LEFT = "\u2190";
  var ARROW_RIGHT = "\u2192";
  var ARROW_UP_LEFT = "\u2196";
  var ARROW_UP_RIGHT = "\u2197";
  var ARROW_DOWN_LEFT = "\u2199";
  var ARROW_DOWN_RIGHT = "\u2198";
  function getBrowserUiPositionArrows(browserUiPosition) {
    switch (browserUiPosition) {
      case "TopLeft":
        return {
          TopLeft: void 0,
          TopRight: ARROW_RIGHT,
          BottomLeft: ARROW_DOWN,
          BottomRight: ARROW_DOWN_RIGHT
        };
      case "TopRight":
        return {
          TopLeft: ARROW_LEFT,
          TopRight: void 0,
          BottomLeft: ARROW_DOWN_LEFT,
          BottomRight: ARROW_DOWN
        };
      case "BottomLeft":
        return {
          TopLeft: ARROW_UP,
          TopRight: ARROW_UP_RIGHT,
          BottomLeft: void 0,
          BottomRight: ARROW_RIGHT
        };
      case "BottomRight":
        return {
          TopLeft: ARROW_UP_LEFT,
          TopRight: ARROW_UP,
          BottomLeft: ARROW_LEFT,
          BottomRight: void 0
        };
    }
  }
  function statusIconAndText(model) {
    switch (model.status.tag) {
      case "Busy":
        return {
          icon: "\u23F3",
          status: "Waiting for compilation"
        };
      case "CompileError":
        return {
          icon: "\u{1F6A8}",
          status: "Compilation error"
        };
      case "Connecting":
        return {
          icon: "\u{1F50C}",
          status: "Connecting"
        };
      case "ElmJsonError":
        return {
          icon: "\u{1F6A8}",
          status: "elm.json or inputs error"
        };
      case "EvalError":
        return {
          icon: "\u26D4\uFE0F",
          status: "Eval error"
        };
      case "Idle":
        return {
          icon: "\u2705",
          status: "Successfully compiled"
        };
      case "SleepingBeforeReconnect":
        return {
          icon: "\u{1F50C}",
          status: "Sleeping"
        };
      case "UnexpectedError":
        return {
          icon: "\u274C",
          status: "Unexpected error"
        };
      case "WaitingForReload":
        return model.elmCompiledTimestamp === model.elmCompiledTimestampBeforeReload ? {
          icon: "\u274C",
          status: "Reload trouble"
        } : {
          icon: "\u23F3",
          status: "Waiting for reload"
        };
    }
  }
  function viewStatus(dispatch, model, info) {
    const { status, compilationMode } = model;
    switch (status.tag) {
      case "Busy":
        return {
          dl: [],
          content: [
            ...viewCompilationModeChooser({
              dispatch,
              sendKey: void 0,
              compilationMode,
              // Avoid the warning flashing by when switching modes (which is usually very fast).
              warnAboutCompilationModeMismatch: false,
              info
            }),
            ...status.errorOverlay === void 0 ? [] : [viewErrorOverlayToggleButton(dispatch, status.errorOverlay)]
          ]
        };
      case "CompileError":
        return {
          dl: [],
          content: [
            ...viewCompilationModeChooser({
              dispatch,
              sendKey: status.sendKey,
              compilationMode,
              warnAboutCompilationModeMismatch: true,
              info
            }),
            viewErrorOverlayToggleButton(dispatch, status.errorOverlay),
            ...status.openEditorError === void 0 ? [] : viewOpenEditorError(status.openEditorError)
          ]
        };
      case "Connecting":
        return {
          dl: [
            ["attempt", status.attemptNumber.toString()],
            ["sleep", printRetryWaitMs(status.attemptNumber)]
          ],
          content: [
            ...viewHttpsInfo(info.webSocketUrl),
            h(HTMLButtonElement, { disabled: true }, "Connecting web socket\u2026")
          ]
        };
      case "ElmJsonError":
        return {
          dl: [],
          content: [
            h(HTMLPreElement, { style: { minWidth: "80ch" } }, status.error)
          ]
        };
      case "EvalError":
        return {
          dl: [],
          content: [
            h(
              HTMLParagraphElement,
              {},
              "Check the console in the browser developer tools to see errors!"
            )
          ]
        };
      case "Idle":
        return {
          dl: [],
          content: viewCompilationModeChooser({
            dispatch,
            sendKey: status.sendKey,
            compilationMode,
            warnAboutCompilationModeMismatch: true,
            info
          })
        };
      case "SleepingBeforeReconnect":
        return {
          dl: [
            ["attempt", status.attemptNumber.toString()],
            ["sleep", printRetryWaitMs(status.attemptNumber)]
          ],
          content: [
            ...viewHttpsInfo(info.webSocketUrl),
            h(
              HTMLButtonElement,
              {
                onclick: () => {
                  dispatch({ tag: "PressedReconnectNow" });
                }
              },
              "Reconnect web socket now"
            )
          ]
        };
      case "UnexpectedError":
        return {
          dl: [],
          content: [
            h(
              HTMLParagraphElement,
              {},
              "I ran into an unexpected error! This is the error message:"
            ),
            h(HTMLPreElement, {}, status.message)
          ]
        };
      case "WaitingForReload":
        return {
          dl: [],
          content: model.elmCompiledTimestamp === model.elmCompiledTimestampBeforeReload ? [
            "A while ago I reloaded the page to get new compiled JavaScript.",
            "But it looks like after the last page reload I got the same JavaScript as before, instead of new stuff!",
            `The old JavaScript was compiled ${new Date(
              model.elmCompiledTimestamp
            ).toLocaleString()}, and so was the JavaScript currently running.`,
            "I currently need to reload the page again, but fear a reload loop if I try.",
            "Do you have accidental HTTP caching enabled maybe?",
            "Try hard refreshing the page and see if that helps, and consider disabling HTTP caching during development."
          ].map((text) => h(HTMLParagraphElement, {}, text)) : [h(HTMLParagraphElement, {}, "Waiting for other targets\u2026")]
        };
    }
  }
  function viewErrorOverlayToggleButton(dispatch, errorOverlay) {
    return h(
      HTMLButtonElement,
      {
        attrs: {
          "data-test-id": errorOverlay.openErrorOverlay ? "HideErrorOverlayButton" : "ShowErrorOverlayButton"
        },
        onclick: () => {
          dispatch({
            tag: "ChangedOpenErrorOverlay",
            openErrorOverlay: !errorOverlay.openErrorOverlay
          });
        }
      },
      errorOverlay.openErrorOverlay ? "Hide errors" : "Show errors"
    );
  }
  function viewOpenEditorError(error) {
    switch (error.tag) {
      case "EnvNotSet":
        return [
          h(
            HTMLDivElement,
            { className: CLASS.envNotSet },
            h(
              HTMLParagraphElement,
              {},
              "\u2139\uFE0F Clicking error locations only works if you set it up."
            ),
            h(
              HTMLParagraphElement,
              {},
              "Check this out: ",
              h(
                HTMLAnchorElement,
                {
                  href: "https://lydell.github.io/elm-watch/browser-ui/#clickable-error-locations",
                  target: "_blank",
                  rel: "noreferrer"
                },
                h(
                  HTMLElement,
                  { localName: "strong" },
                  "Clickable error locations"
                )
              )
            )
          )
        ];
      case "InvalidFilePath":
      case "CommandFailed":
        return [
          h(
            HTMLParagraphElement,
            {},
            h(
              HTMLElement,
              { localName: "strong" },
              "Opening the location in your editor failed!"
            )
          ),
          h(HTMLPreElement, {}, error.message)
        ];
    }
  }
  function compilationModeIcon(compilationMode) {
    switch (compilationMode) {
      case "proxy":
        return void 0;
      case "debug":
        return icon("\u{1F41B}", "Debug mode", { className: CLASS.debugModeIcon });
      case "standard":
        return void 0;
      case "optimize":
        return icon("\u{1F680}", "Optimize mode");
    }
  }
  function printWebSocketUrl(url) {
    const hostname = url.hostname.endsWith(".localhost") ? "localhost" : url.hostname;
    return `${url.protocol}//${hostname}:${url.port}`;
  }
  function viewHttpsInfo(webSocketUrl) {
    return webSocketUrl.protocol === "wss:" ? [
      h(
        HTMLParagraphElement,
        {},
        h(HTMLElement, { localName: "strong" }, "Having trouble connecting?")
      ),
      h(
        HTMLParagraphElement,
        {},
        " You might need to ",
        h(
          HTMLAnchorElement,
          { href: new URL(`https://${webSocketUrl.host}/accept`).href },
          "accept elm-watch\u2019s self-signed certificate"
        ),
        ". "
      ),
      h(
        HTMLParagraphElement,
        {},
        h(
          HTMLAnchorElement,
          {
            href: "https://lydell.github.io/elm-watch/https/",
            target: "_blank",
            rel: "noreferrer"
          },
          "More information"
        ),
        "."
      )
    ] : [];
  }
  var noDebuggerYetReason = "The Elm debugger isn't available at this point.";
  var noDebuggerNoAppsReason = "The Elm debugger cannot be enabled until at least one Elm app has been initialized. (Check the browser console for errors if you expected an Elm app to be initialized by now.)";
  function noDebuggerReason(noDebuggerProgramTypes) {
    return `The Elm debugger isn't supported by ${humanList(
      Array.from(noDebuggerProgramTypes, (programType) => `\`${programType}\``),
      "and"
    )} programs.`;
  }
  function reloadReasonToString(reason) {
    switch (reason.tag) {
      case "FlagsTypeChanged":
        return `the flags type in \`${reason.moduleName}\` changed and now the passed flags aren't correct anymore. The idea is to try to run with new flags!
This is the error:
${reason.jsonErrorMessage}`;
      case "HotReloadCaughtError":
        return `hot reload for \`${reason.moduleName}\` failed, probably because of incompatible model changes.
This is the error:
${unknownErrorToString(reason.caughtError)}`;
      case "InitReturnValueChanged":
        return `\`${reason.moduleName}.init\` returned something different than last time. Let's start fresh!`;
      case "MessageTypeChangedInDebugMode":
        return `the message type in \`${reason.moduleName}\` changed in debug mode ("debug metadata" changed).`;
      case "NewPortAdded":
        return `a new port '${reason.name}' was added. The idea is to give JavaScript code a chance to set it up!`;
      case "ProgramTypeChanged":
        return `\`${reason.moduleName}.main\` changed from \`${reason.previousProgramType}\` to \`${reason.newProgramType}\`.`;
    }
  }
  function unknownErrorToString(error) {
    return error instanceof Error ? error.stack !== void 0 ? (
      // In Chrome (V8), `.stack` looks like this: `${errorConstructorName}: ${message}\n${stack}`.
      // In Firefox and Safari, `.stack` is only the stacktrace (does not contain the message).
      error.stack.includes(error.message) ? error.stack : `${error.message}
${error.stack}`
    ) : error.message : repr(error);
  }
  function humanList(list, joinWord) {
    const { length } = list;
    return length <= 1 ? list.join("") : length === 2 ? list.join(` ${joinWord} `) : `${list.slice(0, length - 2).join(", ")}, ${list.slice(-2).join(` ${joinWord} `)}`;
  }
  function viewCompilationModeChooser({
    dispatch,
    sendKey,
    compilationMode: selectedMode,
    warnAboutCompilationModeMismatch,
    info
  }) {
    const compilationModes = [
      { mode: "debug", name: "Debug", toggled: info.debugModeToggled },
      { mode: "standard", name: "Standard", toggled: { tag: "Enabled" } },
      { mode: "optimize", name: "Optimize", toggled: { tag: "Enabled" } }
    ];
    return [
      h(
        HTMLFieldSetElement,
        { disabled: sendKey === void 0 },
        h(HTMLLegendElement, {}, "Compilation mode"),
        ...compilationModes.map(({ mode, name, toggled: status }) => {
          const nameWithIcon = h(
            HTMLSpanElement,
            { className: CLASS.compilationModeWithIcon },
            name,
            mode === selectedMode ? compilationModeIcon(mode) : void 0
          );
          return h(
            HTMLLabelElement,
            { className: status.tag },
            h(HTMLInputElement, {
              type: "radio",
              name: `CompilationMode-${info.targetName}`,
              value: mode,
              checked: mode === selectedMode,
              disabled: sendKey === void 0 || status.tag === "Disabled",
              onchange: sendKey === void 0 ? null : () => {
                dispatch({
                  tag: "ChangedCompilationMode",
                  compilationMode: mode,
                  sendKey
                });
              }
            }),
            ...status.tag === "Enabled" ? [
              nameWithIcon,
              warnAboutCompilationModeMismatch && mode === selectedMode && selectedMode !== info.originalCompilationMode && info.originalCompilationMode !== "proxy" ? h(
                HTMLElement,
                { localName: "small" },
                `Note: The code currently running is in ${ORIGINAL_COMPILATION_MODE} mode.`
              ) : void 0
            ] : [
              nameWithIcon,
              h(HTMLElement, { localName: "small" }, status.reason)
            ]
          );
        })
      )
    ];
  }
  var DATA_TARGET_NAMES = "data-target-names";
  function updateErrorOverlay(targetName, dispatch, sendKey, errors, overlay, overlayCloseButton) {
    const existingErrorElements = new Map(
      Array.from(overlay.children, (element) => [
        element.id,
        {
          targetNames: new Set(
            // Newline is not a valid target name character.
            (element.getAttribute(DATA_TARGET_NAMES) ?? "").split("\n")
          ),
          element
        }
      ])
    );
    for (const [id, { targetNames, element }] of existingErrorElements) {
      if (targetNames.has(targetName) && !errors.has(id)) {
        targetNames.delete(targetName);
        if (targetNames.size === 0) {
          element.remove();
        } else {
          element.setAttribute(DATA_TARGET_NAMES, [...targetNames].join("\n"));
        }
      }
    }
    let previousElement = void 0;
    for (const [id, error] of errors) {
      const maybeExisting = existingErrorElements.get(id);
      if (maybeExisting === void 0) {
        const element = viewOverlayError(
          targetName,
          dispatch,
          sendKey,
          id,
          error
        );
        if (previousElement === void 0) {
          overlay.prepend(element);
        } else {
          previousElement.after(element);
        }
        overlay.style.backgroundColor = error.backgroundColor;
        overlayCloseButton.style.setProperty(
          "--foregroundColor",
          error.foregroundColor
        );
        overlayCloseButton.style.setProperty(
          "--backgroundColor",
          error.backgroundColor
        );
        previousElement = element;
      } else {
        if (!maybeExisting.targetNames.has(targetName)) {
          maybeExisting.element.setAttribute(
            DATA_TARGET_NAMES,
            [...maybeExisting.targetNames, targetName].join("\n")
          );
        }
        previousElement = maybeExisting.element;
      }
    }
    const hidden = !overlay.hasChildNodes();
    overlay.hidden = hidden;
    overlayCloseButton.hidden = hidden;
    overlayCloseButton.style.right = `${overlay.offsetWidth - overlay.clientWidth}px`;
  }
  function viewOverlayError(targetName, dispatch, sendKey, id, error) {
    return h(
      HTMLDetailsElement,
      {
        open: true,
        id,
        style: {
          backgroundColor: error.backgroundColor,
          color: error.foregroundColor
        },
        attrs: {
          [DATA_TARGET_NAMES]: targetName
        }
      },
      h(
        HTMLElement,
        { localName: "summary" },
        h(
          HTMLSpanElement,
          {
            className: CLASS.errorTitle,
            style: {
              backgroundColor: error.backgroundColor
            }
          },
          error.title
        ),
        error.location === void 0 ? void 0 : h(
          HTMLParagraphElement,
          {},
          viewErrorLocation(dispatch, sendKey, error.location)
        )
      ),
      h(HTMLPreElement, { innerHTML: error.htmlContent })
    );
  }
  function viewErrorLocation(dispatch, sendKey, location) {
    switch (location.tag) {
      case "FileOnly":
        return viewErrorLocationButton(
          dispatch,
          sendKey,
          {
            file: location.file,
            line: 1,
            column: 1
          },
          location.file
        );
      case "FileWithLineAndColumn": {
        return viewErrorLocationButton(
          dispatch,
          sendKey,
          location,
          `${location.file}:${location.line}:${location.column}`
        );
      }
      case "Target":
        return `Target: ${location.targetName}`;
    }
  }
  function viewErrorLocationButton(dispatch, sendKey, location, text) {
    return sendKey === void 0 ? text : h(
      HTMLButtonElement,
      {
        className: CLASS.errorLocationButton,
        onclick: () => {
          dispatch({
            tag: "PressedOpenEditor",
            file: location.file,
            line: location.line,
            column: location.column,
            sendKey
          });
        }
      },
      text
    );
  }
  if (typeof WebSocket !== "undefined") {
    run();
  }
})();
(function(scope){
'use strict';

var _Platform_effectManagers = {}, _Scheduler_enqueue; // added by elm-watch

function F(arity, fun, wrapper) {
  wrapper.a = arity;
  wrapper.f = fun;
  return wrapper;
}

function F2(fun) {
  return F(2, fun, function(a) { return function(b) { return fun(a,b); }; })
}
function F3(fun) {
  return F(3, fun, function(a) {
    return function(b) { return function(c) { return fun(a, b, c); }; };
  });
}
function F4(fun) {
  return F(4, fun, function(a) { return function(b) { return function(c) {
    return function(d) { return fun(a, b, c, d); }; }; };
  });
}
function F5(fun) {
  return F(5, fun, function(a) { return function(b) { return function(c) {
    return function(d) { return function(e) { return fun(a, b, c, d, e); }; }; }; };
  });
}
function F6(fun) {
  return F(6, fun, function(a) { return function(b) { return function(c) {
    return function(d) { return function(e) { return function(f) {
    return fun(a, b, c, d, e, f); }; }; }; }; };
  });
}
function F7(fun) {
  return F(7, fun, function(a) { return function(b) { return function(c) {
    return function(d) { return function(e) { return function(f) {
    return function(g) { return fun(a, b, c, d, e, f, g); }; }; }; }; }; };
  });
}
function F8(fun) {
  return F(8, fun, function(a) { return function(b) { return function(c) {
    return function(d) { return function(e) { return function(f) {
    return function(g) { return function(h) {
    return fun(a, b, c, d, e, f, g, h); }; }; }; }; }; }; };
  });
}
function F9(fun) {
  return F(9, fun, function(a) { return function(b) { return function(c) {
    return function(d) { return function(e) { return function(f) {
    return function(g) { return function(h) { return function(i) {
    return fun(a, b, c, d, e, f, g, h, i); }; }; }; }; }; }; }; };
  });
}

function A2(fun, a, b) {
  return fun.a === 2 ? fun.f(a, b) : fun(a)(b);
}
function A3(fun, a, b, c) {
  return fun.a === 3 ? fun.f(a, b, c) : fun(a)(b)(c);
}
function A4(fun, a, b, c, d) {
  return fun.a === 4 ? fun.f(a, b, c, d) : fun(a)(b)(c)(d);
}
function A5(fun, a, b, c, d, e) {
  return fun.a === 5 ? fun.f(a, b, c, d, e) : fun(a)(b)(c)(d)(e);
}
function A6(fun, a, b, c, d, e, f) {
  return fun.a === 6 ? fun.f(a, b, c, d, e, f) : fun(a)(b)(c)(d)(e)(f);
}
function A7(fun, a, b, c, d, e, f, g) {
  return fun.a === 7 ? fun.f(a, b, c, d, e, f, g) : fun(a)(b)(c)(d)(e)(f)(g);
}
function A8(fun, a, b, c, d, e, f, g, h) {
  return fun.a === 8 ? fun.f(a, b, c, d, e, f, g, h) : fun(a)(b)(c)(d)(e)(f)(g)(h);
}
function A9(fun, a, b, c, d, e, f, g, h, i) {
  return fun.a === 9 ? fun.f(a, b, c, d, e, f, g, h, i) : fun(a)(b)(c)(d)(e)(f)(g)(h)(i);
}

console.warn('Compiled in DEV mode. Follow the advice at https://elm-lang.org/0.19.1/optimize for better performance and smaller assets.');


var _JsArray_empty = [];

function _JsArray_singleton(value)
{
    return [value];
}

function _JsArray_length(array)
{
    return array.length;
}

var _JsArray_initialize = F3(function(size, offset, func)
{
    var result = new Array(size);

    for (var i = 0; i < size; i++)
    {
        result[i] = func(offset + i);
    }

    return result;
});

var _JsArray_initializeFromList = F2(function (max, ls)
{
    var result = new Array(max);

    for (var i = 0; i < max && ls.b; i++)
    {
        result[i] = ls.a;
        ls = ls.b;
    }

    result.length = i;
    return _Utils_Tuple2(result, ls);
});

var _JsArray_unsafeGet = F2(function(index, array)
{
    return array[index];
});

var _JsArray_unsafeSet = F3(function(index, value, array)
{
    var length = array.length;
    var result = new Array(length);

    for (var i = 0; i < length; i++)
    {
        result[i] = array[i];
    }

    result[index] = value;
    return result;
});

var _JsArray_push = F2(function(value, array)
{
    var length = array.length;
    var result = new Array(length + 1);

    for (var i = 0; i < length; i++)
    {
        result[i] = array[i];
    }

    result[length] = value;
    return result;
});

var _JsArray_foldl = F3(function(func, acc, array)
{
    var length = array.length;

    for (var i = 0; i < length; i++)
    {
        acc = A2(func, array[i], acc);
    }

    return acc;
});

var _JsArray_foldr = F3(function(func, acc, array)
{
    for (var i = array.length - 1; i >= 0; i--)
    {
        acc = A2(func, array[i], acc);
    }

    return acc;
});

var _JsArray_map = F2(function(func, array)
{
    var length = array.length;
    var result = new Array(length);

    for (var i = 0; i < length; i++)
    {
        result[i] = func(array[i]);
    }

    return result;
});

var _JsArray_indexedMap = F3(function(func, offset, array)
{
    var length = array.length;
    var result = new Array(length);

    for (var i = 0; i < length; i++)
    {
        result[i] = A2(func, offset + i, array[i]);
    }

    return result;
});

var _JsArray_slice = F3(function(from, to, array)
{
    return array.slice(from, to);
});

var _JsArray_appendN = F3(function(n, dest, source)
{
    var destLen = dest.length;
    var itemsToCopy = n - destLen;

    if (itemsToCopy > source.length)
    {
        itemsToCopy = source.length;
    }

    var size = destLen + itemsToCopy;
    var result = new Array(size);

    for (var i = 0; i < destLen; i++)
    {
        result[i] = dest[i];
    }

    for (var i = 0; i < itemsToCopy; i++)
    {
        result[i + destLen] = source[i];
    }

    return result;
});



// LOG

var _Debug_log_UNUSED = F2(function(tag, value)
{
	return value;
});

var _Debug_log = F2(function(tag, value)
{
	console.log(tag + ': ' + _Debug_toString(value));
	return value;
});


// TODOS

function _Debug_todo(moduleName, region)
{
	return function(message) {
		_Debug_crash(8, moduleName, region, message);
	};
}

function _Debug_todoCase(moduleName, region, value)
{
	return function(message) {
		_Debug_crash(9, moduleName, region, value, message);
	};
}


// TO STRING

function _Debug_toString_UNUSED(value)
{
	return '<internals>';
}

function _Debug_toString(value)
{
	return _Debug_toAnsiString(false, value);
}

function _Debug_toAnsiString(ansi, value)
{
	if (typeof value === 'function')
	{
		return _Debug_internalColor(ansi, '<function>');
	}

	if (typeof value === 'boolean')
	{
		return _Debug_ctorColor(ansi, value ? 'True' : 'False');
	}

	if (typeof value === 'number')
	{
		return _Debug_numberColor(ansi, value + '');
	}

	if (value instanceof String)
	{
		return _Debug_charColor(ansi, "'" + _Debug_addSlashes(value, true) + "'");
	}

	if (typeof value === 'string')
	{
		return _Debug_stringColor(ansi, '"' + _Debug_addSlashes(value, false) + '"');
	}

	if (typeof value === 'object' && '$' in value)
	{
		var tag = value.$;

		if (typeof tag === 'number')
		{
			return _Debug_internalColor(ansi, '<internals>');
		}

		if (tag[0] === '#')
		{
			var output = [];
			for (var k in value)
			{
				if (k === '$') continue;
				output.push(_Debug_toAnsiString(ansi, value[k]));
			}
			return '(' + output.join(',') + ')';
		}

		if (tag === 'Set_elm_builtin')
		{
			return _Debug_ctorColor(ansi, 'Set')
				+ _Debug_fadeColor(ansi, '.fromList') + ' '
				+ _Debug_toAnsiString(ansi, $elm$core$Set$toList(value));
		}

		if (tag === 'RBNode_elm_builtin' || tag === 'RBEmpty_elm_builtin')
		{
			return _Debug_ctorColor(ansi, 'Dict')
				+ _Debug_fadeColor(ansi, '.fromList') + ' '
				+ _Debug_toAnsiString(ansi, $elm$core$Dict$toList(value));
		}

		if (tag === 'Array_elm_builtin')
		{
			return _Debug_ctorColor(ansi, 'Array')
				+ _Debug_fadeColor(ansi, '.fromList') + ' '
				+ _Debug_toAnsiString(ansi, $elm$core$Array$toList(value));
		}

		if (tag === '::' || tag === '[]')
		{
			var output = '[';

			value.b && (output += _Debug_toAnsiString(ansi, value.a), value = value.b)

			for (; value.b; value = value.b) // WHILE_CONS
			{
				output += ',' + _Debug_toAnsiString(ansi, value.a);
			}
			return output + ']';
		}

		var output = '';
		for (var i in value)
		{
			if (i === '$') continue;
			var str = _Debug_toAnsiString(ansi, value[i]);
			var c0 = str[0];
			var parenless = c0 === '{' || c0 === '(' || c0 === '[' || c0 === '<' || c0 === '"' || str.indexOf(' ') < 0;
			output += ' ' + (parenless ? str : '(' + str + ')');
		}
		return _Debug_ctorColor(ansi, tag) + output;
	}

	if (typeof DataView === 'function' && value instanceof DataView)
	{
		return _Debug_stringColor(ansi, '<' + value.byteLength + ' bytes>');
	}

	if (typeof File !== 'undefined' && value instanceof File)
	{
		return _Debug_internalColor(ansi, '<' + value.name + '>');
	}

	if (typeof value === 'object')
	{
		var output = [];
		for (var key in value)
		{
			var field = key[0] === '_' ? key.slice(1) : key;
			output.push(_Debug_fadeColor(ansi, field) + ' = ' + _Debug_toAnsiString(ansi, value[key]));
		}
		if (output.length === 0)
		{
			return '{}';
		}
		return '{ ' + output.join(', ') + ' }';
	}

	return _Debug_internalColor(ansi, '<internals>');
}

function _Debug_addSlashes(str, isChar)
{
	var s = str
		.replace(/\\/g, '\\\\')
		.replace(/\n/g, '\\n')
		.replace(/\t/g, '\\t')
		.replace(/\r/g, '\\r')
		.replace(/\v/g, '\\v')
		.replace(/\0/g, '\\0');

	if (isChar)
	{
		return s.replace(/\'/g, '\\\'');
	}
	else
	{
		return s.replace(/\"/g, '\\"');
	}
}

function _Debug_ctorColor(ansi, string)
{
	return ansi ? '\x1b[96m' + string + '\x1b[0m' : string;
}

function _Debug_numberColor(ansi, string)
{
	return ansi ? '\x1b[95m' + string + '\x1b[0m' : string;
}

function _Debug_stringColor(ansi, string)
{
	return ansi ? '\x1b[93m' + string + '\x1b[0m' : string;
}

function _Debug_charColor(ansi, string)
{
	return ansi ? '\x1b[92m' + string + '\x1b[0m' : string;
}

function _Debug_fadeColor(ansi, string)
{
	return ansi ? '\x1b[37m' + string + '\x1b[0m' : string;
}

function _Debug_internalColor(ansi, string)
{
	return ansi ? '\x1b[36m' + string + '\x1b[0m' : string;
}

function _Debug_toHexDigit(n)
{
	return String.fromCharCode(n < 10 ? 48 + n : 55 + n);
}


// CRASH


function _Debug_crash_UNUSED(identifier)
{
	throw new Error('https://github.com/elm/core/blob/1.0.0/hints/' + identifier + '.md');
}


function _Debug_crash(identifier, fact1, fact2, fact3, fact4)
{
	switch(identifier)
	{
		case 0:
			throw new Error('What node should I take over? In JavaScript I need something like:\n\n    Elm.Main.init({\n        node: document.getElementById("elm-node")\n    })\n\nYou need to do this with any Browser.sandbox or Browser.element program.');

		case 1:
			throw new Error('Browser.application programs cannot handle URLs like this:\n\n    ' + document.location.href + '\n\nWhat is the root? The root of your file system? Try looking at this program with `elm reactor` or some other server.');

		case 2:
			var jsonErrorString = fact1;
			throw new Error('Problem with the flags given to your Elm program on initialization.\n\n' + jsonErrorString);

		case 3:
			var portName = fact1;
			throw new Error('There can only be one port named `' + portName + '`, but your program has multiple.');

		case 4:
			var portName = fact1;
			var problem = fact2;
			throw new Error('Trying to send an unexpected type of value through port `' + portName + '`:\n' + problem);

		case 5:
			throw new Error('Trying to use `(==)` on functions.\nThere is no way to know if functions are "the same" in the Elm sense.\nRead more about this at https://package.elm-lang.org/packages/elm/core/latest/Basics#== which describes why it is this way and what the better version will look like.');

		case 6:
			var moduleName = fact1;
			throw new Error('Your page is loading multiple Elm scripts with a module named ' + moduleName + '. Maybe a duplicate script is getting loaded accidentally? If not, rename one of them so I know which is which!');

		case 8:
			var moduleName = fact1;
			var region = fact2;
			var message = fact3;
			throw new Error('TODO in module `' + moduleName + '` ' + _Debug_regionToString(region) + '\n\n' + message);

		case 9:
			var moduleName = fact1;
			var region = fact2;
			var value = fact3;
			var message = fact4;
			throw new Error(
				'TODO in module `' + moduleName + '` from the `case` expression '
				+ _Debug_regionToString(region) + '\n\nIt received the following value:\n\n    '
				+ _Debug_toString(value).replace('\n', '\n    ')
				+ '\n\nBut the branch that handles it says:\n\n    ' + message.replace('\n', '\n    ')
			);

		case 10:
			throw new Error('Bug in https://github.com/elm/virtual-dom/issues');

		case 11:
			throw new Error('Cannot perform mod 0. Division by zero error.');
	}
}

function _Debug_regionToString(region)
{
	if (region.start.line === region.end.line)
	{
		return 'on line ' + region.start.line;
	}
	return 'on lines ' + region.start.line + ' through ' + region.end.line;
}



// EQUALITY

function _Utils_eq(x, y)
{
	for (
		var pair, stack = [], isEqual = _Utils_eqHelp(x, y, 0, stack);
		isEqual && (pair = stack.pop());
		isEqual = _Utils_eqHelp(pair.a, pair.b, 0, stack)
		)
	{}

	return isEqual;
}

function _Utils_eqHelp(x, y, depth, stack)
{
	if (x === y)
	{
		return true;
	}

	if (typeof x !== 'object' || x === null || y === null)
	{
		typeof x === 'function' && _Debug_crash(5);
		return false;
	}

	if (depth > 100)
	{
		stack.push(_Utils_Tuple2(x,y));
		return true;
	}

	/**/
	if (x.$ === 'Set_elm_builtin')
	{
		x = $elm$core$Set$toList(x);
		y = $elm$core$Set$toList(y);
	}
	if (x.$ === 'RBNode_elm_builtin' || x.$ === 'RBEmpty_elm_builtin')
	{
		x = $elm$core$Dict$toList(x);
		y = $elm$core$Dict$toList(y);
	}
	//*/

	/**_UNUSED/
	if (x.$ < 0)
	{
		x = $elm$core$Dict$toList(x);
		y = $elm$core$Dict$toList(y);
	}
	//*/

	for (var key in x)
	{
		if (!_Utils_eqHelp(x[key], y[key], depth + 1, stack))
		{
			return false;
		}
	}
	return true;
}

var _Utils_equal = F2(_Utils_eq);
var _Utils_notEqual = F2(function(a, b) { return !_Utils_eq(a,b); });



// COMPARISONS

// Code in Generate/JavaScript.hs, Basics.js, and List.js depends on
// the particular integer values assigned to LT, EQ, and GT.

function _Utils_cmp(x, y, ord)
{
	if (typeof x !== 'object')
	{
		return x === y ? /*EQ*/ 0 : x < y ? /*LT*/ -1 : /*GT*/ 1;
	}

	/**/
	if (x instanceof String)
	{
		var a = x.valueOf();
		var b = y.valueOf();
		return a === b ? 0 : a < b ? -1 : 1;
	}
	//*/

	/**_UNUSED/
	if (typeof x.$ === 'undefined')
	//*/
	/**/
	if (x.$[0] === '#')
	//*/
	{
		return (ord = _Utils_cmp(x.a, y.a))
			? ord
			: (ord = _Utils_cmp(x.b, y.b))
				? ord
				: _Utils_cmp(x.c, y.c);
	}

	// traverse conses until end of a list or a mismatch
	for (; x.b && y.b && !(ord = _Utils_cmp(x.a, y.a)); x = x.b, y = y.b) {} // WHILE_CONSES
	return ord || (x.b ? /*GT*/ 1 : y.b ? /*LT*/ -1 : /*EQ*/ 0);
}

var _Utils_lt = F2(function(a, b) { return _Utils_cmp(a, b) < 0; });
var _Utils_le = F2(function(a, b) { return _Utils_cmp(a, b) < 1; });
var _Utils_gt = F2(function(a, b) { return _Utils_cmp(a, b) > 0; });
var _Utils_ge = F2(function(a, b) { return _Utils_cmp(a, b) >= 0; });

var _Utils_compare = F2(function(x, y)
{
	var n = _Utils_cmp(x, y);
	return n < 0 ? $elm$core$Basics$LT : n ? $elm$core$Basics$GT : $elm$core$Basics$EQ;
});


// COMMON VALUES

var _Utils_Tuple0_UNUSED = 0;
var _Utils_Tuple0 = { $: '#0' };

function _Utils_Tuple2_UNUSED(a, b) { return { a: a, b: b }; }
function _Utils_Tuple2(a, b) { return { $: '#2', a: a, b: b }; }

function _Utils_Tuple3_UNUSED(a, b, c) { return { a: a, b: b, c: c }; }
function _Utils_Tuple3(a, b, c) { return { $: '#3', a: a, b: b, c: c }; }

function _Utils_chr_UNUSED(c) { return c; }
function _Utils_chr(c) { return new String(c); }


// RECORDS

function _Utils_update(oldRecord, updatedFields)
{
	var newRecord = {};

	for (var key in oldRecord)
	{
		newRecord[key] = oldRecord[key];
	}

	for (var key in updatedFields)
	{
		newRecord[key] = updatedFields[key];
	}

	return newRecord;
}


// APPEND

var _Utils_append = F2(_Utils_ap);

function _Utils_ap(xs, ys)
{
	// append Strings
	if (typeof xs === 'string')
	{
		return xs + ys;
	}

	// append Lists
	if (!xs.b)
	{
		return ys;
	}
	var root = _List_Cons(xs.a, ys);
	xs = xs.b
	for (var curr = root; xs.b; xs = xs.b) // WHILE_CONS
	{
		curr = curr.b = _List_Cons(xs.a, ys);
	}
	return root;
}



var _List_Nil_UNUSED = { $: 0 };
var _List_Nil = { $: '[]' };

function _List_Cons_UNUSED(hd, tl) { return { $: 1, a: hd, b: tl }; }
function _List_Cons(hd, tl) { return { $: '::', a: hd, b: tl }; }


var _List_cons = F2(_List_Cons);

function _List_fromArray(arr)
{
	var out = _List_Nil;
	for (var i = arr.length; i--; )
	{
		out = _List_Cons(arr[i], out);
	}
	return out;
}

function _List_toArray(xs)
{
	for (var out = []; xs.b; xs = xs.b) // WHILE_CONS
	{
		out.push(xs.a);
	}
	return out;
}

var _List_map2 = F3(function(f, xs, ys)
{
	for (var arr = []; xs.b && ys.b; xs = xs.b, ys = ys.b) // WHILE_CONSES
	{
		arr.push(A2(f, xs.a, ys.a));
	}
	return _List_fromArray(arr);
});

var _List_map3 = F4(function(f, xs, ys, zs)
{
	for (var arr = []; xs.b && ys.b && zs.b; xs = xs.b, ys = ys.b, zs = zs.b) // WHILE_CONSES
	{
		arr.push(A3(f, xs.a, ys.a, zs.a));
	}
	return _List_fromArray(arr);
});

var _List_map4 = F5(function(f, ws, xs, ys, zs)
{
	for (var arr = []; ws.b && xs.b && ys.b && zs.b; ws = ws.b, xs = xs.b, ys = ys.b, zs = zs.b) // WHILE_CONSES
	{
		arr.push(A4(f, ws.a, xs.a, ys.a, zs.a));
	}
	return _List_fromArray(arr);
});

var _List_map5 = F6(function(f, vs, ws, xs, ys, zs)
{
	for (var arr = []; vs.b && ws.b && xs.b && ys.b && zs.b; vs = vs.b, ws = ws.b, xs = xs.b, ys = ys.b, zs = zs.b) // WHILE_CONSES
	{
		arr.push(A5(f, vs.a, ws.a, xs.a, ys.a, zs.a));
	}
	return _List_fromArray(arr);
});

var _List_sortBy = F2(function(f, xs)
{
	return _List_fromArray(_List_toArray(xs).sort(function(a, b) {
		return _Utils_cmp(f(a), f(b));
	}));
});

var _List_sortWith = F2(function(f, xs)
{
	return _List_fromArray(_List_toArray(xs).sort(function(a, b) {
		var ord = A2(f, a, b);
		return ord === $elm$core$Basics$EQ ? 0 : ord === $elm$core$Basics$LT ? -1 : 1;
	}));
});



// MATH

var _Basics_add = F2(function(a, b) { return a + b; });
var _Basics_sub = F2(function(a, b) { return a - b; });
var _Basics_mul = F2(function(a, b) { return a * b; });
var _Basics_fdiv = F2(function(a, b) { return a / b; });
var _Basics_idiv = F2(function(a, b) { return (a / b) | 0; });
var _Basics_pow = F2(Math.pow);

var _Basics_remainderBy = F2(function(b, a) { return a % b; });

// https://www.microsoft.com/en-us/research/wp-content/uploads/2016/02/divmodnote-letter.pdf
var _Basics_modBy = F2(function(modulus, x)
{
	var answer = x % modulus;
	return modulus === 0
		? _Debug_crash(11)
		:
	((answer > 0 && modulus < 0) || (answer < 0 && modulus > 0))
		? answer + modulus
		: answer;
});


// TRIGONOMETRY

var _Basics_pi = Math.PI;
var _Basics_e = Math.E;
var _Basics_cos = Math.cos;
var _Basics_sin = Math.sin;
var _Basics_tan = Math.tan;
var _Basics_acos = Math.acos;
var _Basics_asin = Math.asin;
var _Basics_atan = Math.atan;
var _Basics_atan2 = F2(Math.atan2);


// MORE MATH

function _Basics_toFloat(x) { return x; }
function _Basics_truncate(n) { return n | 0; }
function _Basics_isInfinite(n) { return n === Infinity || n === -Infinity; }

var _Basics_ceiling = Math.ceil;
var _Basics_floor = Math.floor;
var _Basics_round = Math.round;
var _Basics_sqrt = Math.sqrt;
var _Basics_log = Math.log;
var _Basics_isNaN = isNaN;


// BOOLEANS

function _Basics_not(bool) { return !bool; }
var _Basics_and = F2(function(a, b) { return a && b; });
var _Basics_or  = F2(function(a, b) { return a || b; });
var _Basics_xor = F2(function(a, b) { return a !== b; });



var _String_cons = F2(function(chr, str)
{
	return chr + str;
});

function _String_uncons(string)
{
	var word = string.charCodeAt(0);
	return !isNaN(word)
		? $elm$core$Maybe$Just(
			0xD800 <= word && word <= 0xDBFF
				? _Utils_Tuple2(_Utils_chr(string[0] + string[1]), string.slice(2))
				: _Utils_Tuple2(_Utils_chr(string[0]), string.slice(1))
		)
		: $elm$core$Maybe$Nothing;
}

var _String_append = F2(function(a, b)
{
	return a + b;
});

function _String_length(str)
{
	return str.length;
}

var _String_map = F2(function(func, string)
{
	var len = string.length;
	var array = new Array(len);
	var i = 0;
	while (i < len)
	{
		var word = string.charCodeAt(i);
		if (0xD800 <= word && word <= 0xDBFF)
		{
			array[i] = func(_Utils_chr(string[i] + string[i+1]));
			i += 2;
			continue;
		}
		array[i] = func(_Utils_chr(string[i]));
		i++;
	}
	return array.join('');
});

var _String_filter = F2(function(isGood, str)
{
	var arr = [];
	var len = str.length;
	var i = 0;
	while (i < len)
	{
		var char = str[i];
		var word = str.charCodeAt(i);
		i++;
		if (0xD800 <= word && word <= 0xDBFF)
		{
			char += str[i];
			i++;
		}

		if (isGood(_Utils_chr(char)))
		{
			arr.push(char);
		}
	}
	return arr.join('');
});

function _String_reverse(str)
{
	var len = str.length;
	var arr = new Array(len);
	var i = 0;
	while (i < len)
	{
		var word = str.charCodeAt(i);
		if (0xD800 <= word && word <= 0xDBFF)
		{
			arr[len - i] = str[i + 1];
			i++;
			arr[len - i] = str[i - 1];
			i++;
		}
		else
		{
			arr[len - i] = str[i];
			i++;
		}
	}
	return arr.join('');
}

var _String_foldl = F3(function(func, state, string)
{
	var len = string.length;
	var i = 0;
	while (i < len)
	{
		var char = string[i];
		var word = string.charCodeAt(i);
		i++;
		if (0xD800 <= word && word <= 0xDBFF)
		{
			char += string[i];
			i++;
		}
		state = A2(func, _Utils_chr(char), state);
	}
	return state;
});

var _String_foldr = F3(function(func, state, string)
{
	var i = string.length;
	while (i--)
	{
		var char = string[i];
		var word = string.charCodeAt(i);
		if (0xDC00 <= word && word <= 0xDFFF)
		{
			i--;
			char = string[i] + char;
		}
		state = A2(func, _Utils_chr(char), state);
	}
	return state;
});

var _String_split = F2(function(sep, str)
{
	return str.split(sep);
});

var _String_join = F2(function(sep, strs)
{
	return strs.join(sep);
});

var _String_slice = F3(function(start, end, str) {
	return str.slice(start, end);
});

function _String_trim(str)
{
	return str.trim();
}

function _String_trimLeft(str)
{
	return str.replace(/^\s+/, '');
}

function _String_trimRight(str)
{
	return str.replace(/\s+$/, '');
}

function _String_words(str)
{
	return _List_fromArray(str.trim().split(/\s+/g));
}

function _String_lines(str)
{
	return _List_fromArray(str.split(/\r\n|\r|\n/g));
}

function _String_toUpper(str)
{
	return str.toUpperCase();
}

function _String_toLower(str)
{
	return str.toLowerCase();
}

var _String_any = F2(function(isGood, string)
{
	var i = string.length;
	while (i--)
	{
		var char = string[i];
		var word = string.charCodeAt(i);
		if (0xDC00 <= word && word <= 0xDFFF)
		{
			i--;
			char = string[i] + char;
		}
		if (isGood(_Utils_chr(char)))
		{
			return true;
		}
	}
	return false;
});

var _String_all = F2(function(isGood, string)
{
	var i = string.length;
	while (i--)
	{
		var char = string[i];
		var word = string.charCodeAt(i);
		if (0xDC00 <= word && word <= 0xDFFF)
		{
			i--;
			char = string[i] + char;
		}
		if (!isGood(_Utils_chr(char)))
		{
			return false;
		}
	}
	return true;
});

var _String_contains = F2(function(sub, str)
{
	return str.indexOf(sub) > -1;
});

var _String_startsWith = F2(function(sub, str)
{
	return str.indexOf(sub) === 0;
});

var _String_endsWith = F2(function(sub, str)
{
	return str.length >= sub.length &&
		str.lastIndexOf(sub) === str.length - sub.length;
});

var _String_indexes = F2(function(sub, str)
{
	var subLen = sub.length;

	if (subLen < 1)
	{
		return _List_Nil;
	}

	var i = 0;
	var is = [];

	while ((i = str.indexOf(sub, i)) > -1)
	{
		is.push(i);
		i = i + subLen;
	}

	return _List_fromArray(is);
});


// TO STRING

function _String_fromNumber(number)
{
	return number + '';
}


// INT CONVERSIONS

function _String_toInt(str)
{
	var total = 0;
	var code0 = str.charCodeAt(0);
	var start = code0 == 0x2B /* + */ || code0 == 0x2D /* - */ ? 1 : 0;

	for (var i = start; i < str.length; ++i)
	{
		var code = str.charCodeAt(i);
		if (code < 0x30 || 0x39 < code)
		{
			return $elm$core$Maybe$Nothing;
		}
		total = 10 * total + code - 0x30;
	}

	return i == start
		? $elm$core$Maybe$Nothing
		: $elm$core$Maybe$Just(code0 == 0x2D ? -total : total);
}


// FLOAT CONVERSIONS

function _String_toFloat(s)
{
	// check if it is a hex, octal, or binary number
	if (s.length === 0 || /[\sxbo]/.test(s))
	{
		return $elm$core$Maybe$Nothing;
	}
	var n = +s;
	// faster isNaN check
	return n === n ? $elm$core$Maybe$Just(n) : $elm$core$Maybe$Nothing;
}

function _String_fromList(chars)
{
	return _List_toArray(chars).join('');
}




function _Char_toCode(char)
{
	var code = char.charCodeAt(0);
	if (0xD800 <= code && code <= 0xDBFF)
	{
		return (code - 0xD800) * 0x400 + char.charCodeAt(1) - 0xDC00 + 0x10000
	}
	return code;
}

function _Char_fromCode(code)
{
	return _Utils_chr(
		(code < 0 || 0x10FFFF < code)
			? '\uFFFD'
			:
		(code <= 0xFFFF)
			? String.fromCharCode(code)
			:
		(code -= 0x10000,
			String.fromCharCode(Math.floor(code / 0x400) + 0xD800, code % 0x400 + 0xDC00)
		)
	);
}

function _Char_toUpper(char)
{
	return _Utils_chr(char.toUpperCase());
}

function _Char_toLower(char)
{
	return _Utils_chr(char.toLowerCase());
}

function _Char_toLocaleUpper(char)
{
	return _Utils_chr(char.toLocaleUpperCase());
}

function _Char_toLocaleLower(char)
{
	return _Utils_chr(char.toLocaleLowerCase());
}



/**/
function _Json_errorToString(error)
{
	return $elm$json$Json$Decode$errorToString(error);
}
//*/


// CORE DECODERS

function _Json_succeed(msg)
{
	return {
		$: 0,
		a: msg
	};
}

function _Json_fail(msg)
{
	return {
		$: 1,
		a: msg
	};
}

function _Json_decodePrim(decoder)
{
	return { $: 2, b: decoder };
}

var _Json_decodeInt = _Json_decodePrim(function(value) {
	return (typeof value !== 'number')
		? _Json_expecting('an INT', value)
		:
	(-2147483647 < value && value < 2147483647 && (value | 0) === value)
		? $elm$core$Result$Ok(value)
		:
	(isFinite(value) && !(value % 1))
		? $elm$core$Result$Ok(value)
		: _Json_expecting('an INT', value);
});

var _Json_decodeBool = _Json_decodePrim(function(value) {
	return (typeof value === 'boolean')
		? $elm$core$Result$Ok(value)
		: _Json_expecting('a BOOL', value);
});

var _Json_decodeFloat = _Json_decodePrim(function(value) {
	return (typeof value === 'number')
		? $elm$core$Result$Ok(value)
		: _Json_expecting('a FLOAT', value);
});

var _Json_decodeValue = _Json_decodePrim(function(value) {
	return $elm$core$Result$Ok(_Json_wrap(value));
});

var _Json_decodeString = _Json_decodePrim(function(value) {
	return (typeof value === 'string')
		? $elm$core$Result$Ok(value)
		: (value instanceof String)
			? $elm$core$Result$Ok(value + '')
			: _Json_expecting('a STRING', value);
});

function _Json_decodeList(decoder) { return { $: 3, b: decoder }; }
function _Json_decodeArray(decoder) { return { $: 4, b: decoder }; }

function _Json_decodeNull(value) { return { $: 5, c: value }; }

var _Json_decodeField = F2(function(field, decoder)
{
	return {
		$: 6,
		d: field,
		b: decoder
	};
});

var _Json_decodeIndex = F2(function(index, decoder)
{
	return {
		$: 7,
		e: index,
		b: decoder
	};
});

function _Json_decodeKeyValuePairs(decoder)
{
	return {
		$: 8,
		b: decoder
	};
}

function _Json_mapMany(f, decoders)
{
	return {
		$: 9,
		f: f,
		g: decoders
	};
}

var _Json_andThen = F2(function(callback, decoder)
{
	return {
		$: 10,
		b: decoder,
		h: callback
	};
});

function _Json_oneOf(decoders)
{
	return {
		$: 11,
		g: decoders
	};
}


// DECODING OBJECTS

var _Json_map1 = F2(function(f, d1)
{
	return _Json_mapMany(f, [d1]);
});

var _Json_map2 = F3(function(f, d1, d2)
{
	return _Json_mapMany(f, [d1, d2]);
});

var _Json_map3 = F4(function(f, d1, d2, d3)
{
	return _Json_mapMany(f, [d1, d2, d3]);
});

var _Json_map4 = F5(function(f, d1, d2, d3, d4)
{
	return _Json_mapMany(f, [d1, d2, d3, d4]);
});

var _Json_map5 = F6(function(f, d1, d2, d3, d4, d5)
{
	return _Json_mapMany(f, [d1, d2, d3, d4, d5]);
});

var _Json_map6 = F7(function(f, d1, d2, d3, d4, d5, d6)
{
	return _Json_mapMany(f, [d1, d2, d3, d4, d5, d6]);
});

var _Json_map7 = F8(function(f, d1, d2, d3, d4, d5, d6, d7)
{
	return _Json_mapMany(f, [d1, d2, d3, d4, d5, d6, d7]);
});

var _Json_map8 = F9(function(f, d1, d2, d3, d4, d5, d6, d7, d8)
{
	return _Json_mapMany(f, [d1, d2, d3, d4, d5, d6, d7, d8]);
});


// DECODE

var _Json_runOnString = F2(function(decoder, string)
{
	try
	{
		var value = JSON.parse(string);
		return _Json_runHelp(decoder, value);
	}
	catch (e)
	{
		return $elm$core$Result$Err(A2($elm$json$Json$Decode$Failure, 'This is not valid JSON! ' + e.message, _Json_wrap(string)));
	}
});

var _Json_run = F2(function(decoder, value)
{
	return _Json_runHelp(decoder, _Json_unwrap(value));
});

function _Json_runHelp(decoder, value)
{
	switch (decoder.$)
	{
		case 2:
			return decoder.b(value);

		case 5:
			return (value === null)
				? $elm$core$Result$Ok(decoder.c)
				: _Json_expecting('null', value);

		case 3:
			if (!_Json_isArray(value))
			{
				return _Json_expecting('a LIST', value);
			}
			return _Json_runArrayDecoder(decoder.b, value, _List_fromArray);

		case 4:
			if (!_Json_isArray(value))
			{
				return _Json_expecting('an ARRAY', value);
			}
			return _Json_runArrayDecoder(decoder.b, value, _Json_toElmArray);

		case 6:
			var field = decoder.d;
			if (typeof value !== 'object' || value === null || !(field in value))
			{
				return _Json_expecting('an OBJECT with a field named `' + field + '`', value);
			}
			var result = _Json_runHelp(decoder.b, value[field]);
			return ($elm$core$Result$isOk(result)) ? result : $elm$core$Result$Err(A2($elm$json$Json$Decode$Field, field, result.a));

		case 7:
			var index = decoder.e;
			if (!_Json_isArray(value))
			{
				return _Json_expecting('an ARRAY', value);
			}
			if (index >= value.length)
			{
				return _Json_expecting('a LONGER array. Need index ' + index + ' but only see ' + value.length + ' entries', value);
			}
			var result = _Json_runHelp(decoder.b, value[index]);
			return ($elm$core$Result$isOk(result)) ? result : $elm$core$Result$Err(A2($elm$json$Json$Decode$Index, index, result.a));

		case 8:
			if (typeof value !== 'object' || value === null || _Json_isArray(value))
			{
				return _Json_expecting('an OBJECT', value);
			}

			var keyValuePairs = _List_Nil;
			// TODO test perf of Object.keys and switch when support is good enough
			for (var key in value)
			{
				if (value.hasOwnProperty(key))
				{
					var result = _Json_runHelp(decoder.b, value[key]);
					if (!$elm$core$Result$isOk(result))
					{
						return $elm$core$Result$Err(A2($elm$json$Json$Decode$Field, key, result.a));
					}
					keyValuePairs = _List_Cons(_Utils_Tuple2(key, result.a), keyValuePairs);
				}
			}
			return $elm$core$Result$Ok($elm$core$List$reverse(keyValuePairs));

		case 9:
			var answer = decoder.f;
			var decoders = decoder.g;
			for (var i = 0; i < decoders.length; i++)
			{
				var result = _Json_runHelp(decoders[i], value);
				if (!$elm$core$Result$isOk(result))
				{
					return result;
				}
				answer = answer(result.a);
			}
			return $elm$core$Result$Ok(answer);

		case 10:
			var result = _Json_runHelp(decoder.b, value);
			return (!$elm$core$Result$isOk(result))
				? result
				: _Json_runHelp(decoder.h(result.a), value);

		case 11:
			var errors = _List_Nil;
			for (var temp = decoder.g; temp.b; temp = temp.b) // WHILE_CONS
			{
				var result = _Json_runHelp(temp.a, value);
				if ($elm$core$Result$isOk(result))
				{
					return result;
				}
				errors = _List_Cons(result.a, errors);
			}
			return $elm$core$Result$Err($elm$json$Json$Decode$OneOf($elm$core$List$reverse(errors)));

		case 1:
			return $elm$core$Result$Err(A2($elm$json$Json$Decode$Failure, decoder.a, _Json_wrap(value)));

		case 0:
			return $elm$core$Result$Ok(decoder.a);
	}
}

function _Json_runArrayDecoder(decoder, value, toElmValue)
{
	var len = value.length;
	var array = new Array(len);
	for (var i = 0; i < len; i++)
	{
		var result = _Json_runHelp(decoder, value[i]);
		if (!$elm$core$Result$isOk(result))
		{
			return $elm$core$Result$Err(A2($elm$json$Json$Decode$Index, i, result.a));
		}
		array[i] = result.a;
	}
	return $elm$core$Result$Ok(toElmValue(array));
}

function _Json_isArray(value)
{
	return Array.isArray(value) || (typeof FileList !== 'undefined' && value instanceof FileList);
}

function _Json_toElmArray(array)
{
	return A2($elm$core$Array$initialize, array.length, function(i) { return array[i]; });
}

function _Json_expecting(type, value)
{
	return $elm$core$Result$Err(A2($elm$json$Json$Decode$Failure, 'Expecting ' + type, _Json_wrap(value)));
}


// EQUALITY

function _Json_equality(x, y)
{
	if (x === y)
	{
		return true;
	}

	if (x.$ !== y.$)
	{
		return false;
	}

	switch (x.$)
	{
		case 0:
		case 1:
			return x.a === y.a;

		case 2:
			return x.b === y.b;

		case 5:
			return x.c === y.c;

		case 3:
		case 4:
		case 8:
			return _Json_equality(x.b, y.b);

		case 6:
			return x.d === y.d && _Json_equality(x.b, y.b);

		case 7:
			return x.e === y.e && _Json_equality(x.b, y.b);

		case 9:
			return x.f === y.f && _Json_listEquality(x.g, y.g);

		case 10:
			return x.h === y.h && _Json_equality(x.b, y.b);

		case 11:
			return _Json_listEquality(x.g, y.g);
	}
}

function _Json_listEquality(aDecoders, bDecoders)
{
	var len = aDecoders.length;
	if (len !== bDecoders.length)
	{
		return false;
	}
	for (var i = 0; i < len; i++)
	{
		if (!_Json_equality(aDecoders[i], bDecoders[i]))
		{
			return false;
		}
	}
	return true;
}


// ENCODE

var _Json_encode = F2(function(indentLevel, value)
{
	return JSON.stringify(_Json_unwrap(value), null, indentLevel) + '';
});

function _Json_wrap(value) { return { $: 0, a: value }; }
function _Json_unwrap(value) { return value.a; }

function _Json_wrap_UNUSED(value) { return value; }
function _Json_unwrap_UNUSED(value) { return value; }

function _Json_emptyArray() { return []; }
function _Json_emptyObject() { return {}; }

var _Json_addField = F3(function(key, value, object)
{
	object[key] = _Json_unwrap(value);
	return object;
});

function _Json_addEntry(func)
{
	return F2(function(entry, array)
	{
		array.push(_Json_unwrap(func(entry)));
		return array;
	});
}

var _Json_encodeNull = _Json_wrap(null);



// TASKS

function _Scheduler_succeed(value)
{
	return {
		$: 0,
		a: value
	};
}

function _Scheduler_fail(error)
{
	return {
		$: 1,
		a: error
	};
}

// This function was slightly modified by elm-watch.
function _Scheduler_binding(callback)
{
	return {
		$: 2,
		b: callback,
		// c: null // commented out by elm-watch
		c: Function.prototype // added by elm-watch
	};
}

var _Scheduler_andThen = F2(function(callback, task)
{
	return {
		$: 3,
		b: callback,
		d: task
	};
});

var _Scheduler_onError = F2(function(callback, task)
{
	return {
		$: 4,
		b: callback,
		d: task
	};
});

function _Scheduler_receive(callback)
{
	return {
		$: 5,
		b: callback
	};
}


// PROCESSES

var _Scheduler_guid = 0;

function _Scheduler_rawSpawn(task)
{
	var proc = {
		$: 0,
		e: _Scheduler_guid++,
		f: task,
		g: null,
		h: []
	};

	_Scheduler_enqueue(proc);

	return proc;
}

function _Scheduler_spawn(task)
{
	return _Scheduler_binding(function(callback) {
		callback(_Scheduler_succeed(_Scheduler_rawSpawn(task)));
	});
}

function _Scheduler_rawSend(proc, msg)
{
	proc.h.push(msg);
	_Scheduler_enqueue(proc);
}

var _Scheduler_send = F2(function(proc, msg)
{
	return _Scheduler_binding(function(callback) {
		_Scheduler_rawSend(proc, msg);
		callback(_Scheduler_succeed(_Utils_Tuple0));
	});
});

function _Scheduler_kill(proc)
{
	return _Scheduler_binding(function(callback) {
		var task = proc.f;
		if (task.$ === 2 && task.c)
		{
			task.c();
		}

		proc.f = null;

		callback(_Scheduler_succeed(_Utils_Tuple0));
	});
}


/* STEP PROCESSES

type alias Process =
  { $ : tag
  , id : unique_id
  , root : Task
  , stack : null | { $: SUCCEED | FAIL, a: callback, b: stack }
  , mailbox : [msg]
  }

*/


var _Scheduler_working = false;
var _Scheduler_queue = [];


function _Scheduler_enqueue(proc)
{
	_Scheduler_queue.push(proc);
	if (_Scheduler_working)
	{
		return;
	}
	_Scheduler_working = true;
	while (proc = _Scheduler_queue.shift())
	{
		_Scheduler_step(proc);
	}
	_Scheduler_working = false;
}


function _Scheduler_step(proc)
{
	while (proc.f)
	{
		var rootTag = proc.f.$;
		if (rootTag === 0 || rootTag === 1)
		{
			while (proc.g && proc.g.$ !== rootTag)
			{
				proc.g = proc.g.i;
			}
			if (!proc.g)
			{
				return;
			}
			proc.f = proc.g.b(proc.f.a);
			proc.g = proc.g.i;
		}
		else if (rootTag === 2)
		{
			proc.f.c = proc.f.b(function(newRoot) {
				proc.f = newRoot;
				_Scheduler_enqueue(proc);
			// }); // commented out by elm-watch
			}) || Function.prototype; // added by elm-watch
			return;
		}
		else if (rootTag === 5)
		{
			if (proc.h.length === 0)
			{
				return;
			}
			proc.f = proc.f.b(proc.h.shift());
		}
		else // if (rootTag === 3 || rootTag === 4)
		{
			proc.g = {
				$: rootTag === 3 ? 0 : 1,
				b: proc.f.b,
				i: proc.g
			};
			proc.f = proc.f.d;
		}
	}
}



function _Process_sleep(time)
{
	return _Scheduler_binding(function(callback) {
		var id = setTimeout(function() {
			callback(_Scheduler_succeed(_Utils_Tuple0));
		}, time);

		return function() { clearTimeout(id); };
	});
}




// PROGRAMS


// This function was slightly modified by elm-watch.
var _Platform_worker = F4(function(impl, flagDecoder, debugMetadata, args)
{
	return _Platform_initialize(
		"Platform.worker", // added by elm-watch
		false, // isDebug, added by elm-watch
		debugMetadata, // added by elm-watch
		flagDecoder,
		args,
		impl.init,
		// impl.update, // commented out by elm-watch
		// impl.subscriptions, // commented out by elm-watch
		impl, // added by elm-watch
		function() { return function() {} }
	);
});



// INITIALIZE A PROGRAM


// added by elm-watch
var _elmWatchTargetName = "Main";

// This whole function was changed by elm-watch.
function _Platform_initialize(programType, isDebug, debugMetadata, flagDecoder, args, init, impl, stepperBuilder)
{
	if (args === "__elmWatchReturnData") {
		return { impl: impl, debugMetadata: debugMetadata, flagDecoder : flagDecoder, programType: programType, _Platform_effectManagers: _Platform_effectManagers, _Scheduler_enqueue: _Scheduler_enqueue };
	}

	var flags = _Json_wrap(args ? args['flags'] : undefined);
	var flagResult = A2(_Json_run, flagDecoder, flags);
	$elm$core$Result$isOk(flagResult) || _Debug_crash(2 /**/, _Json_errorToString(flagResult.a) /**/);
	var managers = {};
	var initUrl = programType === "Browser.application" ? _Browser_getUrl() : undefined;
	globalThis.__ELM_WATCH_INIT_URL = initUrl;
	var initPair = init(flagResult.a);
	delete globalThis.__ELM_WATCH_INIT_URL;
	var model = initPair.a;
	var stepper = stepperBuilder(sendToApp, model);
	var ports = _Platform_setupEffects(managers, sendToApp);
	var update;
	var subscriptions;

	function setUpdateAndSubscriptions() {
		update = impl.update || impl._impl.update;
		subscriptions = impl.subscriptions || impl._impl.subscriptions;
		if (isDebug) {
			update = $elm$browser$Debugger$Main$wrapUpdate(update);
			subscriptions = $elm$browser$Debugger$Main$wrapSubs(subscriptions);
		}
	}

	function sendToApp(msg, viewMetadata) {
		var pair = A2(update, msg, model);
		stepper(model = pair.a, viewMetadata);
		_Platform_enqueueEffects(managers, pair.b, subscriptions(model));
	}

	setUpdateAndSubscriptions();

	var skippedInitCmds = globalThis.__ELM_WATCH ? globalThis.__ELM_WATCH.SHOULD_SKIP_INIT_CMDS(_elmWatchTargetName) : false;

	_Platform_enqueueEffects(managers, skippedInitCmds ? _Platform_batch(_List_Nil) : initPair.b, subscriptions(model));

	function __elmWatchHotReload(newData) {
		_Platform_enqueueEffects(managers, _Platform_batch(_List_Nil), _Platform_batch(_List_Nil));
		_Scheduler_enqueue = newData._Scheduler_enqueue;

		var reloadReasons = [];

		for (var key in newData._Platform_effectManagers) {
			var manager = newData._Platform_effectManagers[key];
			if (!(key in _Platform_effectManagers)) {
				_Platform_effectManagers[key] = manager;
				managers[key] = _Platform_instantiateManager(manager, sendToApp);
				if (manager.a) {
					reloadReasons.push({ tag: "NewPortAdded", name: key });
					manager.a(key, sendToApp)
				}
			}
		}

		for (var key in newData.impl) {
			if (key === "_impl" && impl._impl) {
				for (var subKey in newData.impl[key]) {
					impl._impl[subKey] = newData.impl[key][subKey];
				}
			} else {
				impl[key] = newData.impl[key];
			}
		}

		var newFlagResult = A2(_Json_run, newData.flagDecoder, flags);
		if (!$elm$core$Result$isOk(newFlagResult)) {
			return reloadReasons.concat({ tag: "FlagsTypeChanged", jsonErrorMessage: _Json_errorToString(newFlagResult.a) });
		}
		if (!_Utils_eq_elmWatchInternal(debugMetadata, newData.debugMetadata)) {
			return reloadReasons.concat({ tag: "MessageTypeChangedInDebugMode" });
		}
		init = impl.init || impl._impl.init;
		if (isDebug) {
			init = A3($elm$browser$Debugger$Main$wrapInit, _Json_wrap(newData.debugMetadata), initPair.a.popout, init);
		}
		globalThis.__ELM_WATCH_INIT_URL = initUrl;
		var newInitPair = init(newFlagResult.a);
		delete globalThis.__ELM_WATCH_INIT_URL;
		if (!_Utils_eq_elmWatchInternal(initPair, newInitPair)) {
			return reloadReasons.concat({ tag: "InitReturnValueChanged" });
		}

		setUpdateAndSubscriptions();
		stepper(model, true /* isSync */);
		_Platform_enqueueEffects(managers, skippedInitCmds ? newInitPair.b : _Platform_batch(_List_Nil), subscriptions(model));
		skippedInitCmds = false;
		return reloadReasons;
	}

	function __elmWatchRunInitCmds() {
		if (skippedInitCmds) {
			_Platform_enqueueEffects(managers, initPair.b, subscriptions(model));
			skippedInitCmds = false;
		}
	}

	return Object.defineProperties(
		ports ? { ports: ports } : {},
		{
			__elmWatchHotReload: { value: __elmWatchHotReload },
			__elmWatchRunInitCmds: { value: __elmWatchRunInitCmds },
			__elmWatchProgramType: { value: programType },
		}
	);
}

// This whole function was added by elm-watch.
// Copy-paste of _Utils_eq but does not assume that x and y have the same type,
// and considers functions to always be equal.
function _Utils_eq_elmWatchInternal(x, y)
{
	for (
		var pair, stack = [], isEqual = _Utils_eqHelp_elmWatchInternal(x, y, 0, stack);
		isEqual && (pair = stack.pop());
		isEqual = _Utils_eqHelp_elmWatchInternal(pair.a, pair.b, 0, stack)
		)
	{}

	return isEqual;
}

// This whole function was added by elm-watch.
function _Utils_eqHelp_elmWatchInternal(x, y, depth, stack)
{
	if (x === y) {
		return true;
	}

	var xType = _Utils_typeof_elmWatchInternal(x);
	var yType = _Utils_typeof_elmWatchInternal(y);

	if (xType !== yType) {
		return false;
	}

	switch (xType) {
		case "primitive":
			return false;
		case "function":
			return true;
	}

	if (x.$ !== y.$) {
		return false;
	}

	if (x.$ === 'Set_elm_builtin') {
		x = $elm$core$Set$toList(x);
		y = $elm$core$Set$toList(y);
	} else if (x.$ === 'RBNode_elm_builtin' || x.$ === 'RBEmpty_elm_builtin' || x.$ < 0) {
		x = $elm$core$Dict$toList(x);
		y = $elm$core$Dict$toList(y);
	}

	if (Object.keys(x).length !== Object.keys(y).length) {
		return false;
	}

	if (depth > 100) {
		stack.push(_Utils_Tuple2(x, y));
		return true;
	}

	for (var key in x) {
		if (!_Utils_eqHelp_elmWatchInternal(x[key], y[key], depth + 1, stack)) {
			return false;
		}
	}
	return true;
}

// This whole function was added by elm-watch.
function _Utils_typeof_elmWatchInternal(x)
{
	var type = typeof x;
	return type === "function"
		? "function"
		: type !== "object" || type === null
		? "primitive"
		: "objectOrArray";
}



// TRACK PRELOADS
//
// This is used by code in elm/browser and elm/http
// to register any HTTP requests that are triggered by init.
//


var _Platform_preload;


function _Platform_registerPreload(url)
{
	_Platform_preload.add(url);
}



// EFFECT MANAGERS


var _Platform_effectManagers = {};


function _Platform_setupEffects(managers, sendToApp)
{
	var ports;

	// setup all necessary effect managers
	for (var key in _Platform_effectManagers)
	{
		var manager = _Platform_effectManagers[key];

		if (manager.a)
		{
			ports = ports || {};
			ports[key] = manager.a(key, sendToApp);
		}

		managers[key] = _Platform_instantiateManager(manager, sendToApp);
	}

	return ports;
}


function _Platform_createManager(init, onEffects, onSelfMsg, cmdMap, subMap)
{
	return {
		b: init,
		c: onEffects,
		d: onSelfMsg,
		e: cmdMap,
		f: subMap
	};
}


function _Platform_instantiateManager(info, sendToApp)
{
	var router = {
		g: sendToApp,
		h: undefined
	};

	var onEffects = info.c;
	var onSelfMsg = info.d;
	var cmdMap = info.e;
	var subMap = info.f;

	function loop(state)
	{
		return A2(_Scheduler_andThen, loop, _Scheduler_receive(function(msg)
		{
			var value = msg.a;

			if (msg.$ === 0)
			{
				return A3(onSelfMsg, router, value, state);
			}

			return cmdMap && subMap
				? A4(onEffects, router, value.i, value.j, state)
				: A3(onEffects, router, cmdMap ? value.i : value.j, state);
		}));
	}

	return router.h = _Scheduler_rawSpawn(A2(_Scheduler_andThen, loop, info.b));
}



// ROUTING


var _Platform_sendToApp = F2(function(router, msg)
{
	return _Scheduler_binding(function(callback)
	{
		router.g(msg);
		callback(_Scheduler_succeed(_Utils_Tuple0));
	});
});


var _Platform_sendToSelf = F2(function(router, msg)
{
	return A2(_Scheduler_send, router.h, {
		$: 0,
		a: msg
	});
});



// BAGS


function _Platform_leaf(home)
{
	return function(value)
	{
		return {
			$: 1,
			k: home,
			l: value
		};
	};
}


function _Platform_batch(list)
{
	return {
		$: 2,
		m: list
	};
}


var _Platform_map = F2(function(tagger, bag)
{
	return {
		$: 3,
		n: tagger,
		o: bag
	}
});



// PIPE BAGS INTO EFFECT MANAGERS
//
// Effects must be queued!
//
// Say your init contains a synchronous command, like Time.now or Time.here
//
//   - This will produce a batch of effects (FX_1)
//   - The synchronous task triggers the subsequent `update` call
//   - This will produce a batch of effects (FX_2)
//
// If we just start dispatching FX_2, subscriptions from FX_2 can be processed
// before subscriptions from FX_1. No good! Earlier versions of this code had
// this problem, leading to these reports:
//
//   https://github.com/elm/core/issues/980
//   https://github.com/elm/core/pull/981
//   https://github.com/elm/compiler/issues/1776
//
// The queue is necessary to avoid ordering issues for synchronous commands.


// Why use true/false here? Why not just check the length of the queue?
// The goal is to detect "are we currently dispatching effects?" If we
// are, we need to bail and let the ongoing while loop handle things.
//
// Now say the queue has 1 element. When we dequeue the final element,
// the queue will be empty, but we are still actively dispatching effects.
// So you could get queue jumping in a really tricky category of cases.
//
var _Platform_effectsQueue = [];
var _Platform_effectsActive = false;


function _Platform_enqueueEffects(managers, cmdBag, subBag)
{
	_Platform_effectsQueue.push({ p: managers, q: cmdBag, r: subBag });

	if (_Platform_effectsActive) return;

	_Platform_effectsActive = true;
	for (var fx; fx = _Platform_effectsQueue.shift(); )
	{
		_Platform_dispatchEffects(fx.p, fx.q, fx.r);
	}
	_Platform_effectsActive = false;
}


function _Platform_dispatchEffects(managers, cmdBag, subBag)
{
	var effectsDict = {};
	_Platform_gatherEffects(true, cmdBag, effectsDict, null);
	_Platform_gatherEffects(false, subBag, effectsDict, null);

	for (var home in managers)
	{
		_Scheduler_rawSend(managers[home], {
			$: 'fx',
			a: effectsDict[home] || { i: _List_Nil, j: _List_Nil }
		});
	}
}


function _Platform_gatherEffects(isCmd, bag, effectsDict, taggers)
{
	switch (bag.$)
	{
		case 1:
			var home = bag.k;
			var effect = _Platform_toEffect(isCmd, home, taggers, bag.l);
			effectsDict[home] = _Platform_insert(isCmd, effect, effectsDict[home]);
			return;

		case 2:
			for (var list = bag.m; list.b; list = list.b) // WHILE_CONS
			{
				_Platform_gatherEffects(isCmd, list.a, effectsDict, taggers);
			}
			return;

		case 3:
			_Platform_gatherEffects(isCmd, bag.o, effectsDict, {
				s: bag.n,
				t: taggers
			});
			return;
	}
}


function _Platform_toEffect(isCmd, home, taggers, value)
{
	function applyTaggers(x)
	{
		for (var temp = taggers; temp; temp = temp.t)
		{
			x = temp.s(x);
		}
		return x;
	}

	var map = isCmd
		? _Platform_effectManagers[home].e
		: _Platform_effectManagers[home].f;

	return A2(map, applyTaggers, value)
}


function _Platform_insert(isCmd, newEffect, effects)
{
	effects = effects || { i: _List_Nil, j: _List_Nil };

	isCmd
		? (effects.i = _List_Cons(newEffect, effects.i))
		: (effects.j = _List_Cons(newEffect, effects.j));

	return effects;
}



// PORTS


function _Platform_checkPortName(name)
{
	if (_Platform_effectManagers[name])
	{
		_Debug_crash(3, name)
	}
}



// OUTGOING PORTS


function _Platform_outgoingPort(name, converter)
{
	_Platform_checkPortName(name);
	_Platform_effectManagers[name] = {
		e: _Platform_outgoingPortMap,
		u: converter,
		a: _Platform_setupOutgoingPort
	};
	return _Platform_leaf(name);
}


var _Platform_outgoingPortMap = F2(function(tagger, value) { return value; });


function _Platform_setupOutgoingPort(name)
{
	var subs = [];
	var converter = _Platform_effectManagers[name].u;

	// CREATE MANAGER

	var init = _Process_sleep(0);

	_Platform_effectManagers[name].b = init;
	_Platform_effectManagers[name].c = F3(function(router, cmdList, state)
	{
		for ( ; cmdList.b; cmdList = cmdList.b) // WHILE_CONS
		{
			// grab a separate reference to subs in case unsubscribe is called
			var currentSubs = subs;
			var value = _Json_unwrap(converter(cmdList.a));
			for (var i = 0; i < currentSubs.length; i++)
			{
				currentSubs[i](value);
			}
		}
		return init;
	});

	// PUBLIC API

	function subscribe(callback)
	{
		subs.push(callback);
	}

	function unsubscribe(callback)
	{
		// copy subs into a new array in case unsubscribe is called within a
		// subscribed callback
		subs = subs.slice();
		var index = subs.indexOf(callback);
		if (index >= 0)
		{
			subs.splice(index, 1);
		}
	}

	return {
		subscribe: subscribe,
		unsubscribe: unsubscribe
	};
}



// INCOMING PORTS


function _Platform_incomingPort(name, converter)
{
	_Platform_checkPortName(name);
	_Platform_effectManagers[name] = {
		f: _Platform_incomingPortMap,
		u: converter,
		a: _Platform_setupIncomingPort
	};
	return _Platform_leaf(name);
}


var _Platform_incomingPortMap = F2(function(tagger, finalTagger)
{
	return function(value)
	{
		return tagger(finalTagger(value));
	};
});


function _Platform_setupIncomingPort(name, sendToApp)
{
	var subs = _List_Nil;
	var converter = _Platform_effectManagers[name].u;

	// CREATE MANAGER

	var init = _Scheduler_succeed(null);

	_Platform_effectManagers[name].b = init;
	_Platform_effectManagers[name].c = F3(function(router, subList, state)
	{
		subs = subList;
		return init;
	});

	// PUBLIC API

	function send(incomingValue)
	{
		var result = A2(_Json_run, converter, _Json_wrap(incomingValue));

		$elm$core$Result$isOk(result) || _Debug_crash(4, name, result.a);

		var value = result.a;
		for (var temp = subs; temp.b; temp = temp.b) // WHILE_CONS
		{
			sendToApp(temp.a(value));
		}
	}

	return { send: send };
}



// EXPORT ELM MODULES
//
// Have DEBUG and PROD versions so that we can (1) give nicer errors in
// debug mode and (2) not pay for the bits needed for that in prod mode.
//


function _Platform_export_UNUSED(exports)
{
	scope['Elm']
		? _Platform_mergeExportsProd(scope['Elm'], exports)
		: scope['Elm'] = exports;
}


function _Platform_mergeExportsProd(obj, exports)
{
	for (var name in exports)
	{
		(name in obj)
			? (name == 'init')
				? _Debug_crash(6)
				: _Platform_mergeExportsProd(obj[name], exports[name])
			: (obj[name] = exports[name]);
	}
}


function _Platform_export(exports)
{
	// added by elm-watch
	if (globalThis.__ELM_WATCH) {
		if (globalThis.__ELM_WATCH.IS_REGISTERING) {
			globalThis.__ELM_WATCH.REGISTER(_elmWatchTargetName, exports);
		} else {
			globalThis.__ELM_WATCH.HOT_RELOAD(_elmWatchTargetName, exports);
			return;
		}
	}

	scope['Elm']
		? _Platform_mergeExportsDebug('Elm', scope['Elm'], exports) // Always calls the debug version with elm-watch (the only difference is an error message).
		: scope['Elm'] = exports;
}


function _Platform_mergeExportsDebug(moduleName, obj, exports)
{
	for (var name in exports)
	{
		(name in obj)
			? (name == 'init')
				? _Debug_crash(6, moduleName)
				: _Platform_mergeExportsDebug(moduleName + '.' + name, obj[name], exports[name])
			: (obj[name] = exports[name]);
	}
}




// HELPERS


var _VirtualDom_divertHrefToApp;

var _VirtualDom_doc = typeof document !== 'undefined' ? document : {};


function _VirtualDom_appendChild(parent, child)
{
	parent.appendChild(child);
}

// This whole function was changed by elm-watch.
var _VirtualDom_init = F4(function(virtualNode, flagDecoder, debugMetadata, args)
{
	var programType = "Html";

	if (args === "__elmWatchReturnData") {
		return { virtualNode: virtualNode, programType: programType, _Platform_effectManagers: _Platform_effectManagers, _Scheduler_enqueue: _Scheduler_enqueue };
	}

	/**_UNUSED/ // always UNUSED with elm-watch
	var node = args['node'];
	//*/
	/**/
	var node = args && args['node'] ? args['node'] : _Debug_crash(0);
	//*/

	var sendToApp = function() {};
	var tNode = typeof _VirtualDom_createTNode === 'function' ? _VirtualDom_createTNode(undefined) : undefined;
	var nextNode = _VirtualDom_render(virtualNode, sendToApp, tNode);
	if (tNode !== undefined) {
		nextNode.elmTree = tNode;
	}
	node.parentNode.replaceChild(nextNode, node);
	node = nextNode;

	function __elmWatchHotReload(newData) {
		var patches = _VirtualDom_diff(virtualNode, newData.virtualNode);
		node = _VirtualDom_applyPatches(node, virtualNode, patches, sendToApp);
		virtualNode = newData.virtualNode;
		return [];
	}

	return Object.defineProperties(
		{},
		{
			__elmWatchHotReload: { value: __elmWatchHotReload },
			__elmWatchRunInitCmds: { value: Function.prototype },
			__elmWatchProgramType: { value: programType },
		}
	);
});



// TEXT


function _VirtualDom_text(string)
{
	return {
		$: 0,
		a: string
	};
}



// NODE


var _VirtualDom_nodeNS = F2(function(namespace, tag)
{
	return F2(function(factList, kidList)
	{
		for (var kids = [], descendantsCount = 0; kidList.b; kidList = kidList.b) // WHILE_CONS
		{
			var kid = kidList.a;
			descendantsCount += (kid.b || 0);
			kids.push(kid);
		}
		descendantsCount += kids.length;

		return {
			$: 1,
			c: tag,
			d: _VirtualDom_organizeFacts(factList),
			e: kids,
			f: namespace,
			b: descendantsCount
		};
	});
});


var _VirtualDom_node = _VirtualDom_nodeNS(undefined);



// KEYED NODE


var _VirtualDom_keyedNodeNS = F2(function(namespace, tag)
{
	return F2(function(factList, kidList)
	{
		for (var kids = [], descendantsCount = 0; kidList.b; kidList = kidList.b) // WHILE_CONS
		{
			var kid = kidList.a;
			descendantsCount += (kid.b.b || 0);
			kids.push(kid);
		}
		descendantsCount += kids.length;

		return {
			$: 2,
			c: tag,
			d: _VirtualDom_organizeFacts(factList),
			e: kids,
			f: namespace,
			b: descendantsCount
		};
	});
});


var _VirtualDom_keyedNode = _VirtualDom_keyedNodeNS(undefined);



// CUSTOM


function _VirtualDom_custom(factList, model, render, diff)
{
	return {
		$: 3,
		d: _VirtualDom_organizeFacts(factList),
		g: model,
		h: render,
		i: diff
	};
}



// MAP


var _VirtualDom_map = F2(function(tagger, node)
{
	return {
		$: 4,
		j: tagger,
		k: node,
		b: 1 + (node.b || 0)
	};
});



// LAZY


function _VirtualDom_thunk(refs, thunk)
{
	return {
		$: 5,
		l: refs,
		m: thunk,
		k: undefined
	};
}

var _VirtualDom_lazy = F2(function(func, a)
{
	return _VirtualDom_thunk([func, a], function() {
		return func(a);
	});
});

var _VirtualDom_lazy2 = F3(function(func, a, b)
{
	return _VirtualDom_thunk([func, a, b], function() {
		return A2(func, a, b);
	});
});

var _VirtualDom_lazy3 = F4(function(func, a, b, c)
{
	return _VirtualDom_thunk([func, a, b, c], function() {
		return A3(func, a, b, c);
	});
});

var _VirtualDom_lazy4 = F5(function(func, a, b, c, d)
{
	return _VirtualDom_thunk([func, a, b, c, d], function() {
		return A4(func, a, b, c, d);
	});
});

var _VirtualDom_lazy5 = F6(function(func, a, b, c, d, e)
{
	return _VirtualDom_thunk([func, a, b, c, d, e], function() {
		return A5(func, a, b, c, d, e);
	});
});

var _VirtualDom_lazy6 = F7(function(func, a, b, c, d, e, f)
{
	return _VirtualDom_thunk([func, a, b, c, d, e, f], function() {
		return A6(func, a, b, c, d, e, f);
	});
});

var _VirtualDom_lazy7 = F8(function(func, a, b, c, d, e, f, g)
{
	return _VirtualDom_thunk([func, a, b, c, d, e, f, g], function() {
		return A7(func, a, b, c, d, e, f, g);
	});
});

var _VirtualDom_lazy8 = F9(function(func, a, b, c, d, e, f, g, h)
{
	return _VirtualDom_thunk([func, a, b, c, d, e, f, g, h], function() {
		return A8(func, a, b, c, d, e, f, g, h);
	});
});



// FACTS


var _VirtualDom_on = F2(function(key, handler)
{
	return {
		$: 'a0',
		n: key,
		o: handler
	};
});
var _VirtualDom_style = F2(function(key, value)
{
	return {
		$: 'a1',
		n: key,
		o: value
	};
});
var _VirtualDom_property = F2(function(key, value)
{
	return {
		$: 'a2',
		n: key,
		o: value
	};
});
var _VirtualDom_attribute = F2(function(key, value)
{
	return {
		$: 'a3',
		n: key,
		o: value
	};
});
var _VirtualDom_attributeNS = F3(function(namespace, key, value)
{
	return {
		$: 'a4',
		n: key,
		o: { f: namespace, o: value }
	};
});



// XSS ATTACK VECTOR CHECKS
//
// For some reason, tabs can appear in href protocols and it still works.
// So '\tjava\tSCRIPT:alert("!!!")' and 'javascript:alert("!!!")' are the same
// in practice. That is why _VirtualDom_RE_js and _VirtualDom_RE_js_html look
// so freaky.
//
// Pulling the regular expressions out to the top level gives a slight speed
// boost in small benchmarks (4-10%) but hoisting values to reduce allocation
// can be unpredictable in large programs where JIT may have a harder time with
// functions are not fully self-contained. The benefit is more that the js and
// js_html ones are so weird that I prefer to see them near each other.


var _VirtualDom_RE_script = /^script$/i;
var _VirtualDom_RE_on_formAction = /^(on|formAction$)/i;
var _VirtualDom_RE_js = /^\s*j\s*a\s*v\s*a\s*s\s*c\s*r\s*i\s*p\s*t\s*:/i;
var _VirtualDom_RE_js_html = /^\s*(j\s*a\s*v\s*a\s*s\s*c\s*r\s*i\s*p\s*t\s*:|d\s*a\s*t\s*a\s*:\s*t\s*e\s*x\s*t\s*\/\s*h\s*t\s*m\s*l\s*(,|;))/i;


function _VirtualDom_noScript(tag)
{
	return _VirtualDom_RE_script.test(tag) ? 'p' : tag;
}

function _VirtualDom_noOnOrFormAction(key)
{
	return _VirtualDom_RE_on_formAction.test(key) ? 'data-' + key : key;
}

function _VirtualDom_noInnerHtmlOrFormAction(key)
{
	return key == 'innerHTML' || key == 'formAction' ? 'data-' + key : key;
}

function _VirtualDom_noJavaScriptUri(value)
{
	return _VirtualDom_RE_js.test(value)
		? /**_UNUSED/''//*//**/'javascript:alert("This is an XSS vector. Please use ports or web components instead.")'//*/
		: value;
}

function _VirtualDom_noJavaScriptOrHtmlUri(value)
{
	return _VirtualDom_RE_js_html.test(value)
		? /**_UNUSED/''//*//**/'javascript:alert("This is an XSS vector. Please use ports or web components instead.")'//*/
		: value;
}

function _VirtualDom_noJavaScriptOrHtmlJson(value)
{
	return (typeof _Json_unwrap(value) === 'string' && _VirtualDom_RE_js_html.test(_Json_unwrap(value)))
		? _Json_wrap(
			/**_UNUSED/''//*//**/'javascript:alert("This is an XSS vector. Please use ports or web components instead.")'//*/
		) : value;
}



// MAP FACTS


var _VirtualDom_mapAttribute = F2(function(func, attr)
{
	return (attr.$ === 'a0')
		? A2(_VirtualDom_on, attr.n, _VirtualDom_mapHandler(func, attr.o))
		: attr;
});

function _VirtualDom_mapHandler(func, handler)
{
	var tag = $elm$virtual_dom$VirtualDom$toHandlerInt(handler);

	// 0 = Normal
	// 1 = MayStopPropagation
	// 2 = MayPreventDefault
	// 3 = Custom

	return {
		$: handler.$,
		a:
			!tag
				? A2($elm$json$Json$Decode$map, func, handler.a)
				:
			A3($elm$json$Json$Decode$map2,
				tag < 3
					? _VirtualDom_mapEventTuple
					: _VirtualDom_mapEventRecord,
				$elm$json$Json$Decode$succeed(func),
				handler.a
			)
	};
}

var _VirtualDom_mapEventTuple = F2(function(func, tuple)
{
	return _Utils_Tuple2(func(tuple.a), tuple.b);
});

var _VirtualDom_mapEventRecord = F2(function(func, record)
{
	return {
		message: func(record.message),
		stopPropagation: record.stopPropagation,
		preventDefault: record.preventDefault
	}
});



// ORGANIZE FACTS


function _VirtualDom_organizeFacts(factList)
{
	for (var facts = {}; factList.b; factList = factList.b) // WHILE_CONS
	{
		var entry = factList.a;

		var tag = entry.$;
		var key = entry.n;
		var value = entry.o;

		if (tag === 'a2')
		{
			(key === 'className')
				? _VirtualDom_addClass(facts, key, _Json_unwrap(value))
				: facts[key] = _Json_unwrap(value);

			continue;
		}

		var subFacts = facts[tag] || (facts[tag] = {});
		(tag === 'a3' && key === 'class')
			? _VirtualDom_addClass(subFacts, key, value)
			: subFacts[key] = value;
	}

	return facts;
}

function _VirtualDom_addClass(object, key, newClass)
{
	var classes = object[key];
	object[key] = classes ? classes + ' ' + newClass : newClass;
}



// RENDER


function _VirtualDom_render(vNode, eventNode)
{
	var tag = vNode.$;

	if (tag === 5)
	{
		return _VirtualDom_render(vNode.k || (vNode.k = vNode.m()), eventNode);
	}

	if (tag === 0)
	{
		return _VirtualDom_doc.createTextNode(vNode.a);
	}

	if (tag === 4)
	{
		var subNode = vNode.k;
		var tagger = vNode.j;

		while (subNode.$ === 4)
		{
			typeof tagger !== 'object'
				? tagger = [tagger, subNode.j]
				: tagger.push(subNode.j);

			subNode = subNode.k;
		}

		var subEventRoot = { j: tagger, p: eventNode };
		var domNode = _VirtualDom_render(subNode, subEventRoot);
		domNode.elm_event_node_ref = subEventRoot;
		return domNode;
	}

	if (tag === 3)
	{
		var domNode = vNode.h(vNode.g);
		_VirtualDom_applyFacts(domNode, eventNode, vNode.d);
		return domNode;
	}

	// at this point `tag` must be 1 or 2

	var domNode = vNode.f
		? _VirtualDom_doc.createElementNS(vNode.f, vNode.c)
		: _VirtualDom_doc.createElement(vNode.c);

	if (_VirtualDom_divertHrefToApp && vNode.c == 'a')
	{
		domNode.addEventListener('click', _VirtualDom_divertHrefToApp(domNode));
	}

	_VirtualDom_applyFacts(domNode, eventNode, vNode.d);

	for (var kids = vNode.e, i = 0; i < kids.length; i++)
	{
		_VirtualDom_appendChild(domNode, _VirtualDom_render(tag === 1 ? kids[i] : kids[i].b, eventNode));
	}

	return domNode;
}



// APPLY FACTS


function _VirtualDom_applyFacts(domNode, eventNode, facts)
{
	for (var key in facts)
	{
		var value = facts[key];

		key === 'a1'
			? _VirtualDom_applyStyles(domNode, value)
			:
		key === 'a0'
			? _VirtualDom_applyEvents(domNode, eventNode, value)
			:
		key === 'a3'
			? _VirtualDom_applyAttrs(domNode, value)
			:
		key === 'a4'
			? _VirtualDom_applyAttrsNS(domNode, value)
			:
		((key !== 'value' && key !== 'checked') || domNode[key] !== value) && (domNode[key] = value);
	}
}



// APPLY STYLES


function _VirtualDom_applyStyles(domNode, styles)
{
	var domNodeStyle = domNode.style;

	for (var key in styles)
	{
		domNodeStyle[key] = styles[key];
	}
}



// APPLY ATTRS


function _VirtualDom_applyAttrs(domNode, attrs)
{
	for (var key in attrs)
	{
		var value = attrs[key];
		typeof value !== 'undefined'
			? domNode.setAttribute(key, value)
			: domNode.removeAttribute(key);
	}
}



// APPLY NAMESPACED ATTRS


function _VirtualDom_applyAttrsNS(domNode, nsAttrs)
{
	for (var key in nsAttrs)
	{
		var pair = nsAttrs[key];
		var namespace = pair.f;
		var value = pair.o;

		typeof value !== 'undefined'
			? domNode.setAttributeNS(namespace, key, value)
			: domNode.removeAttributeNS(namespace, key);
	}
}



// APPLY EVENTS


function _VirtualDom_applyEvents(domNode, eventNode, events)
{
	var allCallbacks = domNode.elmFs || (domNode.elmFs = {});

	for (var key in events)
	{
		var newHandler = events[key];
		var oldCallback = allCallbacks[key];

		if (!newHandler)
		{
			domNode.removeEventListener(key, oldCallback);
			allCallbacks[key] = undefined;
			continue;
		}

		if (oldCallback)
		{
			var oldHandler = oldCallback.q;
			if (oldHandler.$ === newHandler.$)
			{
				oldCallback.q = newHandler;
				continue;
			}
			domNode.removeEventListener(key, oldCallback);
		}

		oldCallback = _VirtualDom_makeCallback(eventNode, newHandler);
		domNode.addEventListener(key, oldCallback,
			_VirtualDom_passiveSupported
			&& { passive: $elm$virtual_dom$VirtualDom$toHandlerInt(newHandler) < 2 }
		);
		allCallbacks[key] = oldCallback;
	}
}



// PASSIVE EVENTS


var _VirtualDom_passiveSupported;

try
{
	window.addEventListener('t', null, Object.defineProperty({}, 'passive', {
		get: function() { _VirtualDom_passiveSupported = true; }
	}));
}
catch(e) {}



// EVENT HANDLERS


function _VirtualDom_makeCallback(eventNode, initialHandler)
{
	function callback(event)
	{
		var handler = callback.q;
		var result = _Json_runHelp(handler.a, event);

		if (!$elm$core$Result$isOk(result))
		{
			return;
		}

		var tag = $elm$virtual_dom$VirtualDom$toHandlerInt(handler);

		// 0 = Normal
		// 1 = MayStopPropagation
		// 2 = MayPreventDefault
		// 3 = Custom

		var value = result.a;
		var message = !tag ? value : tag < 3 ? value.a : value.message;
		var stopPropagation = tag == 1 ? value.b : tag == 3 && value.stopPropagation;
		var currentEventNode = (
			stopPropagation && event.stopPropagation(),
			(tag == 2 ? value.b : tag == 3 && value.preventDefault) && event.preventDefault(),
			eventNode
		);
		var tagger;
		var i;
		while (tagger = currentEventNode.j)
		{
			if (typeof tagger == 'function')
			{
				message = tagger(message);
			}
			else
			{
				for (var i = tagger.length; i--; )
				{
					message = tagger[i](message);
				}
			}
			currentEventNode = currentEventNode.p;
		}
		currentEventNode(message, stopPropagation); // stopPropagation implies isSync
	}

	callback.q = initialHandler;

	return callback;
}

function _VirtualDom_equalEvents(x, y)
{
	return x.$ == y.$ && _Json_equality(x.a, y.a);
}



// DIFF


// TODO: Should we do patches like in iOS?
//
// type Patch
//   = At Int Patch
//   | Batch (List Patch)
//   | Change ...
//
// How could it not be better?
//
function _VirtualDom_diff(x, y)
{
	var patches = [];
	_VirtualDom_diffHelp(x, y, patches, 0);
	return patches;
}


function _VirtualDom_pushPatch(patches, type, index, data)
{
	var patch = {
		$: type,
		r: index,
		s: data,
		t: undefined,
		u: undefined
	};
	patches.push(patch);
	return patch;
}


function _VirtualDom_diffHelp(x, y, patches, index)
{
	if (x === y)
	{
		return;
	}

	var xType = x.$;
	var yType = y.$;

	// Bail if you run into different types of nodes. Implies that the
	// structure has changed significantly and it's not worth a diff.
	if (xType !== yType)
	{
		if (xType === 1 && yType === 2)
		{
			y = _VirtualDom_dekey(y);
			yType = 1;
		}
		else
		{
			_VirtualDom_pushPatch(patches, 0, index, y);
			return;
		}
	}

	// Now we know that both nodes are the same $.
	switch (yType)
	{
		case 5:
			var xRefs = x.l;
			var yRefs = y.l;
			var i = xRefs.length;
			var same = i === yRefs.length;
			while (same && i--)
			{
				same = xRefs[i] === yRefs[i];
			}
			if (same)
			{
				y.k = x.k;
				return;
			}
			y.k = y.m();
			var subPatches = [];
			_VirtualDom_diffHelp(x.k, y.k, subPatches, 0);
			subPatches.length > 0 && _VirtualDom_pushPatch(patches, 1, index, subPatches);
			return;

		case 4:
			// gather nested taggers
			var xTaggers = x.j;
			var yTaggers = y.j;
			var nesting = false;

			var xSubNode = x.k;
			while (xSubNode.$ === 4)
			{
				nesting = true;

				typeof xTaggers !== 'object'
					? xTaggers = [xTaggers, xSubNode.j]
					: xTaggers.push(xSubNode.j);

				xSubNode = xSubNode.k;
			}

			var ySubNode = y.k;
			while (ySubNode.$ === 4)
			{
				nesting = true;

				typeof yTaggers !== 'object'
					? yTaggers = [yTaggers, ySubNode.j]
					: yTaggers.push(ySubNode.j);

				ySubNode = ySubNode.k;
			}

			// Just bail if different numbers of taggers. This implies the
			// structure of the virtual DOM has changed.
			if (nesting && xTaggers.length !== yTaggers.length)
			{
				_VirtualDom_pushPatch(patches, 0, index, y);
				return;
			}

			// check if taggers are "the same"
			if (nesting ? !_VirtualDom_pairwiseRefEqual(xTaggers, yTaggers) : xTaggers !== yTaggers)
			{
				_VirtualDom_pushPatch(patches, 2, index, yTaggers);
			}

			// diff everything below the taggers
			_VirtualDom_diffHelp(xSubNode, ySubNode, patches, index + 1);
			return;

		case 0:
			if (x.a !== y.a)
			{
				_VirtualDom_pushPatch(patches, 3, index, y.a);
			}
			return;

		case 1:
			_VirtualDom_diffNodes(x, y, patches, index, _VirtualDom_diffKids);
			return;

		case 2:
			_VirtualDom_diffNodes(x, y, patches, index, _VirtualDom_diffKeyedKids);
			return;

		case 3:
			if (x.h !== y.h)
			{
				_VirtualDom_pushPatch(patches, 0, index, y);
				return;
			}

			var factsDiff = _VirtualDom_diffFacts(x.d, y.d);
			factsDiff && _VirtualDom_pushPatch(patches, 4, index, factsDiff);

			var patch = y.i(x.g, y.g);
			patch && _VirtualDom_pushPatch(patches, 5, index, patch);

			return;
	}
}

// assumes the incoming arrays are the same length
function _VirtualDom_pairwiseRefEqual(as, bs)
{
	for (var i = 0; i < as.length; i++)
	{
		if (as[i] !== bs[i])
		{
			return false;
		}
	}

	return true;
}

function _VirtualDom_diffNodes(x, y, patches, index, diffKids)
{
	// Bail if obvious indicators have changed. Implies more serious
	// structural changes such that it's not worth it to diff.
	if (x.c !== y.c || x.f !== y.f)
	{
		_VirtualDom_pushPatch(patches, 0, index, y);
		return;
	}

	var factsDiff = _VirtualDom_diffFacts(x.d, y.d);
	factsDiff && _VirtualDom_pushPatch(patches, 4, index, factsDiff);

	diffKids(x, y, patches, index);
}



// DIFF FACTS


// TODO Instead of creating a new diff object, it's possible to just test if
// there *is* a diff. During the actual patch, do the diff again and make the
// modifications directly. This way, there's no new allocations. Worth it?
function _VirtualDom_diffFacts(x, y, category)
{
	var diff;

	// look for changes and removals
	for (var xKey in x)
	{
		if (xKey === 'a1' || xKey === 'a0' || xKey === 'a3' || xKey === 'a4')
		{
			var subDiff = _VirtualDom_diffFacts(x[xKey], y[xKey] || {}, xKey);
			if (subDiff)
			{
				diff = diff || {};
				diff[xKey] = subDiff;
			}
			continue;
		}

		// remove if not in the new facts
		if (!(xKey in y))
		{
			diff = diff || {};
			diff[xKey] =
				!category
					? (typeof x[xKey] === 'string' ? '' : null)
					:
				(category === 'a1')
					? ''
					:
				(category === 'a0' || category === 'a3')
					? undefined
					:
				{ f: x[xKey].f, o: undefined };

			continue;
		}

		var xValue = x[xKey];
		var yValue = y[xKey];

		// reference equal, so don't worry about it
		if (xValue === yValue && xKey !== 'value' && xKey !== 'checked'
			|| category === 'a0' && _VirtualDom_equalEvents(xValue, yValue))
		{
			continue;
		}

		diff = diff || {};
		diff[xKey] = yValue;
	}

	// add new stuff
	for (var yKey in y)
	{
		if (!(yKey in x))
		{
			diff = diff || {};
			diff[yKey] = y[yKey];
		}
	}

	return diff;
}



// DIFF KIDS


function _VirtualDom_diffKids(xParent, yParent, patches, index)
{
	var xKids = xParent.e;
	var yKids = yParent.e;

	var xLen = xKids.length;
	var yLen = yKids.length;

	// FIGURE OUT IF THERE ARE INSERTS OR REMOVALS

	if (xLen > yLen)
	{
		_VirtualDom_pushPatch(patches, 6, index, {
			v: yLen,
			i: xLen - yLen
		});
	}
	else if (xLen < yLen)
	{
		_VirtualDom_pushPatch(patches, 7, index, {
			v: xLen,
			e: yKids
		});
	}

	// PAIRWISE DIFF EVERYTHING ELSE

	for (var minLen = xLen < yLen ? xLen : yLen, i = 0; i < minLen; i++)
	{
		var xKid = xKids[i];
		_VirtualDom_diffHelp(xKid, yKids[i], patches, ++index);
		index += xKid.b || 0;
	}
}



// KEYED DIFF


function _VirtualDom_diffKeyedKids(xParent, yParent, patches, rootIndex)
{
	var localPatches = [];

	var changes = {}; // Dict String Entry
	var inserts = []; // Array { index : Int, entry : Entry }
	// type Entry = { tag : String, vnode : VNode, index : Int, data : _ }

	var xKids = xParent.e;
	var yKids = yParent.e;
	var xLen = xKids.length;
	var yLen = yKids.length;
	var xIndex = 0;
	var yIndex = 0;

	var index = rootIndex;

	while (xIndex < xLen && yIndex < yLen)
	{
		var x = xKids[xIndex];
		var y = yKids[yIndex];

		var xKey = x.a;
		var yKey = y.a;
		var xNode = x.b;
		var yNode = y.b;

		var newMatch = undefined;
		var oldMatch = undefined;

		// check if keys match

		if (xKey === yKey)
		{
			index++;
			_VirtualDom_diffHelp(xNode, yNode, localPatches, index);
			index += xNode.b || 0;

			xIndex++;
			yIndex++;
			continue;
		}

		// look ahead 1 to detect insertions and removals.

		var xNext = xKids[xIndex + 1];
		var yNext = yKids[yIndex + 1];

		if (xNext)
		{
			var xNextKey = xNext.a;
			var xNextNode = xNext.b;
			oldMatch = yKey === xNextKey;
		}

		if (yNext)
		{
			var yNextKey = yNext.a;
			var yNextNode = yNext.b;
			newMatch = xKey === yNextKey;
		}


		// swap x and y
		if (newMatch && oldMatch)
		{
			index++;
			_VirtualDom_diffHelp(xNode, yNextNode, localPatches, index);
			_VirtualDom_insertNode(changes, localPatches, xKey, yNode, yIndex, inserts);
			index += xNode.b || 0;

			index++;
			_VirtualDom_removeNode(changes, localPatches, xKey, xNextNode, index);
			index += xNextNode.b || 0;

			xIndex += 2;
			yIndex += 2;
			continue;
		}

		// insert y
		if (newMatch)
		{
			index++;
			_VirtualDom_insertNode(changes, localPatches, yKey, yNode, yIndex, inserts);
			_VirtualDom_diffHelp(xNode, yNextNode, localPatches, index);
			index += xNode.b || 0;

			xIndex += 1;
			yIndex += 2;
			continue;
		}

		// remove x
		if (oldMatch)
		{
			index++;
			_VirtualDom_removeNode(changes, localPatches, xKey, xNode, index);
			index += xNode.b || 0;

			index++;
			_VirtualDom_diffHelp(xNextNode, yNode, localPatches, index);
			index += xNextNode.b || 0;

			xIndex += 2;
			yIndex += 1;
			continue;
		}

		// remove x, insert y
		if (xNext && xNextKey === yNextKey)
		{
			index++;
			_VirtualDom_removeNode(changes, localPatches, xKey, xNode, index);
			_VirtualDom_insertNode(changes, localPatches, yKey, yNode, yIndex, inserts);
			index += xNode.b || 0;

			index++;
			_VirtualDom_diffHelp(xNextNode, yNextNode, localPatches, index);
			index += xNextNode.b || 0;

			xIndex += 2;
			yIndex += 2;
			continue;
		}

		break;
	}

	// eat up any remaining nodes with removeNode and insertNode

	while (xIndex < xLen)
	{
		index++;
		var x = xKids[xIndex];
		var xNode = x.b;
		_VirtualDom_removeNode(changes, localPatches, x.a, xNode, index);
		index += xNode.b || 0;
		xIndex++;
	}

	while (yIndex < yLen)
	{
		var endInserts = endInserts || [];
		var y = yKids[yIndex];
		_VirtualDom_insertNode(changes, localPatches, y.a, y.b, undefined, endInserts);
		yIndex++;
	}

	if (localPatches.length > 0 || inserts.length > 0 || endInserts)
	{
		_VirtualDom_pushPatch(patches, 8, rootIndex, {
			w: localPatches,
			x: inserts,
			y: endInserts
		});
	}
}



// CHANGES FROM KEYED DIFF


var _VirtualDom_POSTFIX = '_elmW6BL';


function _VirtualDom_insertNode(changes, localPatches, key, vnode, yIndex, inserts)
{
	var entry = changes[key];

	// never seen this key before
	if (!entry)
	{
		entry = {
			c: 0,
			z: vnode,
			r: yIndex,
			s: undefined
		};

		inserts.push({ r: yIndex, A: entry });
		changes[key] = entry;

		return;
	}

	// this key was removed earlier, a match!
	if (entry.c === 1)
	{
		inserts.push({ r: yIndex, A: entry });

		entry.c = 2;
		var subPatches = [];
		_VirtualDom_diffHelp(entry.z, vnode, subPatches, entry.r);
		entry.r = yIndex;
		entry.s.s = {
			w: subPatches,
			A: entry
		};

		return;
	}

	// this key has already been inserted or moved, a duplicate!
	_VirtualDom_insertNode(changes, localPatches, key + _VirtualDom_POSTFIX, vnode, yIndex, inserts);
}


function _VirtualDom_removeNode(changes, localPatches, key, vnode, index)
{
	var entry = changes[key];

	// never seen this key before
	if (!entry)
	{
		var patch = _VirtualDom_pushPatch(localPatches, 9, index, undefined);

		changes[key] = {
			c: 1,
			z: vnode,
			r: index,
			s: patch
		};

		return;
	}

	// this key was inserted earlier, a match!
	if (entry.c === 0)
	{
		entry.c = 2;
		var subPatches = [];
		_VirtualDom_diffHelp(vnode, entry.z, subPatches, index);

		_VirtualDom_pushPatch(localPatches, 9, index, {
			w: subPatches,
			A: entry
		});

		return;
	}

	// this key has already been removed or moved, a duplicate!
	_VirtualDom_removeNode(changes, localPatches, key + _VirtualDom_POSTFIX, vnode, index);
}



// ADD DOM NODES
//
// Each DOM node has an "index" assigned in order of traversal. It is important
// to minimize our crawl over the actual DOM, so these indexes (along with the
// descendantsCount of virtual nodes) let us skip touching entire subtrees of
// the DOM if we know there are no patches there.


function _VirtualDom_addDomNodes(domNode, vNode, patches, eventNode)
{
	_VirtualDom_addDomNodesHelp(domNode, vNode, patches, 0, 0, vNode.b, eventNode);
}


// assumes `patches` is non-empty and indexes increase monotonically.
function _VirtualDom_addDomNodesHelp(domNode, vNode, patches, i, low, high, eventNode)
{
	var patch = patches[i];
	var index = patch.r;

	while (index === low)
	{
		var patchType = patch.$;

		if (patchType === 1)
		{
			_VirtualDom_addDomNodes(domNode, vNode.k, patch.s, eventNode);
		}
		else if (patchType === 8)
		{
			patch.t = domNode;
			patch.u = eventNode;

			var subPatches = patch.s.w;
			if (subPatches.length > 0)
			{
				_VirtualDom_addDomNodesHelp(domNode, vNode, subPatches, 0, low, high, eventNode);
			}
		}
		else if (patchType === 9)
		{
			patch.t = domNode;
			patch.u = eventNode;

			var data = patch.s;
			if (data)
			{
				data.A.s = domNode;
				var subPatches = data.w;
				if (subPatches.length > 0)
				{
					_VirtualDom_addDomNodesHelp(domNode, vNode, subPatches, 0, low, high, eventNode);
				}
			}
		}
		else
		{
			patch.t = domNode;
			patch.u = eventNode;
		}

		i++;

		if (!(patch = patches[i]) || (index = patch.r) > high)
		{
			return i;
		}
	}

	var tag = vNode.$;

	if (tag === 4)
	{
		var subNode = vNode.k;

		while (subNode.$ === 4)
		{
			subNode = subNode.k;
		}

		return _VirtualDom_addDomNodesHelp(domNode, subNode, patches, i, low + 1, high, domNode.elm_event_node_ref);
	}

	// tag must be 1 or 2 at this point

	var vKids = vNode.e;
	var childNodes = domNode.childNodes;
	for (var j = 0; j < vKids.length; j++)
	{
		low++;
		var vKid = tag === 1 ? vKids[j] : vKids[j].b;
		var nextLow = low + (vKid.b || 0);
		if (low <= index && index <= nextLow)
		{
			i = _VirtualDom_addDomNodesHelp(childNodes[j], vKid, patches, i, low, nextLow, eventNode);
			if (!(patch = patches[i]) || (index = patch.r) > high)
			{
				return i;
			}
		}
		low = nextLow;
	}
	return i;
}



// APPLY PATCHES


function _VirtualDom_applyPatches(rootDomNode, oldVirtualNode, patches, eventNode)
{
	if (patches.length === 0)
	{
		return rootDomNode;
	}

	_VirtualDom_addDomNodes(rootDomNode, oldVirtualNode, patches, eventNode);
	return _VirtualDom_applyPatchesHelp(rootDomNode, patches);
}

function _VirtualDom_applyPatchesHelp(rootDomNode, patches)
{
	for (var i = 0; i < patches.length; i++)
	{
		var patch = patches[i];
		var localDomNode = patch.t
		var newNode = _VirtualDom_applyPatch(localDomNode, patch);
		if (localDomNode === rootDomNode)
		{
			rootDomNode = newNode;
		}
	}
	return rootDomNode;
}

function _VirtualDom_applyPatch(domNode, patch)
{
	switch (patch.$)
	{
		case 0:
			return _VirtualDom_applyPatchRedraw(domNode, patch.s, patch.u);

		case 4:
			_VirtualDom_applyFacts(domNode, patch.u, patch.s);
			return domNode;

		case 3:
			domNode.replaceData(0, domNode.length, patch.s);
			return domNode;

		case 1:
			return _VirtualDom_applyPatchesHelp(domNode, patch.s);

		case 2:
			if (domNode.elm_event_node_ref)
			{
				domNode.elm_event_node_ref.j = patch.s;
			}
			else
			{
				domNode.elm_event_node_ref = { j: patch.s, p: patch.u };
			}
			return domNode;

		case 6:
			var data = patch.s;
			for (var i = 0; i < data.i; i++)
			{
				domNode.removeChild(domNode.childNodes[data.v]);
			}
			return domNode;

		case 7:
			var data = patch.s;
			var kids = data.e;
			var i = data.v;
			var theEnd = domNode.childNodes[i];
			for (; i < kids.length; i++)
			{
				domNode.insertBefore(_VirtualDom_render(kids[i], patch.u), theEnd);
			}
			return domNode;

		case 9:
			var data = patch.s;
			if (!data)
			{
				domNode.parentNode.removeChild(domNode);
				return domNode;
			}
			var entry = data.A;
			if (typeof entry.r !== 'undefined')
			{
				domNode.parentNode.removeChild(domNode);
			}
			entry.s = _VirtualDom_applyPatchesHelp(domNode, data.w);
			return domNode;

		case 8:
			return _VirtualDom_applyPatchReorder(domNode, patch);

		case 5:
			return patch.s(domNode);

		default:
			_Debug_crash(10); // 'Ran into an unknown patch!'
	}
}


function _VirtualDom_applyPatchRedraw(domNode, vNode, eventNode)
{
	var parentNode = domNode.parentNode;
	var newNode = _VirtualDom_render(vNode, eventNode);

	if (!newNode.elm_event_node_ref)
	{
		newNode.elm_event_node_ref = domNode.elm_event_node_ref;
	}

	if (parentNode && newNode !== domNode)
	{
		parentNode.replaceChild(newNode, domNode);
	}
	return newNode;
}


function _VirtualDom_applyPatchReorder(domNode, patch)
{
	var data = patch.s;

	// remove end inserts
	var frag = _VirtualDom_applyPatchReorderEndInsertsHelp(data.y, patch);

	// removals
	domNode = _VirtualDom_applyPatchesHelp(domNode, data.w);

	// inserts
	var inserts = data.x;
	for (var i = 0; i < inserts.length; i++)
	{
		var insert = inserts[i];
		var entry = insert.A;
		var node = entry.c === 2
			? entry.s
			: _VirtualDom_render(entry.z, patch.u);
		domNode.insertBefore(node, domNode.childNodes[insert.r]);
	}

	// add end inserts
	if (frag)
	{
		_VirtualDom_appendChild(domNode, frag);
	}

	return domNode;
}


function _VirtualDom_applyPatchReorderEndInsertsHelp(endInserts, patch)
{
	if (!endInserts)
	{
		return;
	}

	var frag = _VirtualDom_doc.createDocumentFragment();
	for (var i = 0; i < endInserts.length; i++)
	{
		var insert = endInserts[i];
		var entry = insert.A;
		_VirtualDom_appendChild(frag, entry.c === 2
			? entry.s
			: _VirtualDom_render(entry.z, patch.u)
		);
	}
	return frag;
}


function _VirtualDom_virtualize(node)
{
	// TEXT NODES

	if (node.nodeType === 3)
	{
		return _VirtualDom_text(node.textContent);
	}


	// WEIRD NODES

	if (node.nodeType !== 1)
	{
		return _VirtualDom_text('');
	}


	// ELEMENT NODES

	var attrList = _List_Nil;
	var attrs = node.attributes;
	for (var i = attrs.length; i--; )
	{
		var attr = attrs[i];
		var name = attr.name;
		var value = attr.value;
		attrList = _List_Cons( A2(_VirtualDom_attribute, name, value), attrList );
	}

	var tag = node.tagName.toLowerCase();
	var kidList = _List_Nil;
	var kids = node.childNodes;

	for (var i = kids.length; i--; )
	{
		kidList = _List_Cons(_VirtualDom_virtualize(kids[i]), kidList);
	}
	return A3(_VirtualDom_node, tag, attrList, kidList);
}

function _VirtualDom_dekey(keyedNode)
{
	var keyedKids = keyedNode.e;
	var len = keyedKids.length;
	var kids = new Array(len);
	for (var i = 0; i < len; i++)
	{
		kids[i] = keyedKids[i].b;
	}

	return {
		$: 1,
		c: keyedNode.c,
		d: keyedNode.d,
		e: kids,
		f: keyedNode.f,
		b: keyedNode.b
	};
}




// ELEMENT


var _Debugger_element;

// This function was slightly modified by elm-watch.
var _Browser_element = _Debugger_element || F4(function(impl, flagDecoder, debugMetadata, args)
{
	return _Platform_initialize(
		impl._impl ? "Browser.sandbox" : "Browser.element", // added by elm-watch
		false, // isDebug, added by elm-watch
		debugMetadata, // added by elm-watch
		flagDecoder,
		args,
		impl.init,
		// impl.update, // commented out by elm-watch
		// impl.subscriptions, // commented out by elm-watch
		impl, // added by elm-watch
		function(sendToApp, initialModel) {
			// var view = impl.view; // commented out by elm-watch
			/**_UNUSED/ // always UNUSED with elm-watch
			var domNode = args['node'];
			//*/
			/**/
			var domNode = args && args['node'] ? args['node'] : _Debug_crash(0);
			//*/
			var currNode = _VirtualDom_virtualize(domNode);

			return _Browser_makeAnimator(initialModel, function(model)
			{
				// var nextNode = view(model); // commented out by elm-watch
				var nextNode = impl.view(model); // added by elm-watch
				var patches = _VirtualDom_diff(currNode, nextNode);
				domNode = _VirtualDom_applyPatches(domNode, currNode, patches, sendToApp);
				currNode = nextNode;
			});
		}
	);
});



// DOCUMENT


var _Debugger_document;

// This function was slightly modified by elm-watch.
var _Browser_document = _Debugger_document || F4(function(impl, flagDecoder, debugMetadata, args)
{
	return _Platform_initialize(
		impl._impl ? "Browser.application" : "Browser.document", // added by elm-watch
		false, // isDebug, added by elm-watch
		debugMetadata, // added by elm-watch
		flagDecoder,
		args,
		impl.init,
		// impl.update, // commented out by elm-watch
		// impl.subscriptions, // commented out by elm-watch
		impl, // added by elm-watch
		function(sendToApp, initialModel) {
			var divertHrefToApp = impl.setup && impl.setup(sendToApp)
			// var view = impl.view; // commented out by elm-watch
			var title = _VirtualDom_doc.title;
			var bodyNode = _VirtualDom_doc.body;
			_VirtualDom_divertHrefToApp = divertHrefToApp; // added by elm-watch
			var currNode = _VirtualDom_virtualize(bodyNode);
			_VirtualDom_divertHrefToApp = 0; // added by elm-watch
			return _Browser_makeAnimator(initialModel, function(model)
			{
				_VirtualDom_divertHrefToApp = divertHrefToApp;
				// var doc = view(model); // commented out by elm-watch
				var doc = impl.view(model); // added by elm-watch
				var nextNode = _VirtualDom_node('body')(_List_Nil)(doc.body);
				var patches = _VirtualDom_diff(currNode, nextNode);
				bodyNode = _VirtualDom_applyPatches(bodyNode, currNode, patches, sendToApp);
				currNode = nextNode;
				_VirtualDom_divertHrefToApp = 0;
				(title !== doc.title) && (_VirtualDom_doc.title = title = doc.title);
			});
		}
	);
});



// ANIMATION


var _Browser_cancelAnimationFrame =
	typeof cancelAnimationFrame !== 'undefined'
		? cancelAnimationFrame
		: function(id) { clearTimeout(id); };

var _Browser_requestAnimationFrame =
	typeof requestAnimationFrame !== 'undefined'
		? requestAnimationFrame
		: function(callback) { return setTimeout(callback, 1000 / 60); };


function _Browser_makeAnimator(model, draw)
{
	draw(model);

	var state = 0;

	function updateIfNeeded()
	{
		state = state === 1
			? 0
			: ( _Browser_requestAnimationFrame(updateIfNeeded), draw(model), 1 );
	}

	return function(nextModel, isSync)
	{
		model = nextModel;

		isSync
			? ( draw(model),
				state === 2 && (state = 1)
				)
			: ( state === 0 && _Browser_requestAnimationFrame(updateIfNeeded),
				state = 2
				);
	};
}



// APPLICATION


// This function was slightly modified by elm-watch.
function _Browser_application(impl)
{
	// var onUrlChange = impl.onUrlChange; // commented out by elm-watch
	// var onUrlRequest = impl.onUrlRequest; // commented out by elm-watch
	// var key = function() { key.a(onUrlChange(_Browser_getUrl())); }; // commented out by elm-watch
	var key = function() { key.a(impl.onUrlChange(_Browser_getUrl())); }; // added by elm-watch

	return _Browser_document({
		setup: function(sendToApp)
		{
			key.a = sendToApp;
			_Browser_window.addEventListener('popstate', key);
			_Browser_window.navigator.userAgent.indexOf('Trident') < 0 || _Browser_window.addEventListener('hashchange', key);

			return F2(function(domNode, event)
			{
				if (!event.ctrlKey && !event.metaKey && !event.shiftKey && event.button < 1 && !domNode.target && !domNode.hasAttribute('download'))
				{
					event.preventDefault();
					var href = domNode.href;
					var curr = _Browser_getUrl();
					var next = $elm$url$Url$fromString(href).a;
					sendToApp(impl.onUrlRequest(
						(next
							&& curr.protocol === next.protocol
							&& curr.host === next.host
							&& curr.port_.a === next.port_.a
						)
							? $elm$browser$Browser$Internal(next)
							: $elm$browser$Browser$External(href)
					));
				}
			});
		},
		init: function(flags)
		{
			// return A3(impl.init, flags, _Browser_getUrl(), key); // commented out by elm-watch
			return A3(impl.init, flags, globalThis.__ELM_WATCH_INIT_URL, key); // added by elm-watch
		},
		// view: impl.view, // commented out by elm-watch
		// update: impl.update, // commented out by elm-watch
		// subscriptions: impl.subscriptions // commented out by elm-watch
		view: function(model) { return impl.view(model); }, // added by elm-watch
		_impl: impl // added by elm-watch
	});
}

function _Browser_getUrl()
{
	return $elm$url$Url$fromString(_VirtualDom_doc.location.href).a || _Debug_crash(1);
}

var _Browser_go = F2(function(key, n)
{
	return A2($elm$core$Task$perform, $elm$core$Basics$never, _Scheduler_binding(function() {
		n && history.go(n);
		key();
	}));
});

var _Browser_pushUrl = F2(function(key, url)
{
	return A2($elm$core$Task$perform, $elm$core$Basics$never, _Scheduler_binding(function() {
		history.pushState({}, '', url);
		key();
	}));
});

var _Browser_replaceUrl = F2(function(key, url)
{
	return A2($elm$core$Task$perform, $elm$core$Basics$never, _Scheduler_binding(function() {
		history.replaceState({}, '', url);
		key();
	}));
});



// GLOBAL EVENTS


var _Browser_fakeNode = { addEventListener: function() {}, removeEventListener: function() {} };
var _Browser_doc = typeof document !== 'undefined' ? document : _Browser_fakeNode;
var _Browser_window = typeof window !== 'undefined' ? window : _Browser_fakeNode;

var _Browser_on = F3(function(node, eventName, sendToSelf)
{
	return _Scheduler_spawn(_Scheduler_binding(function(callback)
	{
		function handler(event)	{ _Scheduler_rawSpawn(sendToSelf(event)); }
		node.addEventListener(eventName, handler, _VirtualDom_passiveSupported && { passive: true });
		return function() { node.removeEventListener(eventName, handler); };
	}));
});

var _Browser_decodeEvent = F2(function(decoder, event)
{
	var result = _Json_runHelp(decoder, event);
	return $elm$core$Result$isOk(result) ? $elm$core$Maybe$Just(result.a) : $elm$core$Maybe$Nothing;
});



// PAGE VISIBILITY


function _Browser_visibilityInfo()
{
	return (typeof _VirtualDom_doc.hidden !== 'undefined')
		? { hidden: 'hidden', change: 'visibilitychange' }
		:
	(typeof _VirtualDom_doc.mozHidden !== 'undefined')
		? { hidden: 'mozHidden', change: 'mozvisibilitychange' }
		:
	(typeof _VirtualDom_doc.msHidden !== 'undefined')
		? { hidden: 'msHidden', change: 'msvisibilitychange' }
		:
	(typeof _VirtualDom_doc.webkitHidden !== 'undefined')
		? { hidden: 'webkitHidden', change: 'webkitvisibilitychange' }
		: { hidden: 'hidden', change: 'visibilitychange' };
}



// ANIMATION FRAMES


function _Browser_rAF()
{
	return _Scheduler_binding(function(callback)
	{
		var id = _Browser_requestAnimationFrame(function() {
			callback(_Scheduler_succeed(Date.now()));
		});

		return function() {
			_Browser_cancelAnimationFrame(id);
		};
	});
}


function _Browser_now()
{
	return _Scheduler_binding(function(callback)
	{
		callback(_Scheduler_succeed(Date.now()));
	});
}



// DOM STUFF


function _Browser_withNode(id, doStuff)
{
	return _Scheduler_binding(function(callback)
	{
		_Browser_requestAnimationFrame(function() {
			var node = document.getElementById(id);
			callback(node
				? _Scheduler_succeed(doStuff(node))
				: _Scheduler_fail($elm$browser$Browser$Dom$NotFound(id))
			);
		});
	});
}


function _Browser_withWindow(doStuff)
{
	return _Scheduler_binding(function(callback)
	{
		_Browser_requestAnimationFrame(function() {
			callback(_Scheduler_succeed(doStuff()));
		});
	});
}


// FOCUS and BLUR


var _Browser_call = F2(function(functionName, id)
{
	return _Browser_withNode(id, function(node) {
		node[functionName]();
		return _Utils_Tuple0;
	});
});



// WINDOW VIEWPORT


function _Browser_getViewport()
{
	return {
		scene: _Browser_getScene(),
		viewport: {
			x: _Browser_window.pageXOffset,
			y: _Browser_window.pageYOffset,
			width: _Browser_doc.documentElement.clientWidth,
			height: _Browser_doc.documentElement.clientHeight
		}
	};
}

function _Browser_getScene()
{
	var body = _Browser_doc.body;
	var elem = _Browser_doc.documentElement;
	return {
		width: Math.max(body.scrollWidth, body.offsetWidth, elem.scrollWidth, elem.offsetWidth, elem.clientWidth),
		height: Math.max(body.scrollHeight, body.offsetHeight, elem.scrollHeight, elem.offsetHeight, elem.clientHeight)
	};
}

var _Browser_setViewport = F2(function(x, y)
{
	return _Browser_withWindow(function()
	{
		_Browser_window.scroll(x, y);
		return _Utils_Tuple0;
	});
});



// ELEMENT VIEWPORT


function _Browser_getViewportOf(id)
{
	return _Browser_withNode(id, function(node)
	{
		return {
			scene: {
				width: node.scrollWidth,
				height: node.scrollHeight
			},
			viewport: {
				x: node.scrollLeft,
				y: node.scrollTop,
				width: node.clientWidth,
				height: node.clientHeight
			}
		};
	});
}


var _Browser_setViewportOf = F3(function(id, x, y)
{
	return _Browser_withNode(id, function(node)
	{
		node.scrollLeft = x;
		node.scrollTop = y;
		return _Utils_Tuple0;
	});
});



// ELEMENT


function _Browser_getElement(id)
{
	return _Browser_withNode(id, function(node)
	{
		var rect = node.getBoundingClientRect();
		var x = _Browser_window.pageXOffset;
		var y = _Browser_window.pageYOffset;
		return {
			scene: _Browser_getScene(),
			viewport: {
				x: x,
				y: y,
				width: _Browser_doc.documentElement.clientWidth,
				height: _Browser_doc.documentElement.clientHeight
			},
			element: {
				x: x + rect.left,
				y: y + rect.top,
				width: rect.width,
				height: rect.height
			}
		};
	});
}



// LOAD and RELOAD


function _Browser_reload(skipCache)
{
	return A2($elm$core$Task$perform, $elm$core$Basics$never, _Scheduler_binding(function(callback)
	{
		_VirtualDom_doc.location.reload(skipCache);
	}));
}

function _Browser_load(url)
{
	return A2($elm$core$Task$perform, $elm$core$Basics$never, _Scheduler_binding(function(callback)
	{
		try
		{
			_Browser_window.location = url;
		}
		catch(err)
		{
			// Only Firefox can throw a NS_ERROR_MALFORMED_URI exception here.
			// Other browsers reload the page, so let's be consistent about that.
			_VirtualDom_doc.location.reload(false);
		}
	}));
}
var $elm$core$List$cons = _List_cons;
var $elm$core$Elm$JsArray$foldr = _JsArray_foldr;
var $elm$core$Array$foldr = F3(
	function (func, baseCase, _v0) {
		var tree = _v0.c;
		var tail = _v0.d;
		var helper = F2(
			function (node, acc) {
				if (node.$ === 'SubTree') {
					var subTree = node.a;
					return A3($elm$core$Elm$JsArray$foldr, helper, acc, subTree);
				} else {
					var values = node.a;
					return A3($elm$core$Elm$JsArray$foldr, func, acc, values);
				}
			});
		return A3(
			$elm$core$Elm$JsArray$foldr,
			helper,
			A3($elm$core$Elm$JsArray$foldr, func, baseCase, tail),
			tree);
	});
var $elm$core$Array$toList = function (array) {
	return A3($elm$core$Array$foldr, $elm$core$List$cons, _List_Nil, array);
};
var $elm$core$Dict$foldr = F3(
	function (func, acc, t) {
		foldr:
		while (true) {
			if (t.$ === 'RBEmpty_elm_builtin') {
				return acc;
			} else {
				var key = t.b;
				var value = t.c;
				var left = t.d;
				var right = t.e;
				var $temp$func = func,
					$temp$acc = A3(
					func,
					key,
					value,
					A3($elm$core$Dict$foldr, func, acc, right)),
					$temp$t = left;
				func = $temp$func;
				acc = $temp$acc;
				t = $temp$t;
				continue foldr;
			}
		}
	});
var $elm$core$Dict$toList = function (dict) {
	return A3(
		$elm$core$Dict$foldr,
		F3(
			function (key, value, list) {
				return A2(
					$elm$core$List$cons,
					_Utils_Tuple2(key, value),
					list);
			}),
		_List_Nil,
		dict);
};
var $elm$core$Dict$keys = function (dict) {
	return A3(
		$elm$core$Dict$foldr,
		F3(
			function (key, value, keyList) {
				return A2($elm$core$List$cons, key, keyList);
			}),
		_List_Nil,
		dict);
};
var $elm$core$Set$toList = function (_v0) {
	var dict = _v0.a;
	return $elm$core$Dict$keys(dict);
};
var $elm$core$Basics$EQ = {$: 'EQ'};
var $elm$core$Basics$GT = {$: 'GT'};
var $elm$core$Basics$LT = {$: 'LT'};
var $elm$core$Result$Err = function (a) {
	return {$: 'Err', a: a};
};
var $elm$json$Json$Decode$Failure = F2(
	function (a, b) {
		return {$: 'Failure', a: a, b: b};
	});
var $elm$json$Json$Decode$Field = F2(
	function (a, b) {
		return {$: 'Field', a: a, b: b};
	});
var $elm$json$Json$Decode$Index = F2(
	function (a, b) {
		return {$: 'Index', a: a, b: b};
	});
var $elm$core$Result$Ok = function (a) {
	return {$: 'Ok', a: a};
};
var $elm$json$Json$Decode$OneOf = function (a) {
	return {$: 'OneOf', a: a};
};
var $elm$core$Basics$False = {$: 'False'};
var $elm$core$Basics$add = _Basics_add;
var $elm$core$Maybe$Just = function (a) {
	return {$: 'Just', a: a};
};
var $elm$core$Maybe$Nothing = {$: 'Nothing'};
var $elm$core$String$all = _String_all;
var $elm$core$Basics$and = _Basics_and;
var $elm$core$Basics$append = _Utils_append;
var $elm$json$Json$Encode$encode = _Json_encode;
var $elm$core$String$fromInt = _String_fromNumber;
var $elm$core$String$join = F2(
	function (sep, chunks) {
		return A2(
			_String_join,
			sep,
			_List_toArray(chunks));
	});
var $elm$core$String$split = F2(
	function (sep, string) {
		return _List_fromArray(
			A2(_String_split, sep, string));
	});
var $elm$json$Json$Decode$indent = function (str) {
	return A2(
		$elm$core$String$join,
		'\n    ',
		A2($elm$core$String$split, '\n', str));
};
var $elm$core$List$foldl = F3(
	function (func, acc, list) {
		foldl:
		while (true) {
			if (!list.b) {
				return acc;
			} else {
				var x = list.a;
				var xs = list.b;
				var $temp$func = func,
					$temp$acc = A2(func, x, acc),
					$temp$list = xs;
				func = $temp$func;
				acc = $temp$acc;
				list = $temp$list;
				continue foldl;
			}
		}
	});
var $elm$core$List$length = function (xs) {
	return A3(
		$elm$core$List$foldl,
		F2(
			function (_v0, i) {
				return i + 1;
			}),
		0,
		xs);
};
var $elm$core$List$map2 = _List_map2;
var $elm$core$Basics$le = _Utils_le;
var $elm$core$Basics$sub = _Basics_sub;
var $elm$core$List$rangeHelp = F3(
	function (lo, hi, list) {
		rangeHelp:
		while (true) {
			if (_Utils_cmp(lo, hi) < 1) {
				var $temp$lo = lo,
					$temp$hi = hi - 1,
					$temp$list = A2($elm$core$List$cons, hi, list);
				lo = $temp$lo;
				hi = $temp$hi;
				list = $temp$list;
				continue rangeHelp;
			} else {
				return list;
			}
		}
	});
var $elm$core$List$range = F2(
	function (lo, hi) {
		return A3($elm$core$List$rangeHelp, lo, hi, _List_Nil);
	});
var $elm$core$List$indexedMap = F2(
	function (f, xs) {
		return A3(
			$elm$core$List$map2,
			f,
			A2(
				$elm$core$List$range,
				0,
				$elm$core$List$length(xs) - 1),
			xs);
	});
var $elm$core$Char$toCode = _Char_toCode;
var $elm$core$Char$isLower = function (_char) {
	var code = $elm$core$Char$toCode(_char);
	return (97 <= code) && (code <= 122);
};
var $elm$core$Char$isUpper = function (_char) {
	var code = $elm$core$Char$toCode(_char);
	return (code <= 90) && (65 <= code);
};
var $elm$core$Basics$or = _Basics_or;
var $elm$core$Char$isAlpha = function (_char) {
	return $elm$core$Char$isLower(_char) || $elm$core$Char$isUpper(_char);
};
var $elm$core$Char$isDigit = function (_char) {
	var code = $elm$core$Char$toCode(_char);
	return (code <= 57) && (48 <= code);
};
var $elm$core$Char$isAlphaNum = function (_char) {
	return $elm$core$Char$isLower(_char) || ($elm$core$Char$isUpper(_char) || $elm$core$Char$isDigit(_char));
};
var $elm$core$List$reverse = function (list) {
	return A3($elm$core$List$foldl, $elm$core$List$cons, _List_Nil, list);
};
var $elm$core$String$uncons = _String_uncons;
var $elm$json$Json$Decode$errorOneOf = F2(
	function (i, error) {
		return '\n\n(' + ($elm$core$String$fromInt(i + 1) + (') ' + $elm$json$Json$Decode$indent(
			$elm$json$Json$Decode$errorToString(error))));
	});
var $elm$json$Json$Decode$errorToString = function (error) {
	return A2($elm$json$Json$Decode$errorToStringHelp, error, _List_Nil);
};
var $elm$json$Json$Decode$errorToStringHelp = F2(
	function (error, context) {
		errorToStringHelp:
		while (true) {
			switch (error.$) {
				case 'Field':
					var f = error.a;
					var err = error.b;
					var isSimple = function () {
						var _v1 = $elm$core$String$uncons(f);
						if (_v1.$ === 'Nothing') {
							return false;
						} else {
							var _v2 = _v1.a;
							var _char = _v2.a;
							var rest = _v2.b;
							return $elm$core$Char$isAlpha(_char) && A2($elm$core$String$all, $elm$core$Char$isAlphaNum, rest);
						}
					}();
					var fieldName = isSimple ? ('.' + f) : ('[\'' + (f + '\']'));
					var $temp$error = err,
						$temp$context = A2($elm$core$List$cons, fieldName, context);
					error = $temp$error;
					context = $temp$context;
					continue errorToStringHelp;
				case 'Index':
					var i = error.a;
					var err = error.b;
					var indexName = '[' + ($elm$core$String$fromInt(i) + ']');
					var $temp$error = err,
						$temp$context = A2($elm$core$List$cons, indexName, context);
					error = $temp$error;
					context = $temp$context;
					continue errorToStringHelp;
				case 'OneOf':
					var errors = error.a;
					if (!errors.b) {
						return 'Ran into a Json.Decode.oneOf with no possibilities' + function () {
							if (!context.b) {
								return '!';
							} else {
								return ' at json' + A2(
									$elm$core$String$join,
									'',
									$elm$core$List$reverse(context));
							}
						}();
					} else {
						if (!errors.b.b) {
							var err = errors.a;
							var $temp$error = err,
								$temp$context = context;
							error = $temp$error;
							context = $temp$context;
							continue errorToStringHelp;
						} else {
							var starter = function () {
								if (!context.b) {
									return 'Json.Decode.oneOf';
								} else {
									return 'The Json.Decode.oneOf at json' + A2(
										$elm$core$String$join,
										'',
										$elm$core$List$reverse(context));
								}
							}();
							var introduction = starter + (' failed in the following ' + ($elm$core$String$fromInt(
								$elm$core$List$length(errors)) + ' ways:'));
							return A2(
								$elm$core$String$join,
								'\n\n',
								A2(
									$elm$core$List$cons,
									introduction,
									A2($elm$core$List$indexedMap, $elm$json$Json$Decode$errorOneOf, errors)));
						}
					}
				default:
					var msg = error.a;
					var json = error.b;
					var introduction = function () {
						if (!context.b) {
							return 'Problem with the given value:\n\n';
						} else {
							return 'Problem with the value at json' + (A2(
								$elm$core$String$join,
								'',
								$elm$core$List$reverse(context)) + ':\n\n    ');
						}
					}();
					return introduction + ($elm$json$Json$Decode$indent(
						A2($elm$json$Json$Encode$encode, 4, json)) + ('\n\n' + msg));
			}
		}
	});
var $elm$core$Array$branchFactor = 32;
var $elm$core$Array$Array_elm_builtin = F4(
	function (a, b, c, d) {
		return {$: 'Array_elm_builtin', a: a, b: b, c: c, d: d};
	});
var $elm$core$Elm$JsArray$empty = _JsArray_empty;
var $elm$core$Basics$ceiling = _Basics_ceiling;
var $elm$core$Basics$fdiv = _Basics_fdiv;
var $elm$core$Basics$logBase = F2(
	function (base, number) {
		return _Basics_log(number) / _Basics_log(base);
	});
var $elm$core$Basics$toFloat = _Basics_toFloat;
var $elm$core$Array$shiftStep = $elm$core$Basics$ceiling(
	A2($elm$core$Basics$logBase, 2, $elm$core$Array$branchFactor));
var $elm$core$Array$empty = A4($elm$core$Array$Array_elm_builtin, 0, $elm$core$Array$shiftStep, $elm$core$Elm$JsArray$empty, $elm$core$Elm$JsArray$empty);
var $elm$core$Elm$JsArray$initialize = _JsArray_initialize;
var $elm$core$Array$Leaf = function (a) {
	return {$: 'Leaf', a: a};
};
var $elm$core$Basics$apL = F2(
	function (f, x) {
		return f(x);
	});
var $elm$core$Basics$apR = F2(
	function (x, f) {
		return f(x);
	});
var $elm$core$Basics$eq = _Utils_equal;
var $elm$core$Basics$floor = _Basics_floor;
var $elm$core$Elm$JsArray$length = _JsArray_length;
var $elm$core$Basics$gt = _Utils_gt;
var $elm$core$Basics$max = F2(
	function (x, y) {
		return (_Utils_cmp(x, y) > 0) ? x : y;
	});
var $elm$core$Basics$mul = _Basics_mul;
var $elm$core$Array$SubTree = function (a) {
	return {$: 'SubTree', a: a};
};
var $elm$core$Elm$JsArray$initializeFromList = _JsArray_initializeFromList;
var $elm$core$Array$compressNodes = F2(
	function (nodes, acc) {
		compressNodes:
		while (true) {
			var _v0 = A2($elm$core$Elm$JsArray$initializeFromList, $elm$core$Array$branchFactor, nodes);
			var node = _v0.a;
			var remainingNodes = _v0.b;
			var newAcc = A2(
				$elm$core$List$cons,
				$elm$core$Array$SubTree(node),
				acc);
			if (!remainingNodes.b) {
				return $elm$core$List$reverse(newAcc);
			} else {
				var $temp$nodes = remainingNodes,
					$temp$acc = newAcc;
				nodes = $temp$nodes;
				acc = $temp$acc;
				continue compressNodes;
			}
		}
	});
var $elm$core$Tuple$first = function (_v0) {
	var x = _v0.a;
	return x;
};
var $elm$core$Array$treeFromBuilder = F2(
	function (nodeList, nodeListSize) {
		treeFromBuilder:
		while (true) {
			var newNodeSize = $elm$core$Basics$ceiling(nodeListSize / $elm$core$Array$branchFactor);
			if (newNodeSize === 1) {
				return A2($elm$core$Elm$JsArray$initializeFromList, $elm$core$Array$branchFactor, nodeList).a;
			} else {
				var $temp$nodeList = A2($elm$core$Array$compressNodes, nodeList, _List_Nil),
					$temp$nodeListSize = newNodeSize;
				nodeList = $temp$nodeList;
				nodeListSize = $temp$nodeListSize;
				continue treeFromBuilder;
			}
		}
	});
var $elm$core$Array$builderToArray = F2(
	function (reverseNodeList, builder) {
		if (!builder.nodeListSize) {
			return A4(
				$elm$core$Array$Array_elm_builtin,
				$elm$core$Elm$JsArray$length(builder.tail),
				$elm$core$Array$shiftStep,
				$elm$core$Elm$JsArray$empty,
				builder.tail);
		} else {
			var treeLen = builder.nodeListSize * $elm$core$Array$branchFactor;
			var depth = $elm$core$Basics$floor(
				A2($elm$core$Basics$logBase, $elm$core$Array$branchFactor, treeLen - 1));
			var correctNodeList = reverseNodeList ? $elm$core$List$reverse(builder.nodeList) : builder.nodeList;
			var tree = A2($elm$core$Array$treeFromBuilder, correctNodeList, builder.nodeListSize);
			return A4(
				$elm$core$Array$Array_elm_builtin,
				$elm$core$Elm$JsArray$length(builder.tail) + treeLen,
				A2($elm$core$Basics$max, 5, depth * $elm$core$Array$shiftStep),
				tree,
				builder.tail);
		}
	});
var $elm$core$Basics$idiv = _Basics_idiv;
var $elm$core$Basics$lt = _Utils_lt;
var $elm$core$Array$initializeHelp = F5(
	function (fn, fromIndex, len, nodeList, tail) {
		initializeHelp:
		while (true) {
			if (fromIndex < 0) {
				return A2(
					$elm$core$Array$builderToArray,
					false,
					{nodeList: nodeList, nodeListSize: (len / $elm$core$Array$branchFactor) | 0, tail: tail});
			} else {
				var leaf = $elm$core$Array$Leaf(
					A3($elm$core$Elm$JsArray$initialize, $elm$core$Array$branchFactor, fromIndex, fn));
				var $temp$fn = fn,
					$temp$fromIndex = fromIndex - $elm$core$Array$branchFactor,
					$temp$len = len,
					$temp$nodeList = A2($elm$core$List$cons, leaf, nodeList),
					$temp$tail = tail;
				fn = $temp$fn;
				fromIndex = $temp$fromIndex;
				len = $temp$len;
				nodeList = $temp$nodeList;
				tail = $temp$tail;
				continue initializeHelp;
			}
		}
	});
var $elm$core$Basics$remainderBy = _Basics_remainderBy;
var $elm$core$Array$initialize = F2(
	function (len, fn) {
		if (len <= 0) {
			return $elm$core$Array$empty;
		} else {
			var tailLen = len % $elm$core$Array$branchFactor;
			var tail = A3($elm$core$Elm$JsArray$initialize, tailLen, len - tailLen, fn);
			var initialFromIndex = (len - tailLen) - $elm$core$Array$branchFactor;
			return A5($elm$core$Array$initializeHelp, fn, initialFromIndex, len, _List_Nil, tail);
		}
	});
var $elm$core$Basics$True = {$: 'True'};
var $elm$core$Result$isOk = function (result) {
	if (result.$ === 'Ok') {
		return true;
	} else {
		return false;
	}
};
var $elm$json$Json$Decode$andThen = _Json_andThen;
var $elm$json$Json$Decode$bool = _Json_decodeBool;
var $elm$json$Json$Decode$map = _Json_map1;
var $elm$json$Json$Decode$map2 = _Json_map2;
var $elm$json$Json$Decode$succeed = _Json_succeed;
var $elm$virtual_dom$VirtualDom$toHandlerInt = function (handler) {
	switch (handler.$) {
		case 'Normal':
			return 0;
		case 'MayStopPropagation':
			return 1;
		case 'MayPreventDefault':
			return 2;
		default:
			return 3;
	}
};
var $elm$browser$Browser$External = function (a) {
	return {$: 'External', a: a};
};
var $elm$browser$Browser$Internal = function (a) {
	return {$: 'Internal', a: a};
};
var $elm$core$Basics$identity = function (x) {
	return x;
};
var $elm$browser$Browser$Dom$NotFound = function (a) {
	return {$: 'NotFound', a: a};
};
var $elm$url$Url$Http = {$: 'Http'};
var $elm$url$Url$Https = {$: 'Https'};
var $elm$url$Url$Url = F6(
	function (protocol, host, port_, path, query, fragment) {
		return {fragment: fragment, host: host, path: path, port_: port_, protocol: protocol, query: query};
	});
var $elm$core$String$contains = _String_contains;
var $elm$core$String$length = _String_length;
var $elm$core$String$slice = _String_slice;
var $elm$core$String$dropLeft = F2(
	function (n, string) {
		return (n < 1) ? string : A3(
			$elm$core$String$slice,
			n,
			$elm$core$String$length(string),
			string);
	});
var $elm$core$String$indexes = _String_indexes;
var $elm$core$String$isEmpty = function (string) {
	return string === '';
};
var $elm$core$String$left = F2(
	function (n, string) {
		return (n < 1) ? '' : A3($elm$core$String$slice, 0, n, string);
	});
var $elm$core$String$toInt = _String_toInt;
var $elm$url$Url$chompBeforePath = F5(
	function (protocol, path, params, frag, str) {
		if ($elm$core$String$isEmpty(str) || A2($elm$core$String$contains, '@', str)) {
			return $elm$core$Maybe$Nothing;
		} else {
			var _v0 = A2($elm$core$String$indexes, ':', str);
			if (!_v0.b) {
				return $elm$core$Maybe$Just(
					A6($elm$url$Url$Url, protocol, str, $elm$core$Maybe$Nothing, path, params, frag));
			} else {
				if (!_v0.b.b) {
					var i = _v0.a;
					var _v1 = $elm$core$String$toInt(
						A2($elm$core$String$dropLeft, i + 1, str));
					if (_v1.$ === 'Nothing') {
						return $elm$core$Maybe$Nothing;
					} else {
						var port_ = _v1;
						return $elm$core$Maybe$Just(
							A6(
								$elm$url$Url$Url,
								protocol,
								A2($elm$core$String$left, i, str),
								port_,
								path,
								params,
								frag));
					}
				} else {
					return $elm$core$Maybe$Nothing;
				}
			}
		}
	});
var $elm$url$Url$chompBeforeQuery = F4(
	function (protocol, params, frag, str) {
		if ($elm$core$String$isEmpty(str)) {
			return $elm$core$Maybe$Nothing;
		} else {
			var _v0 = A2($elm$core$String$indexes, '/', str);
			if (!_v0.b) {
				return A5($elm$url$Url$chompBeforePath, protocol, '/', params, frag, str);
			} else {
				var i = _v0.a;
				return A5(
					$elm$url$Url$chompBeforePath,
					protocol,
					A2($elm$core$String$dropLeft, i, str),
					params,
					frag,
					A2($elm$core$String$left, i, str));
			}
		}
	});
var $elm$url$Url$chompBeforeFragment = F3(
	function (protocol, frag, str) {
		if ($elm$core$String$isEmpty(str)) {
			return $elm$core$Maybe$Nothing;
		} else {
			var _v0 = A2($elm$core$String$indexes, '?', str);
			if (!_v0.b) {
				return A4($elm$url$Url$chompBeforeQuery, protocol, $elm$core$Maybe$Nothing, frag, str);
			} else {
				var i = _v0.a;
				return A4(
					$elm$url$Url$chompBeforeQuery,
					protocol,
					$elm$core$Maybe$Just(
						A2($elm$core$String$dropLeft, i + 1, str)),
					frag,
					A2($elm$core$String$left, i, str));
			}
		}
	});
var $elm$url$Url$chompAfterProtocol = F2(
	function (protocol, str) {
		if ($elm$core$String$isEmpty(str)) {
			return $elm$core$Maybe$Nothing;
		} else {
			var _v0 = A2($elm$core$String$indexes, '#', str);
			if (!_v0.b) {
				return A3($elm$url$Url$chompBeforeFragment, protocol, $elm$core$Maybe$Nothing, str);
			} else {
				var i = _v0.a;
				return A3(
					$elm$url$Url$chompBeforeFragment,
					protocol,
					$elm$core$Maybe$Just(
						A2($elm$core$String$dropLeft, i + 1, str)),
					A2($elm$core$String$left, i, str));
			}
		}
	});
var $elm$core$String$startsWith = _String_startsWith;
var $elm$url$Url$fromString = function (str) {
	return A2($elm$core$String$startsWith, 'http://', str) ? A2(
		$elm$url$Url$chompAfterProtocol,
		$elm$url$Url$Http,
		A2($elm$core$String$dropLeft, 7, str)) : (A2($elm$core$String$startsWith, 'https://', str) ? A2(
		$elm$url$Url$chompAfterProtocol,
		$elm$url$Url$Https,
		A2($elm$core$String$dropLeft, 8, str)) : $elm$core$Maybe$Nothing);
};
var $elm$core$Basics$never = function (_v0) {
	never:
	while (true) {
		var nvr = _v0.a;
		var $temp$_v0 = nvr;
		_v0 = $temp$_v0;
		continue never;
	}
};
var $elm$core$Task$Perform = function (a) {
	return {$: 'Perform', a: a};
};
var $elm$core$Task$succeed = _Scheduler_succeed;
var $elm$core$Task$init = $elm$core$Task$succeed(_Utils_Tuple0);
var $elm$core$List$foldrHelper = F4(
	function (fn, acc, ctr, ls) {
		if (!ls.b) {
			return acc;
		} else {
			var a = ls.a;
			var r1 = ls.b;
			if (!r1.b) {
				return A2(fn, a, acc);
			} else {
				var b = r1.a;
				var r2 = r1.b;
				if (!r2.b) {
					return A2(
						fn,
						a,
						A2(fn, b, acc));
				} else {
					var c = r2.a;
					var r3 = r2.b;
					if (!r3.b) {
						return A2(
							fn,
							a,
							A2(
								fn,
								b,
								A2(fn, c, acc)));
					} else {
						var d = r3.a;
						var r4 = r3.b;
						var res = (ctr > 500) ? A3(
							$elm$core$List$foldl,
							fn,
							acc,
							$elm$core$List$reverse(r4)) : A4($elm$core$List$foldrHelper, fn, acc, ctr + 1, r4);
						return A2(
							fn,
							a,
							A2(
								fn,
								b,
								A2(
									fn,
									c,
									A2(fn, d, res))));
					}
				}
			}
		}
	});
var $elm$core$List$foldr = F3(
	function (fn, acc, ls) {
		return A4($elm$core$List$foldrHelper, fn, acc, 0, ls);
	});
var $elm$core$List$map = F2(
	function (f, xs) {
		return A3(
			$elm$core$List$foldr,
			F2(
				function (x, acc) {
					return A2(
						$elm$core$List$cons,
						f(x),
						acc);
				}),
			_List_Nil,
			xs);
	});
var $elm$core$Task$andThen = _Scheduler_andThen;
var $elm$core$Task$map = F2(
	function (func, taskA) {
		return A2(
			$elm$core$Task$andThen,
			function (a) {
				return $elm$core$Task$succeed(
					func(a));
			},
			taskA);
	});
var $elm$core$Task$map2 = F3(
	function (func, taskA, taskB) {
		return A2(
			$elm$core$Task$andThen,
			function (a) {
				return A2(
					$elm$core$Task$andThen,
					function (b) {
						return $elm$core$Task$succeed(
							A2(func, a, b));
					},
					taskB);
			},
			taskA);
	});
var $elm$core$Task$sequence = function (tasks) {
	return A3(
		$elm$core$List$foldr,
		$elm$core$Task$map2($elm$core$List$cons),
		$elm$core$Task$succeed(_List_Nil),
		tasks);
};
var $elm$core$Platform$sendToApp = _Platform_sendToApp;
var $elm$core$Task$spawnCmd = F2(
	function (router, _v0) {
		var task = _v0.a;
		return _Scheduler_spawn(
			A2(
				$elm$core$Task$andThen,
				$elm$core$Platform$sendToApp(router),
				task));
	});
var $elm$core$Task$onEffects = F3(
	function (router, commands, state) {
		return A2(
			$elm$core$Task$map,
			function (_v0) {
				return _Utils_Tuple0;
			},
			$elm$core$Task$sequence(
				A2(
					$elm$core$List$map,
					$elm$core$Task$spawnCmd(router),
					commands)));
	});
var $elm$core$Task$onSelfMsg = F3(
	function (_v0, _v1, _v2) {
		return $elm$core$Task$succeed(_Utils_Tuple0);
	});
var $elm$core$Task$cmdMap = F2(
	function (tagger, _v0) {
		var task = _v0.a;
		return $elm$core$Task$Perform(
			A2($elm$core$Task$map, tagger, task));
	});
_Platform_effectManagers['Task'] = _Platform_createManager($elm$core$Task$init, $elm$core$Task$onEffects, $elm$core$Task$onSelfMsg, $elm$core$Task$cmdMap);
var $elm$core$Task$command = _Platform_leaf('Task');
var $elm$core$Task$perform = F2(
	function (toMessage, task) {
		return $elm$core$Task$command(
			$elm$core$Task$Perform(
				A2($elm$core$Task$map, toMessage, task)));
	});
var $elm$browser$Browser$element = _Browser_element;
var $elm$json$Json$Decode$field = _Json_decodeField;
var $elm$html$Html$a = _VirtualDom_node('a');
var $elm$core$Platform$Cmd$batch = _Platform_batch;
var $elm$core$Platform$Cmd$none = $elm$core$Platform$Cmd$batch(_List_Nil);
var $elm$virtual_dom$VirtualDom$text = _VirtualDom_text;
var $elm$html$Html$text = $elm$virtual_dom$VirtualDom$text;
var $author$project$Main$init = function (_v0) {
	var tessellation = _v0.tessellation;
	var categories = _v0.categories;
	var theme = _v0.theme;
	var strokeCol = _v0.strokeCol;
	var primary = _v0.primary;
	var secondary = _v0.secondary;
	var ternary = _v0.ternary;
	var quart = _v0.quart;
	var stroke = _v0.stroke;
	return _Utils_Tuple2(
		{
			animated: false,
			animationKey: 0,
			customPrimary: primary,
			customQuart: quart,
			customSecondary: secondary,
			customStroke: strokeCol,
			customTernary: ternary,
			downloadData: A2(
				$elm$html$Html$a,
				_List_Nil,
				_List_fromArray(
					[
						$elm$html$Html$text('loading')
					])),
			selectedTess: tessellation,
			selectedTheme: theme,
			stroke: stroke,
			toggledCategories: categories
		},
		$elm$core$Platform$Cmd$none);
};
var $elm$json$Json$Decode$list = _Json_decodeList;
var $elm$core$Platform$Sub$batch = _Platform_batch;
var $elm$core$Platform$Sub$none = $elm$core$Platform$Sub$batch(_List_Nil);
var $elm$json$Json$Decode$string = _Json_decodeString;
var $author$project$Main$SetLocal = F2(
	function (a, b) {
		return {$: 'SetLocal', a: a, b: b};
	});
var $author$project$Main$TriggerDownloadPort = {$: 'TriggerDownloadPort'};
var $elm$html$Html$div = _VirtualDom_node('div');
var $elm$core$Basics$compare = _Utils_compare;
var $elm$core$Dict$get = F2(
	function (targetKey, dict) {
		get:
		while (true) {
			if (dict.$ === 'RBEmpty_elm_builtin') {
				return $elm$core$Maybe$Nothing;
			} else {
				var key = dict.b;
				var value = dict.c;
				var left = dict.d;
				var right = dict.e;
				var _v1 = A2($elm$core$Basics$compare, targetKey, key);
				switch (_v1.$) {
					case 'LT':
						var $temp$targetKey = targetKey,
							$temp$dict = left;
						targetKey = $temp$targetKey;
						dict = $temp$dict;
						continue get;
					case 'EQ':
						return $elm$core$Maybe$Just(value);
					default:
						var $temp$targetKey = targetKey,
							$temp$dict = right;
						targetKey = $temp$targetKey;
						dict = $temp$dict;
						continue get;
				}
			}
		}
	});
var $elm$svg$Svg$Attributes$class = _VirtualDom_attribute('class');
var $elm$core$List$any = F2(
	function (isOkay, list) {
		any:
		while (true) {
			if (!list.b) {
				return false;
			} else {
				var x = list.a;
				var xs = list.b;
				if (isOkay(x)) {
					return true;
				} else {
					var $temp$isOkay = isOkay,
						$temp$list = xs;
					isOkay = $temp$isOkay;
					list = $temp$list;
					continue any;
				}
			}
		}
	});
var $elm$core$Basics$sqrt = _Basics_sqrt;
var $author$project$Util$distance = F2(
	function (p1, p2) {
		var dy = p2.y - p1.y;
		var dx = p2.x - p1.x;
		return $elm$core$Basics$sqrt((dy * dy) + (dx * dx));
	});
var $author$project$Util$epsilon = 0.001;
var $author$project$Rules$collides = F2(
	function (p1, p2) {
		return _Utils_cmp(
			A2($author$project$Util$distance, p1.centre, p2.centre),
			(p1.dist + p2.dist) - $author$project$Util$epsilon) < 0;
	});
var $author$project$Rules$hugePoly = F2(
	function (p, _v0) {
		var b1 = _v0.a;
		var b2 = _v0.b;
		return _Utils_cmp(b2.y, p.scale) < 0;
	});
var $elm$core$Basics$ge = _Utils_ge;
var $author$project$Util$inside = F2(
	function (p1, _v0) {
		var p2 = _v0.a;
		var p3 = _v0.b;
		return (_Utils_cmp(p1.x, p2.x) > -1) && ((_Utils_cmp(p1.x, p3.x) < 1) && ((_Utils_cmp(p1.y, p2.y) > -1) && (_Utils_cmp(p1.y, p3.y) < 1)));
	});
var $author$project$Polygon$normalizeAngle = function (x) {
	return x - (360 * $elm$core$Basics$floor(x / 360));
};
var $author$project$Polygon$anglesEqual = F2(
	function (a, b) {
		var diff = $author$project$Polygon$normalizeAngle(a - b);
		return (_Utils_cmp(diff, $author$project$Util$epsilon) < 0) || (_Utils_cmp(diff, 360 - $author$project$Util$epsilon) > 0);
	});
var $author$project$Polygon$equals = F2(
	function (p1, p2) {
		return _Utils_eq(p1.lengths, p2.lengths) && (_Utils_eq(p1.angles, p2.angles) && A2($author$project$Polygon$anglesEqual, p1.rotation, p2.rotation));
	});
var $author$project$Rules$eq = F2(
	function (p1, p2) {
		return A2($author$project$Polygon$equals, p1.poly, p2.poly) && _Utils_eq(p1.col, p2.col);
	});
var $author$project$Rules$eq2 = F2(
	function (p1, p2) {
		return _Utils_eq(p1.poly.lengths, p2.poly.lengths) && (_Utils_eq(p1.poly.angles, p2.poly.angles) && _Utils_eq(p1.col, p2.col));
	});
var $author$project$Rules$applies = F2(
	function (rule, p) {
		return (rule.subdivide ? true : _Utils_eq(rule.anchor.scale, p.scale)) && (rule.rotatable ? A2($author$project$Rules$eq2, rule.anchor, p) : A2($author$project$Rules$eq, rule.anchor, p));
	});
var $elm$core$List$append = F2(
	function (xs, ys) {
		if (!ys.b) {
			return xs;
		} else {
			return A3($elm$core$List$foldr, $elm$core$List$cons, ys, xs);
		}
	});
var $elm$core$List$concat = function (lists) {
	return A3($elm$core$List$foldr, $elm$core$List$append, _List_Nil, lists);
};
var $elm$core$List$concatMap = F2(
	function (f, list) {
		return $elm$core$List$concat(
			A2($elm$core$List$map, f, list));
	});
var $elm$core$List$filter = F2(
	function (isGood, list) {
		return A3(
			$elm$core$List$foldr,
			F2(
				function (x, xs) {
					return isGood(x) ? A2($elm$core$List$cons, x, xs) : xs;
				}),
			_List_Nil,
			list);
	});
var $elm$core$List$isEmpty = function (xs) {
	if (!xs.b) {
		return true;
	} else {
		return false;
	}
};
var $elm$core$Basics$negate = function (n) {
	return -n;
};
var $author$project$Util$neg = function (_v0) {
	var x = _v0.x;
	var y = _v0.y;
	return {x: -x, y: -y};
};
var $elm$core$Basics$not = _Basics_not;
var $author$project$Util$add = F2(
	function (p, q) {
		return {x: p.x + q.x, y: p.y + q.y};
	});
var $elm$core$Basics$cos = _Basics_cos;
var $elm$core$Basics$pi = _Basics_pi;
var $elm$core$Basics$degrees = function (angleInDegrees) {
	return (angleInDegrees * $elm$core$Basics$pi) / 180;
};
var $elm$core$Basics$sin = _Basics_sin;
var $author$project$Util$sub = F2(
	function (p, q) {
		return {x: p.x - q.x, y: p.y - q.y};
	});
var $author$project$Util$rotateAround = F3(
	function (origin, angle, p) {
		var sina = $elm$core$Basics$sin(
			$elm$core$Basics$degrees(-angle));
		var p2 = A2($author$project$Util$sub, p, origin);
		var cosa = $elm$core$Basics$cos(
			$elm$core$Basics$degrees(-angle));
		var p3 = {x: (p2.x * cosa) - (p2.y * sina), y: (p2.y * cosa) + (p2.x * sina)};
		return A2($author$project$Util$add, p3, origin);
	});
var $author$project$Polygon$setOrigin = F2(
	function (origin, _v0) {
		var lengths = _v0.lengths;
		var angles = _v0.angles;
		var rotation = _v0.rotation;
		return {angles: angles, lengths: lengths, origin: origin, rotation: rotation};
	});
var $author$project$Polygon$setRotation = F2(
	function (angle, _v0) {
		var lengths = _v0.lengths;
		var angles = _v0.angles;
		var origin = _v0.origin;
		return {angles: angles, lengths: lengths, origin: origin, rotation: angle};
	});
var $author$project$Rules$rt = F3(
	function (origin, angle, pc) {
		return _Utils_update(
			pc,
			{
				centre: A3($author$project$Util$rotateAround, origin, angle, pc.centre),
				poly: A2(
					$author$project$Polygon$setOrigin,
					A3($author$project$Util$rotateAround, origin, angle, pc.poly.origin),
					A2($author$project$Polygon$setRotation, angle + pc.poly.rotation, pc.poly))
			});
	});
var $author$project$Util$mul = F2(
	function (s, p) {
		return {x: s * p.x, y: s * p.y};
	});
var $author$project$Rules$sc = F2(
	function (scalar, pc) {
		var p = pc.poly;
		return _Utils_update(
			pc,
			{
				centre: A2(
					$author$project$Util$add,
					A2($author$project$Util$mul, scalar, p.origin),
					A2(
						$author$project$Util$mul,
						scalar,
						A2($author$project$Util$sub, pc.centre, p.origin))),
				dist: pc.dist * scalar,
				poly: _Utils_update(
					p,
					{
						origin: A2($author$project$Util$mul, scalar, p.origin)
					}),
				scale: pc.scale * scalar
			});
	});
var $author$project$Polygon$translate = F2(
	function (point, poly) {
		return _Utils_update(
			poly,
			{
				origin: A2($author$project$Util$add, poly.origin, point)
			});
	});
var $author$project$Rules$tr = F2(
	function (p, pc) {
		return _Utils_update(
			pc,
			{
				centre: A2($author$project$Util$add, pc.centre, p),
				poly: A2($author$project$Polygon$translate, p, pc.poly)
			});
	});
var $author$project$Rules$modify = F3(
	function (tess, p, rest) {
		var subs = A2(
			$elm$core$List$concatMap,
			function (rule) {
				return A2(
					$elm$core$List$map,
					function (p2) {
						return A2(
							$author$project$Rules$tr,
							$author$project$Util$neg(rule.anchor.poly.origin),
							A2(
								$author$project$Rules$tr,
								p.poly.origin,
								A3(
									$author$project$Rules$rt,
									rule.anchor.poly.origin,
									p.poly.rotation - rule.anchor.poly.rotation,
									A2($author$project$Rules$sc, p.scale / rule.anchor.scale, p2))));
					},
					rule.additions);
			},
			A2(
				$elm$core$List$filter,
				function (rule) {
					return A2($author$project$Rules$applies, rule, p);
				},
				A2(
					$elm$core$List$filter,
					function (rule) {
						return _Utils_cmp(rule.fragment, p.scale) < 1;
					},
					A2(
						$elm$core$List$filter,
						function (rule) {
							return rule.subdivide;
						},
						tess.rules))));
		var adds = A2(
			$elm$core$List$concatMap,
			function (rule) {
				return A2(
					$elm$core$List$map,
					function (p2) {
						return A2(
							$author$project$Rules$tr,
							$author$project$Util$neg(rule.anchor.poly.origin),
							A2(
								$author$project$Rules$tr,
								p.poly.origin,
								A3($author$project$Rules$rt, rule.anchor.poly.origin, p.poly.rotation - rule.anchor.poly.rotation, p2)));
					},
					rule.additions);
			},
			A2(
				$elm$core$List$filter,
				function (rule) {
					return A2($author$project$Rules$applies, rule, p);
				},
				A2(
					$elm$core$List$filter,
					function (rule) {
						return !rule.subdivide;
					},
					tess.rules)));
		return _Utils_update(
			tess,
			{
				closed: $elm$core$List$isEmpty(subs) ? A2($elm$core$List$cons, p, tess.closed) : tess.closed,
				open: _Utils_ap(
					subs,
					_Utils_ap(rest, adds))
			});
	});
var $author$project$Rules$step = F2(
	function (tess, bounds) {
		var _v0 = tess.open;
		if (!_v0.b) {
			return tess;
		} else {
			var p = _v0.a;
			var rest = _v0.b;
			return ((!A2($author$project$Util$inside, p.centre, bounds)) || (A2(
				$elm$core$List$any,
				$author$project$Rules$collides(p),
				tess.closed) || A2($author$project$Rules$hugePoly, p, bounds))) ? _Utils_update(
				tess,
				{open: rest}) : A3($author$project$Rules$modify, tess, p, rest);
		}
	});
var $author$project$Rules$fix = F2(
	function (tess, bounds) {
		fix:
		while (true) {
			var _v0 = tess.open;
			if (!_v0.b) {
				return _Utils_update(
					tess,
					{
						closed: $elm$core$List$reverse(tess.closed)
					});
			} else {
				var $temp$tess = A2($author$project$Rules$step, tess, bounds),
					$temp$bounds = bounds;
				tess = $temp$tess;
				bounds = $temp$bounds;
				continue fix;
			}
		}
	});
var $elm$core$String$fromFloat = _String_fromNumber;
var $elm$svg$Svg$Attributes$height = _VirtualDom_attribute('height');
var $elm$core$List$head = function (list) {
	if (list.b) {
		var x = list.a;
		var xs = list.b;
		return $elm$core$Maybe$Just(x);
	} else {
		return $elm$core$Maybe$Nothing;
	}
};
var $author$project$Rules$keep0 = F3(
	function (val, x, y) {
		return (!val) ? x : y;
	});
var $author$project$Rules$placeStart = F3(
	function (tess, w, h) {
		var centre = function () {
			var _v0 = $elm$core$List$head(tess.rules);
			if (_v0.$ === 'Nothing') {
				return {x: 0, y: 0};
			} else {
				var rule = _v0.a;
				return rule.anchor.centre;
			}
		}();
		var distance = {
			x: A3($author$project$Rules$keep0, tess.start.x, 0, ((tess.start.x * w) / tess.size) - centre.x),
			y: A3($author$project$Rules$keep0, tess.start.y, 0, ((tess.start.y * h) / tess.size) - centre.y)
		};
		return _Utils_update(
			tess,
			{
				closed: A2(
					$elm$core$List$map,
					$author$project$Rules$tr(distance),
					tess.closed),
				open: A2(
					$elm$core$List$map,
					$author$project$Rules$tr(distance),
					tess.open)
			});
	});
var $elm$svg$Svg$trustedNode = _VirtualDom_nodeNS('http://www.w3.org/2000/svg');
var $elm$svg$Svg$animate = $elm$svg$Svg$trustedNode('animate');
var $elm$core$Tuple$pair = F2(
	function (a, b) {
		return _Utils_Tuple2(a, b);
	});
var $author$project$Polygon$pointSequence = F3(
	function (point, rotation, polyList) {
		if (!polyList.b) {
			return _List_Nil;
		} else {
			var _v1 = polyList.a;
			var length = _v1.a;
			var angle = _v1.b;
			var rest = polyList.b;
			var next_rotation = (180 + rotation) + angle;
			var next_point = {
				x: point.x + (length * $elm$core$Basics$cos(
					$elm$core$Basics$degrees(next_rotation))),
				y: point.y - (length * $elm$core$Basics$sin(
					$elm$core$Basics$degrees(next_rotation)))
			};
			return A2(
				$elm$core$List$cons,
				point,
				A3($author$project$Polygon$pointSequence, next_point, next_rotation, rest));
		}
	});
var $author$project$Polygon$asPoints = function (_v0) {
	var lengths = _v0.lengths;
	var angles = _v0.angles;
	var rotation = _v0.rotation;
	var origin = _v0.origin;
	return A2(
		$elm$core$List$map,
		$author$project$Util$add(origin),
		A3(
			$author$project$Polygon$pointSequence,
			{x: 0, y: 0},
			0,
			A3(
				$elm$core$List$map2,
				$elm$core$Tuple$pair,
				lengths,
				A2($elm$core$List$cons, rotation + 180, angles))));
};
var $elm$svg$Svg$Attributes$attributeName = _VirtualDom_attribute('attributeName');
var $elm$svg$Svg$Attributes$begin = _VirtualDom_attribute('begin');
var $author$project$Polygon$calcDelay = F2(
	function (index, total) {
		var t = index / total;
		var stretch = 800;
		var maxDelay = 5.0;
		var cumulativeDelay = A2($elm$core$Basics$logBase, 10, 1 + (t * stretch)) / A2($elm$core$Basics$logBase, 10, 1 + stretch);
		return $elm$core$String$fromFloat(cumulativeDelay * maxDelay) + 's';
	});
var $author$project$Polygon$drawAt = F2(
	function (origin, points) {
		return A2(
			$elm$core$List$map,
			$author$project$Util$add(origin),
			points);
	});
var $elm$svg$Svg$Attributes$dur = _VirtualDom_attribute('dur');
var $elm$svg$Svg$Attributes$fill = _VirtualDom_attribute('fill');
var $elm$svg$Svg$Attributes$from = function (value) {
	return A2(
		_VirtualDom_attribute,
		'from',
		_VirtualDom_noJavaScriptUri(value));
};
var $author$project$Util$getVar = function (color) {
	switch (color.$) {
		case 'Primary':
			return '--primary-color';
		case 'Secondary':
			return '--secondary-color';
		case 'Ternary':
			return '--ternary-color';
		case 'Quart':
			return '--quart-color';
		default:
			return '--stroke-color';
	}
};
var $elm$svg$Svg$Attributes$opacity = _VirtualDom_attribute('opacity');
var $elm$svg$Svg$Attributes$points = _VirtualDom_attribute('points');
var $elm$svg$Svg$polygon = $elm$svg$Svg$trustedNode('polygon');
var $author$project$Polygon$scaleWith = F2(
	function (size, points) {
		return A2(
			$elm$core$List$map,
			function (p) {
				return A2($author$project$Util$mul, size, p);
			},
			points);
	});
var $elm$svg$Svg$Attributes$stroke = _VirtualDom_attribute('stroke');
var $elm$svg$Svg$Attributes$strokeWidth = _VirtualDom_attribute('stroke-width');
var $elm$svg$Svg$Attributes$to = function (value) {
	return A2(
		_VirtualDom_attribute,
		'to',
		_VirtualDom_noJavaScriptUri(value));
};
var $author$project$Polygon$polygonAnimatedSvg = F7(
	function (poly, size, origin, color, w, index, total) {
		var svgPoints = A2(
			$elm$core$String$join,
			' ',
			A2(
				$elm$core$List$map,
				function (p) {
					return $elm$core$String$fromFloat(p.x) + (',' + $elm$core$String$fromFloat(p.y));
				},
				A2(
					$author$project$Polygon$drawAt,
					origin,
					A2(
						$author$project$Polygon$scaleWith,
						size,
						$author$project$Polygon$asPoints(poly)))));
		var delay = A2($author$project$Polygon$calcDelay, index, total);
		return A2(
			$elm$svg$Svg$polygon,
			_List_fromArray(
				[
					$elm$svg$Svg$Attributes$points(svgPoints),
					$elm$svg$Svg$Attributes$fill(
					'var(' + ($author$project$Util$getVar(color) + ')')),
					$elm$svg$Svg$Attributes$stroke(
					'var(' + ($author$project$Util$getVar(color) + ')')),
					$elm$svg$Svg$Attributes$strokeWidth(
					$elm$core$String$fromFloat(w)),
					$elm$svg$Svg$Attributes$class('poly'),
					$elm$svg$Svg$Attributes$opacity('0')
				]),
			_List_fromArray(
				[
					A2(
					$elm$svg$Svg$animate,
					_List_fromArray(
						[
							$elm$svg$Svg$Attributes$attributeName('opacity'),
							$elm$svg$Svg$Attributes$from('1'),
							$elm$svg$Svg$Attributes$to('1'),
							$elm$svg$Svg$Attributes$begin(delay),
							$elm$svg$Svg$Attributes$dur('0.001s'),
							$elm$svg$Svg$Attributes$fill('freeze')
						]),
					_List_Nil)
				]));
	});
var $author$project$Rules$rescale = function (pc) {
	var p = pc.poly;
	return _Utils_update(
		pc,
		{
			poly: _Utils_update(
				p,
				{
					lengths: A2(
						$elm$core$List$map,
						function (l) {
							return l * pc.scale;
						},
						p.lengths)
				})
		});
};
var $author$project$Rules$renderAnimatedTess = function (_v0) {
	var closed = _v0.closed;
	var size = _v0.size;
	return A2(
		$elm$core$List$indexedMap,
		F2(
			function (i, p) {
				return A7(
					$author$project$Polygon$polygonAnimatedSvg,
					p.poly,
					size,
					{x: 0, y: 0},
					p.col,
					2,
					i,
					$elm$core$List$length(closed));
			}),
		A2($elm$core$List$map, $author$project$Rules$rescale, closed));
};
var $author$project$Polygon$polygonSvg = F5(
	function (poly, size, origin, color, w) {
		var svgPoints = A2(
			$elm$core$String$join,
			' ',
			A2(
				$elm$core$List$map,
				function (p) {
					return $elm$core$String$fromFloat(p.x) + (',' + $elm$core$String$fromFloat(p.y));
				},
				A2(
					$author$project$Polygon$drawAt,
					origin,
					A2(
						$author$project$Polygon$scaleWith,
						size,
						$author$project$Polygon$asPoints(poly)))));
		return A2(
			$elm$svg$Svg$polygon,
			_List_fromArray(
				[
					$elm$svg$Svg$Attributes$points(svgPoints),
					$elm$svg$Svg$Attributes$fill(
					'var(' + ($author$project$Util$getVar(color) + ')')),
					$elm$svg$Svg$Attributes$stroke(
					'var(' + ($author$project$Util$getVar(color) + ')')),
					$elm$svg$Svg$Attributes$strokeWidth(
					$elm$core$String$fromFloat(w))
				]),
			_List_Nil);
	});
var $author$project$Rules$renderStaticTess = function (_v0) {
	var closed = _v0.closed;
	var size = _v0.size;
	return A2(
		$elm$core$List$map,
		function (p) {
			return A5(
				$author$project$Polygon$polygonSvg,
				p.poly,
				size,
				{x: 0, y: 0},
				p.col,
				2);
		},
		A2($elm$core$List$map, $author$project$Rules$rescale, closed));
};
var $author$project$Rules$renderTess = F2(
	function (tess, animated) {
		return animated ? $author$project$Rules$renderAnimatedTess(tess) : $author$project$Rules$renderStaticTess(tess);
	});
var $elm$core$Tuple$second = function (_v0) {
	var y = _v0.b;
	return y;
};
var $elm$svg$Svg$svg = $elm$svg$Svg$trustedNode('svg');
var $elm$svg$Svg$Attributes$viewBox = _VirtualDom_attribute('viewBox');
var $elm$svg$Svg$Attributes$width = _VirtualDom_attribute('width');
var $author$project$Main$showTess = F4(
	function (tess, animated, w, h) {
		return A2(
			$elm$svg$Svg$svg,
			_List_fromArray(
				[
					$elm$svg$Svg$Attributes$viewBox(
					'0 0 ' + ($elm$core$String$fromFloat(w) + (' ' + $elm$core$String$fromFloat(h)))),
					$elm$svg$Svg$Attributes$width(
					$elm$core$String$fromFloat(w)),
					$elm$svg$Svg$Attributes$height(
					$elm$core$String$fromFloat(h)),
					$elm$svg$Svg$Attributes$class('tess-svg')
				]),
			A2(
				$author$project$Rules$renderTess,
				A2(
					$author$project$Rules$fix,
					A3($author$project$Rules$placeStart, tess, w, h),
					_Utils_Tuple2(
						{x: (-1) * tess.margin.a, y: (-1) * tess.margin.a},
						{x: (w / tess.size) + tess.margin.b, y: (h / tess.size) + tess.margin.b})),
				animated));
	});
var $elm$core$Dict$RBEmpty_elm_builtin = {$: 'RBEmpty_elm_builtin'};
var $elm$core$Dict$empty = $elm$core$Dict$RBEmpty_elm_builtin;
var $elm$core$Dict$Black = {$: 'Black'};
var $elm$core$Dict$RBNode_elm_builtin = F5(
	function (a, b, c, d, e) {
		return {$: 'RBNode_elm_builtin', a: a, b: b, c: c, d: d, e: e};
	});
var $elm$core$Dict$Red = {$: 'Red'};
var $elm$core$Dict$balance = F5(
	function (color, key, value, left, right) {
		if ((right.$ === 'RBNode_elm_builtin') && (right.a.$ === 'Red')) {
			var _v1 = right.a;
			var rK = right.b;
			var rV = right.c;
			var rLeft = right.d;
			var rRight = right.e;
			if ((left.$ === 'RBNode_elm_builtin') && (left.a.$ === 'Red')) {
				var _v3 = left.a;
				var lK = left.b;
				var lV = left.c;
				var lLeft = left.d;
				var lRight = left.e;
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					$elm$core$Dict$Red,
					key,
					value,
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Black, lK, lV, lLeft, lRight),
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Black, rK, rV, rLeft, rRight));
			} else {
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					color,
					rK,
					rV,
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Red, key, value, left, rLeft),
					rRight);
			}
		} else {
			if ((((left.$ === 'RBNode_elm_builtin') && (left.a.$ === 'Red')) && (left.d.$ === 'RBNode_elm_builtin')) && (left.d.a.$ === 'Red')) {
				var _v5 = left.a;
				var lK = left.b;
				var lV = left.c;
				var _v6 = left.d;
				var _v7 = _v6.a;
				var llK = _v6.b;
				var llV = _v6.c;
				var llLeft = _v6.d;
				var llRight = _v6.e;
				var lRight = left.e;
				return A5(
					$elm$core$Dict$RBNode_elm_builtin,
					$elm$core$Dict$Red,
					lK,
					lV,
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Black, llK, llV, llLeft, llRight),
					A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Black, key, value, lRight, right));
			} else {
				return A5($elm$core$Dict$RBNode_elm_builtin, color, key, value, left, right);
			}
		}
	});
var $elm$core$Dict$insertHelp = F3(
	function (key, value, dict) {
		if (dict.$ === 'RBEmpty_elm_builtin') {
			return A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Red, key, value, $elm$core$Dict$RBEmpty_elm_builtin, $elm$core$Dict$RBEmpty_elm_builtin);
		} else {
			var nColor = dict.a;
			var nKey = dict.b;
			var nValue = dict.c;
			var nLeft = dict.d;
			var nRight = dict.e;
			var _v1 = A2($elm$core$Basics$compare, key, nKey);
			switch (_v1.$) {
				case 'LT':
					return A5(
						$elm$core$Dict$balance,
						nColor,
						nKey,
						nValue,
						A3($elm$core$Dict$insertHelp, key, value, nLeft),
						nRight);
				case 'EQ':
					return A5($elm$core$Dict$RBNode_elm_builtin, nColor, nKey, value, nLeft, nRight);
				default:
					return A5(
						$elm$core$Dict$balance,
						nColor,
						nKey,
						nValue,
						nLeft,
						A3($elm$core$Dict$insertHelp, key, value, nRight));
			}
		}
	});
var $elm$core$Dict$insert = F3(
	function (key, value, dict) {
		var _v0 = A3($elm$core$Dict$insertHelp, key, value, dict);
		if ((_v0.$ === 'RBNode_elm_builtin') && (_v0.a.$ === 'Red')) {
			var _v1 = _v0.a;
			var k = _v0.b;
			var v = _v0.c;
			var l = _v0.d;
			var r = _v0.e;
			return A5($elm$core$Dict$RBNode_elm_builtin, $elm$core$Dict$Black, k, v, l, r);
		} else {
			var x = _v0;
			return x;
		}
	});
var $elm$core$Dict$fromList = function (assocs) {
	return A3(
		$elm$core$List$foldl,
		F2(
			function (_v0, dict) {
				var key = _v0.a;
				var value = _v0.b;
				return A3($elm$core$Dict$insert, key, value, dict);
			}),
		$elm$core$Dict$empty,
		assocs);
};
var $author$project$Util$Quart = {$: 'Quart'};
var $author$project$Util$Secondary = {$: 'Secondary'};
var $author$project$Util$Ternary = {$: 'Ternary'};
var $author$project$Util$Primary = {$: 'Primary'};
var $author$project$Shapes$equilateral = {
	angles: _List_fromArray(
		[60, 60, 60]),
	lengths: _List_fromArray(
		[1, 1, 1]),
	origin: {x: 0, y: 0},
	rotation: 0
};
var $author$project$Rules$eqi = {
	centre: {
		x: 0.5,
		y: $elm$core$Basics$sqrt(3) / 6
	},
	col: $author$project$Util$Primary,
	dist: $elm$core$Basics$sqrt(3) / 6,
	poly: $author$project$Shapes$equilateral,
	scale: 1
};
var $author$project$Shapes$floret = {
	angles: _List_fromArray(
		[120, 120, 120, 120, 60]),
	lengths: _List_fromArray(
		[
			1 + (2 * $elm$core$Basics$cos(
			$elm$core$Basics$degrees(60))),
			1,
			1,
			1,
			1 + (2 * $elm$core$Basics$cos(
			$elm$core$Basics$degrees(60)))
		]),
	origin: {x: 0, y: 0},
	rotation: 0
};
var $author$project$Rules$flr = {
	centre: {
		x: 1 + $elm$core$Basics$cos(
			$elm$core$Basics$degrees(60)),
		y: ($elm$core$Basics$sin(
			$elm$core$Basics$degrees(60)) * (1 + (2 * $elm$core$Basics$cos(
			$elm$core$Basics$degrees(60))))) / 2
	},
	col: $author$project$Util$Primary,
	dist: 0.5,
	poly: $author$project$Shapes$floret,
	scale: 1
};
var $author$project$Util$mag = function (_v0) {
	var x = _v0.x;
	var y = _v0.y;
	return $elm$core$Basics$sqrt((x * x) + (y * y));
};
var $author$project$Shapes$obtuseIso = {
	angles: _List_fromArray(
		[30, 30, 120]),
	lengths: _List_fromArray(
		[
			1,
			2 * $elm$core$Basics$cos(
			$elm$core$Basics$degrees(30)),
			1
		]),
	origin: {x: 0, y: 0},
	rotation: 0
};
var $author$project$Rules$ois = {
	centre: A2(
		$author$project$Util$mul,
		2 / 3,
		{
			x: 0.25,
			y: $elm$core$Basics$cos(
				$elm$core$Basics$degrees(30)) / 2
		}),
	col: $author$project$Util$Primary,
	dist: $author$project$Util$mag(
		{
			x: 0.25,
			y: $elm$core$Basics$cos(
				$elm$core$Basics$degrees(30)) / 2
		}) / 3,
	poly: $author$project$Shapes$obtuseIso,
	scale: 1
};
var $elm$core$List$drop = F2(
	function (n, list) {
		drop:
		while (true) {
			if (n <= 0) {
				return list;
			} else {
				if (!list.b) {
					return list;
				} else {
					var x = list.a;
					var xs = list.b;
					var $temp$n = n - 1,
						$temp$list = xs;
					n = $temp$n;
					list = $temp$list;
					continue drop;
				}
			}
		}
	});
var $elm$core$Basics$modBy = _Basics_modBy;
var $author$project$Polygon$getPoint = F2(
	function (index, poly) {
		var n = $elm$core$List$length(poly.lengths);
		var _v0 = $elm$core$List$head(
			A2(
				$elm$core$List$drop,
				A2($elm$core$Basics$modBy, n, n + index),
				$author$project$Polygon$asPoints(poly)));
		if (_v0.$ === 'Nothing') {
			return {x: 0, y: 0};
		} else {
			var point = _v0.a;
			return point;
		}
	});
var $author$project$Rules$pt = F2(
	function (alfa, pc) {
		var prevP = A2(
			$author$project$Polygon$getPoint,
			$elm$core$Basics$ceiling(alfa),
			$author$project$Rules$rescale(pc).poly);
		var nextP = A2(
			$author$project$Polygon$getPoint,
			$elm$core$Basics$floor(alfa),
			$author$project$Rules$rescale(pc).poly);
		return A2(
			$author$project$Util$add,
			nextP,
			A2(
				$author$project$Util$mul,
				$elm$core$Basics$ceiling(alfa) - alfa,
				A2($author$project$Util$sub, prevP, nextP)));
	});
var $author$project$Shapes$square = {
	angles: _List_fromArray(
		[90, 90, 90, 90]),
	lengths: _List_fromArray(
		[1, 1, 1, 1]),
	origin: {x: 0, y: 0},
	rotation: 0
};
var $author$project$Rules$squ = {
	centre: {x: 0.5, y: 0.5},
	col: $author$project$Util$Primary,
	dist: 0.5,
	poly: $author$project$Shapes$square,
	scale: 1
};
var $author$project$Rules$r = {
	additions: _List_Nil,
	anchor: $author$project$Rules$squ,
	bounds: _Utils_Tuple2(
		{x: -5, y: -5},
		{x: 10, y: 10}),
	fragment: 1,
	rotatable: true,
	subdivide: false
};
var $author$project$Shapes$right = {
	angles: _List_fromArray(
		[30, 90, 60]),
	lengths: _List_fromArray(
		[
			1,
			$elm$core$Basics$cos(
			$elm$core$Basics$degrees(30)),
			$elm$core$Basics$cos(
			$elm$core$Basics$degrees(60))
		]),
	origin: {x: 0, y: 0},
	rotation: 0
};
var $author$project$Rules$rgt = function () {
	var c = A2(
		$author$project$Util$mul,
		2 / 3,
		A2(
			$author$project$Util$add,
			A2($author$project$Polygon$getPoint, 1, $author$project$Shapes$right),
			A2(
				$author$project$Util$mul,
				0.5,
				A2(
					$author$project$Util$sub,
					A2($author$project$Polygon$getPoint, 2, $author$project$Shapes$right),
					A2($author$project$Polygon$getPoint, 1, $author$project$Shapes$right)))));
	return {centre: c, col: $author$project$Util$Primary, dist: 0.12, poly: $author$project$Shapes$right, scale: 1};
}();
var $author$project$Shapes$rhombus = {
	angles: _List_fromArray(
		[60, 120, 60, 120]),
	lengths: _List_fromArray(
		[1, 1, 1, 1]),
	origin: {x: 0, y: 0},
	rotation: 0
};
var $author$project$Rules$rho = {
	centre: {
		x: $elm$core$Basics$cos(
			$elm$core$Basics$degrees(60)) / 2,
		y: $elm$core$Basics$cos(
			$elm$core$Basics$degrees(30)) / 2
	},
	col: $author$project$Util$Primary,
	dist: ($elm$core$Basics$cos(
		$elm$core$Basics$degrees(30)) * $elm$core$Basics$cos(
		$elm$core$Basics$degrees(30))) / 2,
	poly: $author$project$Shapes$rhombus,
	scale: 1
};
var $author$project$Rules$rto = $author$project$Rules$rt(
	{x: 0, y: 0});
var $author$project$Rules$t = {
	closed: _List_Nil,
	margin: _Utils_Tuple2(0, 0),
	open: _List_Nil,
	rules: _List_Nil,
	size: 30,
	start: {x: 0.5, y: 0.5}
};
var $author$project$RuleBased$Fractal$floretFractalTess = function () {
	var petal1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2($author$project$Rules$rto, -60, $author$project$Rules$flr)
				]),
			anchor: $author$project$Rules$flr,
			bounds: _Utils_Tuple2(
				{x: -0.75, y: 0},
				{x: 3, y: 2.5})
		});
	var next3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					$author$project$Rules$flr,
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$flr),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 2, $author$project$Rules$flr),
						A2($author$project$Rules$rto, -120, $author$project$Rules$flr)))
				]),
			anchor: A2(
				$author$project$Rules$tr,
				$author$project$Util$neg(
					A2(
						$author$project$Rules$pt,
						2,
						A2($author$project$Rules$rto, 120, $author$project$Rules$flr))),
				A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$flr),
					A2($author$project$Rules$rto, 120, $author$project$Rules$flr))),
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 4.5, y: 4.5}),
			rotatable: false
		});
	var next2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2(
							$author$project$Rules$pt,
							2,
							A2($author$project$Rules$rto, 120, $author$project$Rules$flr))),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 4, $author$project$Rules$flr),
						A2($author$project$Rules$rto, 120, $author$project$Rules$flr))),
					$author$project$Rules$flr
				]),
			anchor: A2(
				$author$project$Rules$tr,
				A2($author$project$Rules$pt, 1, $author$project$Rules$flr),
				A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$flr),
					A2($author$project$Rules$rto, -120, $author$project$Rules$flr))),
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 4.5, y: 4.5}),
			rotatable: false
		});
	var next1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$flr),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 2, $author$project$Rules$flr),
						A2($author$project$Rules$rto, -120, $author$project$Rules$flr))),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2(
							$author$project$Rules$pt,
							2,
							A2($author$project$Rules$rto, 120, $author$project$Rules$flr))),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 4, $author$project$Rules$flr),
						A2($author$project$Rules$rto, 120, $author$project$Rules$flr)))
				]),
			anchor: $author$project$Rules$flr,
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 4.5, y: 4.5}),
			rotatable: false
		});
	var fractal = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						0.5,
						A2($author$project$Rules$rto, -60, $author$project$Rules$flr)),
					A2($author$project$Rules$rto, -120, $author$project$Rules$ois)),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						4,
						A2($author$project$Rules$rto, -60, $author$project$Rules$flr)),
					A2(
						$author$project$Rules$rto,
						60,
						A2(
							$author$project$Rules$sc,
							1 + (2 * $elm$core$Basics$cos(
								$elm$core$Basics$degrees(60))),
							_Utils_update(
								$author$project$Rules$rgt,
								{col: $author$project$Util$Secondary})))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						1,
						A2($author$project$Rules$rto, -60, $author$project$Rules$flr)),
					A2(
						$author$project$Rules$rto,
						-180,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						4,
						A2($author$project$Rules$rto, -60, $author$project$Rules$flr)),
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Quart})),
					A2(
					$author$project$Rules$tr,
					{x: -1, y: 0},
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Rules$pt,
							1,
							A2($author$project$Rules$rto, -60, $author$project$Rules$flr)),
						_Utils_update(
							$author$project$Rules$rho,
							{col: $author$project$Util$Quart})))
				]),
			anchor: A2($author$project$Rules$rto, -60, $author$project$Rules$flr),
			bounds: _Utils_Tuple2(
				{x: -1, y: 0},
				{x: 2, y: 2.5}),
			rotatable: true,
			subdivide: true
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(3, 3),
			open: _List_fromArray(
				[
					$author$project$Rules$flr,
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$flr),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 2, $author$project$Rules$flr),
						A2($author$project$Rules$rto, -120, $author$project$Rules$flr))),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2(
							$author$project$Rules$pt,
							2,
							A2($author$project$Rules$rto, 120, $author$project$Rules$flr))),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 4, $author$project$Rules$flr),
						A2($author$project$Rules$rto, 120, $author$project$Rules$flr)))
				]),
			rules: _List_fromArray(
				[petal1, next1, next2, next3, fractal]),
			size: 25
		});
}();
var $author$project$Shapes$rectangle = {
	angles: _List_fromArray(
		[90, 90, 90, 90]),
	lengths: _List_fromArray(
		[1.618, 1, 1.618, 1]),
	origin: {x: 0, y: 0},
	rotation: 0
};
var $author$project$Rules$rect = {
	centre: {x: 1.618 / 2, y: 0.5},
	col: $author$project$Util$Primary,
	dist: 0.5,
	poly: $author$project$Shapes$rectangle,
	scale: 1
};
var $author$project$RuleBased$Fractal$goldenSpiralTess = function () {
	var spiral = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					_Utils_update(
					$author$project$Rules$squ,
					{col: $author$project$Util$Ternary}),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 1},
					A2(
						$author$project$Rules$sc,
						1 / 1.618,
						A2(
							$author$project$Rules$rto,
							90,
							_Utils_update(
								$author$project$Rules$rect,
								{col: $author$project$Util$Ternary}))))
				]),
			anchor: _Utils_update(
				$author$project$Rules$rect,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 1.618, y: 1}),
			fragment: 0.5,
			rotatable: true,
			subdivide: true
		});
	var grow = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: (-1.618) / 2, y: -0.5},
					A2($author$project$Rules$sc, 2, $author$project$Rules$rect)),
					_Utils_update(
					$author$project$Rules$rect,
					{col: $author$project$Util$Ternary})
				]),
			anchor: $author$project$Rules$rect,
			bounds: _Utils_Tuple2(
				{x: (-1.618) / 2, y: -0.5},
				{x: 1.618 * 2, y: 2}),
			subdivide: true
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(3, 3),
			open: _List_fromArray(
				[$author$project$Rules$rect]),
			rules: _List_fromArray(
				[grow, spiral]),
			size: 10
		});
}();
var $author$project$Shapes$hexagon = {
	angles: _List_fromArray(
		[120, 120, 120, 120, 120, 120]),
	lengths: _List_fromArray(
		[1, 1, 1, 1, 1, 1]),
	origin: {x: 0, y: 0},
	rotation: 0
};
var $author$project$Rules$hex = A3(
	$author$project$Rules$rt,
	{x: 0, y: 0},
	30,
	{
		centre: {x: 0.5, y: 0.86},
		col: $author$project$Util$Primary,
		dist: 0.86,
		poly: $author$project$Shapes$hexagon,
		scale: 1
	});
var $author$project$RuleBased$Fractal$hexagonalRecursionTess = function () {
	var small_hex = A2(
		$author$project$Rules$sc,
		0.8,
		_Utils_update(
			$author$project$Rules$hex,
			{col: $author$project$Util$Secondary}));
	var shrink = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(small_hex.centre),
					A2($author$project$Rules$tr, $author$project$Rules$hex.centre, small_hex))
				]),
			anchor: $author$project$Rules$hex,
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 1.7, y: 1}),
			subdivide: true
		});
	var recursion = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Util$mul,
						2,
						A2($author$project$Rules$pt, 1, $author$project$Rules$hex)),
					A2(
						$author$project$Rules$rto,
						-30,
						_Utils_update(
							$author$project$Rules$rho,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Util$mul,
						2,
						A2($author$project$Rules$pt, 3, $author$project$Rules$hex)),
					A2(
						$author$project$Rules$rto,
						-150,
						_Utils_update(
							$author$project$Rules$rho,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Util$mul,
						2,
						A2($author$project$Rules$pt, 5, $author$project$Rules$hex)),
					A2(
						$author$project$Rules$rto,
						90,
						_Utils_update(
							$author$project$Rules$rho,
							{col: $author$project$Util$Ternary}))),
					_Utils_update(
					$author$project$Rules$hex,
					{col: $author$project$Util$Secondary}),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$hex),
					_Utils_update(
						$author$project$Rules$hex,
						{col: $author$project$Util$Secondary})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$hex),
					_Utils_update(
						$author$project$Rules$hex,
						{col: $author$project$Util$Secondary}))
				]),
			anchor: A2(
				$author$project$Rules$sc,
				2,
				_Utils_update(
					$author$project$Rules$hex,
					{col: $author$project$Util$Secondary})),
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 3.4, y: 2}),
			fragment: 0.8,
			subdivide: true
		});
	var grow = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg($author$project$Rules$hex.centre),
					A2($author$project$Rules$sc, 2, $author$project$Rules$hex))
				]),
			anchor: $author$project$Rules$hex,
			bounds: _Utils_Tuple2(
				{x: -0.86, y: -0.5},
				{x: 3.4, y: 2}),
			subdivide: true
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			open: _List_fromArray(
				[$author$project$Rules$hex]),
			rules: _List_fromArray(
				[grow, shrink, recursion]),
			size: 15
		});
}();
var $author$project$Shapes$prism = {
	angles: _List_fromArray(
		[90, 120, 120, 120, 90]),
	lengths: _List_fromArray(
		[
			(((2 * $elm$core$Basics$cos(
			$elm$core$Basics$degrees(30))) * $elm$core$Basics$sqrt(2)) * 2) * $elm$core$Basics$cos(
			$elm$core$Basics$degrees(75)),
			1,
			($elm$core$Basics$sqrt(2) * 2) * $elm$core$Basics$cos(
			$elm$core$Basics$degrees(75)),
			($elm$core$Basics$sqrt(2) * 2) * $elm$core$Basics$cos(
			$elm$core$Basics$degrees(75)),
			1
		]),
	origin: {x: 0, y: 0},
	rotation: 0
};
var $author$project$Rules$pri = {
	centre: {
		x: (($elm$core$Basics$cos(
			$elm$core$Basics$degrees(30)) * $elm$core$Basics$sqrt(2)) * 2) * $elm$core$Basics$cos(
			$elm$core$Basics$degrees(75)),
		y: 0.5
	},
	col: $author$project$Util$Primary,
	dist: 0.5,
	poly: $author$project$Shapes$prism,
	scale: 1
};
var $author$project$RuleBased$Fractal$kuvinaStarTess = function () {
	var triTile2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$eqi),
					$author$project$Rules$eqi),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 2, $author$project$Rules$eqi)),
					$author$project$Rules$eqi)
				]),
			anchor: $author$project$Rules$eqi,
			bounds: _Utils_Tuple2(
				{x: -1, y: 0},
				{x: 3, y: 1}),
			rotatable: false
		});
	var triTile1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$eqi),
					A2($author$project$Rules$rto, -60, $author$project$Rules$eqi)),
					A2($author$project$Rules$rto, -60, $author$project$Rules$eqi),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$eqi),
					$author$project$Rules$eqi),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 1, $author$project$Rules$eqi)),
					$author$project$Rules$eqi)
				]),
			anchor: $author$project$Rules$eqi,
			bounds: _Utils_Tuple2(
				{x: -1, y: 0},
				{x: 3, y: 1}),
			rotatable: false
		});
	var rL = 1 / (2 * $elm$core$Basics$cos(
		$elm$core$Basics$degrees(30)));
	var hP = $elm$core$Basics$sin(
		$elm$core$Basics$degrees(30)) / (2 * $elm$core$Basics$cos(
		$elm$core$Basics$degrees(30)));
	var hO = $elm$core$Basics$sin(
		$elm$core$Basics$degrees(30)) * 2.7;
	var sca = hO / ((hP + rL) + 1);
	var tS = (2.7 - (2 * $elm$core$Basics$cos(
		$elm$core$Basics$degrees(30)))) - (rL * sca);
	var tS2 = ((($elm$core$Basics$cos(
		$elm$core$Basics$degrees(30)) * 2.7) - 1) - tS) - (sca / 2);
	var penta1 = {
		angles: _List_fromArray(
			[120, 90, 120, 120, 90]),
		lengths: _List_fromArray(
			[tS, tS + 0.02, tS + 0.04, tS2, 1 - tS2]),
		origin: {x: 0, y: 0},
		rotation: 0
	};
	var pen1 = {
		centre: {x: tS / 2, y: tS / 2},
		col: $author$project$Util$Primary,
		dist: tS2 / 2,
		poly: penta1,
		scale: 1
	};
	var penta2 = {
		angles: _List_fromArray(
			[120, 120, 90, 120, 90]),
		lengths: _List_fromArray(
			[1 - tS2, tS2 + 0.02, tS, tS + 0.04, tS2]),
		origin: {x: 0, y: 0},
		rotation: 0
	};
	var pen2 = {
		centre: {x: tS / 2, y: tS / 2},
		col: $author$project$Util$Primary,
		dist: tS2 / 2,
		poly: penta2,
		scale: 1
	};
	var bigT = A2(
		$author$project$Rules$sc,
		2 * $elm$core$Basics$cos(
			$elm$core$Basics$degrees(30)),
		$author$project$Rules$eqi);
	var subRule = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					bigT.centre,
					A2($author$project$Rules$rto, 150, $author$project$Rules$ois)),
					A2(
					$author$project$Rules$tr,
					bigT.centre,
					A2($author$project$Rules$rto, 30, $author$project$Rules$ois)),
					A2(
					$author$project$Rules$tr,
					bigT.centre,
					A2($author$project$Rules$rto, -90, $author$project$Rules$ois))
				]),
			anchor: bigT,
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 1.7, y: 1}),
			subdivide: true
		});
	var bigO = A2(
		$author$project$Rules$sc,
		2.7,
		A2($author$project$Rules$rto, -30, $author$project$Rules$ois));
	var kuvi = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2(
							$author$project$Rules$pt,
							3,
							A2(
								$author$project$Rules$sc,
								sca,
								A2(
									$author$project$Rules$sc,
									rL,
									A2($author$project$Rules$rto, -90, $author$project$Rules$rho))))),
					A2(
						$author$project$Rules$sc,
						sca,
						A2(
							$author$project$Rules$sc,
							rL,
							A2($author$project$Rules$rto, -90, $author$project$Rules$rho)))),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: sca * rL},
					A2(
						$author$project$Rules$sc,
						sca,
						A2(
							$author$project$Rules$sc,
							rL,
							A2($author$project$Rules$rto, -150, $author$project$Rules$rho)))),
					A2(
					$author$project$Rules$tr,
					{x: sca / 2, y: 0},
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 1.5, bigO),
						A2(
							$author$project$Rules$sc,
							(sca * 1) / A2($author$project$Rules$pt, 1, $author$project$Rules$pri).x,
							A2(
								$author$project$Rules$rto,
								180,
								_Utils_update(
									$author$project$Rules$pri,
									{col: $author$project$Util$Primary}))))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						1,
						A2(
							$author$project$Rules$sc,
							sca,
							A2(
								$author$project$Rules$sc,
								rL,
								A2($author$project$Rules$rto, -150, $author$project$Rules$rho)))),
					A2(
						$author$project$Rules$sc,
						tS,
						A2(
							$author$project$Rules$rto,
							-90,
							_Utils_update(
								$author$project$Rules$eqi,
								{col: $author$project$Util$Secondary})))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						1,
						A2(
							$author$project$Rules$sc,
							sca,
							A2(
								$author$project$Rules$sc,
								rL,
								A2($author$project$Rules$rto, -30, $author$project$Rules$rho)))),
					A2(
						$author$project$Rules$sc,
						tS,
						A2(
							$author$project$Rules$rto,
							-30,
							_Utils_update(
								$author$project$Rules$eqi,
								{col: $author$project$Util$Secondary})))),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Rules$pt,
							2,
							A2($author$project$Rules$rto, 180, $author$project$Rules$ois)),
						A2(
							$author$project$Rules$tr,
							A2($author$project$Rules$pt, 2, bigO),
							A2(
								$author$project$Rules$rto,
								-30,
								_Utils_update(
									pen1,
									{col: $author$project$Util$Quart}))))),
					A2(
					$author$project$Rules$tr,
					{x: -1, y: 0},
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Rules$pt,
							1,
							A2($author$project$Rules$rto, 120, $author$project$Rules$ois)),
						A2(
							$author$project$Rules$tr,
							A2($author$project$Rules$pt, 1, bigO),
							A2(
								$author$project$Rules$rto,
								-60,
								_Utils_update(
									pen2,
									{col: $author$project$Util$Quart}))))),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 2, bigO),
						A2(
							$author$project$Rules$sc,
							tS2,
							A2(
								$author$project$Rules$rto,
								60,
								_Utils_update(
									$author$project$Rules$eqi,
									{col: $author$project$Util$Secondary}))))),
					A2(
					$author$project$Rules$tr,
					{x: -1, y: 0},
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 1, bigO),
						A2(
							$author$project$Rules$sc,
							tS2,
							A2(
								$author$project$Rules$rto,
								180,
								_Utils_update(
									$author$project$Rules$eqi,
									{col: $author$project$Util$Secondary}))))),
					A2(
					$author$project$Rules$tr,
					{x: -1, y: 0},
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 1, bigO),
						A2($author$project$Rules$rto, 120, $author$project$Rules$ois))),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 2, bigO),
						A2($author$project$Rules$rto, 180, $author$project$Rules$ois)))
				]),
			anchor: bigO,
			bounds: _Utils_Tuple2(
				{x: -2.5, y: -0.5},
				{x: 5, y: 2}),
			fragment: 0.5,
			subdivide: true
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[$author$project$Rules$eqi]),
			rules: _List_fromArray(
				[triTile1, triTile2, subRule, kuvi]),
			size: 170
		});
}();
var $author$project$Shapes$pentagon = {
	angles: _List_fromArray(
		[108, 108, 108, 108, 108]),
	lengths: _List_fromArray(
		[1, 1, 1, 1, 1]),
	origin: {x: 0, y: 0},
	rotation: 0
};
var $elm$core$Basics$tan = _Basics_tan;
var $author$project$Rules$pen = {
	centre: {
		x: 0.5,
		y: 0.5 * $elm$core$Basics$tan(
			$elm$core$Basics$degrees(54))
	},
	col: $author$project$Util$Primary,
	dist: 0.5 * $elm$core$Basics$tan(
		$elm$core$Basics$degrees(54)),
	poly: $author$project$Shapes$pentagon,
	scale: 1
};
var $author$project$Rules$sz = F2(
	function (size, pc) {
		var p = pc.poly;
		return _Utils_update(
			pc,
			{
				centre: A2(
					$author$project$Util$add,
					pc.poly.origin,
					A2(
						$author$project$Util$mul,
						size,
						A2($author$project$Util$sub, pc.centre, pc.poly.origin))),
				dist: pc.dist * size,
				poly: _Utils_update(
					p,
					{
						lengths: A2(
							$elm$core$List$map,
							function (l) {
								return l * size;
							},
							p.lengths)
					})
			});
	});
var $author$project$RuleBased$Fractal$regularPentagonalTess = function () {
	var up2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[$author$project$Rules$pen]),
			anchor: A2(
				$author$project$Rules$tr,
				A2($author$project$Rules$pt, 2, $author$project$Rules$pen),
				A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, $author$project$Rules$pen),
					A2(
						$author$project$Rules$rto,
						180,
						_Utils_update(
							$author$project$Rules$pen,
							{col: $author$project$Util$Secondary})))),
			bounds: _Utils_Tuple2(
				{x: 0, y: -0.5},
				{x: 2, y: 4}),
			rotatable: false
		});
	var up = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$pen),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 3, $author$project$Rules$pen),
						A2(
							$author$project$Rules$rto,
							180,
							_Utils_update(
								$author$project$Rules$pen,
								{col: $author$project$Util$Secondary}))))
				]),
			anchor: $author$project$Rules$pen,
			bounds: _Utils_Tuple2(
				{x: 0, y: -0.5},
				{x: 2, y: 4}),
			rotatable: false
		});
	var rows = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{
						x: (A2($author$project$Rules$pt, 2, $author$project$Rules$pen).x * 2) - 1,
						y: 0
					},
					$author$project$Rules$pen),
					A2(
					$author$project$Rules$tr,
					{
						x: ((-A2($author$project$Rules$pt, 2, $author$project$Rules$pen).x) * 2) + 1,
						y: 0
					},
					$author$project$Rules$pen)
				]),
			anchor: $author$project$Rules$pen,
			bounds: _Utils_Tuple2(
				{x: -2, y: 0},
				{x: 5, y: 2}),
			rotatable: false
		});
	var fractal = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$sc,
					0.5,
					A2(
						$author$project$Rules$sz,
						2,
						_Utils_update(
							$author$project$Rules$pen,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, $author$project$Rules$pen),
					A2(
						$author$project$Rules$sc,
						$elm$core$Basics$sin(
							$elm$core$Basics$degrees(36)),
						A2(
							$author$project$Rules$tr,
							A2($author$project$Rules$pt, 3, $author$project$Rules$pen),
							A2(
								$author$project$Rules$rto,
								180,
								_Utils_update(
									$author$project$Rules$pen,
									{col: $author$project$Util$Ternary}))))),
					A2(
					$author$project$Rules$tr,
					{x: 0.5, y: 0},
					A2(
						$author$project$Rules$sc,
						0.45,
						A2(
							$author$project$Rules$tr,
							{x: 0.5, y: 0},
							A2(
								$author$project$Rules$rto,
								180,
								_Utils_update(
									$author$project$Rules$pen,
									{col: $author$project$Util$Ternary})))))
				]),
			anchor: _Utils_update(
				$author$project$Rules$pen,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: -0.5, y: -0.35},
				{x: 2, y: 2.5}),
			fragment: 0.05,
			rotatable: true,
			subdivide: true
		});
	var down2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[$author$project$Rules$pen]),
			anchor: A2(
				$author$project$Rules$tr,
				A2($author$project$Rules$pt, 1, $author$project$Rules$pen),
				A2(
					$author$project$Rules$rto,
					180,
					_Utils_update(
						$author$project$Rules$pen,
						{col: $author$project$Util$Secondary}))),
			bounds: _Utils_Tuple2(
				{x: -0.5, y: -2},
				{x: 2, y: 4}),
			rotatable: false
		});
	var down = function () {
		var small = A2(
			$author$project$Rules$sc,
			((A2($author$project$Rules$pt, 2, $author$project$Rules$pen).x * 2) - 2) / ((A2($author$project$Rules$pt, 2, $author$project$Rules$pen).x * 2) - 1),
			_Utils_update(
				$author$project$Rules$pen,
				{col: $author$project$Util$Ternary}));
		return _Utils_update(
			$author$project$Rules$r,
			{
				additions: _List_fromArray(
					[
						A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 1, $author$project$Rules$pen),
						A2(
							$author$project$Rules$rto,
							180,
							_Utils_update(
								$author$project$Rules$pen,
								{col: $author$project$Util$Secondary}))),
						A2(
						$author$project$Rules$tr,
						$author$project$Util$neg(
							A2($author$project$Rules$pt, 4, small)),
						A2(
							$author$project$Rules$tr,
							{x: 1, y: 0},
							small))
					]),
				anchor: $author$project$Rules$pen,
				bounds: _Utils_Tuple2(
					{x: -0.5, y: -2},
					{x: 2, y: 4}),
				rotatable: false
			});
	}();
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(3, 3),
			open: _List_fromArray(
				[$author$project$Rules$pen]),
			rules: _List_fromArray(
				[rows, down, up, down2, up2, fractal]),
			size: 100
		});
}();
var $author$project$RuleBased$Fractal$sierpinskiTriangleTess = function () {
	var shrink = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					_Utils_update(
					$author$project$Rules$eqi,
					{col: $author$project$Util$Secondary})
				]),
			anchor: $author$project$Rules$eqi,
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 1, y: 1}),
			subdivide: true
		});
	var recursion = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						1,
						A2($author$project$Rules$rto, 60, $author$project$Rules$eqi)),
					A2(
						$author$project$Rules$rto,
						60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$rto,
					60,
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Secondary})),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					A2(
						$author$project$Rules$rto,
						60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						1,
						A2($author$project$Rules$rto, 60, $author$project$Rules$eqi)),
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: A2(
				$author$project$Rules$sc,
				2,
				A2(
					$author$project$Rules$rto,
					60,
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Secondary}))),
			bounds: _Utils_Tuple2(
				{x: 0, y: -1.7},
				{x: 2, y: 2}),
			fragment: 2,
			subdivide: true
		});
	var grow = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{
						x: -0.5,
						y: $elm$core$Basics$sqrt(3) / 4
					},
					A2(
						$author$project$Rules$rto,
						60,
						A2($author$project$Rules$sc, 2, $author$project$Rules$eqi)))
				]),
			anchor: A2($author$project$Rules$rto, 60, $author$project$Rules$eqi),
			bounds: _Utils_Tuple2(
				{x: -0.5, y: -1.4},
				{x: 2, y: 2}),
			subdivide: true
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			open: _List_fromArray(
				[
					A2(
					$author$project$Rules$rto,
					60,
					A2($author$project$Rules$sc, 1.2, $author$project$Rules$eqi))
				]),
			rules: _List_fromArray(
				[grow, shrink, recursion]),
			size: 10
		});
}();
var $author$project$RuleBased$Fractal$squareFractalTess = function () {
	var shrink = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					_Utils_update(
					$author$project$Rules$squ,
					{col: $author$project$Util$Secondary})
				]),
			anchor: $author$project$Rules$squ,
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 1, y: 1}),
			subdivide: true
		});
	var grow = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: -0.5, y: -0.5},
					A2($author$project$Rules$sc, 2, $author$project$Rules$squ))
				]),
			bounds: _Utils_Tuple2(
				{x: -0.5, y: -0.5},
				{x: 2, y: 2}),
			subdivide: true
		});
	var diag = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$sc,
					1 / 2,
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Secondary})),
					A2(
					$author$project$Rules$tr,
					{x: 0.5, y: 0.5},
					A2(
						$author$project$Rules$sc,
						1 / 2,
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					{x: 0.5, y: 0},
					A2(
						$author$project$Rules$sc,
						1 / 2,
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 0.5},
					A2(
						$author$project$Rules$sc,
						1 / 2,
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Ternary})))
				]),
			anchor: _Utils_update(
				$author$project$Rules$squ,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 1, y: 1}),
			fragment: 1,
			subdivide: true
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			open: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: -0.1, y: -0.1},
					A2($author$project$Rules$sc, 1.2, $author$project$Rules$squ))
				]),
			rules: _List_fromArray(
				[grow, shrink, diag]),
			size: 10
		});
}();
var $author$project$RuleBased$Fractal$turtleShellTess = function () {
	var turtle = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					$author$project$Rules$hex,
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$hex),
					_Utils_update(
						$author$project$Rules$hex,
						{col: $author$project$Util$Secondary})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$hex),
					_Utils_update(
						$author$project$Rules$hex,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Util$mul,
						2,
						A2($author$project$Rules$pt, 1, $author$project$Rules$hex)),
					A2(
						$author$project$Rules$rto,
						-30,
						_Utils_update(
							$author$project$Rules$rho,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Util$mul,
						2,
						A2($author$project$Rules$pt, 3, $author$project$Rules$hex)),
					A2(
						$author$project$Rules$rto,
						-150,
						_Utils_update(
							$author$project$Rules$rho,
							{col: $author$project$Util$Primary}))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Util$mul,
						2,
						A2($author$project$Rules$pt, 5, $author$project$Rules$hex)),
					A2(
						$author$project$Rules$rto,
						90,
						_Utils_update(
							$author$project$Rules$rho,
							{col: $author$project$Util$Secondary})))
				]),
			anchor: A2(
				$author$project$Rules$sc,
				2,
				_Utils_update(
					$author$project$Rules$hex,
					{col: $author$project$Util$Ternary})),
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 3.4, y: 2}),
			subdivide: true
		});
	var hexTile = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 4, $author$project$Rules$hex)),
					_Utils_update(
						$author$project$Rules$hex,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: -1},
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 1, $author$project$Rules$hex),
						_Utils_update(
							$author$project$Rules$hex,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$hex),
					_Utils_update(
						$author$project$Rules$hex,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$hex),
					_Utils_update(
						$author$project$Rules$hex,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					A2(
						$author$project$Rules$tr,
						$author$project$Util$neg(
							A2($author$project$Rules$pt, 1, $author$project$Rules$hex)),
						_Utils_update(
							$author$project$Rules$hex,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 2, $author$project$Rules$hex)),
					_Utils_update(
						$author$project$Rules$hex,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: _Utils_update(
				$author$project$Rules$hex,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: -1.6, y: -2},
				{x: 5, y: 5})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[
					_Utils_update(
					$author$project$Rules$hex,
					{col: $author$project$Util$Ternary})
				]),
			rules: _List_fromArray(
				[hexTile, turtle]),
			size: 40
		});
}();
var $author$project$RuleBased$Fractal$fractalTesselations = _List_fromArray(
	[
		_Utils_Tuple2('Floret Fan', $author$project$RuleBased$Fractal$floretFractalTess),
		_Utils_Tuple2('Square Diagonal', $author$project$RuleBased$Fractal$squareFractalTess),
		_Utils_Tuple2('Sierpinski Triangle', $author$project$RuleBased$Fractal$sierpinskiTriangleTess),
		_Utils_Tuple2('Kuvina Star', $author$project$RuleBased$Fractal$kuvinaStarTess),
		_Utils_Tuple2('Hexagonal Recursion', $author$project$RuleBased$Fractal$hexagonalRecursionTess),
		_Utils_Tuple2('Turtle Shell', $author$project$RuleBased$Fractal$turtleShellTess),
		_Utils_Tuple2('Regular Pentagonal', $author$project$RuleBased$Fractal$regularPentagonalTess),
		_Utils_Tuple2('Golden Spiral', $author$project$RuleBased$Fractal$goldenSpiralTess)
	]);
var $author$project$Rules$hexv = {
	centre: {x: 0.5, y: 0.86},
	col: $author$project$Util$Primary,
	dist: 0.86,
	poly: $author$project$Shapes$hexagon,
	scale: 1
};
var $author$project$RuleBased$Isogonal$hexaGyraTess = function () {
	var triRule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 5, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Rules$pt,
							1,
							A2($author$project$Rules$sz, 2, $author$project$Rules$eqi)),
						$author$project$Rules$hexv))
				]),
			anchor: A2(
				$author$project$Rules$sc,
				2,
				_Utils_update(
					$author$project$Rules$eqi,
					{col: $author$project$Util$Ternary})),
			bounds: _Utils_Tuple2(
				{x: -1, y: 0},
				{x: 5, y: 5})
		});
	var triRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Rules$pt,
							1,
							A2(
								$author$project$Rules$sz,
								2,
								A2($author$project$Rules$rto, 60, $author$project$Rules$eqi))),
						$author$project$Rules$hexv))
				]),
			anchor: A2(
				$author$project$Rules$rto,
				60,
				A2(
					$author$project$Rules$sc,
					2,
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Secondary}))),
			bounds: _Utils_Tuple2(
				{x: -1, y: -3},
				{x: 5, y: 5})
		});
	var hexRule = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$rto,
					60,
					A2(
						$author$project$Rules$sc,
						2,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$sc,
						2,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$rto,
						-60,
						A2(
							$author$project$Rules$sc,
							2,
							_Utils_update(
								$author$project$Rules$eqi,
								{col: $author$project$Util$Secondary})))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$rto,
						-120,
						A2(
							$author$project$Rules$sc,
							2,
							_Utils_update(
								$author$project$Rules$eqi,
								{col: $author$project$Util$Ternary})))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$rto,
						-180,
						A2(
							$author$project$Rules$sc,
							2,
							_Utils_update(
								$author$project$Rules$eqi,
								{col: $author$project$Util$Secondary})))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 5, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$rto,
						-240,
						A2(
							$author$project$Rules$sc,
							2,
							_Utils_update(
								$author$project$Rules$eqi,
								{col: $author$project$Util$Ternary}))))
				]),
			anchor: $author$project$Rules$hexv,
			bounds: _Utils_Tuple2(
				{x: -2, y: -1.5},
				{x: 5, y: 5})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(2, 1),
			open: _List_fromArray(
				[
					A2($author$project$Rules$rto, 0, $author$project$Rules$hexv)
				]),
			rules: _List_fromArray(
				[hexRule, triRule1, triRule2]),
			size: 20
		});
}();
var $author$project$RuleBased$Isogonal$hexaStarTess = function () {
	var hx = A2($author$project$Rules$sz, 2, $author$project$Rules$hexv);
	var hexRule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, hx),
					A2(
						$author$project$Rules$tr,
						{x: -1, y: 0},
						A2($author$project$Rules$sc, 2, $author$project$Rules$hexv))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, hx),
					A2(
						$author$project$Rules$rto,
						-60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Quart})))
				]),
			anchor: A2(
				$author$project$Rules$sc,
				2,
				_Utils_update(
					$author$project$Rules$hexv,
					{col: $author$project$Util$Secondary})),
			bounds: _Utils_Tuple2(
				{x: -1.5, y: 0},
				{x: 5, y: 7})
		});
	var hexRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$rto,
					60,
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, hx),
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, hx),
					A2(
						$author$project$Rules$rto,
						-60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, hx),
					A2(
						$author$project$Rules$rto,
						-120,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, hx),
					A2(
						$author$project$Rules$rto,
						-180,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 5, hx),
					A2(
						$author$project$Rules$rto,
						120,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Ternary})))
				]),
			anchor: A2($author$project$Rules$sc, 2, $author$project$Rules$hexv),
			bounds: _Utils_Tuple2(
				{x: -1.2, y: -0.5},
				{x: 5, y: 5})
		});
	var eq1 = A2(
		$author$project$Rules$rto,
		180,
		_Utils_update(
			$author$project$Rules$eqi,
			{col: $author$project$Util$Ternary}));
	var triRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, eq1),
					A2(
						$author$project$Rules$sc,
						2,
						_Utils_update(
							$author$project$Rules$hexv,
							{col: $author$project$Util$Secondary})))
				]),
			anchor: eq1,
			bounds: _Utils_Tuple2(
				{x: -2.2, y: -0.5},
				{x: 5, y: 5})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(2, 2),
			open: _List_fromArray(
				[
					A2(
					$author$project$Rules$sc,
					2,
					A2($author$project$Rules$rto, 0, $author$project$Rules$hexv))
				]),
			rules: _List_fromArray(
				[hexRule1, triRule1, hexRule2]),
			size: 15
		});
}();
var $author$project$RuleBased$Isogonal$pythagoreanTess = function () {
	var squareRule3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: -2},
					A2(
						$author$project$Rules$sc,
						3,
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					{x: -2, y: -3},
					A2($author$project$Rules$sc, 3, $author$project$Rules$squ)),
					A2(
					$author$project$Rules$tr,
					{x: -3, y: 0},
					A2(
						$author$project$Rules$sc,
						3,
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					A2($author$project$Rules$sc, 3, $author$project$Rules$squ))
				]),
			anchor: A3(
				$author$project$Rules$rt,
				{x: 0.5, y: 0.5},
				90,
				_Utils_update(
					$author$project$Rules$squ,
					{col: $author$project$Util$Ternary})),
			bounds: _Utils_Tuple2(
				{x: -3, y: -3},
				{x: 7, y: 7}),
			rotatable: false
		});
	var squareRule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: -2},
					A2($author$project$Rules$sc, 3, $author$project$Rules$squ)),
					A2(
					$author$project$Rules$tr,
					{x: -2, y: -3},
					A2(
						$author$project$Rules$sc,
						3,
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					{x: -3, y: 0},
					A2($author$project$Rules$sc, 3, $author$project$Rules$squ)),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					A2(
						$author$project$Rules$sc,
						3,
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Secondary})))
				]),
			anchor: _Utils_update(
				$author$project$Rules$squ,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: -3, y: -3},
				{x: 7, y: 7}),
			rotatable: false
		});
	var squareRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 3, y: 0},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Ternary})),
					A3(
					$author$project$Rules$rt,
					{x: 2.5, y: 3.5},
					90,
					A2(
						$author$project$Rules$tr,
						{x: 2, y: 3},
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					{x: -1, y: 2},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Ternary})),
					A3(
					$author$project$Rules$rt,
					{x: 0.5, y: -0.5},
					90,
					A2(
						$author$project$Rules$tr,
						{x: 0, y: -1},
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Ternary})))
				]),
			anchor: A2($author$project$Rules$sc, 3, $author$project$Rules$squ),
			bounds: _Utils_Tuple2(
				{x: -1, y: -1},
				{x: 5, y: 5}),
			rotatable: false
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[
					A2($author$project$Rules$sc, 3, $author$project$Rules$squ)
				]),
			rules: _List_fromArray(
				[squareRule2, squareRule1, squareRule3]),
			size: 10
		});
}();
var $author$project$RuleBased$Isogonal$squareRowsTess = function () {
	var squareRule4 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 0.5, y: 1},
					$author$project$Rules$squ)
				]),
			anchor: _Utils_update(
				$author$project$Rules$squ,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 2, y: 3}),
			rotatable: false
		});
	var squareRule3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: -0.5, y: 1},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: $author$project$Rules$squ,
			bounds: _Utils_Tuple2(
				{x: -0.5, y: 0},
				{x: 2, y: 3}),
			rotatable: false
		});
	var squareRule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$sz,
					1 / 2,
					A2(
						$author$project$Rules$sc,
						2,
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Secondary})),
					A2(
					$author$project$Rules$tr,
					{x: 2, y: 0},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: _Utils_update(
				$author$project$Rules$squ,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 3, y: 1}),
			rotatable: false,
			subdivide: true
		});
	var squareRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$sz,
					1 / 2,
					A2($author$project$Rules$sc, 2, $author$project$Rules$squ)),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Quart})),
					A2(
					$author$project$Rules$tr,
					{x: 2, y: 0},
					$author$project$Rules$squ)
				]),
			anchor: $author$project$Rules$squ,
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 3, y: 1}),
			rotatable: false,
			subdivide: true
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(0, 1),
			open: _List_fromArray(
				[$author$project$Rules$squ]),
			rules: _List_fromArray(
				[squareRule1, squareRule2, squareRule3, squareRule4]),
			start: {x: 0, y: 0}
		});
}();
var $author$project$RuleBased$Isogonal$triangularRowsTess = function () {
	var rightRule = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$sz,
					1 / 2,
					A2(
						$author$project$Rules$sc,
						2,
						A2(
							$author$project$Rules$rto,
							-60,
							_Utils_update(
								$author$project$Rules$eqi,
								{col: $author$project$Util$Secondary})))),
					A2(
					$author$project$Rules$sz,
					1 / 2,
					A2($author$project$Rules$sc, 2, $author$project$Rules$eqi)),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					A2(
						$author$project$Rules$sz,
						1 / 4,
						A2(
							$author$project$Rules$sc,
							4,
							A2(
								$author$project$Rules$rto,
								-60,
								_Utils_update(
									$author$project$Rules$eqi,
									{col: $author$project$Util$Secondary})))))
				]),
			anchor: A2(
				$author$project$Rules$sz,
				1 / 4,
				A2(
					$author$project$Rules$sc,
					4,
					A2(
						$author$project$Rules$rto,
						-60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary})))),
			bounds: _Utils_Tuple2(
				{x: -0.5, y: 0},
				{x: 2, y: 1}),
			subdivide: true
		});
	var downRule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					$author$project$Rules$eqi,
					A2(
					$author$project$Rules$tr,
					{x: -0.5, y: 0},
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 2, $author$project$Rules$eqi),
						A2(
							$author$project$Rules$sz,
							1 / 2,
							A2($author$project$Rules$sc, 2, $author$project$Rules$eqi))))
				]),
			anchor: A2(
				$author$project$Rules$sz,
				1 / 2,
				A2($author$project$Rules$sc, 2, $author$project$Rules$eqi)),
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 1, y: 2}),
			subdivide: true
		});
	var downRule = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: -0.5, y: 0},
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 2, $author$project$Rules$eqi),
						A2(
							$author$project$Rules$sz,
							1 / 2,
							A2(
								$author$project$Rules$sc,
								2,
								A2(
									$author$project$Rules$rto,
									-60,
									_Utils_update(
										$author$project$Rules$eqi,
										{col: $author$project$Util$Secondary})))))),
					A2(
					$author$project$Rules$rto,
					-60,
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Secondary}))
				]),
			anchor: A2(
				$author$project$Rules$sz,
				1 / 2,
				A2(
					$author$project$Rules$sc,
					2,
					A2(
						$author$project$Rules$rto,
						-60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary})))),
			bounds: _Utils_Tuple2(
				{x: -0.5, y: 0},
				{x: 1, y: 2}),
			subdivide: true
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(0, 1),
			open: _List_fromArray(
				[
					A2(
					$author$project$Rules$sz,
					1 / 4,
					A2(
						$author$project$Rules$sc,
						4,
						A2(
							$author$project$Rules$rto,
							-60,
							_Utils_update(
								$author$project$Rules$eqi,
								{col: $author$project$Util$Secondary}))))
				]),
			rules: _List_fromArray(
				[downRule, rightRule, downRule2]),
			start: {x: 0, y: 0}
		});
}();
var $author$project$RuleBased$Isogonal$trithagoreanTess = function () {
	var triRule3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2($author$project$Rules$sc, 3, $author$project$Rules$eqi),
					A2(
					$author$project$Rules$tr,
					{x: -3, y: 0},
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Util$mul,
							2,
							A2(
								$author$project$Polygon$getPoint,
								1,
								A2($author$project$Polygon$setRotation, 60, $author$project$Shapes$equilateral))),
						A2($author$project$Rules$sc, 3, $author$project$Rules$eqi))),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Polygon$getPoint, 2, $author$project$Shapes$equilateral)),
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Util$mul,
							2,
							A2(
								$author$project$Polygon$getPoint,
								1,
								A2($author$project$Polygon$setRotation, 60, $author$project$Shapes$equilateral))),
						A2($author$project$Rules$sc, 3, $author$project$Rules$eqi)))
				]),
			anchor: A2(
				$author$project$Rules$rto,
				60,
				A2(
					$author$project$Rules$sc,
					2,
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Secondary}))),
			bounds: _Utils_Tuple2(
				{x: -1.7, y: -2.5},
				{x: 5, y: 5}),
			rotatable: false
		});
	var triRule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: -2, y: 0},
					A2(
						$author$project$Rules$rto,
						60,
						A2(
							$author$project$Rules$sc,
							2,
							_Utils_update(
								$author$project$Rules$eqi,
								{col: $author$project$Util$Secondary})))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Polygon$getPoint,
						1,
						A2($author$project$Polygon$setRotation, 60, $author$project$Shapes$equilateral)),
					A2(
						$author$project$Rules$rto,
						60,
						A2(
							$author$project$Rules$sc,
							2,
							_Utils_update(
								$author$project$Rules$eqi,
								{col: $author$project$Util$Secondary})))),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2(
							$author$project$Util$mul,
							2,
							A2(
								$author$project$Polygon$getPoint,
								1,
								A2($author$project$Polygon$setRotation, 60, $author$project$Shapes$equilateral)))),
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Polygon$getPoint,
							2,
							A2($author$project$Polygon$setRotation, 60, $author$project$Shapes$equilateral)),
						A2(
							$author$project$Rules$rto,
							60,
							A2(
								$author$project$Rules$sc,
								2,
								_Utils_update(
									$author$project$Rules$eqi,
									{col: $author$project$Util$Secondary})))))
				]),
			anchor: A2(
				$author$project$Rules$rto,
				60,
				_Utils_update(
					$author$project$Rules$eqi,
					{col: $author$project$Util$Ternary})),
			bounds: _Utils_Tuple2(
				{x: -1.7, y: -2.3},
				{x: 4, y: 4}),
			rotatable: false
		});
	var triRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 2, y: 0},
					A2(
						$author$project$Rules$rto,
						60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Util$mul,
						3,
						A2($author$project$Polygon$getPoint, 2, $author$project$Shapes$equilateral)),
					A2(
						$author$project$Rules$rto,
						60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2(
							$author$project$Polygon$getPoint,
							1,
							A2($author$project$Polygon$setRotation, 60, $author$project$Shapes$equilateral))),
					A2(
						$author$project$Rules$rto,
						60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Ternary})))
				]),
			anchor: A2($author$project$Rules$sc, 3, $author$project$Rules$eqi),
			bounds: _Utils_Tuple2(
				{x: -0.3, y: -1.2},
				{x: 4, y: 4}),
			rotatable: false
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(2, 1),
			open: _List_fromArray(
				[
					A2($author$project$Rules$sc, 3, $author$project$Rules$eqi)
				]),
			rules: _List_fromArray(
				[triRule1, triRule2, triRule3]),
			size: 15
		});
}();
var $author$project$RuleBased$Isogonal$isogonalTesselations = _List_fromArray(
	[
		_Utils_Tuple2('Square Rows', $author$project$RuleBased$Isogonal$squareRowsTess),
		_Utils_Tuple2('Triangular Rows', $author$project$RuleBased$Isogonal$triangularRowsTess),
		_Utils_Tuple2('Pythagorean', $author$project$RuleBased$Isogonal$pythagoreanTess),
		_Utils_Tuple2('Trithagorean', $author$project$RuleBased$Isogonal$trithagoreanTess),
		_Utils_Tuple2('Hexa Star', $author$project$RuleBased$Isogonal$hexaStarTess),
		_Utils_Tuple2('Hexa Gyra', $author$project$RuleBased$Isogonal$hexaGyraTess)
	]);
var $author$project$Shapes$cairo = {
	angles: _List_fromArray(
		[120, 90, 120, 90, 120]),
	lengths: _List_fromArray(
		[
			($elm$core$Basics$sqrt(2) * 2) * $elm$core$Basics$cos(
			$elm$core$Basics$degrees(75)),
			1,
			1,
			1,
			1
		]),
	origin: {x: 0, y: 0},
	rotation: 0
};
var $author$project$Rules$car = {
	centre: {
		x: $elm$core$Basics$sqrt(2) * $elm$core$Basics$cos(
			$elm$core$Basics$degrees(75)),
		y: ($elm$core$Basics$cos(
			$elm$core$Basics$degrees(30)) + $elm$core$Basics$sin(
			$elm$core$Basics$degrees(30))) / 2
	},
	col: $author$project$Util$Primary,
	dist: 0.5,
	poly: $author$project$Shapes$cairo,
	scale: 1
};
var $author$project$RuleBased$Laves$cairoPentagonalTess = function () {
	var upR = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						3,
						A2($author$project$Rules$rto, 180, $author$project$Rules$car)),
					A2($author$project$Rules$rto, 90, $author$project$Rules$car))
				]),
			anchor: A2(
				$author$project$Rules$rto,
				180,
				_Utils_update(
					$author$project$Rules$car,
					{col: $author$project$Util$Ternary})),
			bounds: _Utils_Tuple2(
				{x: -1, y: -2.5},
				{x: 2, y: 2.5})
		});
	var rightR = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						1,
						A2($author$project$Rules$rto, 90, $author$project$Rules$car)),
					A2($author$project$Rules$rto, 270, $author$project$Rules$car))
				]),
			anchor: A2(
				$author$project$Rules$rto,
				90,
				_Utils_update(
					$author$project$Rules$car,
					{col: $author$project$Util$Secondary})),
			bounds: _Utils_Tuple2(
				{x: -1.25, y: -0.8},
				{x: 2.5, y: 1})
		});
	var rhomb2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						3,
						A2($author$project$Rules$rto, 90, $author$project$Rules$car)),
					_Utils_update(
						$author$project$Rules$car,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$car),
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Rules$pt,
							3,
							A2($author$project$Rules$rto, 90, $author$project$Rules$car)),
						A2(
							$author$project$Rules$rto,
							180,
							_Utils_update(
								$author$project$Rules$car,
								{col: $author$project$Util$Quart})))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Util$sub,
						A2($author$project$Rules$pt, 2, $author$project$Rules$car),
						A2($author$project$Rules$pt, 4, $author$project$Rules$car)),
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Rules$pt,
							4,
							A2($author$project$Rules$rto, 90, $author$project$Rules$car)),
						A2(
							$author$project$Rules$tr,
							A2(
								$author$project$Rules$pt,
								2,
								A2($author$project$Rules$rto, 90, $author$project$Rules$car)),
							A2($author$project$Rules$rto, -90, $author$project$Rules$car))))
				]),
			anchor: A2(
				$author$project$Rules$rto,
				90,
				_Utils_update(
					$author$project$Rules$car,
					{col: $author$project$Util$Secondary})),
			bounds: _Utils_Tuple2(
				{x: 0, y: -1.8},
				{x: 3.5, y: 3})
		});
	var rhomb1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						3,
						A2($author$project$Rules$rto, 90, $author$project$Rules$car)),
					_Utils_update(
						$author$project$Rules$car,
						{col: $author$project$Util$Quart})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$car),
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Rules$pt,
							3,
							A2($author$project$Rules$rto, 90, $author$project$Rules$car)),
						A2(
							$author$project$Rules$rto,
							180,
							_Utils_update(
								$author$project$Rules$car,
								{col: $author$project$Util$Ternary})))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Util$sub,
						A2($author$project$Rules$pt, 2, $author$project$Rules$car),
						A2($author$project$Rules$pt, 4, $author$project$Rules$car)),
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Rules$pt,
							4,
							A2($author$project$Rules$rto, 90, $author$project$Rules$car)),
						A2(
							$author$project$Rules$tr,
							A2(
								$author$project$Rules$pt,
								2,
								A2($author$project$Rules$rto, 90, $author$project$Rules$car)),
							A2(
								$author$project$Rules$rto,
								-90,
								_Utils_update(
									$author$project$Rules$car,
									{col: $author$project$Util$Secondary})))))
				]),
			anchor: A2($author$project$Rules$rto, 90, $author$project$Rules$car),
			bounds: _Utils_Tuple2(
				{x: 0, y: -1.8},
				{x: 3.5, y: 3})
		});
	var leftR = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						1,
						A2($author$project$Rules$rto, 90, $author$project$Rules$car)),
					A2(
						$author$project$Rules$rto,
						270,
						_Utils_update(
							$author$project$Rules$car,
							{col: $author$project$Util$Secondary})))
				]),
			anchor: A2($author$project$Rules$rto, 90, $author$project$Rules$car),
			bounds: _Utils_Tuple2(
				{x: -1.25, y: -0.8},
				{x: 2.5, y: 1})
		});
	var downR = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						3,
						A2($author$project$Rules$rto, 180, $author$project$Rules$car)),
					A2(
						$author$project$Rules$rto,
						90,
						_Utils_update(
							$author$project$Rules$car,
							{col: $author$project$Util$Secondary})))
				]),
			anchor: A2(
				$author$project$Rules$rto,
				180,
				_Utils_update(
					$author$project$Rules$car,
					{col: $author$project$Util$Quart})),
			bounds: _Utils_Tuple2(
				{x: -1, y: -2.5},
				{x: 2, y: 2.5})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: -1, y: 0},
					A2($author$project$Rules$rto, 90, $author$project$Rules$car))
				]),
			rules: _List_fromArray(
				[rhomb1, rhomb2, leftR, rightR, upR, downR]),
			size: 20
		});
}();
var $author$project$Shapes$kite = {
	angles: _List_fromArray(
		[90, 120, 90, 60]),
	lengths: _List_fromArray(
		[
			$elm$core$Basics$cos(
			$elm$core$Basics$degrees(30)),
			$elm$core$Basics$cos(
			$elm$core$Basics$degrees(60)),
			$elm$core$Basics$cos(
			$elm$core$Basics$degrees(60)),
			$elm$core$Basics$cos(
			$elm$core$Basics$degrees(30))
		]),
	origin: {x: 0, y: 0},
	rotation: 0
};
var $author$project$Rules$kit = function () {
	var c = A2(
		$author$project$Util$add,
		A2(
			$author$project$Util$mul,
			0.5,
			A2(
				$author$project$Util$sub,
				A2($author$project$Polygon$getPoint, 3, $author$project$Shapes$kite),
				A2($author$project$Polygon$getPoint, 1, $author$project$Shapes$kite))),
		A2($author$project$Polygon$getPoint, 1, $author$project$Shapes$kite));
	return {centre: c, col: $author$project$Util$Primary, dist: 0.21, poly: $author$project$Shapes$kite, scale: 1};
}();
var $author$project$RuleBased$Laves$deltodailTriHexagonalTess = function () {
	var triTile2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: -1, y: 0},
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 2, $author$project$Rules$eqi),
						$author$project$Rules$eqi)),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					A2(
						$author$project$Rules$tr,
						$author$project$Util$neg(
							A2($author$project$Rules$pt, 2, $author$project$Rules$eqi)),
						$author$project$Rules$eqi))
				]),
			anchor: $author$project$Rules$eqi,
			bounds: _Utils_Tuple2(
				{x: -1, y: 0},
				{x: 3, y: 1}),
			rotatable: false
		});
	var triTile1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$eqi),
					A2(
						$author$project$Rules$rto,
						-60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$rto,
					-60,
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Secondary})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$eqi),
					$author$project$Rules$eqi),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 1, $author$project$Rules$eqi)),
					$author$project$Rules$eqi)
				]),
			anchor: $author$project$Rules$eqi,
			bounds: _Utils_Tuple2(
				{x: -1, y: 0},
				{x: 3, y: 1}),
			rotatable: false
		});
	var bigT = A2(
		$author$project$Rules$sc,
		2 * $elm$core$Basics$cos(
			$elm$core$Basics$degrees(30)),
		$author$project$Rules$eqi);
	var subRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					_Utils_update(
					$author$project$Rules$kit,
					{col: $author$project$Util$Secondary}),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, bigT),
					A2(
						$author$project$Rules$rto,
						-120,
						_Utils_update(
							$author$project$Rules$kit,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, bigT),
					A2($author$project$Rules$rto, 120, $author$project$Rules$kit))
				]),
			anchor: bigT,
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 1.7, y: 1}),
			rotatable: false,
			subdivide: true
		});
	var subRule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2($author$project$Rules$rto, -60, $author$project$Rules$kit),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						1,
						A2($author$project$Rules$rto, -60, bigT)),
					A2(
						$author$project$Rules$rto,
						-180,
						_Utils_update(
							$author$project$Rules$kit,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						2,
						A2($author$project$Rules$rto, -60, bigT)),
					A2(
						$author$project$Rules$rto,
						60,
						_Utils_update(
							$author$project$Rules$kit,
							{col: $author$project$Util$Ternary})))
				]),
			anchor: A2(
				$author$project$Rules$rto,
				-60,
				_Utils_update(
					bigT,
					{col: $author$project$Util$Secondary})),
			bounds: _Utils_Tuple2(
				{
					x: -$elm$core$Basics$cos(
						$elm$core$Basics$degrees(30)),
					y: 0
				},
				{x: 1.7, y: 1}),
			rotatable: false,
			subdivide: true
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[$author$project$Rules$eqi]),
			rules: _List_fromArray(
				[triTile1, triTile2, subRule1, subRule2]),
			size: 60
		});
}();
var $author$project$Shapes$left = {
	angles: _List_fromArray(
		[60, 90, 30]),
	lengths: _List_fromArray(
		[
			1,
			$elm$core$Basics$cos(
			$elm$core$Basics$degrees(60)),
			$elm$core$Basics$cos(
			$elm$core$Basics$degrees(30))
		]),
	origin: {x: 0, y: 0},
	rotation: 0
};
var $author$project$Rules$lft = function () {
	var c = A2(
		$author$project$Util$mul,
		2 / 3,
		A2(
			$author$project$Util$add,
			A2($author$project$Polygon$getPoint, 1, $author$project$Shapes$left),
			A2(
				$author$project$Util$mul,
				0.5,
				A2(
					$author$project$Util$sub,
					A2($author$project$Polygon$getPoint, 2, $author$project$Shapes$left),
					A2($author$project$Polygon$getPoint, 1, $author$project$Shapes$left)))));
	return {centre: c, col: $author$project$Util$Primary, dist: 0.12, poly: $author$project$Shapes$left, scale: 1};
}();
var $author$project$RuleBased$Laves$disdyakisRhombileTess = function () {
	var subRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2($author$project$Rules$rto, -30, $author$project$Rules$rgt),
					A2(
					$author$project$Rules$tr,
					$author$project$Rules$hex.centre,
					A2(
						$author$project$Rules$rto,
						150,
						_Utils_update(
							$author$project$Rules$lft,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$hex),
					A2(
						$author$project$Rules$rto,
						-90,
						_Utils_update(
							$author$project$Rules$rgt,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					$author$project$Rules$hex.centre,
					A2($author$project$Rules$rto, 90, $author$project$Rules$lft)),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$hex),
					A2(
						$author$project$Rules$rto,
						-150,
						_Utils_update(
							$author$project$Rules$rgt,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					$author$project$Rules$hex.centre,
					A2(
						$author$project$Rules$rto,
						30,
						_Utils_update(
							$author$project$Rules$lft,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, $author$project$Rules$hex),
					A2($author$project$Rules$rto, 150, $author$project$Rules$rgt)),
					A2(
					$author$project$Rules$tr,
					$author$project$Rules$hex.centre,
					A2(
						$author$project$Rules$rto,
						-30,
						_Utils_update(
							$author$project$Rules$lft,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$hex),
					A2(
						$author$project$Rules$rto,
						90,
						_Utils_update(
							$author$project$Rules$rgt,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					$author$project$Rules$hex.centre,
					A2($author$project$Rules$rto, -90, $author$project$Rules$lft)),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 5, $author$project$Rules$hex),
					A2(
						$author$project$Rules$rto,
						30,
						_Utils_update(
							$author$project$Rules$rgt,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					$author$project$Rules$hex.centre,
					A2(
						$author$project$Rules$rto,
						-150,
						_Utils_update(
							$author$project$Rules$lft,
							{col: $author$project$Util$Ternary})))
				]),
			anchor: $author$project$Rules$hex,
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 1.7, y: 1}),
			rotatable: false,
			subdivide: true
		});
	var hexTile = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 4, $author$project$Rules$hex)),
					$author$project$Rules$hex),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: -1},
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 1, $author$project$Rules$hex),
						$author$project$Rules$hex)),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$hex),
					$author$project$Rules$hex),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$hex),
					$author$project$Rules$hex),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					A2(
						$author$project$Rules$tr,
						$author$project$Util$neg(
							A2($author$project$Rules$pt, 1, $author$project$Rules$hex)),
						$author$project$Rules$hex)),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 2, $author$project$Rules$hex)),
					$author$project$Rules$hex)
				]),
			anchor: $author$project$Rules$hex,
			bounds: _Utils_Tuple2(
				{x: -1.6, y: -2},
				{x: 5, y: 5})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[$author$project$Rules$hex]),
			rules: _List_fromArray(
				[hexTile, subRule1]),
			size: 40
		});
}();
var $author$project$RuleBased$Laves$floretPentagonalTess = function () {
	var petal3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$rto,
					-60,
					_Utils_update(
						$author$project$Rules$flr,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: _Utils_update(
				$author$project$Rules$flr,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: -0.75, y: 0},
				{x: 3, y: 2.5})
		});
	var petal2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$rto,
					-60,
					_Utils_update(
						$author$project$Rules$flr,
						{col: $author$project$Util$Secondary}))
				]),
			anchor: _Utils_update(
				$author$project$Rules$flr,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: -0.75, y: 0},
				{x: 3, y: 2.5})
		});
	var petal1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2($author$project$Rules$rto, -60, $author$project$Rules$flr)
				]),
			anchor: $author$project$Rules$flr,
			bounds: _Utils_Tuple2(
				{x: -0.75, y: 0},
				{x: 3, y: 2.5})
		});
	var next3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					_Utils_update(
					$author$project$Rules$flr,
					{col: $author$project$Util$Ternary}),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$flr),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 2, $author$project$Rules$flr),
						A2(
							$author$project$Rules$rto,
							-120,
							_Utils_update(
								$author$project$Rules$flr,
								{col: $author$project$Util$Secondary}))))
				]),
			anchor: A2(
				$author$project$Rules$tr,
				$author$project$Util$neg(
					A2(
						$author$project$Rules$pt,
						2,
						A2($author$project$Rules$rto, 120, $author$project$Rules$flr))),
				A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$flr),
					A2($author$project$Rules$rto, 120, $author$project$Rules$flr))),
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 4.5, y: 4.5}),
			rotatable: false
		});
	var next2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2(
							$author$project$Rules$pt,
							2,
							A2($author$project$Rules$rto, 120, $author$project$Rules$flr))),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 4, $author$project$Rules$flr),
						A2(
							$author$project$Rules$rto,
							120,
							_Utils_update(
								$author$project$Rules$flr,
								{col: $author$project$Util$Ternary})))),
					_Utils_update(
					$author$project$Rules$flr,
					{col: $author$project$Util$Secondary})
				]),
			anchor: A2(
				$author$project$Rules$tr,
				A2($author$project$Rules$pt, 1, $author$project$Rules$flr),
				A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$flr),
					A2($author$project$Rules$rto, -120, $author$project$Rules$flr))),
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 4.5, y: 4.5}),
			rotatable: false
		});
	var next1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$flr),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 2, $author$project$Rules$flr),
						A2(
							$author$project$Rules$rto,
							-120,
							_Utils_update(
								$author$project$Rules$flr,
								{col: $author$project$Util$Ternary})))),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2(
							$author$project$Rules$pt,
							2,
							A2($author$project$Rules$rto, 120, $author$project$Rules$flr))),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 4, $author$project$Rules$flr),
						A2(
							$author$project$Rules$rto,
							120,
							_Utils_update(
								$author$project$Rules$flr,
								{col: $author$project$Util$Secondary}))))
				]),
			anchor: $author$project$Rules$flr,
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 4.5, y: 4.5}),
			rotatable: false
		});
	var add3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$rto,
					-120,
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 2, $author$project$Rules$flr),
						A2(
							$author$project$Rules$tr,
							A2($author$project$Rules$pt, 1, $author$project$Rules$flr),
							A2($author$project$Rules$rto, 180, $author$project$Rules$flr))))
				]),
			anchor: A2(
				$author$project$Rules$rto,
				-120,
				_Utils_update(
					$author$project$Rules$flr,
					{col: $author$project$Util$Secondary})),
			bounds: _Utils_Tuple2(
				{x: -3.5, y: 0},
				{x: 3.5, y: 3.5}),
			rotatable: false
		});
	var add2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$rto,
					120,
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 2, $author$project$Rules$flr),
						A2(
							$author$project$Rules$tr,
							A2($author$project$Rules$pt, 1, $author$project$Rules$flr),
							A2($author$project$Rules$rto, 180, $author$project$Rules$flr))))
				]),
			anchor: A2(
				$author$project$Rules$rto,
				120,
				_Utils_update(
					$author$project$Rules$flr,
					{col: $author$project$Util$Secondary})),
			bounds: _Utils_Tuple2(
				{x: -2.2, y: -4.3},
				{x: 3, y: 4.5}),
			rotatable: false
		});
	var add1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$flr),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 1, $author$project$Rules$flr),
						A2($author$project$Rules$rto, 180, $author$project$Rules$flr)))
				]),
			anchor: _Utils_update(
				$author$project$Rules$flr,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: 0, y: -1},
				{x: 4.5, y: 3}),
			rotatable: false
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(3, 4),
			open: _List_fromArray(
				[
					$author$project$Rules$flr,
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$flr),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 2, $author$project$Rules$flr),
						A2(
							$author$project$Rules$rto,
							-120,
							_Utils_update(
								$author$project$Rules$flr,
								{col: $author$project$Util$Ternary})))),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2(
							$author$project$Rules$pt,
							2,
							A2($author$project$Rules$rto, 120, $author$project$Rules$flr))),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 4, $author$project$Rules$flr),
						A2(
							$author$project$Rules$rto,
							120,
							_Utils_update(
								$author$project$Rules$flr,
								{col: $author$project$Util$Secondary}))))
				]),
			rules: _List_fromArray(
				[petal1, next1, petal2, next2, petal3, next3, add1, add2, add3]),
			size: 15
		});
}();
var $author$project$RuleBased$Laves$prismaticPentagonalTess = function () {
	var up2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$pri),
					A2($author$project$Rules$rto, 180, $author$project$Rules$pri))
				]),
			anchor: _Utils_update(
				$author$project$Rules$pri,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: 0, y: -1.5},
				{x: 1, y: 3})
		});
	var up1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$pri),
					A2(
						$author$project$Rules$rto,
						180,
						_Utils_update(
							$author$project$Rules$pri,
							{col: $author$project$Util$Secondary})))
				]),
			anchor: $author$project$Rules$pri,
			bounds: _Utils_Tuple2(
				{x: 0, y: -1.5},
				{x: 1, y: 3})
		});
	var prism3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 1, $author$project$Rules$pri)),
					_Utils_update(
						$author$project$Rules$pri,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$pri),
					_Utils_update(
						$author$project$Rules$pri,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: _Utils_update(
				$author$project$Rules$pri,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: -1.5, y: 0},
				{x: 4, y: 1.5})
		});
	var prism2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 1, $author$project$Rules$pri)),
					$author$project$Rules$pri),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$pri),
					$author$project$Rules$pri)
				]),
			anchor: _Utils_update(
				$author$project$Rules$pri,
				{col: $author$project$Util$Quart}),
			bounds: _Utils_Tuple2(
				{x: -1.5, y: 0},
				{x: 4, y: 1.5})
		});
	var prism1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 1, $author$project$Rules$pri)),
					_Utils_update(
						$author$project$Rules$pri,
						{col: $author$project$Util$Quart})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$pri),
					_Utils_update(
						$author$project$Rules$pri,
						{col: $author$project$Util$Quart}))
				]),
			anchor: $author$project$Rules$pri,
			bounds: _Utils_Tuple2(
				{x: -1.5, y: 0},
				{x: 4, y: 1.5})
		});
	var down2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$pri),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 3, $author$project$Rules$pri),
						A2($author$project$Rules$rto, 180, $author$project$Rules$pri)))
				]),
			anchor: _Utils_update(
				$author$project$Rules$pri,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: -0.3, y: -0.3},
				{x: 2, y: 3})
		});
	var down1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$pri),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 3, $author$project$Rules$pri),
						A2(
							$author$project$Rules$rto,
							180,
							_Utils_update(
								$author$project$Rules$pri,
								{col: $author$project$Util$Secondary}))))
				]),
			anchor: $author$project$Rules$pri,
			bounds: _Utils_Tuple2(
				{x: -0.3, y: -0.3},
				{x: 2, y: 3})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[$author$project$Rules$pri]),
			rules: _List_fromArray(
				[prism1, prism2, prism3, up1, down1, up2, down2]),
			size: 25
		});
}();
var $author$project$RuleBased$Laves$rhombileStarTess = function () {
	var hexTile = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 4, $author$project$Rules$hex)),
					$author$project$Rules$hex),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: -1},
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 1, $author$project$Rules$hex),
						$author$project$Rules$hex)),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$hex),
					$author$project$Rules$hex),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$hex),
					$author$project$Rules$hex),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					A2(
						$author$project$Rules$tr,
						$author$project$Util$neg(
							A2($author$project$Rules$pt, 1, $author$project$Rules$hex)),
						$author$project$Rules$hex)),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 2, $author$project$Rules$hex)),
					$author$project$Rules$hex)
				]),
			anchor: $author$project$Rules$hex,
			bounds: _Utils_Tuple2(
				{x: -1.6, y: -2},
				{x: 5, y: 5})
		});
	var hexB = A2($author$project$Rules$sc, 2, $author$project$Rules$hex);
	var subRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$rto,
					30,
					_Utils_update(
						$author$project$Rules$rho,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, hexB),
					A2(
						$author$project$Rules$rto,
						-30,
						_Utils_update(
							$author$project$Rules$rho,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, hexB),
					A2(
						$author$project$Rules$rto,
						-90,
						_Utils_update(
							$author$project$Rules$rho,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, hexB),
					A2(
						$author$project$Rules$rto,
						-150,
						_Utils_update(
							$author$project$Rules$rho,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, hexB),
					A2(
						$author$project$Rules$rto,
						150,
						_Utils_update(
							$author$project$Rules$rho,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 5, hexB),
					A2(
						$author$project$Rules$rto,
						90,
						_Utils_update(
							$author$project$Rules$rho,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						2,
						A2($author$project$Rules$rto, 30, $author$project$Rules$rho)),
					A2($author$project$Rules$rto, 90, $author$project$Rules$rho)),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						2,
						A2($author$project$Rules$rto, -30, $author$project$Rules$rho)),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 1, hexB),
						A2(
							$author$project$Rules$rto,
							30,
							_Utils_update(
								$author$project$Rules$rho,
								{col: $author$project$Util$Secondary})))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						2,
						A2($author$project$Rules$rto, -90, $author$project$Rules$rho)),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 2, hexB),
						A2($author$project$Rules$rto, -30, $author$project$Rules$rho))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						2,
						A2($author$project$Rules$rto, -150, $author$project$Rules$rho)),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 3, hexB),
						A2(
							$author$project$Rules$rto,
							-90,
							_Utils_update(
								$author$project$Rules$rho,
								{col: $author$project$Util$Secondary})))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						2,
						A2($author$project$Rules$rto, 150, $author$project$Rules$rho)),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 4, hexB),
						A2($author$project$Rules$rto, -150, $author$project$Rules$rho))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						2,
						A2($author$project$Rules$rto, 90, $author$project$Rules$rho)),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 5, hexB),
						A2(
							$author$project$Rules$rto,
							150,
							_Utils_update(
								$author$project$Rules$rho,
								{col: $author$project$Util$Secondary}))))
				]),
			anchor: hexB,
			bounds: _Utils_Tuple2(
				{x: 0, y: -0.7},
				{x: 3.5, y: 3.5}),
			rotatable: false,
			subdivide: true
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[$author$project$Rules$hex]),
			rules: _List_fromArray(
				[hexTile, subRule1]),
			size: 55
		});
}();
var $author$project$RuleBased$Laves$rhombileTess = function () {
	var subRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 5, $author$project$Rules$hex),
					A2($author$project$Rules$rto, 90, $author$project$Rules$rho)),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$hex),
					A2(
						$author$project$Rules$rto,
						-30,
						_Utils_update(
							$author$project$Rules$rho,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, $author$project$Rules$hex),
					A2(
						$author$project$Rules$rto,
						210,
						_Utils_update(
							$author$project$Rules$rho,
							{col: $author$project$Util$Secondary})))
				]),
			anchor: $author$project$Rules$hex,
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 1.7, y: 1}),
			rotatable: false,
			subdivide: true
		});
	var hexTile = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 4, $author$project$Rules$hex)),
					$author$project$Rules$hex),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: -1},
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 1, $author$project$Rules$hex),
						$author$project$Rules$hex)),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$hex),
					$author$project$Rules$hex),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$hex),
					$author$project$Rules$hex),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					A2(
						$author$project$Rules$tr,
						$author$project$Util$neg(
							A2($author$project$Rules$pt, 1, $author$project$Rules$hex)),
						$author$project$Rules$hex)),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 2, $author$project$Rules$hex)),
					$author$project$Rules$hex)
				]),
			anchor: $author$project$Rules$hex,
			bounds: _Utils_Tuple2(
				{x: -1.6, y: -2},
				{x: 5, y: 5})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[$author$project$Rules$hex]),
			rules: _List_fromArray(
				[hexTile, subRule1])
		});
}();
var $author$project$Shapes$isosceles = {
	angles: _List_fromArray(
		[45, 45, 90]),
	lengths: _List_fromArray(
		[
			1,
			2 * $elm$core$Basics$cos(
			$elm$core$Basics$degrees(45)),
			1
		]),
	origin: {x: 0, y: 0},
	rotation: 0
};
var $author$project$Rules$iso = {
	centre: {x: 1 / 3, y: 1 / 3},
	col: $author$project$Util$Primary,
	dist: 1 / 6,
	poly: $author$project$Shapes$isosceles,
	scale: 1
};
var $author$project$RuleBased$Laves$tetrakisSquareTess = function () {
	var subRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$sc,
						$elm$core$Basics$sqrt(2),
						$author$project$Rules$squ).centre,
					A2($author$project$Rules$rto, -135, $author$project$Rules$iso)),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$sc,
						$elm$core$Basics$sqrt(2),
						$author$project$Rules$squ).centre,
					A2(
						$author$project$Rules$rto,
						135,
						_Utils_update(
							$author$project$Rules$iso,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$sc,
						$elm$core$Basics$sqrt(2),
						$author$project$Rules$squ).centre,
					A2(
						$author$project$Rules$rto,
						45,
						_Utils_update(
							$author$project$Rules$iso,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$sc,
						$elm$core$Basics$sqrt(2),
						$author$project$Rules$squ).centre,
					A2(
						$author$project$Rules$rto,
						-45,
						_Utils_update(
							$author$project$Rules$iso,
							{col: $author$project$Util$Quart})))
				]),
			anchor: A2(
				$author$project$Rules$sc,
				$elm$core$Basics$sqrt(2),
				$author$project$Rules$squ),
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{
					x: $elm$core$Basics$sqrt(2),
					y: $elm$core$Basics$sqrt(2)
				}),
			rotatable: false,
			subdivide: true
		});
	var sqTile = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 0, y: -1},
					$author$project$Rules$squ),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: -1},
					$author$project$Rules$squ),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					$author$project$Rules$squ),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 1},
					$author$project$Rules$squ),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					$author$project$Rules$squ),
					A2(
					$author$project$Rules$tr,
					{x: -1, y: 1},
					$author$project$Rules$squ),
					A2(
					$author$project$Rules$tr,
					{x: -1, y: 0},
					$author$project$Rules$squ),
					A2(
					$author$project$Rules$tr,
					{x: -1, y: -1},
					$author$project$Rules$squ)
				]),
			anchor: $author$project$Rules$squ,
			bounds: _Utils_Tuple2(
				{x: -1, y: -1},
				{x: 3, y: 3})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			open: _List_fromArray(
				[$author$project$Rules$squ]),
			rules: _List_fromArray(
				[sqTile, subRule1]),
			size: 40
		});
}();
var $elm$core$List$takeReverse = F3(
	function (n, list, kept) {
		takeReverse:
		while (true) {
			if (n <= 0) {
				return kept;
			} else {
				if (!list.b) {
					return kept;
				} else {
					var x = list.a;
					var xs = list.b;
					var $temp$n = n - 1,
						$temp$list = xs,
						$temp$kept = A2($elm$core$List$cons, x, kept);
					n = $temp$n;
					list = $temp$list;
					kept = $temp$kept;
					continue takeReverse;
				}
			}
		}
	});
var $elm$core$List$takeTailRec = F2(
	function (n, list) {
		return $elm$core$List$reverse(
			A3($elm$core$List$takeReverse, n, list, _List_Nil));
	});
var $elm$core$List$takeFast = F3(
	function (ctr, n, list) {
		if (n <= 0) {
			return _List_Nil;
		} else {
			var _v0 = _Utils_Tuple2(n, list);
			_v0$1:
			while (true) {
				_v0$5:
				while (true) {
					if (!_v0.b.b) {
						return list;
					} else {
						if (_v0.b.b.b) {
							switch (_v0.a) {
								case 1:
									break _v0$1;
								case 2:
									var _v2 = _v0.b;
									var x = _v2.a;
									var _v3 = _v2.b;
									var y = _v3.a;
									return _List_fromArray(
										[x, y]);
								case 3:
									if (_v0.b.b.b.b) {
										var _v4 = _v0.b;
										var x = _v4.a;
										var _v5 = _v4.b;
										var y = _v5.a;
										var _v6 = _v5.b;
										var z = _v6.a;
										return _List_fromArray(
											[x, y, z]);
									} else {
										break _v0$5;
									}
								default:
									if (_v0.b.b.b.b && _v0.b.b.b.b.b) {
										var _v7 = _v0.b;
										var x = _v7.a;
										var _v8 = _v7.b;
										var y = _v8.a;
										var _v9 = _v8.b;
										var z = _v9.a;
										var _v10 = _v9.b;
										var w = _v10.a;
										var tl = _v10.b;
										return (ctr > 1000) ? A2(
											$elm$core$List$cons,
											x,
											A2(
												$elm$core$List$cons,
												y,
												A2(
													$elm$core$List$cons,
													z,
													A2(
														$elm$core$List$cons,
														w,
														A2($elm$core$List$takeTailRec, n - 4, tl))))) : A2(
											$elm$core$List$cons,
											x,
											A2(
												$elm$core$List$cons,
												y,
												A2(
													$elm$core$List$cons,
													z,
													A2(
														$elm$core$List$cons,
														w,
														A3($elm$core$List$takeFast, ctr + 1, n - 4, tl)))));
									} else {
										break _v0$5;
									}
							}
						} else {
							if (_v0.a === 1) {
								break _v0$1;
							} else {
								break _v0$5;
							}
						}
					}
				}
				return list;
			}
			var _v1 = _v0.b;
			var x = _v1.a;
			return _List_fromArray(
				[x]);
		}
	});
var $elm$core$List$take = F2(
	function (n, list) {
		return A3($elm$core$List$takeFast, 0, n, list);
	});
var $author$project$Rules$st = F2(
	function (n, pc) {
		var alfa = A3(
			$elm$core$List$foldl,
			$elm$core$Basics$add,
			0,
			A2($elm$core$List$take, n, pc.poly.angles));
		return A2(
			$author$project$Rules$rto,
			180 * A2($elm$core$Basics$modBy, 2, n),
			A2(
				$author$project$Rules$rto,
				-alfa,
				A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, n, pc)),
					pc)));
	});
var $author$project$RuleBased$Laves$triakisStarTess = function () {
	var hexTile = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 4, $author$project$Rules$hex)),
					$author$project$Rules$hex),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: -1},
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 1, $author$project$Rules$hex),
						$author$project$Rules$hex)),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$hex),
					$author$project$Rules$hex),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$hex),
					$author$project$Rules$hex),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					A2(
						$author$project$Rules$tr,
						$author$project$Util$neg(
							A2($author$project$Rules$pt, 1, $author$project$Rules$hex)),
						$author$project$Rules$hex)),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 2, $author$project$Rules$hex)),
					$author$project$Rules$hex)
				]),
			anchor: $author$project$Rules$hex,
			bounds: _Utils_Tuple2(
				{x: -1.6, y: -2},
				{x: 5, y: 5})
		});
	var hexB = A2(
		$author$project$Rules$sc,
		2 * $elm$core$Basics$cos(
			$elm$core$Basics$degrees(30)),
		$author$project$Rules$hex);
	var subRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2($author$project$Rules$st, 2, $author$project$Rules$ois),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, hexB),
					A2(
						$author$project$Rules$rto,
						-90,
						A2(
							$author$project$Rules$st,
							1,
							_Utils_update(
								$author$project$Rules$ois,
								{col: $author$project$Util$Secondary})))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, hexB),
					A2(
						$author$project$Rules$rto,
						-60,
						A2($author$project$Rules$st, 2, $author$project$Rules$ois))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, hexB),
					A2(
						$author$project$Rules$rto,
						-150,
						A2(
							$author$project$Rules$st,
							1,
							_Utils_update(
								$author$project$Rules$ois,
								{col: $author$project$Util$Secondary})))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, hexB),
					A2(
						$author$project$Rules$rto,
						-120,
						A2($author$project$Rules$st, 2, $author$project$Rules$ois))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, hexB),
					A2(
						$author$project$Rules$rto,
						150,
						A2(
							$author$project$Rules$st,
							1,
							_Utils_update(
								$author$project$Rules$ois,
								{col: $author$project$Util$Secondary})))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, hexB),
					A2(
						$author$project$Rules$rto,
						180,
						A2($author$project$Rules$st, 2, $author$project$Rules$ois))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, hexB),
					A2(
						$author$project$Rules$rto,
						90,
						A2(
							$author$project$Rules$st,
							1,
							_Utils_update(
								$author$project$Rules$ois,
								{col: $author$project$Util$Secondary})))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, hexB),
					A2(
						$author$project$Rules$rto,
						120,
						A2($author$project$Rules$st, 2, $author$project$Rules$ois))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 5, hexB),
					A2(
						$author$project$Rules$rto,
						30,
						A2(
							$author$project$Rules$st,
							1,
							_Utils_update(
								$author$project$Rules$ois,
								{col: $author$project$Util$Secondary})))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 5, hexB),
					A2(
						$author$project$Rules$rto,
						60,
						A2($author$project$Rules$st, 2, $author$project$Rules$ois))),
					A2(
					$author$project$Rules$rto,
					-30,
					A2(
						$author$project$Rules$st,
						1,
						_Utils_update(
							$author$project$Rules$ois,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$rto,
					30,
					A2(
						$author$project$Rules$st,
						1,
						_Utils_update(
							$author$project$Rules$ois,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, hexB),
					A2(
						$author$project$Rules$rto,
						-30,
						A2(
							$author$project$Rules$st,
							1,
							_Utils_update(
								$author$project$Rules$ois,
								{col: $author$project$Util$Ternary})))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, hexB),
					A2(
						$author$project$Rules$rto,
						-90,
						A2(
							$author$project$Rules$st,
							1,
							_Utils_update(
								$author$project$Rules$ois,
								{col: $author$project$Util$Ternary})))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, hexB),
					A2(
						$author$project$Rules$rto,
						-150,
						A2(
							$author$project$Rules$st,
							1,
							_Utils_update(
								$author$project$Rules$ois,
								{col: $author$project$Util$Ternary})))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, hexB),
					A2(
						$author$project$Rules$rto,
						150,
						A2(
							$author$project$Rules$st,
							1,
							_Utils_update(
								$author$project$Rules$ois,
								{col: $author$project$Util$Ternary})))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 5, hexB),
					A2(
						$author$project$Rules$rto,
						90,
						A2(
							$author$project$Rules$st,
							1,
							_Utils_update(
								$author$project$Rules$ois,
								{col: $author$project$Util$Ternary}))))
				]),
			anchor: hexB,
			bounds: _Utils_Tuple2(
				{x: 0, y: -0.6},
				{x: 3, y: 3}),
			rotatable: false,
			subdivide: true
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[$author$project$Rules$hex]),
			rules: _List_fromArray(
				[hexTile, subRule1]),
			size: 55
		});
}();
var $author$project$RuleBased$Laves$triakisTriangularTess = function () {
	var triTile2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$eqi),
					$author$project$Rules$eqi),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 2, $author$project$Rules$eqi)),
					$author$project$Rules$eqi)
				]),
			anchor: $author$project$Rules$eqi,
			bounds: _Utils_Tuple2(
				{x: -1, y: 0},
				{x: 3, y: 1}),
			rotatable: false
		});
	var triTile1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$eqi),
					A2(
						$author$project$Rules$rto,
						-60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$rto,
					-60,
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Secondary})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$eqi),
					$author$project$Rules$eqi),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 1, $author$project$Rules$eqi)),
					$author$project$Rules$eqi)
				]),
			anchor: $author$project$Rules$eqi,
			bounds: _Utils_Tuple2(
				{x: -1, y: 0},
				{x: 3, y: 1}),
			rotatable: false
		});
	var bigT = A2(
		$author$project$Rules$sc,
		2 * $elm$core$Basics$cos(
			$elm$core$Basics$degrees(30)),
		$author$project$Rules$eqi);
	var subRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					bigT.centre,
					A2($author$project$Rules$rto, 150, $author$project$Rules$ois)),
					A2(
					$author$project$Rules$tr,
					bigT.centre,
					A2(
						$author$project$Rules$rto,
						30,
						_Utils_update(
							$author$project$Rules$ois,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					bigT.centre,
					A2(
						$author$project$Rules$rto,
						-90,
						_Utils_update(
							$author$project$Rules$ois,
							{col: $author$project$Util$Ternary})))
				]),
			anchor: bigT,
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 1.7, y: 1}),
			rotatable: false,
			subdivide: true
		});
	var subRule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$rto, -60, bigT).centre,
					A2($author$project$Rules$rto, 90, $author$project$Rules$ois)),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$rto, -60, bigT).centre,
					A2(
						$author$project$Rules$rto,
						-30,
						_Utils_update(
							$author$project$Rules$ois,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$rto, -60, bigT).centre,
					A2(
						$author$project$Rules$rto,
						-150,
						_Utils_update(
							$author$project$Rules$ois,
							{col: $author$project$Util$Ternary})))
				]),
			anchor: A2(
				$author$project$Rules$rto,
				-60,
				_Utils_update(
					bigT,
					{col: $author$project$Util$Secondary})),
			bounds: _Utils_Tuple2(
				{
					x: -$elm$core$Basics$cos(
						$elm$core$Basics$degrees(30)),
					y: 0
				},
				{x: 1.7, y: 1}),
			rotatable: false,
			subdivide: true
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[$author$project$Rules$eqi]),
			rules: _List_fromArray(
				[triTile1, triTile2, subRule1, subRule2]),
			size: 60
		});
}();
var $author$project$RuleBased$Laves$lavesTesselations = _List_fromArray(
	[
		_Utils_Tuple2('Triakis Triangular', $author$project$RuleBased$Laves$triakisTriangularTess),
		_Utils_Tuple2('Triakis Star', $author$project$RuleBased$Laves$triakisStarTess),
		_Utils_Tuple2('Rhombile', $author$project$RuleBased$Laves$rhombileTess),
		_Utils_Tuple2('Rhombile Star', $author$project$RuleBased$Laves$rhombileStarTess),
		_Utils_Tuple2('Tetrakis Square', $author$project$RuleBased$Laves$tetrakisSquareTess),
		_Utils_Tuple2('Disdyakis Rhombile', $author$project$RuleBased$Laves$disdyakisRhombileTess),
		_Utils_Tuple2('Deltoidal Trihexagonal', $author$project$RuleBased$Laves$deltodailTriHexagonalTess),
		_Utils_Tuple2('Cairo Pentagonal', $author$project$RuleBased$Laves$cairoPentagonalTess),
		_Utils_Tuple2('Floret Pentagonal', $author$project$RuleBased$Laves$floretPentagonalTess),
		_Utils_Tuple2('Prismatic Pentagonal', $author$project$RuleBased$Laves$prismaticPentagonalTess)
	]);
var $author$project$RuleBased$Pentagonal$fiveIsoTess = function () {
	var split = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$pri),
					A2(
						$author$project$Rules$rto,
						90,
						A2(
							$author$project$Rules$st,
							3,
							_Utils_update(
								$author$project$Rules$car,
								{col: $author$project$Util$Ternary})))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, $author$project$Rules$pri),
					A2(
						$author$project$Rules$rto,
						30,
						A2(
							$author$project$Rules$st,
							3,
							_Utils_update(
								$author$project$Rules$pri,
								{col: $author$project$Util$Secondary}))))
				]),
			anchor: _Utils_update(
				$author$project$Rules$pri,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 2.5, y: 2.5})
		});
	var petal = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$rto,
					-60,
					A2(
						$author$project$Rules$sc,
						($elm$core$Basics$sqrt(2) * 2) * $elm$core$Basics$cos(
							$elm$core$Basics$degrees(75)),
						$author$project$Rules$flr)),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						4,
						A2(
							$author$project$Rules$sc,
							($elm$core$Basics$sqrt(2) * 2) * $elm$core$Basics$cos(
								$elm$core$Basics$degrees(75)),
							$author$project$Rules$flr)),
					A2(
						$author$project$Rules$st,
						3,
						_Utils_update(
							$author$project$Rules$pri,
							{col: $author$project$Util$Ternary})))
				]),
			anchor: A2(
				$author$project$Rules$sc,
				($elm$core$Basics$sqrt(2) * 2) * $elm$core$Basics$cos(
					$elm$core$Basics$degrees(75)),
				$author$project$Rules$flr),
			bounds: _Utils_Tuple2(
				{x: -1, y: 0},
				{x: 3, y: 3})
		});
	var down2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$pri),
					A2(
						$author$project$Rules$rto,
						180,
						_Utils_update(
							$author$project$Rules$pri,
							{col: $author$project$Util$Secondary})))
				]),
			anchor: _Utils_update(
				$author$project$Rules$pri,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: 0, y: -1.2},
				{x: 1.5, y: 2.5})
		});
	var down1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$pri),
					A2(
						$author$project$Rules$rto,
						180,
						_Utils_update(
							$author$project$Rules$pri,
							{col: $author$project$Util$Ternary})))
				]),
			anchor: _Utils_update(
				$author$project$Rules$pri,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: 0, y: -1.2},
				{x: 1.5, y: 2.5})
		});
	var crown = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$pri),
					A2(
						$author$project$Rules$rto,
						-150,
						_Utils_update(
							$author$project$Rules$car,
							{col: $author$project$Util$Quart}))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						1,
						A2($author$project$Rules$rto, -30, $author$project$Rules$car)),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 2, $author$project$Rules$pri),
						A2(
							$author$project$Rules$rto,
							150,
							_Utils_update(
								$author$project$Rules$car,
								{col: $author$project$Util$Quart})))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$pri),
					A2(
						$author$project$Rules$sc,
						($elm$core$Basics$sqrt(2) * 2) * $elm$core$Basics$cos(
							$elm$core$Basics$degrees(75)),
						A2(
							$author$project$Rules$rto,
							-30,
							A2($author$project$Rules$st, 3, $author$project$Rules$flr))))
				]),
			anchor: _Utils_update(
				$author$project$Rules$pri,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: -1.35, y: 0},
				{x: 4, y: 2})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(3, 3),
			open: _List_fromArray(
				[
					A2(
					$author$project$Rules$sc,
					($elm$core$Basics$sqrt(2) * 2) * $elm$core$Basics$cos(
						$elm$core$Basics$degrees(75)),
					$author$project$Rules$flr)
				]),
			rules: _List_fromArray(
				[petal, down1, crown, down2, split]),
			size: 15
		});
}();
var $author$project$RuleBased$Pentagonal$fourIsoTess = function () {
	var turn2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$pri),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 3, $author$project$Rules$pri),
						A2(
							$author$project$Rules$rto,
							180,
							A2(
								$author$project$Rules$sc,
								0.5,
								A2($author$project$Rules$sz, 2, $author$project$Rules$pri))))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, $author$project$Rules$pri),
					A2(
						$author$project$Rules$rto,
						30,
						_Utils_update(
							$author$project$Rules$car,
							{col: $author$project$Util$Quart}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$pri),
					A2(
						$author$project$Rules$st,
						4,
						_Utils_update(
							$author$project$Rules$car,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$pri),
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Rules$pt,
							1,
							A2($author$project$Rules$st, 4, $author$project$Rules$car)),
						A2(
							$author$project$Rules$st,
							3,
							_Utils_update(
								$author$project$Rules$car,
								{col: $author$project$Util$Secondary}))))
				]),
			anchor: A2(
				$author$project$Rules$sc,
				0.5,
				A2($author$project$Rules$sz, 2, $author$project$Rules$pri)),
			bounds: _Utils_Tuple2(
				{x: -0.5, y: 0},
				{x: 4, y: 3})
		});
	var turn1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$pri),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 3, $author$project$Rules$pri),
						A2($author$project$Rules$rto, 180, $author$project$Rules$pri))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$pri),
					A2(
						$author$project$Rules$rto,
						-30,
						_Utils_update(
							$author$project$Rules$car,
							{col: $author$project$Util$Quart}))),
					A2(
					$author$project$Rules$rto,
					-90,
					A2(
						$author$project$Rules$st,
						2,
						_Utils_update(
							$author$project$Rules$car,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						0,
						A2(
							$author$project$Rules$rto,
							-90,
							A2($author$project$Rules$st, 2, $author$project$Rules$car))),
					A2(
						$author$project$Rules$rto,
						-60,
						A2(
							$author$project$Rules$st,
							3,
							_Utils_update(
								$author$project$Rules$car,
								{col: $author$project$Util$Secondary}))))
				]),
			anchor: $author$project$Rules$pri,
			bounds: _Utils_Tuple2(
				{x: -2.2, y: 0},
				{x: 4, y: 3})
		});
	var slide4 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						1,
						A2(
							$author$project$Rules$tr,
							A2(
								$author$project$Util$mul,
								2,
								A2(
									$author$project$Rules$pt,
									4,
									A2(
										$author$project$Rules$rto,
										30,
										A2($author$project$Rules$st, 3, $author$project$Rules$car)))),
							A2($author$project$Rules$rto, -30, $author$project$Rules$car))),
					A2(
						$author$project$Rules$rto,
						30,
						A2($author$project$Rules$st, 2, $author$project$Rules$pri)))
				]),
			anchor: A2(
				$author$project$Rules$rto,
				30,
				A2(
					$author$project$Rules$st,
					3,
					_Utils_update(
						$author$project$Rules$car,
						{col: $author$project$Util$Secondary}))),
			bounds: _Utils_Tuple2(
				{x: 0, y: -1},
				{x: 3.8, y: 2}),
			rotatable: false
		});
	var slide3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						4,
						A2(
							$author$project$Rules$tr,
							A2(
								$author$project$Rules$pt,
								1,
								A2($author$project$Rules$rto, -30, $author$project$Rules$car)),
							A2(
								$author$project$Rules$rto,
								30,
								A2($author$project$Rules$st, 3, $author$project$Rules$car)))),
					A2(
						$author$project$Rules$rto,
						30,
						A2(
							$author$project$Rules$sc,
							0.5,
							A2($author$project$Rules$sz, 2, $author$project$Rules$pri))))
				]),
			anchor: A2(
				$author$project$Rules$rto,
				-30,
				_Utils_update(
					$author$project$Rules$car,
					{col: $author$project$Util$Secondary})),
			bounds: _Utils_Tuple2(
				{x: -0.6, y: -0.5},
				{x: 3.8, y: 2}),
			rotatable: false
		});
	var slide2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						2,
						A2($author$project$Rules$rto, -120, $author$project$Rules$car)),
					A2(
						$author$project$Rules$rto,
						-90,
						A2($author$project$Rules$st, 1, $author$project$Rules$pri)))
				]),
			anchor: A2(
				$author$project$Rules$st,
				1,
				_Utils_update(
					$author$project$Rules$car,
					{col: $author$project$Util$Secondary})),
			bounds: _Utils_Tuple2(
				{x: -2.5, y: 0},
				{x: 3.8, y: 2}),
			rotatable: false
		});
	var slide1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						0,
						A2(
							$author$project$Rules$tr,
							{x: -1, y: 0},
							A2($author$project$Rules$st, 1, $author$project$Rules$car))),
					A2(
						$author$project$Rules$rto,
						-60,
						A2(
							$author$project$Rules$st,
							4,
							A2(
								$author$project$Rules$sc,
								0.5,
								A2($author$project$Rules$sz, 2, $author$project$Rules$pri)))))
				]),
			anchor: A2(
				$author$project$Rules$st,
				2,
				_Utils_update(
					$author$project$Rules$car,
					{col: $author$project$Util$Secondary})),
			bounds: _Utils_Tuple2(
				{x: -2.5, y: 0},
				{x: 3.8, y: 2}),
			rotatable: false
		});
	var down2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$pri),
					A2(
						$author$project$Rules$rto,
						180,
						A2(
							$author$project$Rules$sc,
							0.5,
							A2($author$project$Rules$sz, 2, $author$project$Rules$pri))))
				]),
			anchor: A2(
				$author$project$Rules$sc,
				0.5,
				A2($author$project$Rules$sz, 2, $author$project$Rules$pri)),
			bounds: _Utils_Tuple2(
				{x: 0, y: -1.5},
				{x: 1.3, y: 3})
		});
	var down1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$pri),
					A2($author$project$Rules$rto, 180, $author$project$Rules$pri))
				]),
			anchor: $author$project$Rules$pri,
			bounds: _Utils_Tuple2(
				{x: 0, y: -1.5},
				{x: 1.3, y: 3})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(3, 3),
			open: _List_fromArray(
				[$author$project$Rules$pri]),
			rules: _List_fromArray(
				[down1, turn1, turn2, down2, slide1, slide3, slide2, slide4]),
			size: 25
		});
}();
var $author$project$RuleBased$Pentagonal$threeIsoTess = function () {
	var petal = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$rto,
					-60,
					A2(
						$author$project$Rules$sc,
						($elm$core$Basics$sqrt(2) * 2) * $elm$core$Basics$cos(
							$elm$core$Basics$degrees(75)),
						_Utils_update(
							$author$project$Rules$flr,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						4,
						A2(
							$author$project$Rules$sc,
							($elm$core$Basics$sqrt(2) * 2) * $elm$core$Basics$cos(
								$elm$core$Basics$degrees(75)),
							$author$project$Rules$flr)),
					A2($author$project$Rules$st, 3, $author$project$Rules$pri))
				]),
			anchor: A2(
				$author$project$Rules$sc,
				($elm$core$Basics$sqrt(2) * 2) * $elm$core$Basics$cos(
					$elm$core$Basics$degrees(75)),
				_Utils_update(
					$author$project$Rules$flr,
					{col: $author$project$Util$Ternary})),
			bounds: _Utils_Tuple2(
				{x: -1, y: 0},
				{x: 3, y: 3})
		});
	var down = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$pri),
					A2($author$project$Rules$rto, 180, $author$project$Rules$pri))
				]),
			anchor: $author$project$Rules$pri,
			bounds: _Utils_Tuple2(
				{x: 0, y: -1.2},
				{x: 1.5, y: 2.5})
		});
	var crowd = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$pri),
					A2(
						$author$project$Rules$rto,
						-150,
						_Utils_update(
							$author$project$Rules$car,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						1,
						A2($author$project$Rules$rto, -30, $author$project$Rules$car)),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 2, $author$project$Rules$pri),
						A2(
							$author$project$Rules$rto,
							150,
							_Utils_update(
								$author$project$Rules$car,
								{col: $author$project$Util$Secondary})))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$pri),
					A2(
						$author$project$Rules$sc,
						($elm$core$Basics$sqrt(2) * 2) * $elm$core$Basics$cos(
							$elm$core$Basics$degrees(75)),
						A2(
							$author$project$Rules$rto,
							-30,
							A2(
								$author$project$Rules$st,
								3,
								_Utils_update(
									$author$project$Rules$flr,
									{col: $author$project$Util$Ternary})))))
				]),
			anchor: $author$project$Rules$pri,
			bounds: _Utils_Tuple2(
				{x: -1.35, y: 0},
				{x: 4, y: 2})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[
					A2(
					$author$project$Rules$sc,
					($elm$core$Basics$sqrt(2) * 2) * $elm$core$Basics$cos(
						$elm$core$Basics$degrees(75)),
					_Utils_update(
						$author$project$Rules$flr,
						{col: $author$project$Util$Ternary}))
				]),
			rules: _List_fromArray(
				[down, crowd, petal]),
			size: 15
		});
}();
var $author$project$RuleBased$Pentagonal$twoIsoTess = function () {
	var turn = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{
						x: 0,
						y: 1 + A2($author$project$Rules$pt, 1, $author$project$Rules$pri).x
					},
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 3, $author$project$Rules$pri),
						A2($author$project$Rules$rto, 90, $author$project$Rules$pri)))
				]),
			anchor: $author$project$Rules$pri,
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 1, y: 4})
		});
	var down = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$pri),
					A2($author$project$Rules$rto, 180, $author$project$Rules$pri))
				]),
			anchor: $author$project$Rules$pri,
			bounds: _Utils_Tuple2(
				{x: 0, y: -1},
				{x: 1, y: 3})
		});
	var crown = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$pri),
					A2(
						$author$project$Rules$rto,
						-30,
						_Utils_update(
							$author$project$Rules$car,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, $author$project$Rules$pri),
					A2(
						$author$project$Rules$rto,
						30,
						_Utils_update(
							$author$project$Rules$car,
							{col: $author$project$Util$Ternary})))
				]),
			anchor: $author$project$Rules$pri,
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 1, y: 3})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(3, 3),
			open: _List_fromArray(
				[$author$project$Rules$pri]),
			rules: _List_fromArray(
				[down, crown, turn]),
			size: 25
		});
}();
var $author$project$RuleBased$Pentagonal$pentagonalTesselations = _List_fromArray(
	[
		_Utils_Tuple2('2-Dual Isohedral', $author$project$RuleBased$Pentagonal$twoIsoTess),
		_Utils_Tuple2('3-Dual Isohedral', $author$project$RuleBased$Pentagonal$threeIsoTess),
		_Utils_Tuple2('4-Dual Isohedral', $author$project$RuleBased$Pentagonal$fourIsoTess),
		_Utils_Tuple2('5-Dual Isohedral', $author$project$RuleBased$Pentagonal$fiveIsoTess)
	]);
var $author$project$RuleBased$Regular$hexagonalFlowerTess = function () {
	var fill4 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 1, $author$project$Rules$hex)),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 5, $author$project$Rules$hex),
						_Utils_update(
							$author$project$Rules$hex,
							{col: $author$project$Util$Quart})))
				]),
			anchor: _Utils_update(
				$author$project$Rules$hex,
				{col: $author$project$Util$Quart}),
			bounds: _Utils_Tuple2(
				{x: -1, y: -1},
				{x: 3, y: 4})
		});
	var fill3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 1, $author$project$Rules$hex)),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 5, $author$project$Rules$hex),
						_Utils_update(
							$author$project$Rules$hex,
							{col: $author$project$Util$Ternary})))
				]),
			anchor: _Utils_update(
				$author$project$Rules$hex,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: -1, y: -1},
				{x: 3, y: 4})
		});
	var fill2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 1, $author$project$Rules$hex)),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 5, $author$project$Rules$hex),
						_Utils_update(
							$author$project$Rules$hex,
							{col: $author$project$Util$Secondary})))
				]),
			anchor: _Utils_update(
				$author$project$Rules$hex,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: -1, y: -1},
				{x: 3, y: 4})
		});
	var fill1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 1, $author$project$Rules$hex)),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 5, $author$project$Rules$hex),
						$author$project$Rules$hex))
				]),
			anchor: $author$project$Rules$hex,
			bounds: _Utils_Tuple2(
				{x: -1, y: -1},
				{x: 3, y: 4})
		});
	var diag4 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 4, $author$project$Rules$hex)),
					_Utils_update(
						$author$project$Rules$hex,
						{col: $author$project$Util$Primary}))
				]),
			anchor: _Utils_update(
				$author$project$Rules$hex,
				{col: $author$project$Util$Quart}),
			bounds: _Utils_Tuple2(
				{x: -1, y: -2},
				{x: 3, y: 4})
		});
	var diag3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 4, $author$project$Rules$hex)),
					_Utils_update(
						$author$project$Rules$hex,
						{col: $author$project$Util$Quart}))
				]),
			anchor: _Utils_update(
				$author$project$Rules$hex,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: -1, y: -2},
				{x: 3, y: 4})
		});
	var diag2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 4, $author$project$Rules$hex)),
					_Utils_update(
						$author$project$Rules$hex,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: _Utils_update(
				$author$project$Rules$hex,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: -1, y: -2},
				{x: 3, y: 4})
		});
	var diag1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 4, $author$project$Rules$hex)),
					_Utils_update(
						$author$project$Rules$hex,
						{col: $author$project$Util$Secondary}))
				]),
			anchor: $author$project$Rules$hex,
			bounds: _Utils_Tuple2(
				{x: -1, y: -2},
				{x: 3, y: 4})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			closed: _List_fromArray(
				[
					A3($author$project$Rules$rt, $author$project$Rules$hex.centre, 30, $author$project$Rules$hex)
				]),
			margin: _Utils_Tuple2(1, 0),
			open: A2(
				$elm$core$List$map,
				A2($author$project$Rules$rt, $author$project$Rules$hex.centre, 30),
				_List_fromArray(
					[
						A2(
						$author$project$Rules$tr,
						$author$project$Util$neg(
							A2($author$project$Rules$pt, 4, $author$project$Rules$hex)),
						_Utils_update(
							$author$project$Rules$hex,
							{col: $author$project$Util$Secondary})),
						A2(
						$author$project$Rules$tr,
						$author$project$Util$neg(
							A2($author$project$Rules$pt, 5, $author$project$Rules$hex)),
						A2(
							$author$project$Rules$tr,
							A2($author$project$Rules$pt, 1, $author$project$Rules$hex),
							A3(
								$author$project$Rules$rt,
								$author$project$Rules$hex.centre,
								-60,
								_Utils_update(
									$author$project$Rules$hex,
									{col: $author$project$Util$Secondary})))),
						A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 2, $author$project$Rules$hex),
						A3(
							$author$project$Rules$rt,
							$author$project$Rules$hex.centre,
							-120,
							_Utils_update(
								$author$project$Rules$hex,
								{col: $author$project$Util$Secondary}))),
						A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 4, $author$project$Rules$hex),
						A3(
							$author$project$Rules$rt,
							$author$project$Rules$hex.centre,
							180,
							_Utils_update(
								$author$project$Rules$hex,
								{col: $author$project$Util$Secondary}))),
						A2(
						$author$project$Rules$tr,
						$author$project$Util$neg(
							A2($author$project$Rules$pt, 1, $author$project$Rules$hex)),
						A2(
							$author$project$Rules$tr,
							A2($author$project$Rules$pt, 5, $author$project$Rules$hex),
							A3(
								$author$project$Rules$rt,
								$author$project$Rules$hex.centre,
								120,
								_Utils_update(
									$author$project$Rules$hex,
									{col: $author$project$Util$Secondary})))),
						A2(
						$author$project$Rules$tr,
						$author$project$Util$neg(
							A2($author$project$Rules$pt, 2, $author$project$Rules$hex)),
						A3(
							$author$project$Rules$rt,
							$author$project$Rules$hex.centre,
							60,
							_Utils_update(
								$author$project$Rules$hex,
								{col: $author$project$Util$Secondary})))
					])),
			rules: _List_fromArray(
				[diag1, diag2, diag3, diag4, fill1, fill2, fill3, fill4]),
			size: 20
		});
}();
var $author$project$RuleBased$Regular$hexagonalTess = function () {
	var hexRule5 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Polygon$getPoint, 2, $author$project$Rules$hex.poly)),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Polygon$getPoint, 4, $author$project$Rules$hex.poly),
						$author$project$Rules$hex))
				]),
			anchor: _Utils_update(
				$author$project$Rules$hex,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: -1, y: -0.2},
				{x: 3.2, y: 3.2}),
			rotatable: false
		});
	var hexRule4 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Polygon$getPoint, 2, $author$project$Rules$hex.poly)),
					A2(
						$author$project$Rules$tr,
						A2($author$project$Polygon$getPoint, 4, $author$project$Rules$hex.poly),
						_Utils_update(
							$author$project$Rules$hex,
							{col: $author$project$Util$Secondary})))
				]),
			anchor: $author$project$Rules$hex,
			bounds: _Utils_Tuple2(
				{x: -1, y: -0.2},
				{x: 3.2, y: 3.2}),
			rotatable: false
		});
	var hexRule3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Polygon$getPoint, 2, $author$project$Rules$hex.poly),
					$author$project$Rules$hex)
				]),
			anchor: _Utils_update(
				$author$project$Rules$hex,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: 0, y: -0.2},
				{x: 3.2, y: 3}),
			rotatable: false
		});
	var hexRule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Polygon$getPoint, 2, $author$project$Rules$hex.poly),
					_Utils_update(
						$author$project$Rules$hex,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: _Utils_update(
				$author$project$Rules$hex,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: 0, y: -0.2},
				{x: 3.2, y: 3}),
			rotatable: false
		});
	var hexRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Polygon$getPoint, 2, $author$project$Rules$hex.poly),
					_Utils_update(
						$author$project$Rules$hex,
						{col: $author$project$Util$Secondary}))
				]),
			anchor: $author$project$Rules$hex,
			bounds: _Utils_Tuple2(
				{x: 0, y: -0.2},
				{x: 3.2, y: 3}),
			rotatable: false
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: -0.5, y: -0.5},
					$author$project$Rules$hex)
				]),
			rules: _List_fromArray(
				[hexRule1, hexRule2, hexRule3, hexRule4, hexRule5]),
			start: {x: 0, y: 0}
		});
}();
var $author$project$RuleBased$Regular$rotatedSquareTess = function () {
	var squareRule4 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2(
							$author$project$Polygon$getPoint,
							1,
							A2($author$project$Polygon$setRotation, 45, $author$project$Rules$squ.poly))),
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Polygon$getPoint,
							3,
							A2($author$project$Polygon$setRotation, 45, $author$project$Rules$squ.poly)),
						A2($author$project$Rules$rto, 45, $author$project$Rules$squ)))
				]),
			anchor: A2($author$project$Rules$rto, 45, $author$project$Rules$squ),
			bounds: _Utils_Tuple2(
				{x: -0.8, y: -0.8},
				{x: 3, y: 2.8}),
			rotatable: false
		});
	var squareRule3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					$author$project$Rules$squ),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					$author$project$Rules$squ)
				]),
			anchor: _Utils_update(
				$author$project$Rules$squ,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: -0.5, y: -0.5},
				{x: 3, y: 3})
		});
	var squareRule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: _Utils_update(
				$author$project$Rules$squ,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: -0.5, y: -0.5},
				{x: 3, y: 3})
		});
	var squareRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Secondary})),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Secondary}))
				]),
			anchor: $author$project$Rules$squ,
			bounds: _Utils_Tuple2(
				{x: -0.5, y: -0.5},
				{x: 3, y: 3})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: -1, y: 0},
					A2($author$project$Rules$rto, 45, $author$project$Rules$squ))
				]),
			rules: _List_fromArray(
				[squareRule1, squareRule2, squareRule3, squareRule4]),
			start: {x: 0, y: 0}
		});
}();
var $author$project$RuleBased$Regular$rotatedTriangularTess = function () {
	var triRule4 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: -0.5, y: 0},
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Polygon$getPoint,
							2,
							A2($author$project$Polygon$setRotation, -60, $author$project$Shapes$equilateral)),
						$author$project$Rules$eqi))
				]),
			anchor: A2(
				$author$project$Rules$tr,
				{x: 0.5, y: 0},
				A2(
					$author$project$Rules$rto,
					-60,
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Secondary}))),
			bounds: _Utils_Tuple2(
				{x: -1, y: -0.2},
				{x: 2, y: 2})
		});
	var triRule3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 0.5, y: 0},
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: A2(
				$author$project$Rules$tr,
				{x: 0.5, y: 0},
				A2(
					$author$project$Rules$rto,
					-60,
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Secondary}))),
			bounds: _Utils_Tuple2(
				{x: -0.5, y: 0},
				{x: 2, y: 1})
		});
	var triRule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: -1, y: 0},
					A2(
						$author$project$Rules$tr,
						A2($author$project$Polygon$getPoint, 2, $author$project$Shapes$equilateral),
						A2(
							$author$project$Rules$rto,
							-60,
							_Utils_update(
								$author$project$Rules$eqi,
								{col: $author$project$Util$Secondary}))))
				]),
			anchor: A2(
				$author$project$Rules$tr,
				{x: 1, y: 0},
				$author$project$Rules$eqi),
			bounds: _Utils_Tuple2(
				{x: -1, y: 0},
				{x: 3, y: 2})
		});
	var triRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Polygon$getPoint, 2, $author$project$Shapes$equilateral),
					A2(
						$author$project$Rules$rto,
						60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Quart}))),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					$author$project$Rules$eqi)
				]),
			anchor: $author$project$Rules$eqi,
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 2, y: 1})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(3, 1),
			open: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: -1, y: 0},
					A2($author$project$Rules$rto, 45, $author$project$Rules$eqi))
				]),
			rules: _List_fromArray(
				[triRule1, triRule2, triRule3, triRule4]),
			start: {x: 0, y: 0}
		});
}();
var $author$project$RuleBased$Regular$squareFlowerTess = function () {
	var fill3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 0, y: -1},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: _Utils_update(
				$author$project$Rules$squ,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: -1, y: -2},
				{x: 3, y: 3})
		});
	var fill2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 0, y: -1},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Secondary}))
				]),
			anchor: _Utils_update(
				$author$project$Rules$squ,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: -1, y: -2},
				{x: 3, y: 3})
		});
	var fill1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 0, y: -1},
					$author$project$Rules$squ)
				]),
			anchor: $author$project$Rules$squ,
			bounds: _Utils_Tuple2(
				{x: -1, y: -2},
				{x: 3, y: 3})
		});
	var diag3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 1},
					$author$project$Rules$squ)
				]),
			anchor: _Utils_update(
				$author$project$Rules$squ,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: -1, y: -1},
				{x: 3, y: 3})
		});
	var diag2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 1},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: _Utils_update(
				$author$project$Rules$squ,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: -1, y: -1},
				{x: 3, y: 3})
		});
	var diag1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 1},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Secondary}))
				]),
			anchor: $author$project$Rules$squ,
			bounds: _Utils_Tuple2(
				{x: -1, y: -1},
				{x: 3, y: 3})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			closed: _List_fromArray(
				[$author$project$Rules$squ]),
			open: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					A2(
						$author$project$Rules$rto,
						-90,
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 1},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Secondary})),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					A2(
						$author$project$Rules$rto,
						90,
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$rto,
					180,
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Secondary}))
				]),
			rules: _List_fromArray(
				[diag1, diag2, diag3, fill1, fill2, fill3])
		});
}();
var $author$project$RuleBased$Regular$squareTess = function () {
	var squareRule3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					$author$project$Rules$squ),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					$author$project$Rules$squ)
				]),
			anchor: _Utils_update(
				$author$project$Rules$squ,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 3, y: 3}),
			rotatable: false
		});
	var squareRule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: _Utils_update(
				$author$project$Rules$squ,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 3, y: 3}),
			rotatable: false
		});
	var squareRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Secondary})),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Secondary}))
				]),
			anchor: $author$project$Rules$squ,
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 3, y: 3}),
			rotatable: false
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			open: _List_fromArray(
				[$author$project$Rules$squ]),
			rules: _List_fromArray(
				[squareRule1, squareRule2, squareRule3]),
			start: {x: 0, y: 0}
		});
}();
var $author$project$RuleBased$Regular$triangularTess = function () {
	var triRule4 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Polygon$getPoint,
						2,
						A2($author$project$Polygon$setRotation, -60, $author$project$Shapes$equilateral)),
					$author$project$Rules$eqi)
				]),
			anchor: A2(
				$author$project$Rules$rto,
				-60,
				_Utils_update(
					$author$project$Rules$eqi,
					{col: $author$project$Util$Secondary})),
			bounds: _Utils_Tuple2(
				{x: -0.5, y: 0},
				{x: 1, y: 2}),
			rotatable: false
		});
	var triRule3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					_Utils_update(
					$author$project$Rules$eqi,
					{col: $author$project$Util$Ternary})
				]),
			anchor: A2(
				$author$project$Rules$rto,
				-60,
				_Utils_update(
					$author$project$Rules$eqi,
					{col: $author$project$Util$Secondary})),
			bounds: _Utils_Tuple2(
				{x: -1, y: 0},
				{x: 2, y: 1}),
			rotatable: false
		});
	var triRule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Polygon$getPoint, 2, $author$project$Shapes$equilateral),
					A2(
						$author$project$Rules$rto,
						-60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary})))
				]),
			anchor: $author$project$Rules$eqi,
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 1, y: 2}),
			rotatable: false
		});
	var triRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Polygon$getPoint, 2, $author$project$Shapes$equilateral),
					A2(
						$author$project$Rules$rto,
						60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Quart}))),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					$author$project$Rules$eqi)
				]),
			anchor: $author$project$Rules$eqi,
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 2, y: 1}),
			rotatable: false
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(0, 1),
			open: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: -0.5, y: 0},
					$author$project$Rules$eqi)
				]),
			rules: _List_fromArray(
				[triRule1, triRule2, triRule3, triRule4]),
			start: {x: 0, y: 0}
		});
}();
var $author$project$RuleBased$Regular$regularTesselations = _List_fromArray(
	[
		_Utils_Tuple2('Square', $author$project$RuleBased$Regular$squareTess),
		_Utils_Tuple2('Rotated Square', $author$project$RuleBased$Regular$rotatedSquareTess),
		_Utils_Tuple2('Square Flower', $author$project$RuleBased$Regular$squareFlowerTess),
		_Utils_Tuple2('Triangular', $author$project$RuleBased$Regular$triangularTess),
		_Utils_Tuple2('Rotated Triangular', $author$project$RuleBased$Regular$rotatedTriangularTess),
		_Utils_Tuple2('Hexagonal', $author$project$RuleBased$Regular$hexagonalTess),
		_Utils_Tuple2('Hexa Flower', $author$project$RuleBased$Regular$hexagonalFlowerTess)
	]);
var $author$project$RuleBased$Semiregular$elongatedTriangularTess = function () {
	var squareRule4 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						2,
						A2($author$project$Rules$rto, -60, $author$project$Rules$eqi)),
					A2(
						$author$project$Rules$tr,
						{x: 0, y: 1},
						$author$project$Rules$squ))
				]),
			anchor: $author$project$Rules$squ,
			bounds: _Utils_Tuple2(
				{x: -1, y: 0},
				{x: 3, y: 3}),
			rotatable: false
		});
	var squareRule3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: _Utils_update(
				$author$project$Rules$squ,
				{col: $author$project$Util$Quart}),
			bounds: _Utils_Tuple2(
				{x: -1, y: 0},
				{x: 3, y: 1}),
			rotatable: false
		});
	var squareRule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					A2(
						$author$project$Rules$rto,
						-60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 1},
					A2(
						$author$project$Rules$rto,
						-60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary})))
				]),
			anchor: $author$project$Rules$squ,
			bounds: _Utils_Tuple2(
				{x: -1, y: 0},
				{x: 3, y: 1}),
			rotatable: false
		});
	var squareRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Quart})),
					A2(
					$author$project$Rules$tr,
					{x: 2, y: 0},
					$author$project$Rules$squ)
				]),
			anchor: $author$project$Rules$squ,
			bounds: _Utils_Tuple2(
				{x: 0, y: 0},
				{x: 3, y: 1}),
			rotatable: false
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[$author$project$Rules$squ]),
			rules: _List_fromArray(
				[squareRule1, squareRule2, squareRule3, squareRule4]),
			start: {x: 0, y: 0}
		});
}();
var $author$project$RuleBased$Semiregular$rhombiTriHexagonalTess = function () {
	var triRule = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					A2(
						$author$project$Rules$rto,
						-30,
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2(
							$author$project$Rules$pt,
							1,
							A2($author$project$Rules$rto, 30, $author$project$Rules$squ))),
					A2(
						$author$project$Rules$rto,
						30,
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Ternary})))
				]),
			anchor: _Utils_update(
				$author$project$Rules$eqi,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: -1, y: -1},
				{x: 3, y: 3})
		});
	var squRule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 4, $author$project$Rules$hexv)),
					$author$project$Rules$hexv)
				]),
			anchor: _Utils_update(
				$author$project$Rules$squ,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: -1, y: -2},
				{x: 3, y: 3})
		});
	var squRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					A2(
						$author$project$Rules$rto,
						-30,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2(
							$author$project$Rules$pt,
							1,
							A2($author$project$Rules$rto, 30, $author$project$Rules$eqi))),
					A2(
						$author$project$Rules$rto,
						30,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary})))
				]),
			anchor: _Utils_update(
				$author$project$Rules$squ,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: -1, y: -1},
				{x: 3, y: 3})
		});
	var hexRule = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 0, y: -1},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: $author$project$Rules$hexv,
			bounds: _Utils_Tuple2(
				{x: -1, y: -1},
				{x: 3, y: 3})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[$author$project$Rules$hexv]),
			rules: _List_fromArray(
				[hexRule, squRule1, triRule, squRule2])
		});
}();
var $author$project$RuleBased$Semiregular$snubSquareTess = function () {
	var triUp = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 0, y: -1},
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Rules$pt,
							1,
							A2($author$project$Rules$rto, 60, $author$project$Rules$eqi)),
						A2($author$project$Rules$rto, -30, $author$project$Rules$eqi))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						1,
						A2($author$project$Rules$rto, 60, $author$project$Rules$eqi)),
					A2($author$project$Rules$rto, 150, $author$project$Rules$eqi))
				]),
			anchor: A2(
				$author$project$Rules$rto,
				60,
				_Utils_update(
					$author$project$Rules$eqi,
					{col: $author$project$Util$Secondary})),
			bounds: _Utils_Tuple2(
				{x: 0, y: -2},
				{x: 1, y: 2})
		});
	var triRight = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$rto,
					60,
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					A2(
						$author$project$Rules$rto,
						30,
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Rules$pt,
						1,
						A2($author$project$Rules$rto, -30, $author$project$Rules$eqi)),
					A2(
						$author$project$Rules$rto,
						60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Rules$pt,
							1,
							A2($author$project$Rules$rto, -30, $author$project$Rules$eqi)),
						A2(
							$author$project$Rules$rto,
							-120,
							_Utils_update(
								$author$project$Rules$eqi,
								{col: $author$project$Util$Secondary}))))
				]),
			anchor: A2($author$project$Rules$rto, -30, $author$project$Rules$eqi),
			bounds: _Utils_Tuple2(
				{x: 0, y: -1},
				{x: 2, y: 3})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{
						x: A2($author$project$Rules$rto, -30, $author$project$Rules$eqi).centre.x,
						y: 0
					},
					A2($author$project$Rules$rto, -30, $author$project$Rules$eqi)),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					A2(
						$author$project$Rules$tr,
						{
							x: A2($author$project$Rules$rto, -30, $author$project$Rules$eqi).centre.x,
							y: 0
						},
						A2($author$project$Rules$rto, 150, $author$project$Rules$eqi)))
				]),
			rules: _List_fromArray(
				[triRight, triUp])
		});
}();
var $author$project$RuleBased$Semiregular$snubTriHexagonalTess = function () {
	var hexRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$rto,
					60,
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Secondary})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$rto,
						120,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$rto,
						60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$eqi),
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$rto,
						60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$hexv),
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$rto,
						60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, $author$project$Rules$hexv),
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$rto,
						-60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$hexv),
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$rto,
						-60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$rto,
						-120,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 5, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$rto,
						-60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 5, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$rto,
						-120,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 5, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$rto,
						-180,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$rto,
					-120,
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$rto,
					-180,
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Secondary})),
					A2(
					$author$project$Rules$rto,
					120,
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: $author$project$Rules$hexv,
			bounds: _Utils_Tuple2(
				{x: -2, y: -2},
				{x: 5, y: 5})
		});
	var diag = $author$project$Util$neg(
		A2($author$project$Rules$pt, 5, $author$project$Rules$hexv));
	var hexRule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 4, $author$project$Rules$hexv)),
					A2($author$project$Rules$tr, diag, $author$project$Rules$hexv)),
					A2(
					$author$project$Rules$tr,
					{x: 2, y: 0},
					A2($author$project$Rules$tr, diag, $author$project$Rules$hexv)),
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 3, $author$project$Rules$hexv),
						$author$project$Rules$hexv)),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$tr,
						$author$project$Util$neg(diag),
						$author$project$Rules$hexv)),
					A2(
					$author$project$Rules$tr,
					{x: -2, y: 0},
					A2(
						$author$project$Rules$tr,
						$author$project$Util$neg(diag),
						$author$project$Rules$hexv)),
					A2(
					$author$project$Rules$tr,
					{x: -1, y: 0},
					A2(
						$author$project$Rules$tr,
						$author$project$Util$neg(
							A2($author$project$Rules$pt, 3, $author$project$Rules$hexv)),
						$author$project$Rules$hexv))
				]),
			anchor: $author$project$Rules$hexv,
			bounds: _Utils_Tuple2(
				{x: -3, y: -3},
				{x: 7, y: 7})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[$author$project$Rules$hexv]),
			rules: _List_fromArray(
				[hexRule1, hexRule2])
		});
}();
var $author$project$RuleBased$Semiregular$triHexagonalTess = function () {
	var ruleTri2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Util$mul,
						2,
						A2(
							$author$project$Rules$pt,
							1,
							A2($author$project$Rules$rto, 60, $author$project$Rules$eqi))),
					_Utils_update(
						$author$project$Rules$hexv,
						{col: $author$project$Util$Quart}))
				]),
			anchor: A2(
				$author$project$Rules$rto,
				60,
				_Utils_update(
					$author$project$Rules$eqi,
					{col: $author$project$Util$Secondary})),
			bounds: _Utils_Tuple2(
				{x: -1, y: -1},
				{x: 4, y: 0})
		});
	var ruleTri1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Util$mul,
						2,
						A2(
							$author$project$Rules$pt,
							1,
							A2($author$project$Rules$rto, 60, $author$project$Rules$eqi))),
					_Utils_update(
						$author$project$Rules$hexv,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: A2(
				$author$project$Rules$sc,
				0.5,
				A2(
					$author$project$Rules$sz,
					2,
					A2(
						$author$project$Rules$rto,
						60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary})))),
			bounds: _Utils_Tuple2(
				{x: -1, y: -1},
				{x: 4, y: 0})
		});
	var ruleHex2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 3, $author$project$Rules$hexv)),
					$author$project$Rules$hexv),
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Util$sub,
						A2($author$project$Rules$pt, 2, $author$project$Rules$hexv),
						A2($author$project$Rules$pt, 5, $author$project$Rules$hexv)),
					$author$project$Rules$hexv)
				]),
			anchor: _Utils_update(
				$author$project$Rules$hexv,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: -1.5, y: -2},
				{x: 5, y: 5})
		});
	var ruleHex1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$hexv),
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Secondary})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 2, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$rto,
						-60,
						A2(
							$author$project$Rules$sc,
							0.5,
							A2(
								$author$project$Rules$sz,
								2,
								_Utils_update(
									$author$project$Rules$eqi,
									{col: $author$project$Util$Secondary}))))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$rto,
						-120,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$rto,
						180,
						A2(
							$author$project$Rules$sc,
							0.5,
							A2(
								$author$project$Rules$sz,
								2,
								_Utils_update(
									$author$project$Rules$eqi,
									{col: $author$project$Util$Secondary}))))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 5, $author$project$Rules$hexv),
					A2(
						$author$project$Rules$rto,
						120,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$rto,
					60,
					A2(
						$author$project$Rules$sc,
						0.5,
						A2(
							$author$project$Rules$sz,
							2,
							_Utils_update(
								$author$project$Rules$eqi,
								{col: $author$project$Util$Secondary}))))
				]),
			anchor: $author$project$Rules$hexv,
			bounds: _Utils_Tuple2(
				{x: -2, y: -1},
				{x: 5, y: 4})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(1, 1),
			open: _List_fromArray(
				[$author$project$Rules$hexv]),
			rules: _List_fromArray(
				[ruleHex1, ruleTri1, ruleTri2, ruleHex2])
		});
}();
var $author$project$Shapes$dodecagon = {
	angles: _List_fromArray(
		[150, 150, 150, 150, 150, 150, 150, 150, 150, 150, 150, 150]),
	lengths: _List_fromArray(
		[1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1]),
	origin: {x: 0, y: 0},
	rotation: 30
};
var $author$project$Rules$dod = {
	centre: {
		x: 0.5 + ($elm$core$Basics$sqrt(3) / 2),
		y: 0.5 + ($elm$core$Basics$sqrt(3) / 2)
	},
	col: $author$project$Util$Primary,
	dist: 1 + ($elm$core$Basics$sqrt(3) / 2),
	poly: $author$project$Shapes$dodecagon,
	scale: 1
};
var $author$project$RuleBased$Semiregular$truncatedHexagonalTess = function () {
	var rule3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2(
						$author$project$Util$sub,
						A2($author$project$Rules$pt, 1, $author$project$Rules$dod),
						A2($author$project$Rules$pt, 8, $author$project$Rules$dod)),
					A3($author$project$Rules$rt, $author$project$Rules$dod.centre, 30, $author$project$Rules$dod)),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 4, $author$project$Rules$dod),
					A2(
						$author$project$Rules$rto,
						-30,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Quart})))
				]),
			anchor: _Utils_update(
				$author$project$Rules$dod,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: 0, y: -4},
				{x: 4, y: 8})
		});
	var rule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					A3(
						$author$project$Rules$rt,
						$author$project$Rules$dod.centre,
						-90,
						_Utils_update(
							$author$project$Rules$dod,
							{col: $author$project$Util$Secondary})))
				]),
			anchor: _Utils_update(
				$author$project$Rules$eqi,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: 0, y: -1},
				{x: 4, y: 5})
		});
	var rule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 1, $author$project$Rules$dod),
					A2(
						$author$project$Rules$rto,
						60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, $author$project$Rules$dod),
					_Utils_update(
						$author$project$Rules$eqi,
						{col: $author$project$Util$Ternary})),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 5, $author$project$Rules$dod),
					A2(
						$author$project$Rules$rto,
						-60,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 7, $author$project$Rules$dod),
					A2(
						$author$project$Rules$rto,
						-120,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 9, $author$project$Rules$dod),
					A2(
						$author$project$Rules$rto,
						180,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 11, $author$project$Rules$dod),
					A2(
						$author$project$Rules$rto,
						120,
						_Utils_update(
							$author$project$Rules$eqi,
							{col: $author$project$Util$Ternary})))
				]),
			anchor: $author$project$Rules$dod,
			bounds: _Utils_Tuple2(
				{x: -1.5, y: -1},
				{x: 5, y: 5})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(2, 2),
			open: _List_fromArray(
				[$author$project$Rules$dod]),
			rules: _List_fromArray(
				[rule1, rule2, rule3]),
			size: 15
		});
}();
var $author$project$Shapes$octagon = {
	angles: _List_fromArray(
		[135, 135, 135, 135, 135, 135, 135, 135]),
	lengths: _List_fromArray(
		[1, 1, 1, 1, 1, 1, 1, 1]),
	origin: {x: 0, y: 0},
	rotation: 0
};
var $author$project$Rules$oct = {
	centre: {
		x: 0.5,
		y: 0.5 + $elm$core$Basics$sqrt(0.5)
	},
	col: $author$project$Util$Primary,
	dist: 0.5 + $elm$core$Basics$sqrt(0.5),
	poly: $author$project$Shapes$octagon,
	scale: 1
};
var $author$project$RuleBased$Semiregular$truncatedSquareTess = function () {
	var rule4 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 5, $author$project$Rules$oct),
					_Utils_update(
						$author$project$Rules$oct,
						{col: $author$project$Util$Secondary})),
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 5, $author$project$Rules$oct)),
					_Utils_update(
						$author$project$Rules$oct,
						{col: $author$project$Util$Secondary}))
				]),
			anchor: $author$project$Rules$oct,
			bounds: _Utils_Tuple2(
				{x: -1, y: -2.2},
				{x: 3, y: 6.8})
		});
	var rule3 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Rules$pt,
							2,
							A2($author$project$Rules$rto, 45, $author$project$Rules$squ)),
						$author$project$Rules$oct)),
					A2(
					$author$project$Rules$tr,
					{x: -1, y: 0},
					A2(
						$author$project$Rules$tr,
						$author$project$Util$neg(
							A2(
								$author$project$Rules$pt,
								2,
								A2($author$project$Rules$rto, 45, $author$project$Rules$squ))),
						$author$project$Rules$oct))
				]),
			anchor: _Utils_update(
				$author$project$Rules$oct,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: -2.8, y: 0},
				{x: 6.8, y: 3})
		});
	var rule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					A2(
						$author$project$Rules$tr,
						A2(
							$author$project$Rules$pt,
							2,
							A2($author$project$Rules$rto, 45, $author$project$Rules$squ)),
						_Utils_update(
							$author$project$Rules$oct,
							{col: $author$project$Util$Secondary}))),
					A2(
					$author$project$Rules$tr,
					{x: -1, y: 0},
					A2(
						$author$project$Rules$tr,
						$author$project$Util$neg(
							A2(
								$author$project$Rules$pt,
								2,
								A2($author$project$Rules$rto, 45, $author$project$Rules$squ))),
						_Utils_update(
							$author$project$Rules$oct,
							{col: $author$project$Util$Secondary})))
				]),
			anchor: $author$project$Rules$oct,
			bounds: _Utils_Tuple2(
				{x: -2.8, y: 0},
				{x: 6.8, y: 3})
		});
	var rule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					A2(
						$author$project$Rules$rto,
						45,
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$rto,
					-135,
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: $author$project$Rules$oct,
			bounds: _Utils_Tuple2(
				{x: -1.5, y: -0.5},
				{x: 4, y: 3})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			open: _List_fromArray(
				[$author$project$Rules$oct]),
			rules: _List_fromArray(
				[rule1, rule2, rule4, rule3]),
			size: 15
		});
}();
var $author$project$RuleBased$Semiregular$truncatedTriHexagonalTess = function () {
	var squRule2 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					$author$project$Util$neg(
						A2($author$project$Rules$pt, 8, $author$project$Rules$dod)),
					$author$project$Rules$dod)
				]),
			anchor: _Utils_update(
				$author$project$Rules$squ,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: -2, y: -3},
				{x: 5, y: 4})
		});
	var squRule1 = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 1, y: 0},
					_Utils_update(
						$author$project$Rules$hex,
						{col: $author$project$Util$Secondary})),
					A2(
					$author$project$Rules$tr,
					{x: 0, y: 1},
					A2(
						$author$project$Rules$tr,
						$author$project$Util$neg(
							A2($author$project$Rules$pt, 2, $author$project$Rules$hex)),
						A2(
							$author$project$Rules$rto,
							60,
							_Utils_update(
								$author$project$Rules$hex,
								{col: $author$project$Util$Secondary}))))
				]),
			anchor: _Utils_update(
				$author$project$Rules$squ,
				{col: $author$project$Util$Ternary}),
			bounds: _Utils_Tuple2(
				{x: -2, y: -1},
				{x: 5, y: 3})
		});
	var hexRule = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 3, $author$project$Rules$hex),
					A2(
						$author$project$Rules$rto,
						-60,
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					{x: -1, y: 0},
					_Utils_update(
						$author$project$Rules$squ,
						{col: $author$project$Util$Ternary}))
				]),
			anchor: _Utils_update(
				$author$project$Rules$hex,
				{col: $author$project$Util$Secondary}),
			bounds: _Utils_Tuple2(
				{x: -2, y: 0},
				{x: 5, y: 3})
		});
	var dodRule = _Utils_update(
		$author$project$Rules$r,
		{
			additions: _List_fromArray(
				[
					A2(
					$author$project$Rules$tr,
					{x: 0, y: -1},
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 1, $author$project$Rules$dod),
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Ternary})))
				]),
			anchor: $author$project$Rules$dod,
			bounds: _Utils_Tuple2(
				{x: -1, y: -1.5},
				{x: 5, y: 5})
		});
	return _Utils_update(
		$author$project$Rules$t,
		{
			margin: _Utils_Tuple2(2, 1),
			open: _List_fromArray(
				[
					$author$project$Rules$dod,
					A2(
					$author$project$Rules$tr,
					{x: 0, y: -1},
					A2(
						$author$project$Rules$tr,
						A2($author$project$Rules$pt, 1, $author$project$Rules$dod),
						_Utils_update(
							$author$project$Rules$squ,
							{col: $author$project$Util$Ternary}))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 5, $author$project$Rules$dod),
					A2(
						$author$project$Rules$rto,
						-30,
						A3(
							$author$project$Rules$rt,
							$author$project$Rules$squ.centre,
							-90,
							_Utils_update(
								$author$project$Rules$squ,
								{col: $author$project$Util$Ternary})))),
					A2(
					$author$project$Rules$tr,
					A2($author$project$Rules$pt, 9, $author$project$Rules$dod),
					A2(
						$author$project$Rules$rto,
						-150,
						A3(
							$author$project$Rules$rt,
							$author$project$Rules$squ.centre,
							-90,
							_Utils_update(
								$author$project$Rules$squ,
								{col: $author$project$Util$Ternary}))))
				]),
			rules: _List_fromArray(
				[dodRule, squRule1, hexRule, squRule2]),
			size: 15
		});
}();
var $author$project$RuleBased$Semiregular$semiregularTesselations = _List_fromArray(
	[
		_Utils_Tuple2('Truncated Square', $author$project$RuleBased$Semiregular$truncatedSquareTess),
		_Utils_Tuple2('Truncated Hexagonal', $author$project$RuleBased$Semiregular$truncatedHexagonalTess),
		_Utils_Tuple2('Trihexagonal', $author$project$RuleBased$Semiregular$triHexagonalTess),
		_Utils_Tuple2('Rhombitrihexagonal', $author$project$RuleBased$Semiregular$rhombiTriHexagonalTess),
		_Utils_Tuple2('Truncated Trihexagonal', $author$project$RuleBased$Semiregular$truncatedTriHexagonalTess),
		_Utils_Tuple2('Snub Trihexagonal', $author$project$RuleBased$Semiregular$snubTriHexagonalTess),
		_Utils_Tuple2('Snub Square', $author$project$RuleBased$Semiregular$snubSquareTess),
		_Utils_Tuple2('Elongated Triangular', $author$project$RuleBased$Semiregular$elongatedTriangularTess)
	]);
var $author$project$Main$categoryTessellations = _List_fromArray(
	[
		_Utils_Tuple2('Regular', $author$project$RuleBased$Regular$regularTesselations),
		_Utils_Tuple2('Isogonal', $author$project$RuleBased$Isogonal$isogonalTesselations),
		_Utils_Tuple2('Semiregular', $author$project$RuleBased$Semiregular$semiregularTesselations),
		_Utils_Tuple2('Laves', $author$project$RuleBased$Laves$lavesTesselations),
		_Utils_Tuple2('Fractal', $author$project$RuleBased$Fractal$fractalTesselations),
		_Utils_Tuple2('Pentagonal', $author$project$RuleBased$Pentagonal$pentagonalTesselations)
	]);
var $author$project$Main$tessellations = A2($elm$core$List$concatMap, $elm$core$Tuple$second, $author$project$Main$categoryTessellations);
var $author$project$Main$tessDict = $elm$core$Dict$fromList($author$project$Main$tessellations);
var $author$project$Main$currentSvg = F4(
	function (model, animated, w, h) {
		var _v0 = A2($elm$core$Dict$get, model.selectedTess, $author$project$Main$tessDict);
		if (_v0.$ === 'Nothing') {
			return A2($elm$html$Html$div, _List_Nil, _List_Nil);
		} else {
			var tess = _v0.a;
			return A4($author$project$Main$showTess, tess, animated, w, h);
		}
	});
var $elm$json$Json$Encode$string = _Json_wrap;
var $author$project$Main$downloadSvg = _Platform_outgoingPort('downloadSvg', $elm$json$Json$Encode$string);
var $elm$core$Basics$always = F2(
	function (a, _v0) {
		return a;
	});
var $author$project$Main$run = function (m) {
	return A2(
		$elm$core$Task$perform,
		$elm$core$Basics$always(m),
		$elm$core$Task$succeed(_Utils_Tuple0));
};
var $elm$json$Json$Encode$list = F2(
	function (func, entries) {
		return _Json_wrap(
			A3(
				$elm$core$List$foldl,
				_Json_addEntry(func),
				_Json_emptyArray(_Utils_Tuple0),
				entries));
	});
var $author$project$Main$setCategories = _Platform_outgoingPort(
	'setCategories',
	$elm$json$Json$Encode$list($elm$json$Json$Encode$string));
var $author$project$Main$setLocal = _Platform_outgoingPort(
	'setLocal',
	function ($) {
		var a = $.a;
		var b = $.b;
		return A2(
			$elm$json$Json$Encode$list,
			$elm$core$Basics$identity,
			_List_fromArray(
				[
					$elm$json$Json$Encode$string(a),
					$elm$json$Json$Encode$string(b)
				]));
	});
var $elm$core$List$member = F2(
	function (x, xs) {
		return A2(
			$elm$core$List$any,
			function (a) {
				return _Utils_eq(a, x);
			},
			xs);
	});
var $elm$core$Basics$neq = _Utils_notEqual;
var $author$project$Main$toggle = F2(
	function (x, xs) {
		return A2($elm$core$List$member, x, xs) ? A2(
			$elm$core$List$filter,
			function (y) {
				return !_Utils_eq(y, x);
			},
			xs) : A2($elm$core$List$cons, x, xs);
	});
var $author$project$Main$update = F2(
	function (msg, model) {
		switch (msg.$) {
			case 'SelectTess':
				var tessName = msg.a;
				return _Utils_Tuple2(
					_Utils_update(
						model,
						{selectedTess: tessName}),
					$author$project$Main$run(
						A2($author$project$Main$SetLocal, 'tess-tessellation', tessName)));
			case 'ToggleCategory':
				var cat = msg.a;
				return _Utils_Tuple2(
					_Utils_update(
						model,
						{
							toggledCategories: A2($author$project$Main$toggle, cat, model.toggledCategories)
						}),
					$author$project$Main$setCategories(
						A2($author$project$Main$toggle, cat, model.toggledCategories)));
			case 'SelectTheme':
				var theme = msg.a;
				return _Utils_Tuple2(
					_Utils_update(
						model,
						{selectedTheme: theme}),
					$author$project$Main$run(
						A2($author$project$Main$SetLocal, 'tess-theme', theme)));
			case 'PickStroke':
				var color = msg.a;
				return _Utils_Tuple2(
					_Utils_update(
						model,
						{customStroke: color}),
					$author$project$Main$run(
						A2($author$project$Main$SetLocal, 'tess-stroke-col', color)));
			case 'PickPrimary':
				var color = msg.a;
				return _Utils_Tuple2(
					_Utils_update(
						model,
						{customPrimary: color}),
					$author$project$Main$run(
						A2($author$project$Main$SetLocal, 'tess-primary', color)));
			case 'PickSecondary':
				var color = msg.a;
				return _Utils_Tuple2(
					_Utils_update(
						model,
						{customSecondary: color}),
					$author$project$Main$run(
						A2($author$project$Main$SetLocal, 'tess-secondary', color)));
			case 'PickTernary':
				var color = msg.a;
				return _Utils_Tuple2(
					_Utils_update(
						model,
						{customTernary: color}),
					$author$project$Main$run(
						A2($author$project$Main$SetLocal, 'tess-ternary', color)));
			case 'PickQuart':
				var color = msg.a;
				return _Utils_Tuple2(
					_Utils_update(
						model,
						{customQuart: color}),
					$author$project$Main$run(
						A2($author$project$Main$SetLocal, 'tess-quart', color)));
			case 'DownloadSvg':
				return _Utils_Tuple2(
					_Utils_update(
						model,
						{
							downloadData: A4($author$project$Main$currentSvg, model, false, 1920, 1080)
						}),
					$author$project$Main$run($author$project$Main$TriggerDownloadPort));
			case 'TriggerDownloadPort':
				return _Utils_Tuple2(
					model,
					$author$project$Main$downloadSvg(model.selectedTess + (' ' + model.selectedTheme)));
			case 'SetLocal':
				var key = msg.a;
				var val = msg.b;
				return _Utils_Tuple2(
					model,
					$author$project$Main$setLocal(
						_Utils_Tuple2(key, val)));
			case 'RunAnimation':
				return _Utils_Tuple2(
					_Utils_update(
						model,
						{animated: true, animationKey: model.animationKey + 1}),
					$elm$core$Platform$Cmd$none);
			default:
				return _Utils_Tuple2(
					_Utils_update(
						model,
						{stroke: !model.stroke}),
					$author$project$Main$run(
						A2(
							$author$project$Main$SetLocal,
							'tess-stroke',
							model.stroke ? 'false' : 'true')));
		}
	});
var $elm$html$Html$Attributes$stringProperty = F2(
	function (key, string) {
		return A2(
			_VirtualDom_property,
			key,
			$elm$json$Json$Encode$string(string));
	});
var $elm$html$Html$Attributes$class = $elm$html$Html$Attributes$stringProperty('className');
var $elm$html$Html$Attributes$id = $elm$html$Html$Attributes$stringProperty('id');
var $elm$virtual_dom$VirtualDom$map = _VirtualDom_map;
var $elm$html$Html$map = $elm$virtual_dom$VirtualDom$map;
var $elm$virtual_dom$VirtualDom$style = _VirtualDom_style;
var $elm$html$Html$Attributes$style = $elm$virtual_dom$VirtualDom$style;
var $author$project$Main$downloadDisplay = function (model) {
	return A2(
		$elm$html$Html$div,
		_List_fromArray(
			[
				$elm$html$Html$Attributes$id('tilingDownload'),
				A2($elm$html$Html$Attributes$style, 'display', 'none')
			]),
		_List_fromArray(
			[
				A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						$elm$html$Html$Attributes$id('tess')
					]),
				_List_fromArray(
					[
						A2($elm$html$Html$map, $elm$core$Basics$never, model.downloadData)
					]))
			]));
};
var $elm$html$Html$h2 = _VirtualDom_node('h2');
var $elm$svg$Svg$circle = $elm$svg$Svg$trustedNode('circle');
var $elm$svg$Svg$Attributes$cx = _VirtualDom_attribute('cx');
var $elm$svg$Svg$Attributes$cy = _VirtualDom_attribute('cy');
var $elm$svg$Svg$Attributes$r = _VirtualDom_attribute('r');
var $author$project$Polygon$pointSvg = F4(
	function (p, size, origin, rad) {
		return A2(
			$elm$svg$Svg$circle,
			_List_fromArray(
				[
					$elm$svg$Svg$Attributes$cx(
					$elm$core$String$fromFloat(origin.x + (p.x * size))),
					$elm$svg$Svg$Attributes$cy(
					$elm$core$String$fromFloat(origin.y + (p.y * size))),
					$elm$svg$Svg$Attributes$r(
					$elm$core$String$fromFloat(rad))
				]),
			_List_Nil);
	});
var $author$project$Polygon$strokePolygonSvg = F4(
	function (poly, size, origin, w) {
		var svgPoints = A2(
			$elm$core$String$join,
			' ',
			A2(
				$elm$core$List$map,
				function (p) {
					return $elm$core$String$fromFloat(p.x) + (',' + $elm$core$String$fromFloat(p.y));
				},
				A2(
					$author$project$Polygon$drawAt,
					origin,
					A2(
						$author$project$Polygon$scaleWith,
						size,
						$author$project$Polygon$asPoints(poly)))));
		return A2(
			$elm$svg$Svg$polygon,
			_List_fromArray(
				[
					$elm$svg$Svg$Attributes$points(svgPoints),
					$elm$svg$Svg$Attributes$fill('none'),
					$elm$svg$Svg$Attributes$strokeWidth(
					$elm$core$String$fromFloat(w))
				]),
			_List_Nil);
	});
var $author$project$Rules$renderRule = function (_v0) {
	var anchor = _v0.anchor;
	var additions = _v0.additions;
	var bounds = _v0.bounds;
	var subdivide = _v0.subdivide;
	var extraAnchor = A4(
		$author$project$Polygon$strokePolygonSvg,
		$author$project$Rules$rescale(anchor).poly,
		1,
		{x: 0, y: 0},
		0.08);
	var anchorSvgs = _List_fromArray(
		[
			A5(
			$author$project$Polygon$polygonSvg,
			$author$project$Rules$rescale(anchor).poly,
			1,
			{x: 0, y: 0},
			anchor.col,
			0.08),
			A4(
			$author$project$Polygon$pointSvg,
			anchor.centre,
			1,
			{x: 0, y: 0},
			0.04)
		]);
	var addSvgs = A2(
		$elm$core$List$concatMap,
		function (addition) {
			return _List_fromArray(
				[
					A5(
					$author$project$Polygon$polygonSvg,
					addition.poly,
					1,
					{x: 0, y: 0},
					addition.col,
					0.04),
					A4(
					$author$project$Polygon$pointSvg,
					addition.centre,
					1,
					{x: 0, y: 0},
					0.04)
				]);
		},
		A2($elm$core$List$map, $author$project$Rules$rescale, additions));
	var _v1 = bounds;
	var tl1 = _v1.a;
	var br1 = _v1.b;
	var br = A2(
		$author$project$Util$add,
		br1,
		{x: 0.8, y: 0.8});
	var tl = A2(
		$author$project$Util$sub,
		tl1,
		{x: 0.4, y: 0.4});
	return A2(
		$elm$svg$Svg$svg,
		_List_fromArray(
			[
				$elm$svg$Svg$Attributes$viewBox(
				$elm$core$String$fromFloat(tl.x) + (' ' + ($elm$core$String$fromFloat(tl.y) + (' ' + ($elm$core$String$fromFloat(br.x) + (' ' + $elm$core$String$fromFloat(br.y))))))),
				$elm$svg$Svg$Attributes$width('200'),
				$elm$svg$Svg$Attributes$height('200')
			]),
		subdivide ? _Utils_ap(
			anchorSvgs,
			_Utils_ap(
				addSvgs,
				_List_fromArray(
					[extraAnchor]))) : _Utils_ap(addSvgs, anchorSvgs));
};
var $author$project$Main$rulesDisplay = function (model) {
	return A2(
		$elm$html$Html$div,
		_List_fromArray(
			[
				$elm$html$Html$Attributes$id('rulesContainer')
			]),
		_List_fromArray(
			[
				A2(
				$elm$html$Html$h2,
				_List_Nil,
				_List_fromArray(
					[
						$elm$html$Html$text('Rules')
					])),
				A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						$elm$html$Html$Attributes$id('rules')
					]),
				function () {
					var _v0 = A2($elm$core$Dict$get, model.selectedTess, $author$project$Main$tessDict);
					if (_v0.$ === 'Nothing') {
						return _List_Nil;
					} else {
						var tess = _v0.a;
						return A2(
							$elm$core$List$map,
							function (r) {
								return $author$project$Rules$renderRule(r);
							},
							tess.rules);
					}
				}())
			]));
};
var $author$project$Main$DownloadSvg = {$: 'DownloadSvg'};
var $author$project$Main$RunAnimation = {$: 'RunAnimation'};
var $elm$html$Html$button = _VirtualDom_node('button');
var $elm$virtual_dom$VirtualDom$Normal = function (a) {
	return {$: 'Normal', a: a};
};
var $elm$virtual_dom$VirtualDom$on = _VirtualDom_on;
var $elm$html$Html$Events$on = F2(
	function (event, decoder) {
		return A2(
			$elm$virtual_dom$VirtualDom$on,
			event,
			$elm$virtual_dom$VirtualDom$Normal(decoder));
	});
var $elm$html$Html$Events$onClick = function (msg) {
	return A2(
		$elm$html$Html$Events$on,
		'click',
		$elm$json$Json$Decode$succeed(msg));
};
var $elm$html$Html$span = _VirtualDom_node('span');
var $author$project$Main$settingsMenu = function (model) {
	return A2(
		$elm$html$Html$div,
		_List_fromArray(
			[
				$elm$html$Html$Attributes$id('settingsContainer')
			]),
		_List_fromArray(
			[
				A2(
				$elm$html$Html$button,
				_List_fromArray(
					[
						$elm$html$Html$Attributes$class('btn'),
						$elm$html$Html$Attributes$class('action-btn'),
						$elm$html$Html$Events$onClick($author$project$Main$RunAnimation),
						$elm$html$Html$Attributes$class('theme' + model.selectedTheme)
					]),
				_List_fromArray(
					[
						A2(
						$elm$html$Html$span,
						_List_fromArray(
							[
								$elm$html$Html$Attributes$class('icon')
							]),
						_List_fromArray(
							[
								$elm$html$Html$text('|>')
							])),
						A2(
						$elm$html$Html$span,
						_List_fromArray(
							[
								$elm$html$Html$Attributes$class('tooltip')
							]),
						_List_fromArray(
							[
								$elm$html$Html$text('Run animation')
							]))
					])),
				A2(
				$elm$html$Html$button,
				_List_fromArray(
					[
						$elm$html$Html$Attributes$class('btn'),
						$elm$html$Html$Attributes$class('action-btn'),
						$elm$html$Html$Events$onClick($author$project$Main$DownloadSvg),
						$elm$html$Html$Attributes$class('theme' + model.selectedTheme)
					]),
				_List_fromArray(
					[
						A2(
						$elm$html$Html$span,
						_List_fromArray(
							[
								$elm$html$Html$Attributes$class('icon'),
								$elm$html$Html$Attributes$class('overline')
							]),
						_List_fromArray(
							[
								$elm$html$Html$text('v')
							])),
						A2(
						$elm$html$Html$span,
						_List_fromArray(
							[
								$elm$html$Html$Attributes$class('tooltip')
							]),
						_List_fromArray(
							[
								$elm$html$Html$text('Download SVG')
							]))
					]))
			]));
};
var $elm$virtual_dom$VirtualDom$keyedNode = function (tag) {
	return _VirtualDom_keyedNode(
		_VirtualDom_noScript(tag));
};
var $elm$html$Html$Keyed$node = $elm$virtual_dom$VirtualDom$keyedNode;
var $author$project$Main$tessDisplay = function (model) {
	return A2(
		$elm$html$Html$div,
		_List_fromArray(
			[
				$elm$html$Html$Attributes$id('tessContainer')
			]),
		_List_fromArray(
			[
				A2(
				$elm$html$Html$h2,
				_List_fromArray(
					[
						$elm$html$Html$Attributes$id('tess-text')
					]),
				_List_fromArray(
					[
						$elm$html$Html$text(model.selectedTess + ' Tessellation')
					])),
				A3(
				$elm$html$Html$Keyed$node,
				'div',
				_List_fromArray(
					[
						$elm$html$Html$Attributes$id('tess')
					]),
				_List_fromArray(
					[
						_Utils_Tuple2(
						$elm$core$String$fromInt(model.animationKey),
						A2(
							$elm$html$Html$map,
							$elm$core$Basics$never,
							A4($author$project$Main$currentSvg, model, model.animated, 800, 800)))
					]))
			]));
};
var $author$project$Main$ToggleCategory = function (a) {
	return {$: 'ToggleCategory', a: a};
};
var $author$project$Main$categoryOption = F2(
	function (category, model) {
		return A2(
			$elm$html$Html$a,
			_List_fromArray(
				[
					$elm$html$Html$Attributes$class('categoryTitle'),
					$elm$html$Html$Events$onClick(
					$author$project$Main$ToggleCategory(category))
				]),
			_List_fromArray(
				[
					$elm$html$Html$text(
					A2($elm$core$List$member, category, model.toggledCategories) ? ('∨ ' + category) : ('> ' + category))
				]));
	});
var $author$project$Main$SelectTess = function (a) {
	return {$: 'SelectTess', a: a};
};
var $author$project$Main$tessOption = F2(
	function (tessName, model) {
		return A2(
			$elm$html$Html$a,
			_List_fromArray(
				[
					$elm$html$Html$Attributes$class('menuItem'),
					$elm$html$Html$Attributes$class(
					_Utils_eq(model.selectedTess, tessName) ? 'selected' : ''),
					$elm$html$Html$Events$onClick(
					$author$project$Main$SelectTess(tessName))
				]),
			_List_fromArray(
				[
					$elm$html$Html$text(tessName)
				]));
	});
var $author$project$Main$tessMenu = function (model) {
	return A2(
		$elm$html$Html$div,
		_List_fromArray(
			[
				$elm$html$Html$Attributes$id('menuContainer')
			]),
		_List_fromArray(
			[
				A2(
				$elm$html$Html$div,
				_List_fromArray(
					[
						$elm$html$Html$Attributes$id('menuContent')
					]),
				A2(
					$elm$core$List$map,
					function (_v0) {
						var cat = _v0.a;
						var tessOptions = _v0.b;
						return A2(
							$elm$html$Html$div,
							_List_fromArray(
								[
									$elm$html$Html$Attributes$class('categoryContainer'),
									A2($elm$core$List$member, cat, model.toggledCategories) ? $elm$html$Html$Attributes$class('shownCategory') : $elm$html$Html$Attributes$class('hiddenCategory')
								]),
							A2(
								$elm$core$List$cons,
								A2($author$project$Main$categoryOption, cat, model),
								A2(
									$elm$core$List$map,
									function (t) {
										return A2($author$project$Main$tessOption, t, model);
									},
									A2($elm$core$List$map, $elm$core$Tuple$first, tessOptions))));
					},
					$author$project$Main$categoryTessellations))
			]));
};
var $author$project$Util$Stroke = {$: 'Stroke'};
var $author$project$Main$ToggleStroke = {$: 'ToggleStroke'};
var $author$project$Main$PickPrimary = function (a) {
	return {$: 'PickPrimary', a: a};
};
var $author$project$Main$PickQuart = function (a) {
	return {$: 'PickQuart', a: a};
};
var $author$project$Main$PickSecondary = function (a) {
	return {$: 'PickSecondary', a: a};
};
var $author$project$Main$PickStroke = function (a) {
	return {$: 'PickStroke', a: a};
};
var $author$project$Main$PickTernary = function (a) {
	return {$: 'PickTernary', a: a};
};
var $elm$html$Html$input = _VirtualDom_node('input');
var $elm$html$Html$label = _VirtualDom_node('label');
var $elm$html$Html$Attributes$name = $elm$html$Html$Attributes$stringProperty('name');
var $elm$html$Html$Events$alwaysStop = function (x) {
	return _Utils_Tuple2(x, true);
};
var $elm$virtual_dom$VirtualDom$MayStopPropagation = function (a) {
	return {$: 'MayStopPropagation', a: a};
};
var $elm$html$Html$Events$stopPropagationOn = F2(
	function (event, decoder) {
		return A2(
			$elm$virtual_dom$VirtualDom$on,
			event,
			$elm$virtual_dom$VirtualDom$MayStopPropagation(decoder));
	});
var $elm$json$Json$Decode$at = F2(
	function (fields, decoder) {
		return A3($elm$core$List$foldr, $elm$json$Json$Decode$field, decoder, fields);
	});
var $elm$html$Html$Events$targetValue = A2(
	$elm$json$Json$Decode$at,
	_List_fromArray(
		['target', 'value']),
	$elm$json$Json$Decode$string);
var $elm$html$Html$Events$onInput = function (tagger) {
	return A2(
		$elm$html$Html$Events$stopPropagationOn,
		'input',
		A2(
			$elm$json$Json$Decode$map,
			$elm$html$Html$Events$alwaysStop,
			A2($elm$json$Json$Decode$map, tagger, $elm$html$Html$Events$targetValue)));
};
var $elm$html$Html$Attributes$type_ = $elm$html$Html$Attributes$stringProperty('type');
var $elm$html$Html$Attributes$value = $elm$html$Html$Attributes$stringProperty('value');
var $author$project$Main$colorPicker = F3(
	function (colorType, labelText, model) {
		return A2(
			$elm$html$Html$label,
			_List_fromArray(
				[
					$elm$html$Html$Attributes$class('customColor')
				]),
			_List_fromArray(
				[
					A2(
					$elm$html$Html$input,
					_List_fromArray(
						[
							$elm$html$Html$Attributes$type_('color'),
							$elm$html$Html$Attributes$name('color-picker'),
							$elm$html$Html$Attributes$value(
							function () {
								switch (colorType.$) {
									case 'Primary':
										return model.customPrimary;
									case 'Secondary':
										return model.customSecondary;
									case 'Ternary':
										return model.customTernary;
									case 'Quart':
										return model.customQuart;
									default:
										return model.customStroke;
								}
							}()),
							$elm$html$Html$Events$onInput(
							function (value) {
								switch (colorType.$) {
									case 'Primary':
										return $author$project$Main$PickPrimary(value);
									case 'Secondary':
										return $author$project$Main$PickSecondary(value);
									case 'Ternary':
										return $author$project$Main$PickTernary(value);
									case 'Quart':
										return $author$project$Main$PickQuart(value);
									default:
										return $author$project$Main$PickStroke(value);
								}
							})
						]),
					_List_Nil),
					$elm$html$Html$text(labelText)
				]));
	});
var $author$project$Main$SelectTheme = function (a) {
	return {$: 'SelectTheme', a: a};
};
var $author$project$Main$themeOption = F2(
	function (themeName, model) {
		return A2(
			$elm$html$Html$a,
			_List_fromArray(
				[
					$elm$html$Html$Attributes$class('menuItem'),
					$elm$html$Html$Attributes$class(
					_Utils_eq(model.selectedTheme, themeName) ? 'selected' : ''),
					$elm$html$Html$Events$onClick(
					$author$project$Main$SelectTheme(themeName))
				]),
			_List_fromArray(
				[
					$elm$html$Html$text(themeName)
				]));
	});
var $author$project$Main$themeOptions = _List_fromArray(
	['Forest', 'Aqua', 'Amethyst', 'Honey', 'Ruby', 'Custom']);
var $author$project$Main$themeMenu = function (model) {
	return A2(
		$elm$html$Html$div,
		_List_fromArray(
			[
				$elm$html$Html$Attributes$id('themeContainer')
			]),
		A2(
			$elm$core$List$cons,
			A2(
				$elm$html$Html$h2,
				_List_Nil,
				_List_fromArray(
					[
						A2(
						$elm$html$Html$div,
						_List_Nil,
						_List_fromArray(
							[
								$elm$html$Html$text('Theme'),
								A2(
								$elm$html$Html$button,
								_List_fromArray(
									[
										$elm$html$Html$Attributes$class('btn'),
										$elm$html$Html$Attributes$class('stroke-btn'),
										$elm$html$Html$Events$onClick($author$project$Main$ToggleStroke)
									]),
								_List_fromArray(
									[
										A2(
										$elm$html$Html$span,
										_List_fromArray(
											[
												$elm$html$Html$Attributes$class('icon')
											]),
										_List_fromArray(
											[
												$elm$html$Html$text(
												model.stroke ? '□' : '■')
											])),
										A2(
										$elm$html$Html$span,
										_List_fromArray(
											[
												$elm$html$Html$Attributes$class('tooltip')
											]),
										_List_fromArray(
											[
												$elm$html$Html$text(
												model.stroke ? 'Hide stroke' : 'Show stroke')
											]))
									]))
							]))
					])),
			_Utils_ap(
				A2(
					$elm$core$List$map,
					function (t) {
						return A2($author$project$Main$themeOption, t, model);
					},
					$author$project$Main$themeOptions),
				(model.selectedTheme === 'Custom') ? _List_fromArray(
					[
						A3($author$project$Main$colorPicker, $author$project$Util$Primary, 'Primary', model),
						A3($author$project$Main$colorPicker, $author$project$Util$Secondary, 'Secondary', model),
						A3($author$project$Main$colorPicker, $author$project$Util$Ternary, 'Ternary', model),
						A3($author$project$Main$colorPicker, $author$project$Util$Quart, 'Quart', model),
						A3($author$project$Main$colorPicker, $author$project$Util$Stroke, 'Stroke', model)
					]) : _List_Nil)));
};
var $author$project$Main$view = function (model) {
	return A2(
		$elm$html$Html$div,
		_List_fromArray(
			[
				$elm$html$Html$Attributes$id('container'),
				$elm$html$Html$Attributes$class('theme' + model.selectedTheme),
				$elm$html$Html$Attributes$class(
				model.stroke ? 'stroke-on' : '')
			]),
		_List_fromArray(
			[
				$author$project$Main$tessMenu(model),
				$author$project$Main$themeMenu(model),
				$author$project$Main$settingsMenu(model),
				$author$project$Main$rulesDisplay(model),
				$author$project$Main$tessDisplay(model),
				$author$project$Main$downloadDisplay(model)
			]));
};
var $author$project$Main$main = $elm$browser$Browser$element(
	{
		init: $author$project$Main$init,
		subscriptions: function (_v0) {
			return $elm$core$Platform$Sub$none;
		},
		update: $author$project$Main$update,
		view: $author$project$Main$view
	});
_Platform_export({'Main':{'init':$author$project$Main$main(
	A2(
		$elm$json$Json$Decode$andThen,
		function (theme) {
			return A2(
				$elm$json$Json$Decode$andThen,
				function (tessellation) {
					return A2(
						$elm$json$Json$Decode$andThen,
						function (ternary) {
							return A2(
								$elm$json$Json$Decode$andThen,
								function (strokeCol) {
									return A2(
										$elm$json$Json$Decode$andThen,
										function (stroke) {
											return A2(
												$elm$json$Json$Decode$andThen,
												function (secondary) {
													return A2(
														$elm$json$Json$Decode$andThen,
														function (quart) {
															return A2(
																$elm$json$Json$Decode$andThen,
																function (primary) {
																	return A2(
																		$elm$json$Json$Decode$andThen,
																		function (categories) {
																			return $elm$json$Json$Decode$succeed(
																				{categories: categories, primary: primary, quart: quart, secondary: secondary, stroke: stroke, strokeCol: strokeCol, ternary: ternary, tessellation: tessellation, theme: theme});
																		},
																		A2(
																			$elm$json$Json$Decode$field,
																			'categories',
																			$elm$json$Json$Decode$list($elm$json$Json$Decode$string)));
																},
																A2($elm$json$Json$Decode$field, 'primary', $elm$json$Json$Decode$string));
														},
														A2($elm$json$Json$Decode$field, 'quart', $elm$json$Json$Decode$string));
												},
												A2($elm$json$Json$Decode$field, 'secondary', $elm$json$Json$Decode$string));
										},
										A2($elm$json$Json$Decode$field, 'stroke', $elm$json$Json$Decode$bool));
								},
								A2($elm$json$Json$Decode$field, 'strokeCol', $elm$json$Json$Decode$string));
						},
						A2($elm$json$Json$Decode$field, 'ternary', $elm$json$Json$Decode$string));
				},
				A2($elm$json$Json$Decode$field, 'tessellation', $elm$json$Json$Decode$string));
		},
		A2($elm$json$Json$Decode$field, 'theme', $elm$json$Json$Decode$string)))(0)}});}(this));