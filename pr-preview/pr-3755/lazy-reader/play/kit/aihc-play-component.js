"use components";
export function instantiate(getCoreModule, imports, instantiateCore, options) {
  const WebAssembly = options?.shim?.globals?.WebAssembly ?? globalThis.WebAssembly;
  if (typeof instantiateCore === 'undefined') {
    if (typeof WebAssembly === 'undefined') throw new Error('no WebAssembly implementation is available: pass instantiateCore or options.shim.globals.WebAssembly');
    instantiateCore = (module, importObject) => WebAssembly.instantiate(module, importObject);
  }
  
  const emptyFunc = () => {};
  
  let dv = new DataView(new ArrayBuffer());
  const dataView = mem => dv.buffer === mem.buffer ? dv : dv = new DataView(mem.buffer);
  
  function toInt64(val) {
    const converted = BigInt(val)
    
    return BigInt.asIntN(64, converted);
  }
  
  
  function toUint64(val) {
    const converted = BigInt(val)
    
    return BigInt.asUintN(64, converted);
  }
  
  
  function toInt32(val) {
    
    return val >> 0;
  }
  
  
  function toUint16(val) {
    
    val >>>= 0;
    val %= 2 ** 16;
    return val;
  }
  
  
  function toUint32(val) {
    
    return val >>> 0;
  }
  
  
  function toUint8(val) {
    
    val >>>= 0;
    val %= 2 ** 8;
    return val;
  }
  
  const utf16Decoder = new TextDecoder('utf-16', { fatal: true, ignoreBOM: true });
  
  const isLE = new Uint8Array(new Uint16Array([1]).buffer)[0] === 1;
  
  function _utf16AllocateAndEncode(str, realloc, memory) {
    if (typeof str !== 'string') {
      throw new TypeError('expected a string, received [' + typeof str + ']');
    }
    const len = str.length;
    const ptr = realloc(0, 0, 2, len * 2);
    const out = new Uint16Array(memory.buffer, ptr, len);
    const put = isLE
    ? (i, ch) => { out[i] = ch; }
    : (i, ch) => { out[i] = (ch & 0xff) << 8 | ch >>> 8; };
    for (let i = 0; i < len; i++) {
      let ch = str.charCodeAt(i);
      if ((ch & 0xf800) === 0xd800) {
        if (ch < 0xdc00 && i + 1 < len && (str.charCodeAt(i + 1) & 0xfc00) === 0xdc00) {
          put(i++, ch);
          ch = str.charCodeAt(i);
        } else {
          // Unpaired surrogates are replaced, as when converting to a `USVString`
          ch = 0xfffd;
        }
      }
      put(i, ch);
    }
    return { ptr, len, codepoints: [...str].length };
  }
  
  const TEXT_DECODER_UTF8 = new TextDecoder('utf-8', { fatal: true, ignoreBOM: true });
  const TEXT_ENCODER_UTF8 = new TextEncoder();
  
  function _utf8AllocateAndEncode(s, realloc, memory) {
    if (typeof s !== 'string') {
      throw new TypeError('expected a string, received [' + typeof s + ']');
    }
    if (s.length === 0) { return { ptr: 1, len: 0 }; }
    // Compute the exact allocation size up front. Some older preview1
    // adapters only support an initial allocation, not a subsequent shrink.
    let len = 0;
    let codepoints = 0;
    for (let i = 0; i < s.length; i++) {
      const ch = s.charCodeAt(i);
      codepoints++;
      if (ch < 0x80) { len += 1; }
      else if (ch < 0x800) { len += 2; }
      else if (ch >= 0xd800 && ch <= 0xdbff &&
      i + 1 < s.length &&
      (s.charCodeAt(i + 1) & 0xfc00) === 0xdc00) {
        len += 4;
        i++;
      } else { len += 3; }
    }
    const ptr = realloc(0, 0, 1, len);
    const { read, written } = TEXT_ENCODER_UTF8.encodeInto(
    s,
    new Uint8Array(memory.buffer, ptr, len),
    );
    if (read !== s.length || written !== len) {
      throw new Error('failed to encode whole string');
    }
    const res = { ptr, len, codepoints };
    return res;
  }
  
  
  async function _utf8AllocateAndEncodeAsync(s, realloc, memory) {
    if (typeof s !== 'string') {
      throw new TypeError('expected a string, received [' + typeof s + ']');
    }
    if (s.length === 0) { return { ptr: 1, len: 0 }; }
    // Compute the exact allocation size up front. Some older preview1
    // adapters only support an initial allocation, not a subsequent shrink.
    let len = 0;
    let codepoints = 0;
    for (let i = 0; i < s.length; i++) {
      const ch = s.charCodeAt(i);
      codepoints++;
      if (ch < 0x80) { len += 1; }
      else if (ch < 0x800) { len += 2; }
      else if (ch >= 0xd800 && ch <= 0xdbff &&
      i + 1 < s.length &&
      (s.charCodeAt(i + 1) & 0xfc00) === 0xdc00) {
        len += 4;
        i++;
      } else { len += 3; }
    }
    const ptr = await realloc(0, 0, 1, len);
    const { read, written } = TEXT_ENCODER_UTF8.encodeInto(
    s,
    new Uint8Array(memory.buffer, ptr, len),
    );
    if (read !== s.length || written !== len) {
      throw new Error('failed to encode whole string');
    }
    const res = { ptr, len, codepoints };
    return res;
  }
  
  const T_FLAG = 1 << 30;
  const HANDLE_INDEX_SPACES = new Map();
  
  function getHandleIndexSpace(key) {
    let space = HANDLE_INDEX_SPACES.get(key);
    if (space === undefined) {
      // One index space per component instance (Canonical ABI
      // `inst.handles`): resource handles, waitables, waitable sets and
      // error contexts share it. Freed indices are reused LIFO, as
      // `Table.add` does. Index 0 is never a handle.
      space = {
        next: 1,
        free: [],
        alloc() { return this.free.length > 0 ? this.free.pop() : this.next++; },
        release(idx) { this.free.push(idx); },
      };
      HANDLE_INDEX_SPACES.set(key, space);
    }
    return space;
  }
  
  
  function rscTableCreateOwn(table, rep) {
    table._createdReps.add(rep);
    const handle = getHandleIndexSpace(table._componentIdx ?? table).alloc();
    table[handle << 1] = 0;
    table[(handle << 1) + 1] = rep | T_FLAG;
    return handle;
  }
  
  const RESOURCE_SCOPE_TASKS = new Map();
  const WebAssemblyRuntimeError = WebAssembly.RuntimeError;
  
  function rscTableRemove(table, handle) {
    const scope = table[handle << 1];
    const val = table[(handle << 1) + 1];
    const own = (val & T_FLAG) !== 0;
    const rep = val & ~T_FLAG;
    if (val === undefined || val === 0 || (scope & T_FLAG) !== 0) {
      throw new WebAssemblyRuntimeError(`unknown handle index ${handle}`);
    }
    if (own && scope !== 0) {
      throw new WebAssemblyRuntimeError('cannot remove owned resource while borrowed');
    }
    const borrowTask = own ? undefined : RESOURCE_SCOPE_TASKS.get(scope);
    // Mark the slot freed and give its index back to the instance's space.
    table[handle << 1] = T_FLAG;
    table[(handle << 1) + 1] = 0;
    getHandleIndexSpace(table._componentIdx ?? table).release(handle);
    borrowTask?.removeBorrowedHandle();
    return { rep, scope, own };
  }
  
  let RESOURCE_SCOPE_ID = 0;
  
  let curResourceBorrows = [];
  const ASYNC_STATE = new Map();
  
  function promiseWithResolvers() {
    if (Promise.withResolvers) {
      return Promise.withResolvers();
    } else {
      let resolve;
      let reject;
      const promise = new Promise((res, rej) => {
        resolve = res;
        reject = rej;
      });
      return { promise, resolve, reject };
    }
  }
  
  const _debugLog = (...args) => {
    if (!globalThis?.process?.env?.JCO_DEBUG) { return; }
    console.debug(...args);
  };
  
  class Waitable {
    #componentIdx;
    
    #pendingEventFn = null;
    
    #promise;
    #resolve;
    #reject;
    
    #waitableSet = null;
    
    #hasSyncWaiter = false;
    
    #idx = null; // to component-global waitables
    
    target;
    
    constructor(args) {
      const { componentIdx, target } = args;
      this.#componentIdx = componentIdx;
      this.target = args.target;
      this.#resetPromise();
    }
    
    componentIdx() { return this.#componentIdx; }
    isInSet() { return this.#waitableSet !== null; }
    
    idx() { return this.#idx; }
    setIdx(idx) {
      if (idx === 0) { throw new Error("waitable idx cannot be zero"); }
      this.#idx = idx;
    }
    
    setTarget(tgt) { this.target = tgt; }
    
    #resetPromise() {
      const { promise, resolve, reject } = promiseWithResolvers()
      this.#promise = promise;
      this.#resolve = resolve;
      this.#reject = reject;
    }
    
    resolve() { this.#resolve(); }
    reject(err) { this.#reject(err); }
    promise() { return this.#promise; }
    
    hasPendingEvent() {
      // _debugLog('[Waitable#hasPendingEvent()]', {
        //     componentIdx: this.#componentIdx,
        //     waitable: this,
        //     waitableSet: this.#waitableSet,
        //     hasPendingEvent: this.#pendingEventFn !== null,
        // });
        return this.#pendingEventFn !== null;
      }
      
      setPendingEvent(fn) {
        _debugLog('[Waitable#setPendingEvent()] args', {
          waitable: this,
          inSet: this.#waitableSet,
        });
        this.#pendingEventFn = fn;
      }
      
      getPendingEvent() {
        _debugLog('[Waitable#getPendingEvent()] args', {
          waitable: this,
          inSet: this.#waitableSet,
          hasPendingEvent: this.#pendingEventFn !== null,
        });
        if (this.#pendingEventFn === null) { return null; }
        const eventFn = this.#pendingEventFn;
        this.#pendingEventFn = null;
        const e = eventFn();
        this.#resetPromise();
        return e;
      }
      
      join(waitableSet) {
        _debugLog('[Waitable#join()] args', {
          waitable: this,
          waitableSet: waitableSet,
          isRemoval: waitableSet === null,
        });
        
        if (this.#waitableSet === undefined) {
          throw new TypeError('waitable set must be not be undefined');
        }
        
        if (this.#waitableSet) {
          this.#waitableSet.removeWaitable(this);
        }
        
        this.#waitableSet = waitableSet;
        
        if (waitableSet) {
          this.#waitableSet.addWaitable(this);
        }
      }
      
      drop() {
        _debugLog('[Waitable#drop()] args', {
          componentIdx: this.#componentIdx,
          waitable: this,
        });
        this.join(null);
      }
      
      async waitForPendingEvent(args) {
        const { cstate } = args;
        if (!cstate) { throw new TypeError('missing component state'); }
        
        if (this.#waitableSet !== null || this.#hasSyncWaiter) {
          throw new Error("waitable is already in a set/has a sync waiter");
        }
        this.#hasSyncWaiter = true;
        await cstate.waitUntil({
          cancellable: false,
          readyFn: () => this.hasPendingEvent(),
        });
        this.#hasSyncWaiter = false;
      }
      
    }
    const INSTANCE_FLAGS = new Map();
    const STORE_TRAP = { error: null };
    const STORE_ASYNC_STATE = { deadlockCheck: null, pendingHostOperations: 0 };
    
    function _checkForDeadlock() {
      if (STORE_ASYNC_STATE.deadlockCheck !== null || STORE_TRAP.error !== null) { return; }
      STORE_ASYNC_STATE.deadlockCheck = setTimeout(() => {
        STORE_ASYNC_STATE.deadlockCheck = null;
        if (STORE_TRAP.error !== null || STORE_ASYNC_STATE.pendingHostOperations > 0) { return; }
        
        const suspendedTasks = new Set();
        for (const state of ASYNC_STATE.values()) {
          if (state.hasPendingSchedulerWork()) {
            state.runTickLoop();
            return;
          }
          for (const meta of state.suspendedTaskMetas()) {
            suspendedTasks.add(meta.task);
          }
        }
        
        const unresolvedRoots = new Set();
        for (const task of suspendedTasks) {
          const root = task.getRootTask();
          if (!root.isResolvedState()) { unresolvedRoots.add(root); }
        }
        if (unresolvedRoots.size === 0) { return; }
        
        const err = new WebAssemblyRuntimeError('wasm trap: deadlock detected: event loop cannot make further progress');
        // Which tasks were waiting, and on whose behalf. The message stays
        // exactly what the Canonical ABI calls for, so this rides alongside
        // it: a deadlock reported from a real program is otherwise a bare
        // sentence, and the state that produced it is gone by the time
        // anyone reads the failure.
        err.deadlockDetail = {
          pendingHostOperations: STORE_ASYNC_STATE.pendingHostOperations,
          suspendedTasks: [...suspendedTasks].map((task) => ({
            taskID: task.id(),
            componentIdx: task.componentIdx(),
            state: task.taskState(),
            rootTaskID: task.getRootTask().id(),
          })),
          unresolvedRootTaskIDs: [...unresolvedRoots].map((root) => root.id()),
        };
        STORE_TRAP.error = err;
        for (const root of unresolvedRoots) {
          root.setErrored(err);
          root.reject(err);
        }
        for (const task of suspendedTasks) {
          if (!task.isResolvedState() && unresolvedRoots.has(task.getRootTask())) {
            task.setErrored(err);
            task.reject(err);
          }
        }
        // A deadlock is a trap of the whole store: no instance may be entered again.
        for (const state of ASYNC_STATE.values()) { state.markTrapped(err); }
        for (const state of ASYNC_STATE.values()) { state.abandonLockWaiters(); }
        for (const state of ASYNC_STATE.values()) { state.abandonAdmissionWaiters(); }
        for (const state of ASYNC_STATE.values()) { state.runTickLoop(); }
      }, 0);
    }
    
    const CORE_TRAP_MESSAGES = new Map([
    ['unreachable', "wasm trap: wasm `unreachable` instruction executed"],
    ['memory access out of bounds', "wasm trap: out of bounds memory access"],
    ['divide by zero', "wasm trap: integer divide by zero"],
    ['remainder by zero', "wasm trap: integer divide by zero"],
    ['divide result unrepresentable', "wasm trap: integer overflow"],
    ['float unrepresentable in integer range', "wasm trap: invalid conversion to integer"],
    ['table index is out of bounds', "wasm trap: undefined element: out of bounds table access"],
    ['function signature mismatch', "wasm trap: indirect call type mismatch"],
    ['call stack exhausted', "wasm trap: call stack exhausted"],
    ]);
    function _normalizeCoreTrap(err) {
      if (!(err instanceof WebAssemblyRuntimeError)) { return err; }
      const message = CORE_TRAP_MESSAGES.get(err.message);
      if (message !== undefined) { err.message = message; }
      return err;
    }
    
    class RepTable {
      // Sentinel marking a freed slot; the freelist link for a freed slot
      // lives in the odd cell. This keeps get()/contains()/remove() on freed
      // reps well-defined (previously they returned/corrupted freelist links).
      static FREE = Symbol('RepTable.free');
      
      #data = [0, null];
      #size = 0;
      #target;
      // An index space shared with the other handle kinds of a component
      // instance (see `getHandleIndexSpace`); without one, this table keeps
      // its own free list.
      #space = null;
      
      constructor(args) {
        this.target = args?.target;
        this.#space = args?.space ?? null;
      }
      
      data() { return this.#data; }
      
      insert(val) {
        if (this.#space !== null) {
          const rep = this.#space.alloc();
          this.#data[rep << 1] = val;
          this.#data[(rep << 1) + 1] = null;
          this.#size += 1;
          return rep;
        }
        _debugLog('[RepTable#insert()] args', { val, target: this.target });
        const freeIdx = this.#data[0];
        if (freeIdx === 0) {
          this.#data.push(val);
          this.#data.push(null);
          const rep = (this.#data.length >> 1) - 1;
          _debugLog('[RepTable#insert()] inserted', { val, target: this.target, rep });
          this.#size += 1;
          return rep;
        }
        const placementIdx = freeIdx << 1;
        if (this.#data[placementIdx] !== RepTable.FREE) {
          throw new Error('corrupt rep table freelist: head does not point at a freed slot');
        }
        this.#data[0] = this.#data[placementIdx + 1];
        this.#data[placementIdx] = val;
        this.#data[placementIdx + 1] = null;
        _debugLog('[RepTable#insert()] inserted', { val, target: this.target, rep: freeIdx });
        this.#size += 1;
        return freeIdx;
      }
      
      get(rep) {
        _debugLog('[RepTable#get()] args', { rep, target: this.target });
        if (rep === 0) { throw new WebAssemblyRuntimeError('invalid resource rep during get, (cannot be 0)'); }
        
        const baseIdx = rep << 1;
        const val = this.#data[baseIdx];
        if (val === RepTable.FREE) { return undefined; }
        return val;
      }
      
      contains(rep) {
        _debugLog('[RepTable#contains()] args', { rep, target: this.target });
        if (rep === 0) { throw new Error('invalid resource rep during contains, (cannot be 0)'); }
        
        const baseIdx = rep << 1;
        const val = this.#data[baseIdx];
        return val !== RepTable.FREE && !!val;
      }
      
      remove(rep) {
        _debugLog('[RepTable#remove()] args', { rep, target: this.target });
        if (rep === 0) { throw new Error('invalid resource rep during remove, (cannot be 0)'); }
        if (this.#space !== null) {
          const baseIdx = rep << 1;
          const val = this.#data[baseIdx];
          if (val === undefined || val === RepTable.FREE) {
            throw new WebAssemblyRuntimeError(`unknown handle index ${rep}`);
          }
          this.#data[baseIdx] = RepTable.FREE;
          this.#data[baseIdx + 1] = null;
          this.#size -= 1;
          this.#space.release(rep);
          return val;
        }
        if (this.#data.length === 2) { throw new Error('invalid'); }
        
        const baseIdx = rep << 1;
        if (baseIdx >= this.#data.length) {
          throw new Error(`invalid rep [${rep}] during remove, out of range`);
        }
        const val = this.#data[baseIdx];
        if (val === RepTable.FREE) {
          throw new WebAssemblyRuntimeError(`double removal of rep [${rep}] (already freed)`);
        }
        
        this.#data[baseIdx] = RepTable.FREE;
        this.#data[baseIdx + 1] = this.#data[0];
        this.#data[0] = rep;
        this.#size -= 1;
        
        return val;
      }
      
      size() { return this.#size; }
      
      clear() {
        _debugLog('[RepTable#clear()] args', { rep, target: this.target });
        this.#data = [0, null];
      }
    }
    
    class ComponentAsyncState {
      static EVENT_HANDLER_EVENTS = [ 'backpressure-change' ];
      
      static TickResult = {
        // no suspended tasks remain
        DONE: 'done',
        // a suspended task was resumed (more may be ready)
        RESUMED: 'resumed',
        // suspended tasks remain but none were ready
        IDLE: 'idle',
      };
      
      #componentIdx;
      #callingAsyncImport = false;
      #syncImportWait = promiseWithResolvers();
      #lockHolderTaskID = null;
      #lockWaiters = [];
      #admissionQueue = [];
      #lockHandoffScheduled = false;
      #pendingTaskStarts = 0;
      #parkedTasks = new Map();
      #suspendedTasksByTaskID = new Map();
      #suspendedTaskIDs = [];
      #errored = null;
      #trapped = false;
      #trapError = null;
      #backpressure = 0;
      #backpressureWaiters = 0n;
      
      #handlerMap = new Map();
      #nextHandlerID = 0n;
      
      #tickLoop = null;
      #tickLoopInterval = null;
      
      #onExclusiveReleaseHandlers = [];
      
      #mayLeave = true;
      
      handles;
      subtasks;
      
      constructor(args) {
        this.#componentIdx = args.componentIdx;
        this.handles = new RepTable({
          target: `component [${this.#componentIdx}] handles (waitable objects)`,
          space: getHandleIndexSpace(this.#componentIdx),
        });
        this.subtasks = new RepTable({ target: `component [${this.#componentIdx}] subtasks` });
      };
      
      componentIdx() { return this.#componentIdx; }
      
      get mayLeave() {
        const flags = INSTANCE_FLAGS.get(this.#componentIdx);
        return flags === undefined ? this.#mayLeave : flags.value === 1;
      }
      set mayLeave(value) {
        if (typeof value !== 'boolean') { throw new TypeError('mayLeave must be a boolean'); }
        this.#mayLeave = value;
        const flags = INSTANCE_FLAGS.get(this.#componentIdx);
        if (flags !== undefined) { flags.value = value ? 1 : 0; }
      }
      
      errored() { return this.#errored !== null; }
      setErrored(err) {
        _debugLog('[ComponentAsyncState#setErrored()] component errored', { err, componentIdx: this.#componentIdx });
        if (this.#errored) { return; }
        if (!err) {
          err = new Error('error elswehere (see other component instance error)')
          err.componentIdx = this.#componentIdx;
        }
        this.#errored = err;
      }
      
      markTrapped(err) {
        if (!(err instanceof WebAssemblyRuntimeError)) {
          return false;
        }
        err = _normalizeCoreTrap(err);
        this.#trapped = true;
        if (this.#trapError === null) { this.#trapError = err; }
        _debugLog('[ComponentAsyncState#markTrapped()] component trapped', { err, componentIdx: this.#componentIdx });
        if (STORE_TRAP.error === null) { STORE_TRAP.error = err; }
        return true;
      }
      
      isTrapped() { return this.#trapped; }
      // For work that was already under way or queued when the instance
      // trapped: it fails with that trap (nothing runs after a trap).
      throwIfInterrupted() {
        if (this.#trapped) {
          throw this.#trapError ?? new WebAssemblyRuntimeError("wasm trap: cannot enter component instance");
        }
      }
      throwIfTrapped() {
        if (this.#trapped) {
          throw new WebAssemblyRuntimeError("wasm trap: cannot enter component instance");
        }
      }
      
      callingSyncImport(val) {
        if (val === undefined) { return this.#callingAsyncImport; }
        if (typeof val !== 'boolean') { throw new TypeError('invalid setting for async import'); }
        const prev = this.#callingAsyncImport;
        this.#callingAsyncImport = val;
        if (prev === true && this.#callingAsyncImport === false) {
          this.#notifySyncImportEnd();
        }
      }
      
      #notifySyncImportEnd() {
        const existing = this.#syncImportWait;
        this.#syncImportWait = promiseWithResolvers();
        existing.resolve();
      }
      
      async waitForSyncImportCallEnd() {
        await this.#syncImportWait.promise;
      }
      
      setBackpressure(v) {
        this.#backpressure = v;
        return this.#backpressure
      }
      getBackpressure() { return this.#backpressure; }
      
      incrementBackpressure() {
        const current = this.#backpressure;
        if (current < 0 || current > 2**16) {
          throw new Error(`invalid current backpressure value [${current}]`);
        }
        const newValue = this.getBackpressure() + 1;
        if (newValue >= 2**16) {
          throw new Error(`invalid new backpressure value [${newValue}], overflow`);
        }
        return this.setBackpressure(newValue);
      }
      
      decrementBackpressure() {
        const current = this.#backpressure;
        if (current < 0 || current > 2**16) {
          throw new Error(`invalid current backpressure value [${current}]`);
        }
        // Canonical ABI `backpressure.dec`: trap if the counter would go
        // below zero.
        const newValue = current - 1;
        if (newValue < 0) {
          throw new WebAssemblyRuntimeError('backpressure counter underflow');
        }
        return this.setBackpressure(newValue);
      }
      hasBackpressure() { return this.#backpressure > 0; }
      
      waitForBackpressure() {
        let backpressureCleared = false;
        const cstate = this;
        cstate.addBackpressureWaiter();
        const handlerID = this.registerHandler({
          event: 'backpressure-change',
          fn: (bp) => {
            if (bp === 0) {
              cstate.removeHandler(handlerID);
              backpressureCleared = true;
            }
          }
        });
        return new Promise((resolve) => {
          const interval = setInterval(() => {
            if (backpressureCleared) { return; }
            clearInterval(interval);
            cstate.removeBackpressureWaiter();
            resolve(null);
          }, 0);
        });
      }
      
      registerHandler(args) {
        const { event, fn } = args;
        if (!event) { throw new Error("missing handler event"); }
        if (!fn) { throw new Error("missing handler fn"); }
        
        if (!ComponentAsyncState.EVENT_HANDLER_EVENTS.includes(event)) {
          throw new Error(`unrecognized event handler [${event}]`);
        }
        
        const handlerID = this.#nextHandlerID++;
        let handlers = this.#handlerMap.get(event);
        if (!handlers) {
          handlers = [];
          this.#handlerMap.set(event, handlers)
        }
        
        handlers.push({ id: handlerID, fn, event });
        return handlerID;
      }
      
      removeHandler(args) {
        const { event, handlerID } = args;
        const registeredHandlers = this.#handlerMap.get(event);
        if (!registeredHandlers) { return; }
        const found = registeredHandlers.find(h => h.id === handlerID);
        if (!found) { return; }
        this.#handlerMap.set(event, this.#handlerMap.get(event).filter(h => h.id !== handlerID));
      }
      
      getBackpressureWaiters() { return this.#backpressureWaiters; }
      addBackpressureWaiter() { this.#backpressureWaiters++; }
      removeBackpressureWaiter() {
        this.#backpressureWaiters--;
        if (this.#backpressureWaiters < 0) {
          throw new Error("unexepctedly negative number of backpressure waiters");
        }
      }
      
      // The per-slice mutual-exclusion lock for guest execution in this
      // component instance. Guest slices (callback invocations and
      // sync-lifted bodies) must be atomic per component even across the
      // JSPI suspensions jco introduces for host imports: wit-bindgen's
      // executors publish per-task state in single linear-memory cells
      // (the wasip3-task pointer, context-local storage discipline) that
      // an interleaved slice of the same component corrupts
      //
      // The lock is *owned*: acquisition records the holder task and
      // release is a no-op for anyone else, so a task exiting can no
      // longer drop a hold it does not own (blind acquire/release-any
      // was the previous discipline). Contended acquisition queues
      // FIFO; release hands the lock to the next waiter directly.
      isExclusivelyLocked() { return this.#lockHolderTaskID !== null; }
      exclusivelyLockedBy(taskID) { return this.#lockHolderTaskID === taskID; }
      
      exclusiveLock(taskID) {
        _debugLog('[ComponentAsyncState#exclusiveLock()]', {
          holder: this.#lockHolderTaskID,
          requester: taskID,
          componentIdx: this.#componentIdx,
        });
        if (taskID === undefined || taskID === null) {
          throw new Error('exclusive lock requires the acquiring task id');
        }
        if (this.#lockHolderTaskID !== null) {
          throw new Error(`component [${this.#componentIdx}] exclusive lock held by task [${this.#lockHolderTaskID}], requested by [${taskID}]`);
        }
        this.#lockHolderTaskID = taskID;
      }
      
      // Awaitable acquisition: takes the lock immediately when free,
      // otherwise queues FIFO behind the current holder and earlier
      // waiters. The resolved promise implies ownership.
      acquireExclusiveLock(taskID) {
        if (taskID === undefined || taskID === null) {
          throw new Error('exclusive lock requires the acquiring task id');
        }
        if (this.#lockHolderTaskID === null) {
          this.#lockHolderTaskID = taskID;
          _debugLog('[ComponentAsyncState#acquireExclusiveLock()] acquired', {
            holder: taskID,
            componentIdx: this.#componentIdx,
          });
          return;
        }
        if (this.#lockHolderTaskID === taskID) {
          throw new Error(`task [${taskID}] already holds the lock for component [${this.#componentIdx}]`);
        }
        _debugLog('[ComponentAsyncState#acquireExclusiveLock()] waiting', {
          holder: this.#lockHolderTaskID,
          requester: taskID,
          componentIdx: this.#componentIdx,
          queued: this.#lockWaiters.length,
        });
        return new Promise((resolve) => {
          this.#lockWaiters.push({ taskID, resolve });
        });
      }
      
      // Release every queued entry without granting ownership, so that
      // calls waiting to enter a trapped store fail instead of hanging.
      // FIFO admission of tasks entering this instance (Canonical ABI
      // `inst.pending`): a task enters only after every task that asked to
      // enter before it has entered or given up, so calls enter in the order
      // they were made, whatever each waits for on the way.
      takeAdmissionTicket(taskID) {
        const ticket = { taskID, ...promiseWithResolvers() };
        this.#admissionQueue.push(ticket);
        return ticket;
      }
      hasPendingAdmissions() { return this.#admissionQueue.length > 0; }
      waitForAdmissionTurn(ticket) {
        if (this.#admissionQueue[0] === ticket) { return; }
        return ticket.promise;
      }
      releaseAdmissionTicket(ticket) {
        const idx = this.#admissionQueue.indexOf(ticket);
        if (idx === -1) { return; }
        this.#admissionQueue.splice(idx, 1);
        if (idx === 0 && this.#admissionQueue.length > 0) {
          this.#admissionQueue[0].resolve();
        }
      }
      // Release every queued entry (the instance trapped): each then fails
      // in `enter()` instead of waiting forever.
      abandonAdmissionWaiters() {
        const tickets = this.#admissionQueue.splice(0);
        for (const ticket of tickets) { ticket.resolve(); }
      }
      
      abandonLockWaiters() {
        const waiters = this.#lockWaiters.splice(0);
        for (const waiter of waiters) { waiter.resolve(); }
      }
      
      cancelExclusiveLockWaiter(taskID) {
        const idx = this.#lockWaiters.findIndex(waiter => waiter.taskID === taskID);
        if (idx === -1) { return false; }
        const [waiter] = this.#lockWaiters.splice(idx, 1);
        // Release the awaiting `enter()` continuation without granting
        // ownership. It observes the task's resolved cancellation state
        // before attempting to execute guest code.
        waiter.resolve();
        return true;
      }
      
      exclusiveRelease(taskID) {
        _debugLog('[ComponentAsyncState#exclusiveRelease()] args', {
          holder: this.#lockHolderTaskID,
          releaser: taskID,
          componentIdx: this.#componentIdx,
        });
        if (this.#lockHolderTaskID !== taskID) {
          // Ownerless releases were the historical behavior; a foreign
          // release now leaves the hold intact
          _debugLog('[ComponentAsyncState#exclusiveRelease()] ignoring foreign release', {
            holder: this.#lockHolderTaskID,
            releaser: taskID,
            componentIdx: this.#componentIdx,
          });
          return false;
        }
        
        // Make the release observable before handing the lock to the next
        // asynchronous guest slice.
        //
        // Release handlers may expose a lifted value whose consumer immediately
        // performs a synchronous call on the same component; that call must run
        // while the instance is genuinely unlocked, not via enterSync's
        // lock-free fallback code.
        this.#lockHolderTaskID = null;
        
        this.#onExclusiveReleaseHandlers = this.#onExclusiveReleaseHandlers.filter(v => !!v);
        for (const [idx, f] of this.#onExclusiveReleaseHandlers.entries()) {
          try {
            this.#onExclusiveReleaseHandlers[idx] = null;
            f();
          } catch (err) {
            _debugLog("error while executing handler for next exclusive release", err);
            throw err;
          }
        }
        this.#scheduleLockHandoff();
        return true;
      }
      
      #scheduleLockHandoff() {
        if (this.#lockHandoffScheduled || this.#lockWaiters.length === 0) { return; }
        this.#lockHandoffScheduled = true;
        queueMicrotask(() => {
          this.#lockHandoffScheduled = false;
          // A synchronous call triggered by a release handler gets the
          // first opportunity to use the unlocked component. Its own
          // release schedules the next handoff; re-queueing one here
          // would spin the microtask queue for as long as the holder
          // stays blocked (e.g. in a synchronous wait), starving every
          // timer, the deadlock detector included.
          if (this.#lockHolderTaskID !== null) { return; }
          const next = this.#lockWaiters.shift();
          if (!next) { return; }
          this.#lockHolderTaskID = next.taskID;
          next.resolve();
        });
      }
      
      onNextExclusiveRelease(fn) {
        _debugLog('[ComponentAsyncState#()onNextExclusiveRelease] registering');
        this.#onExclusiveReleaseHandlers.push(fn);
      }
      
      async waitForExclusiveRelease() {
        while (this.isExclusivelyLocked()) {
          await new Promise(resolve => this.onNextExclusiveRelease(resolve));
        }
      }
      
      #getSuspendedTaskMeta(taskID) {
        return this.#suspendedTasksByTaskID.get(taskID);
      }
      
      #removeSuspendedTaskMeta(taskID) {
        _debugLog('[ComponentAsyncState#removeSuspendedTaskMeta()] removing suspended task', {
          taskID,
          componentIdx: this.#componentIdx,
        });
        const idx = this.#suspendedTaskIDs.findIndex(t => t === taskID);
        const meta = this.#suspendedTasksByTaskID.get(taskID);
        this.#suspendedTaskIDs[idx] = null;
        this.#suspendedTasksByTaskID.delete(taskID);
        return meta;
      }
      
      #addSuspendedTaskMeta(meta) {
        if (!meta) { throw new Error('missing task meta'); }
        const taskID = meta.taskID;
        this.#suspendedTasksByTaskID.set(taskID, meta);
        this.#suspendedTaskIDs.push(taskID);
        if (this.#suspendedTasksByTaskID.size < this.#suspendedTaskIDs.length - 10) {
          this.#suspendedTaskIDs = this.#suspendedTaskIDs.filter(t => t !== null);
        }
      }
      
      // TODO(threads): readyFn is normally on the thread
      suspendTask(args) {
        const { task, readyFn, cancellable, onResume } = args;
        const taskID = task.id();
        const componentIdx = task.componentIdx();
        // (a blocked task ended its first slice)
        task.endFirstSlice();
        _debugLog('[ComponentAsyncState#suspendTask()]', {
          taskID,
          componentIdx: this.#componentIdx,
          taskEntryFnName: task.entryFnName(),
          subtask: task.getParentSubtask(),
        });
        
        if (componentIdx !== this.#componentIdx) {
          throw new Error('assert: task component idx should match async state');
        }
        
        if (this.#getSuspendedTaskMeta(taskID)) {
          throw new Error(`task [${taskID}] already suspended`);
        }
        
        let promise;
        let resume;
        if (onResume) {
          resume = () => onResume(!task.isCancelled());
        } else {
          const resolvers = promiseWithResolvers();
          promise = resolvers.promise;
          resume = () => resolvers.resolve(!task.isCancelled());
        }
        this.#addSuspendedTaskMeta({
          task,
          taskID,
          cancellable,
          readyFn,
          resume: () => {
            _debugLog('[ComponentAsyncState] resuming suspended task', {
              taskID,
              componentIdx: this.#componentIdx,
            });
            // TODO(threads): it's thread cancellation we should be checking for below, not task
            resume();
          },
        });
        
        // A caller synchronously driving one task quantum (for
        // example, subtask.cancel) waits for the resumed task to
        // either resolve or suspend again.
        task.notifyProgress();
        
        this.runTickLoop();
        _checkForDeadlock();
        
        return promise;
      }
      
      resumeTaskByID(taskID) {
        const meta = this.#removeSuspendedTaskMeta(taskID);
        if (!meta) { return false; }
        if (meta.taskID !== taskID) { throw new Error('task ID does not match'); }
        meta.resume();
        return true;
      }
      
      suspendedTaskReady(taskID) {
        const meta = this.#getSuspendedTaskMeta(taskID);
        if (!meta) { return false; }
        if (!meta.readyFn) {
          throw new Error(`suspended task [${taskID}] is missing a readiness function`);
        }
        if (meta.task.isRejected()) { return true; }
        if (!meta.readyFn()) { return false; }
        return !meta.task.needsExclusiveLock()
        || !this.isExclusivelyLocked()
        || this.exclusivelyLockedBy(taskID);
      }
      
      suspendedTaskCancellable(taskID) {
        return !!this.#getSuspendedTaskMeta(taskID)?.cancellable;
      }
      
      isTaskSuspended(taskID) {
        return this.#suspendedTasksByTaskID.has(taskID);
      }
      
      suspendedTaskMetas() {
        return this.#suspendedTasksByTaskID.values();
      }
      
      addPendingTaskStart() { this.#pendingTaskStarts++; }
      removePendingTaskStart() { this.#pendingTaskStarts--; }
      
      hasPendingSchedulerWork() {
        if (this.#pendingTaskStarts > 0) { return true; }
        if (this.#lockHandoffScheduled) { return true; }
        for (const meta of this.#suspendedTasksByTaskID.values()) {
          if (meta.task.isRejected() || meta.readyFn()) { return true; }
        }
        return false;
      }
      
      async runTickLoop() {
        if (this.#tickLoop !== null) { return; }
        this.#tickLoop = 1;
        setTimeout(async () => {
          let result = this.tick();
          while (result !== ComponentAsyncState.TickResult.DONE) {
            if (result === ComponentAsyncState.TickResult.IDLE) {
              _checkForDeadlock();
            }
            // After resuming a task, re-tick as soon as the resumed
            // slice's microtask continuations have drained (timeout 0)
            // so queued sibling resumptions aren't charged the idle
            // polling interval; otherwise poll at the idle cadence.
            const delay = result === ComponentAsyncState.TickResult.RESUMED ? 0 : 10;
            await new Promise((resolve) => setTimeout(resolve, delay));
            result = this.tick();
          }
          this.#tickLoop = null;
        }, 10);
      }
      
      tick() {
        // _debugLog('[ComponentAsyncState#tick()]', { suspendedTaskIDs: this.#suspendedTaskIDs });
        
        const resumableTasks = this.#suspendedTaskIDs.filter(t => t !== null);
        for (const taskID of resumableTasks) {
          const meta = this.#suspendedTasksByTaskID.get(taskID);
          if (!meta || !meta.readyFn) {
            throw new Error(`missing/invalid task despite ID [${taskID}] being present`);
          }
          
          // If the task failed via any means, allow the task to resume because
          // it's been cancelled -- the callback should immediately exit as well
          if (meta.task.isRejected()) {
            _debugLog('[ComponentAsyncState#tick()] detected task rejection, leaving early', { meta });
            this.resumeTaskByID(taskID);
            return ComponentAsyncState.TickResult.RESUMED;
          }
          
          const isReady = this.suspendedTaskReady(taskID);
          if (!isReady) { continue; }
          
          _debugLog('[ComponentAsyncState#tick()] resuming task via tick', {
            taskID,
            componentIdx: this.#componentIdx,
          });
          this.resumeTaskByID(taskID);
          
          // NOTE: during single-flight resumption, we should resume at most one task per
          // tick so that the resumed slice (a microtask continuation)
          // runs -- and its current-task register window opens and
          // closes -- before any sibling task of this component is
          // resumed.
          //
          // Resuming multiple suspended tasks in one synchronous
          // cascade interleaves their register save/restore windows
          // ([restoreA, restoreB, resumeA, resumeB]), re-entering wasm
          // with the register naming the wrong task, and the
          // 'known residual' of the JSPI current-task register
          // fix); with concurrent task lifetimes per component this
          // corrupts guest context-local storage.
          return ComponentAsyncState.TickResult.RESUMED;
        }
        
        const idle = this.#suspendedTaskIDs.filter(t => t !== null).length > 0;
        return idle
        ? ComponentAsyncState.TickResult.IDLE
        : ComponentAsyncState.TickResult.DONE;
      }
      
      createWaitable(args) {
        return new Waitable({ target: args?.target, });
      }
    }
    
    function getOrCreateAsyncState(componentIdx, init) {
      if (!ASYNC_STATE.has(componentIdx)) {
        const newState = new ComponentAsyncState({ componentIdx });
        ASYNC_STATE.set(componentIdx, newState);
      }
      return ASYNC_STATE.get(componentIdx);
    }
    
    function subtaskDrop(componentIdx, subtaskWaitableRep) {
      _debugLog('[subtaskDrop()] args', { componentIdx, subtaskWaitableRep });
      
      const cstate = getOrCreateAsyncState(componentIdx);
      if (!cstate.mayLeave) { throw new Error('component is not marked as may leave, cannot be cancelled'); }
      
      const subtask = cstate.handles.remove(subtaskWaitableRep);
      if (!subtask) { throw new Error('missing/invalid subtask specified for drop in component instance'); }
      
      subtask.drop();
    }
    
    const ASYNC_TASKS_BY_COMPONENT_IDX = new Map();
    const ASYNC_CURRENT_COMPONENT_IDXS = [];
    const CURRENT_TASK_META = {};
    
    function getCurrentTask(componentIdx, taskID) {
      let usedGlobal = false;
      if (componentIdx === undefined || componentIdx === null) {
        throw new Error('missing component idx'); // TODO(fix)
        // componentIdx = ASYNC_CURRENT_COMPONENT_IDXS.at(-1);
        // usedGlobal = true;
      }
      
      const taskMetas = ASYNC_TASKS_BY_COMPONENT_IDX.get(componentIdx);
      if (taskMetas === undefined || taskMetas.length === 0) { return undefined; }
      
      if (taskID) {
        return taskMetas.find(meta => meta.task.id() === taskID);
      }
      
      // The task whose guest code is running is the one the metadata
      // wrappers record for the component (and restore when a suspended
      // stack resumes). The component's most recently created task may
      // be another one, e.g. a prepared callee that has not entered yet
      // while an earlier task of the component is suspended.
      const current = CURRENT_TASK_META[componentIdx];
      if (current && current.taskID !== undefined) {
        const currentMeta = taskMetas.find(meta => meta.task.id() === current.taskID);
        if (currentMeta) { return currentMeta; }
      }
      
      const taskMeta = taskMetas[taskMetas.length - 1];
      if (!taskMeta || !taskMeta.task) { return undefined; }
      
      return taskMeta;
    }
    const symbolDispose = Symbol.dispose || Symbol.for('dispose');
    
    // Dispose of a host-provided value that a guest discarded, using `disposeFn`
    // if provided, otherwise the value's `Symbol.asyncDispose` or `Symbol.dispose`.
    //
    // Disposal runs in a microtask, so host code never runs inside a canonical
    // built-in (where it could re-enter the component), and errors are reported
    // rather than surfaced to the guest.
    function _disposeHostValue(value, disposeFn) {
      if (!disposeFn) {
        if (value === null || (typeof value !== 'object' && typeof value !== 'function')) { return; }
        if (typeof Symbol.asyncDispose === 'symbol' && typeof value[Symbol.asyncDispose] === 'function') {
          disposeFn = value[Symbol.asyncDispose];
        } else if (typeof value[symbolDispose] === 'function') {
          disposeFn = value[symbolDispose];
        } else {
          return;
        }
      }
      const reportErr = (err) => console.error('[jco] error while disposing discarded host value', err);
      queueMicrotask(() => {
        try {
          const res = disposeFn.call(value);
          if (res && typeof res.then === 'function') { res.then(undefined, reportErr); }
        } catch (err) {
          reportErr(err);
        }
      });
    }
    
    const GLOBAL_COMPONENT_MEMORY_MAP = new Map();
    
    function lookupMemoriesForComponent(args) {
      const { componentIdx } = args ?? {};
      if (args.componentIdx === undefined) { throw new TypeError("missing component idx"); }
      
      const metas = GLOBAL_COMPONENT_MEMORY_MAP.get(componentIdx);
      if (!metas) { return []; }
      
      if (args.memoryIdx === undefined) {
        return Object.values(metas);
      }
      
      const meta = metas[args.memoryIdx];
      return meta?.memory;
    }
    
    class AsyncSubtask {
      static _ID = 0n;
      
      static State = {
        STARTING: 0,
        STARTED: 1,
        RETURNED: 2,
        CANCELLED_BEFORE_STARTED: 3,
        CANCELLED_BEFORE_RETURNED: 4,
      };
      
      #id;
      #state = AsyncSubtask.State.STARTING;
      #componentIdx;
      
      #parentTask;
      #childTask = null;
      
      #dropped = false;
      #cancelRequested = false;
      
      #memoryIdx = null;
      #lenders = null;
      
      #waitable = null;
      
      #callbackFn = null;
      #callbackFnName = null;
      
      #postReturnFn = null;
      #onProgressFn = null;
      #pendingEventFn = null;
      
      #callMetadata = {};
      
      #resolved = false;
      
      #onResolveHandlers = [];
      #onStartHandlers = [];
      
      #result = null;
      #resultSet = false;
      
      // Pending value returned by a host implementation of this (async import)
      // subtask, held so it can be disposed if the guest discards the call
      #hostPendingResult = null;
      
      fnName;
      target;
      isAsync;
      isManualAsync;
      // One execution slice awaited by the conditional cancel trampoline.
      cancelProgress = null;
      
      constructor(args) {
        if (typeof args.componentIdx !== 'number') {
          throw new Error('invalid componentIdx for subtask creation');
        }
        this.#componentIdx = args.componentIdx;
        
        this.#id = ++AsyncSubtask._ID;
        this.fnName = args.fnName;
        
        if (!args.parentTask) { throw new Error('missing parent task during subtask creation'); }
        this.#parentTask = args.parentTask;
        
        if (args.childTask) { this.#childTask = args.childTask; }
        
        if (args.memoryIdx) { this.#memoryIdx = args.memoryIdx; }
        
        if (!args.waitable) { throw new Error("missing/invalid waitable"); }
        this.#waitable = args.waitable;
        
        if (args.callMetadata) { this.#callMetadata = args.callMetadata; }
        
        this.#lenders = [];
        this.target = args.target;
        this.isAsync = args.isAsync;
        this.isManualAsync = args.isManualAsync;
      }
      
      id() { return this.#id; }
      parentTaskID() { return this.#parentTask?.id(); }
      childTaskID() { return this.#childTask?.id(); }
      state() { return this.#state; }
      
      waitable() { return this.#waitable; }
      waitableRep() { return this.#waitable.idx(); }
      // The handle index is allocated only when the guest gets to see the
      // subtask (an async lower that did not complete at once), and after the
      // lifted arguments have freed theirs (Canonical ABI `canon_lower`).
      ensureHandle() {
        const existing = this.#waitable.idx();
        if (existing !== null && existing !== undefined) { return existing; }
        const idx = this.#getComponentState().handles.insert(this);
        this.#waitable.setIdx(idx);
        this.#waitable.setTarget(`waitable for subtask (waitable id [${idx}], subtask internal ID [${this.id()}])`);
        return idx;
      }
      
      join() { return this.#waitable.join(...arguments); }
      getPendingEvent() { return this.#waitable.getPendingEvent(...arguments); }
      hasPendingEvent() { return this.#waitable.hasPendingEvent(...arguments); }
      setPendingEvent() { return this.#waitable.setPendingEvent(...arguments); }
      
      setTarget(tgt) { this.target = tgt; }
      
      getResult() {
        if (!this.#resultSet) { throw new Error("subtask result has not been set") }
        return this.#result;
      }
      setResult(v) {
        if (this.#resultSet) { throw new Error("subtask result has already been set"); }
        this.#result = v;
        this.#resultSet = true;
      }
      
      componentIdx() { return this.#componentIdx; }
      
      setChildTask(t) {
        if (!t) { throw new Error('cannot set missing/invalid child task on subtask'); }
        if (this.#childTask) { throw new Error('child task is already set on subtask'); }
        if (this.#parentTask === t) { throw new Error("parent cannot be child"); }
        this.#childTask = t;
      }
      getChildTask(t) { return this.#childTask; }
      
      getParentTask() { return this.#parentTask; }
      
      setCallbackFn(f, name) {
        if (!f) { return; }
        if (this.#callbackFn) { throw new Error('callback fn can only be set once'); }
        this.#callbackFn = f;
        this.#callbackFnName = name;
      }
      
      getCallbackFnName() {
        if (!this.#callbackFn) { return undefined; }
        return this.#callbackFn.name;
      }
      
      setPostReturnFn(f) {
        if (!f) { return; }
        if (this.#postReturnFn) { throw new Error('postReturn fn can only be set once'); }
        this.#postReturnFn = f;
      }
      
      setOnProgressFn(f) {
        if (this.#onProgressFn) { throw new Error('on progress fn can only be set once'); }
        this.#onProgressFn = f;
      }
      
      isNotStarted() {
        return this.#state == AsyncSubtask.State.STARTING;
      }
      
      cancellationRequested() { return this.#cancelRequested; }
      
      // Request cooperative cancellation of this subtask, on behalf of the
      // supertask (i.e. `canon subtask.cancel`).
      //
      // If the callee is another guest task, the request is delivered to it and
      // the callee confirms via `task.cancel` (or still resolves via `task.return`).
      //
      // If the callee is a host function, the pending call is treated as
      // immediately cancelled -- consistent with hosts being expected to resolve
      // cancellation promptly -- and any later host resolution is discarded
      // (see `AsyncTask#onResolve`). The host is notified of the discard by
      // disposing the pending value it returned (see `setHostPendingResult`).
      requestCancellation() {
        _debugLog('[AsyncSubtask#requestCancellation()] args', {
          componentIdx: this.#componentIdx,
          subtaskID: this.#id,
          state: this.#state,
          childTaskID: this.childTaskID(),
          fnName: this.fnName,
        });
        if (this.#cancelRequested) {
          throw new Error('cancellation has already been requested for this subtask');
        }
        this.#cancelRequested = true;
        
        if (this.#resolved) { return; }
        
        if (this.#childTask) {
          this.#childTask.requestCancellation();
          return;
        }
        
        this.onResolve(null);
        this.#disposeHostPendingResult();
      }
      
      // Record the value returned by the host implementation of this subtask.
      //
      // Host imports may return a thenable that implements `Symbol.asyncDispose`
      // or `Symbol.dispose`. If the guest cancels the call before its result is
      // delivered, the result is discarded and the thenable is disposed so the
      // host can stop pending work and release anything it produced.
      setHostPendingResult(v) {
        if (v === null || (typeof v !== 'object' && typeof v !== 'function') || typeof v.then !== 'function') {
          return;
        }
        this.#hostPendingResult = v;
        if (this.#resolved && this.#state !== AsyncSubtask.State.RETURNED) {
          this.#disposeHostPendingResult();
        }
      }
      
      #disposeHostPendingResult() {
        const pending = this.#hostPendingResult;
        if (!pending) { return; }
        this.#hostPendingResult = null;
        _disposeHostValue(pending);
      }
      
      registerOnStartHandler(f) {
        this.#onStartHandlers.push(f);
      }
      
      onStart(args) {
        _debugLog('[AsyncSubtask#onStart()] args', {
          componentIdx: this.#componentIdx,
          subtaskID: this.#id,
          parentTaskID: this.parentTaskID(),
          fnName: this.fnName,
          args,
        });
        
        if (this.#onProgressFn) { this.#onProgressFn(); }
        
        // Starting a nested operation is a task execution boundary.
        // In particular, a cancellation handler may synchronously
        // enter an import which then suspends in the host.  Wake a
        // supertask that is driving one cancellation slice so an
        // async `subtask.cancel` can report BLOCKED without waiting
        // for that nested operation to finish.
        this.#parentTask.notifyProgress();
        
        this.#state = AsyncSubtask.State.STARTED;
        
        let result;
        
        // If we have been provided a helper start function as a result of
        // component fusion performed by wasmtime tooling, then we can call that helper and lifts/lowers will
        // be performed for us.
        //
        // See also documentation on `HostIntrinsic::PrepareCall`
        //
        if (this.#callMetadata.startFn) {
          result = this.#callMetadata.startFn.apply(null, args?.startFnParams ?? []);
        }
        
        return result;
      }
      
      
      registerOnResolveHandler(f) {
        this.#onResolveHandlers.push(f);
      }
      
      reject(subtaskErr) {
        if (this.#resolved) { return; }
        
        if (this.#onProgressFn) { this.#onProgressFn(); }
        
        if (this.#state === AsyncSubtask.State.STARTING) {
          this.#state = AsyncSubtask.State.CANCELLED_BEFORE_STARTED;
        } else if (this.#state === AsyncSubtask.State.STARTED) {
          this.#state = AsyncSubtask.State.CANCELLED_BEFORE_RETURNED;
        } else {
          throw new Error('cannot reject a completed subtask');
        }
        
        this.#resolved = true;
        this.#hostPendingResult = null;
        this.#parentTask.removeSubtask(this);
        this.#parentTask.reject(subtaskErr);
      }
      
      onResolve(subtaskValue) {
        _debugLog('[AsyncSubtask#onResolve()] args', {
          componentIdx: this.#componentIdx,
          subtaskID: this.#id,
          isAsync: this.isAsync,
          childTaskID: this.childTaskID(),
          parentTaskID: this.parentTaskID(),
          parentTaskFnName: this.#parentTask?.entryFnName(),
          fnName: this.fnName,
        });
        
        if (this.#resolved) {
          throw new Error('subtask has already been resolved');
        }
        
        if (this.#onProgressFn) { this.#onProgressFn(); }
        
        if (subtaskValue === null && this.#cancelRequested) {
          if (this.#state === AsyncSubtask.State.STARTING) {
            this.#state = AsyncSubtask.State.CANCELLED_BEFORE_STARTED;
          } else {
            if (this.#state !== AsyncSubtask.State.STARTED) {
              throw new Error('resolved subtask must have been started before cancellation');
            }
            this.#state = AsyncSubtask.State.CANCELLED_BEFORE_RETURNED;
          }
        } else {
          if (this.#state !== AsyncSubtask.State.STARTED) {
            throw new Error('resolved subtask must have been started before completion');
          }
          this.#state = AsyncSubtask.State.RETURNED;
          // The host result is delivered to the guest, so it is no longer ours to dispose
          this.#hostPendingResult = null;
        }
        
        this.setResult(subtaskValue);
        
        for (const f of this.#onResolveHandlers) {
          try {
            f(subtaskValue);
          } catch (err) {
            console.error("error during subtask resolve handler", err);
            throw err;
          }
        }
        
        const callMetadata = this.getCallMetadata();
        
        // TODO(fix): we should be able to easily have the caller's meomry
        // to lower into here, but it's not present in PrepareCall
        const memory = callMetadata.memory ?? this.#parentTask?.getReturnMemory() ?? lookupMemoriesForComponent({ componentIdx: this.#parentTask?.componentIdx() })[0];
        // NOTE: cancelled resolutions carry no value, so nothing is lowered
        const returned = this.#state === AsyncSubtask.State.RETURNED;
        if (returned && callMetadata && !callMetadata.returnFn && (this.isAsync || callMetadata.funcTypeIsAsync) && callMetadata.resultPtr && memory) {
          const { resultPtr, realloc } = callMetadata;
          const lowers = callMetadata.lowers; // may have been updated in task.return of the child
          if (lowers && lowers.length > 0) {
            lowers[0]({
              componentIdx: this.#componentIdx,
              memory,
              realloc,
              vals: [subtaskValue],
              storagePtr: resultPtr,
              stringEncoding: callMetadata.stringEncoding,
            });
          }
        }
        
        this.#resolved = true;
        this.#parentTask.removeSubtask(this);
        
        if (!this.isAsync) {
          this.deliverResolve();
          const rep = this.waitableRep();
          if (rep) {
            try {
              const removed = this.#getComponentState().handles.remove(rep);
              if (removed !== this) {
                throw new Error("unexpectedly received non-self Subtask from handle removal");
              }
              this.drop();
            } catch (err) {
              _debugLog('[AsyncSubtask#onResolve()] failed to remove subtask after sync subtask completion', err);
            }
          }
        }
      }
      
      getStateNumber() { return this.#state; }
      isReturned() { return this.#state === AsyncSubtask.State.RETURNED; }
      
      getCallMetadata() { return this.#callMetadata; }
      
      isResolved() {
        if (this.#state === AsyncSubtask.State.STARTING
        || this.#state === AsyncSubtask.State.STARTED) {
          return false;
        }
        if (this.#state === AsyncSubtask.State.RETURNED
        || this.#state === AsyncSubtask.State.CANCELLED_BEFORE_STARTED
        || this.#state === AsyncSubtask.State.CANCELLED_BEFORE_RETURNED) {
          return true;
        }
        throw new Error('unrecognized internal Subtask state [' + this.#state + ']');
      }
      
      addLender(handle) {
        _debugLog('[AsyncSubtask#addLender()] args', { handle });
        if (!Number.isNumber(handle)) { throw new Error('missing/invalid lender handle [' + handle + ']'); }
        
        if (this.#lenders.length === 0 || this.isResolved()) {
          throw new Error('subtask has no lendors or has already been resolved');
        }
        
        handle.lends++;
        this.#lenders.push(handle);
      }
      
      deliverResolve() {
        _debugLog('[AsyncSubtask#deliverResolve()] args', {
          lenders: this.#lenders,
          parentTaskID: this.parentTaskID(),
          subtaskID: this.#id,
          childTaskID: this.childTaskID(),
          resolved: this.isResolved(),
          resolveDelivered: this.resolveDelivered(),
        });
        
        const cannotDeliverResolve = this.resolveDelivered() || !this.isResolved();
        if (cannotDeliverResolve) {
          throw new Error('subtask cannot deliver resolution twice, and the subtask must be resolved');
        }
        
        for (const lender of this.#lenders) {
          lender.lends--;
        }
        
        this.#lenders = null;
      }
      
      resolveDelivered() {
        _debugLog('[AsyncSubtask#resolveDelivered()] args', { });
        if (this.#lenders === null && !this.isResolved()) {
          throw new Error('invalid subtask state, lenders missing and subtask has not been resolved');
        }
        return this.#lenders === null;
      }
      
      drop() {
        _debugLog('[AsyncSubtask#drop()] args', {
          componentIdx: this.#componentIdx,
          parentTaskID: this.#parentTask?.id(),
          parentTaskFnName: this.#parentTask?.entryFnName(),
          childTaskID: this.#childTask?.id(),
          childTaskFnName: this.#childTask?.entryFnName(),
          subtaskFnName: this.fnName,
        });
        if (!this.#waitable) { throw new Error('missing/invalid inner waitable'); }
        if (!this.resolveDelivered()) {
          throw new Error('cannot drop a subtask which has not yet resolved');
        }
        if (this.#waitable) { this.#waitable.drop() }
        this.#dropped = true;
      }
      
      #getComponentState() {
        const state = getOrCreateAsyncState(this.#componentIdx);
        if (!state) {
          throw new Error('invalid/missing async state for component [' + componentIdx + ']');
        }
        return state;
      }
      
      getWaitableHandleIdx() {
        _debugLog('[AsyncSubtask#getWaitableHandleIdx()] args', { });
        if (!this.#waitable) { throw new Error('missing/invalid waitable'); }
        return this.waitableRep();
      }
    }
    
    function _getGlobalCurrentTaskMeta(componentIdx) {
      const v = componentIdx === undefined || componentIdx === null
      ? CURRENT_TASK_META.current
      : CURRENT_TASK_META[componentIdx];
      if (v === undefined || v === null) {
        return undefined;
      }
      return { ...v };
    }
    
    
    function subtaskCancel(componentIdx, isAsync, subtaskRep, slowOnly = false) {
      _debugLog('[subtaskCancel()] args', { componentIdx, isAsync, subtaskRep });
      
      const state = getOrCreateAsyncState(componentIdx);
      if (!state.mayLeave) { throw new Error('component instance is not marked as may leave, cannot cancel subtask'); }
      
      const subtask = state.handles.get(subtaskRep);
      if (!(subtask instanceof AsyncSubtask)) {
        throw new Error('missing/invalid subtask [' + subtaskRep + '] specified for cancel in component instance');
      }
      if (subtask.resolveDelivered()) {
        throw new Error('`subtask.cancel` called after terminal status delivered');
      }
      if (!isAsync && subtask.waitable().isInSet()) {
        throw new Error('cannot synchronously cancel a subtask that is in a waitable set');
      }
      
      const finishCancel = () => {
        // Consume the subtask's pending resolution event (which also marks the
        // resolution as delivered), then hand the final state back to core wasm.
        // Legal states here: RETURNED, CANCELLED_BEFORE_STARTED, CANCELLED_BEFORE_RETURNED.
        if (subtask.hasPendingEvent()) { subtask.getPendingEvent(); }
        if (!subtask.resolveDelivered()) { subtask.deliverResolve(); }
        
        return subtask.getStateNumber();
      };
      
      if (subtask.cancellationRequested()) {
        if (!slowOnly) {
          throw new Error('cancellation has already been requested for this subtask');
        }
        if (subtask.isResolved()) { return finishCancel(); }
        
        if (subtask.cancelProgress) {
          const progress = subtask.cancelProgress;
          subtask.cancelProgress = null;
          return progress.then(() => {
            if (subtask.isResolved()) { return finishCancel(); }
            if (isAsync) { return 0xFFFFFFFF; }
            const { taskID } = _getGlobalCurrentTaskMeta(componentIdx);
            const taskMeta = getCurrentTask(componentIdx, taskID);
            if (!taskMeta || !taskMeta.task) { throw new Error('invalid/missing async task'); }
            return taskMeta.task.waitUntil({
              cancellable: false,
              readyFn: () => subtask.isResolved(),
            }).then(finishCancel);
          });
        }
        
        const { taskID } = _getGlobalCurrentTaskMeta(componentIdx);
        const taskMeta = getCurrentTask(componentIdx, taskID);
        if (!taskMeta || !taskMeta.task) { throw new Error('invalid/missing async task'); }
        return taskMeta.task.waitUntil({
          cancellable: false,
          readyFn: () => subtask.isResolved(),
        }).then(finishCancel);
      }
      
      let cancellationWillCompleteAsync = false;
      
      if (!subtask.isResolved()) {
        const childTask = subtask.getChildTask();
        subtask.requestCancellation();
        
        if (!subtask.isResolved()) {
          // Cancellation may resume only the cancelled task's
          // implicit callback thread, and only while that thread is
          // parked cancellably in its event loop. No other ready
          // thread in the component instance may run here.
          if (childTask?.hasCallback()) {
            const childState = getOrCreateAsyncState(childTask.componentIdx());
            if (childState.suspendedTaskCancellable(childTask.id()) &&
            childState.suspendedTaskReady(childTask.id())) {
              const progress = childTask.waitForProgress();
              if (!childState.resumeTaskByID(childTask.id())) {
                throw new Error('failed to resume cancelled callback task');
              }
              cancellationWillCompleteAsync = true;
              subtask.cancelProgress = progress;
            }
          }
        }
        
        if (!subtask.isResolved()) {
          // The resumed callee blocked again: async-lowered cancels
          // report BLOCKED (resolution will arrive via a later SUBTASK event),
          // while sync-lowered cancels block the current task until the
          // subtask resolves.
          if (isAsync) {
            // -1 is the canonical BLOCKED status. -2 is an
            // internal signal consumed by the conditional JSPI
            // trampoline when a cancellable child was resumed but
            // its suspended Wasm stack must finish in a microtask.
            return cancellationWillCompleteAsync ? 0xFFFFFFFE : 0xFFFFFFFF;
          }
          
          // The fast half of the conditional JSPI trampoline
          // cannot return a Promise. Signal that the slow,
          // suspending half must finish the synchronous cancel.
          if (!slowOnly) { return 0xFFFFFFFE; }
          
          const { taskID } = _getGlobalCurrentTaskMeta(componentIdx);
          const taskMeta = getCurrentTask(componentIdx, taskID);
          if (!taskMeta || !taskMeta.task) { throw new Error('invalid/missing async task'); }
          return taskMeta.task.waitUntil({
            cancellable: false,
            readyFn: () => subtask.isResolved(),
          }).then(finishCancel);
        }
      }
      
      return finishCancel();
    }
    const ASYNC_CURRENT_TASK_IDS = [];
    
    function clearCurrentTask(componentIdx, taskID) {
      _debugLog('[clearCurrentTask()] args', { componentIdx, taskID });
      
      if (componentIdx === undefined || componentIdx === null) {
        throw new Error('missing/invalid component instance index while ending current task');
      }
      
      const tasks = ASYNC_TASKS_BY_COMPONENT_IDX.get(componentIdx);
      if (!tasks || !Array.isArray(tasks)) {
        throw new Error('missing/invalid tasks for component instance while ending task');
      }
      if (tasks.length == 0) {
        throw new Error(`no current tasks for component instance [${componentIdx}] while ending task`);
      }
      
      const taskIdx = taskID === undefined
      ? tasks.length - 1
      : tasks.findIndex(meta => meta.id === taskID);
      if (taskIdx === -1) { return; }
      
      const taskMeta = tasks.splice(taskIdx, 1)[0];
      const globalTaskIdx = ASYNC_CURRENT_TASK_IDS.lastIndexOf(taskMeta.id);
      if (globalTaskIdx !== -1) {
        ASYNC_CURRENT_TASK_IDS.splice(globalTaskIdx, 1);
        ASYNC_CURRENT_COMPONENT_IDXS.splice(globalTaskIdx, 1);
      }
      return taskMeta.task;
    }
    
    class FutureValue {
      #start;
      #settled;
      #hideThen = 0;
      #thenFn;
      
      constructor(start) {
        if (typeof start !== 'function') {
          throw new TypeError('future start operation must be a function');
        }
        this.#start = start;
        this.#thenFn = this.#then.bind(this);
      }
      
      get then() {
        return this.#hideThen === 0 ? this.#thenFn : undefined;
      }
      
      #read() {
        if (!this.#settled) {
          // The start operation resolves to a non-thenable box so a
          // future-valued payload cannot be assimilated by this Promise.
          this.#settled = Promise.resolve().then(this.#start);
        }
        return this.#settled;
      }
      
      resolveAsValue(resolve) {
        this.#hideThen++;
        try {
          resolve(this);
        } finally {
          this.#hideThen--;
        }
      }
      
      #deliver(resolve, value) {
        if (value instanceof FutureValue) {
          // Promise resolution reads `then` synchronously. Hide it only
          // for that lookup so resolving this layer yields the inner
          // FutureValue instead of recursively awaiting it.
          value.resolveAsValue(resolve);
          return;
        }
        resolve(value);
      }
      
      #then(resolve, reject) {
        return this.#read().then(
        box => this.#deliver(resolve, box.value),
        reject,
        );
      }
    }
    const ASYNC_DETERMINISM = 'random';
    const _coinFlip = () => { return Math.random() > 0.5; };
    
    const ASYNC_EVENT_CODE = {
      NONE: 0,
      SUBTASK: 1,
      STREAM_READ: 2,
      STREAM_WRITE: 3,
      FUTURE_READ: 4,
      FUTURE_WRITE: 5,
      TASK_CANCELLED: 6,
    };
    
    function _withGlobalCurrentTaskMeta(args) {
      _debugLog('[_withGlobalCurrentTaskMeta()] args', args);
      if (!args) { throw new TypeError('args missing'); }
      if (args.taskID === undefined) { throw new TypeError('missing task ID'); }
      if (args.componentIdx === undefined) { throw new TypeError('missing component idx'); }
      if (!args.fn) { throw new TypeError('missing fn'); }
      const { taskID, componentIdx, fn } = args;
      const previous = CURRENT_TASK_META[componentIdx] ?? null;
      const previousCurrent = CURRENT_TASK_META.current ?? null;
      
      try {
        CURRENT_TASK_META.current =
        CURRENT_TASK_META[componentIdx] = { taskID, componentIdx };
        return fn();
      } catch (err) {
        _debugLog("error while executing sync callee/callback", {
          ...args,
          err,
        });
        throw err;
      } finally {
        // Synchronous wrappers can nest without any intervening JS
        // scheduling. Restore the caller rather than clearing it so
        // helper core exports (for example fused return adapters) can
        // temporarily run under a different task of the same component.
        CURRENT_TASK_META[componentIdx] = previous;
        CURRENT_TASK_META.current = previousCurrent;
      }
    }
    
    async function _withGlobalCurrentTaskMetaAsync(args) {
      _debugLog('[_withGlobalCurrentTaskMetaAsync()] args', args);
      if (!args) { throw new TypeError('args missing'); }
      if (args.taskID === undefined) { throw new TypeError('missing task ID'); }
      if (args.componentIdx === undefined) { throw new TypeError('missing component idx'); }
      if (!args.fn) { throw new TypeError('missing fn'); }
      
      const { taskID, componentIdx, fn } = args;
      
      try {
        CURRENT_TASK_META.current =
        CURRENT_TASK_META[componentIdx] = { taskID, componentIdx };
        return await fn();
      } catch (err) {
        _debugLog("error while executing async callee/callback", {
          ...args,
          err,
        });
        throw err;
      } finally {
        CURRENT_TASK_META[componentIdx] = null;
        if (CURRENT_TASK_META.current?.taskID === taskID) {
          CURRENT_TASK_META.current = null;
        }
      }
    }
    
    class AsyncTask {
      static _ID = 0n;
      
      static State = {
        INITIAL: 'initial',
        CANCELLED: 'cancelled',
        CANCEL_PENDING: 'cancel-pending',
        CANCEL_DELIVERED: 'cancel-delivered',
        RESOLVED: 'resolved',
      }
      
      static BlockResult = {
        CANCELLED: 'block.cancelled',
        NOT_CANCELLED: 'block.not-cancelled',
      }
      
      #id;
      #componentIdx;
      #state;
      #isAsync;
      #isManualAsync;
      #callingWasmExport = true;
      #lockFreeEntry = false;
      #preserveFutureResult;
      #entryFnName = null;
      
      #onResolveHandlers = [];
      #progressWaiters = [];
      #completionPromise = null;
      #completionValue;
      #completionReady = false;
      #settleCompletionPromise;
      #rejected = false;
      
      #exitPromise = null;
      #onExitHandlers = [];
      
      #memoryIdx = null;
      #memory = null;
      
      #callbackFn = null;
      #callbackFnName = null;
      
      #postReturnFn = null;
      
      #getCalleeParamsFn = null;
      #calleeIsAsync = null;
      #admissionTicket = null;
      #funcTypeIsAsync = false;
      #returnResultTypeIdx = null;
      
      #stringEncoding = null;
      
      #parentSubtask = null;
      
      #errHandling;
      
      #backpressurePromise;
      #backpressureWaiters = 0n;
      
      #returnLowerFns = null;
      
      #resourceScopeId;
      #resourceBorrowCount = 0;
      #resourceLenders = [];
      #resourceScopeExited = false;
      
      #subtasks = [];
      
      #entered = false;
      #exited = false;
      #errored = null;
      
      cancelled = false;
      cancelRequested = false;
      alwaysTaskReturn = false;
      
      returnCalls =  0;
      storage = [0, 0];
      tmpRetI64HighBits = 0|0;
      
      constructor(opts) {
        this.#id = ++AsyncTask._ID;
        this.#resourceScopeId = ++RESOURCE_SCOPE_ID;
        RESOURCE_SCOPE_TASKS.set(this.#resourceScopeId, this);
        
        if (opts?.componentIdx === undefined) {
          throw new TypeError('missing component id during task creation');
        }
        this.#componentIdx = opts.componentIdx;
        
        this.#state = AsyncTask.State.INITIAL;
        this.#isAsync = opts?.isAsync ?? false;
        this.#isManualAsync = opts?.isManualAsync ?? false;
        this.#preserveFutureResult = opts?.preserveFutureResult ?? false;
        this.#entryFnName = opts.entryFnName;
        // Tasks that execute guest slices (export calls, fused
        // callees) default to true; import-handler tasks pass false
        // explicitly (they run host code nested inside the caller's
        // already-locked slice).
        this.#callingWasmExport = opts?.callingWasmExport !== false;
        
        const {
          promise: completionPromise,
          resolve: resolveCompletionPromise,
          reject: rejectCompletionPromise,
        } = promiseWithResolvers();
        this.#completionPromise = completionPromise;
        // A nested rejection can reach the root task while its Wasm
        // entrypoint is still suspended, before the export wrapper awaits
        // this promise. Mark it handled immediately while preserving the
        // original rejected promise for the eventual caller.
        completionPromise.catch(() => {});
        
        let completionSettled = false;
        const settleCompletionPromise = () => {
          if (completionSettled || !this.#completionReady) { return; }
          completionSettled = true;
          if (this.#errored !== null) {
            rejectCompletionPromise(this.#errored);
          } else if (this.#rejected) {
            rejectCompletionPromise(this.#completionValue);
          } else if (
          this.#preserveFutureResult
          && this.#completionValue instanceof FutureValue
          ) {
            this.#completionValue.resolveAsValue(resolveCompletionPromise);
          } else {
            resolveCompletionPromise(this.#completionValue);
          }
        };
        
        this.#settleCompletionPromise = settleCompletionPromise;
        this.#onResolveHandlers.push((results) => {
          if (this.#parentSubtask !== null) { return; }
          if (!this.#isAsync && !this.#isManualAsync) { return; }
          this.#completionValue = results;
          this.#completionReady = true;
          // Publish after the current guest slice returns, so a trap
          // in that slice can still reject the call. Do not wait for
          // task exit: detached work may require further host calls
          // or consumption of a returned resource's stream.
        });
        
        const {
          promise: exitPromise,
          resolve: resolveExitPromise,
          reject: rejectExitPromise,
        } = promiseWithResolvers();
        this.#exitPromise = exitPromise;
        
        this.#onExitHandlers.push(() => {
          if (this.#parentSubtask === null && (this.#isAsync || this.#isManualAsync)) {
            settleCompletionPromise();
          }
          resolveExitPromise();
        });
        
        if (opts.callbackFn) { this.#callbackFn = opts.callbackFn; }
        if (opts.callbackFnName) { this.#callbackFnName = opts.callbackFnName; }
        
        if (opts.getCalleeParamsFn) { this.#getCalleeParamsFn = opts.getCalleeParamsFn; }
        if (opts.stringEncoding) { this.#stringEncoding = opts.stringEncoding; }
        
        if (opts.parentSubtask) { this.#parentSubtask = opts.parentSubtask; }
        
        
        if (opts.errHandling) { this.#errHandling = opts.errHandling; }
      }
      
      taskState() { return this.#state; }
      id() { return this.#id; }
      componentIdx() { return this.#componentIdx; }
      entryFnName() { return this.#entryFnName; }
      
      resourceScopeId() { return this.#resourceScopeId; }
      
      addBorrowedHandle() {
        if (this.#resourceScopeExited) {
          throw new Error('cannot add a borrow to an exited resource scope');
        }
        this.#resourceBorrowCount++;
      }
      
      removeBorrowedHandle() {
        if (this.#resourceBorrowCount === 0) {
          throw new Error('resource borrow count underflow');
        }
        this.#resourceBorrowCount--;
      }
      
      addResourceLender(table, handle) {
        if (this.#resourceScopeExited) {
          throw new Error('cannot add a lender to an exited resource scope');
        }
        this.#resourceLenders.push({ table, handle });
      }
      
      validateResourceBorrowScope() {
        if (this.#resourceScopeExited) { return; }
        if (this.#resourceBorrowCount !== 0) {
          throw new WebAssemblyRuntimeError('borrow handles still remain at the end of the call');
        }
        for (const { table, handle } of this.#resourceLenders) {
          const idx = handle << 1;
          const lendCount = table[idx];
          if (!Number.isInteger(lendCount) || lendCount <= 0 || lendCount >= 2**30) {
            throw new Error('invalid resource lender state at scope exit');
          }
          table[idx] = lendCount - 1;
        }
        this.#resourceLenders = [];
        this.#resourceScopeExited = true;
        RESOURCE_SCOPE_TASKS.delete(this.#resourceScopeId);
      }
      
      completionPromise() { return this.#completionPromise; }
      settleCompletion() { this.#settleCompletionPromise(); }
      exitPromise() { return this.#exitPromise; }
      
      waitForProgress() {
        const { promise, resolve } = promiseWithResolvers();
        this.#progressWaiters.push(resolve);
        return promise;
      }
      
      notifyProgress() {
        const waiters = this.#progressWaiters;
        this.#progressWaiters = [];
        for (const resolve of waiters) { resolve(); }
      }
      
      isAsync() { return this.#isAsync; }
      isManualAsync() { return this.#isManualAsync; }
      isSync() { return !this.isAsync(); }
      
      getErrHandling() { return this.#errHandling; }
      
      hasCallback() { return this.#callbackFn !== null; }
      
      getReturnMemoryIdx() { return this.#memoryIdx; }
      setReturnMemoryIdx(idx) {
        if (idx === null) { return; }
        this.#memoryIdx = idx;
      }
      
      getReturnMemory() { return this.#memory; }
      setReturnMemory(m) {
        if (m === null) { return; }
        this.#memory = m;
      }
      
      setReturnLowerFns(fns) { this.#returnLowerFns = fns; }
      getReturnLowerFns() { return this.#returnLowerFns; }
      
      setCalleeIsAsync(value) {
        if (typeof value !== 'boolean') { throw new TypeError('callee async state must be a boolean'); }
        this.#calleeIsAsync = value;
      }
      
      setParentSubtask(subtask) {
        if (!subtask || !(subtask instanceof AsyncSubtask)) { return }
        if (this.#parentSubtask) { throw new Error('parent subtask can only be set once'); }
        this.#parentSubtask = subtask;
      }
      
      getParentSubtask() { return this.#parentSubtask; }
      
      // TODO(threads): this is very inefficient, we can pass along a root task,
      // and ideally do not need this once thread support is in place
      getRootTask() {
        let currentSubtask = this.getParentSubtask();
        let task = this;
        while (currentSubtask) {
          task = currentSubtask.getParentTask();
          currentSubtask = task.getParentSubtask();
        }
        return task;
      }
      
      setPostReturnFn(f) {
        if (!f) { return; }
        if (this.#postReturnFn) { throw new Error('postReturn fn can only be set once'); }
        this.#postReturnFn = f;
      }
      
      setCallbackFn(f, name) {
        if (!f) { return; }
        if (this.#callbackFn) { throw new Error('callback fn can only be set once'); }
        this.#callbackFn = f;
        this.#callbackFnName = name;
      }
      
      getCallbackFnName() {
        if (!this.#callbackFnName) { return undefined; }
        return this.#callbackFnName;
      }
      
      runCallbackFn(...args) {
        if (!this.#callbackFn) { throw new Error('no callback function has been set for task'); }
        if (this.#callbackFn._jcoMaySuspend === false) {
          return _withGlobalCurrentTaskMeta({
            taskID: this.#id,
            componentIdx: this.#componentIdx,
            fn: () => this.#callbackFn.apply(null, args),
          });
        }
        return _withGlobalCurrentTaskMetaAsync({
          taskID: this.#id,
          componentIdx: this.#componentIdx,
          fn: () => { return this.#callbackFn.apply(null, args); }
        });
      }
      
      getCalleeParams() {
        if (!this.#getCalleeParamsFn) { throw new Error('missing/invalid getCalleeParamsFn'); }
        return this.#getCalleeParamsFn();
      }
      
      // Legacy manually-async exports are sync-typed in the component
      // but use JSPI precisely so their guest stack may suspend.
      // Canonical ABI: only sync-typed callees may not block (`canon_lift`);
      // an async-lifted callee may, even when called through a sync lowering.
      mayBlock() { return this.isAsync() || this.isManualAsync() || this.isResolvedState() || this.#funcTypeIsAsync }
      // (an async-typed function may block however it was lifted)
      setFuncTypeIsAsync(v) { this.#funcTypeIsAsync = v; }
      // The interned result type of the task's function (checked by `task.return`)
      setReturnResultTypeIdx(v) { this.#returnResultTypeIdx = v; }
      returnResultTypeIdx() { return this.#returnResultTypeIdx; }
      
      mayEnter(task) {
        const cstate = getOrCreateAsyncState(this.#componentIdx);
        if (cstate.hasBackpressure()) {
          _debugLog('[AsyncTask#mayEnter()] disallowed due to backpressure', { taskID: this.#id });
          return false;
        }
        if (!cstate.callingSyncImport()) {
          _debugLog('[AsyncTask#mayEnter()] disallowed due to sync import call', { taskID: this.#id });
          return false;
        }
        const callingSyncExportWithSyncPending = cstate.callingSyncExport && !task.isAsync;
        if (!callingSyncExportWithSyncPending) {
          _debugLog('[AsyncTask#mayEnter()] disallowed due to sync export w/ sync pending', { taskID: this.#id });
          return false;
        }
        return true;
      }
      
      enterSync() {
        if (this.needsExclusiveLock()) {
          const cstate = getOrCreateAsyncState(this.#componentIdx);
          if (!cstate.isExclusivelyLocked()) {
            cstate.exclusiveLock(this.#id);
          } else {
            // A host-called sync export arriving while another
            // task's slice holds the lock: synchronous entry
            // cannot wait, and historically this entry silently
            // stole the hold. Run without the lock instead --
            // the holder's bookkeeping stays intact and its
            // release still pairs
            this.#lockFreeEntry = true;
            _debugLog('[AsyncTask#enterSync()] entering without exclusive lock', {
              taskID: this.#id,
              componentIdx: this.#componentIdx,
            });
          }
        }
        return true;
      }
      
      tryEnter() {
        if (this.#entered) {
          throw new Error(`task with ID [${this.#id}] should not be entered twice`);
        }
        
        if (this.deliverPendingCancel({ cancellable: true })) {
          this.cancel();
          return false;
        }
        
        const cstate = getOrCreateAsyncState(this.#componentIdx);
        if (this.isSync()) {
          this.#entered = true;
          return true;
        }
        if (cstate.hasBackpressure()) { return null; }
        // Entries already queued for this instance go first.
        if (cstate.hasPendingAdmissions()) { return null; }
        if (this.needsExclusiveLock()) {
          if (cstate.isExclusivelyLocked()) { return null; }
          cstate.exclusiveLock(this.#id);
        }
        
        if (this.deliverPendingCancel({ cancellable: true })) {
          cstate.exclusiveRelease(this.#id);
          this.cancel();
          return false;
        }
        
        this.#entered = true;
        return true;
      }
      
      async enter(opts) {
        _debugLog('[AsyncTask#enter()] args', {
          taskID: this.#id,
          componentIdx: this.#componentIdx,
          subtaskID: this.getParentSubtask()?.id(),
          args: opts,
          entryFnName: this.#entryFnName,
        });
        
        if (this.#entered) {
          throw new Error(`task with ID [${this.#id}] should not be entered twice`);
        }
        
        // If cancellation was requested before the task was entered, resolve
        // as cancelled without ever running guest code
        if (this.deliverPendingCancel({ cancellable: true })) {
          this.cancel();
          return false;
        }
        
        const cstate = getOrCreateAsyncState(this.#componentIdx);
        
        if (opts?.isHost) {
          this.#entered = true;
          // A guest task may be synchronously blocked in this
          // host entry. Propagate that boundary so an async
          // cancellation driver can yield BLOCKED while the host
          // operation is outstanding.
          const parentTask = this.#parentSubtask?.getParentTask();
          if (
          parentTask?.taskState() === AsyncTask.State.CANCEL_DELIVERED
          || (parentTask && !parentTask.hasCallback())
          ) {
            parentTask.notifyProgress();
          }
          return this.#entered;
        }
        
        // NOTE: concurrent task lifetimes within one component instance are
        // permitted by the Component Model: entry is governed by the
        // backpressure and exclusive-lock checks below (the lock is held per
        // execution slice, not for the task's lifetime).
        //
        // Serializing entire task lifetimes here (the former "execution slot" queue)
        // deadlocks pipelines where a parked long-lived task's progress depends on a
        // later entry into the same component.
        
        // If a task is synchronous then we can avoid component-relevant
        // tracking and immediately enter.
        if (this.isSync()) {
          this.#entered = true;
          
          // TODO(breaking): remove once manually-specifying async fns is removed
          // It is currently possible for an actually sync export to be specified
          // as async via JSPI
          if (this.#isManualAsync) {
            if (this.needsExclusiveLock()) { await cstate.acquireExclusiveLock(this.#id); }
          }
          
          return this.#entered;
        }
        
        // Enter in the order the calls were made: queue behind every
        // earlier entry into this instance, whatever it waits for.
        const ticket = cstate.takeAdmissionTicket(this.#id);
        this.#admissionTicket = ticket;
        let entered = false;
        try {
          entered = await this.#enterQueued(cstate, ticket);
          return entered;
        } finally {
          // An entered task keeps the slot until its first slice ends
          // (`endFirstSlice`): the next call is admitted once this one
          // returned, blocked or trapped, as `Store.invoke` runs a call.
          if (!entered) { this.endFirstSlice(); }
        }
      }
      
      // The first slice of this task ended (it returned, blocked or trapped):
      // the next entry into the instance may be admitted (Canonical ABI
      // `Store.invoke` runs a call until it first blocks or returns).
      endFirstSlice() {
        const ticket = this.#admissionTicket;
        if (ticket === null) { return; }
        this.#admissionTicket = null;
        getOrCreateAsyncState(this.#componentIdx).releaseAdmissionTicket(ticket);
      }
      
      async #enterQueued(cstate, ticket) {
        await cstate.waitForAdmissionTurn(ticket);
        // Cancelled before it started while it was queued: the task was
        // retired already and must not park in a wait as a dead entry.
        if (this.isResolvedState() || this.isCancelled()) { return false; }
        
        // Wait until there is no backpressure *and* the exclusive lock (if
        // needed) is ours. Backpressure can be set while we wait for the
        // lock (by the task holding it), so it's checked again once the lock
        // is acquired, as the Canonical ABI's `enter_implicit_thread` waits
        // for both together.
        while (true) {
          if (cstate.hasBackpressure()) {
            cstate.addBackpressureWaiter();
            
            const result = await this.waitUntil({
              readyFn: () => {
                return !cstate.hasBackpressure();
              },
              cancellable: true,
            });
            
            cstate.removeBackpressureWaiter();
            
            if (!result || this.isCancelled()) {
              if (!this.isResolvedState()) { this.cancel(); }
              return false;
            }
          }
          
          // Acquire the per-slice exclusive lock (FIFO-queued when
          // contended); the first slice runs under this hold and the
          // driver loop releases/re-acquires it per slice thereafter.
          if (this.needsExclusiveLock()) {
            await cstate.acquireExclusiveLock(this.#id);
            if (cstate.hasBackpressure()) {
              cstate.exclusiveRelease(this.#id);
              continue;
            }
          }
          break;
        }
        
        // The store may have trapped (e.g. a deadlock was detected) while
        // this task waited to enter: it must not run, and its call fails
        // with that trap.
        try {
          cstate.throwIfInterrupted();
        } catch (err) {
          cstate.exclusiveRelease(this.#id);
          this.setErrored(err);
          return false;
        }
        
        // Cancellation-before-start may resolve this task while its
        // queued lock acquisition is still pending. Acquiring the lock
        // does not make the already-resolved task runnable again.
        if (this.isResolvedState() || this.isCancelled()) {
          cstate.exclusiveRelease(this.#id);
          return false;
        }
        
        // Cancellation can be requested while entry is waiting for
        // backpressure or its exclusive lock. Do not execute the guest
        // after acquiring a lock for a task that should no longer start.
        if (this.deliverPendingCancel({ cancellable: true })) {
          cstate.exclusiveRelease(this.#id);
          this.cancel();
          return false;
        }
        
        this.#entered = true;
        return this.#entered;
      }
      
      isRunningState() { return this.#state !== AsyncTask.State.RESOLVED; }
      isResolvedState() { return this.#state === AsyncTask.State.RESOLVED; }
      isResolved() { return this.#state === AsyncTask.State.RESOLVED; }
      isExited() { return this.#exited; }
      
      async waitUntil(opts) {
        const { readyFn, cancellable } = opts;
        _debugLog('[AsyncTask#waitUntil()] args', { taskID: this.#id, args: { cancellable } });
        
        // TODO(fix): check for cancel
        // TODO(fix): determinism
        // TODO(threads): add this thread to waiting list
        
        const keepGoing = await this.suspendUntil({
          readyFn,
          cancellable,
        });
        
        return keepGoing;
      }
      
      async yieldUntil(opts) {
        const { readyFn, cancellable } = opts;
        _debugLog('[AsyncTask#yieldUntil()]', {
          taskID: this.#id,
          args: {
            cancellable,
          },
          componentIdx: this.#componentIdx,
        });
        
        // A callback YIELD is an explicit request to let other work run.
        // Unlike waits whose condition is already ready, it must always
        // suspend for at least one scheduler turn.
        const keepGoing = await this.immediateSuspend({ readyFn, cancellable });
        if (keepGoing) {
          return {
            code: ASYNC_EVENT_CODE.NONE,
            payload0: 0,
            payload1: 0,
          };
        }
        
        return {
          code: ASYNC_EVENT_CODE.TASK_CANCELLED,
          payload0: 0,
          payload1: 0,
        };
      }
      
      async suspendUntil(opts) {
        const { cancellable, readyFn } = opts;
        _debugLog('[AsyncTask#suspendUntil()] args', {
          taskID: this.#id,
          args: {
            cancellable,
          },
          componentIdx: this.#componentIdx,
        });
        
        const pendingCancelled = this.deliverPendingCancel({ cancellable });
        if (pendingCancelled) { return false; }
        
        const completed = await this.immediateSuspendUntil({ readyFn, cancellable });
        return completed;
      }
      
      suspendUntilCallback(opts, onResume) {
        const { cancellable, readyFn } = opts;
        if (this.deliverPendingCancel({ cancellable })) {
          onResume(false);
          return;
        }
        
        const cstate = getOrCreateAsyncState(this.#componentIdx);
        cstate.suspendTask({
          task: this,
          cancellable,
          readyFn: () => {
            if (cancellable && this.#state === AsyncTask.State.CANCEL_PENDING) {
              return true;
            }
            return readyFn();
          },
          onResume: (keepGoing) => {
            if (keepGoing && this.deliverPendingCancel({ cancellable })) {
              keepGoing = false;
            }
            onResume(keepGoing);
          },
        });
      }
      
      // TODO(threads): equivalent to thread.suspend_until()
      async immediateSuspendUntil(opts) {
        const { cancellable, readyFn } = opts;
        _debugLog('[AsyncTask#immediateSuspendUntil()] args', {
          args: {
            cancellable,
            readyFn,
          },
          taskID: this.#id,
          componentIdx: this.#componentIdx,
        });
        
        const ready = readyFn();
        if (ready && ASYNC_DETERMINISM === 'random') {
          const coinFlip = _coinFlip();
          if (coinFlip) { return true }
        }
        
        const keepGoing = await this.immediateSuspend({ cancellable, readyFn });
        return keepGoing;
      }
      
      async immediateSuspend(opts) { // NOTE: equivalent to thread.suspend()
      // A task that already resolved (via `task.return`) has delivered
      // its result: a caller must not wait for this block to end
      // (Canonical ABI: `on_resolve` runs at `task.return`).
      this.settleCompletion();
      // TODO(threads): store readyFn on the thread
      const { cancellable, readyFn } = opts;
      _debugLog('[AsyncTask#immediateSuspend()] args', { cancellable, readyFn });
      
      const pendingCancelled = this.deliverPendingCancel({ cancellable });
      if (pendingCancelled) { return false; }
      
      const cstate = getOrCreateAsyncState(this.#componentIdx);
      const keepGoing = await cstate.suspendTask({
        task: this,
        cancellable,
        readyFn: () => {
          // A pending cancellation request wakes cancellable waits
          if (cancellable && this.#state === AsyncTask.State.CANCEL_PENDING) {
            return true;
          }
          return readyFn();
        },
      });
      if (keepGoing && this.deliverPendingCancel({ cancellable })) { return false; }
      return keepGoing;
    }
    
    deliverPendingCancel(opts) {
      const { cancellable } = opts;
      _debugLog('[AsyncTask#deliverPendingCancel()]', {
        args: { cancellable },
        taskID: this.#id,
        componentIdx: this.#componentIdx,
      });
      
      if (cancellable && this.#state === AsyncTask.State.CANCEL_PENDING) {
        this.#state = AsyncTask.State.CANCEL_DELIVERED;
        return true;
      }
      
      return false;
    }
    
    isCancelled() { return this.cancelled }
    cancellationRequested() { return this.cancelRequested; }
    
    // Request cooperative cancellation of this task, called on behalf of a
    // supertask performing `subtask.cancel` on the subtask this task backs.
    //
    // The request is delivered at this task's next cancellable wait
    // (see suspendUntil/immediateSuspend), at which point the task is
    // expected to acknowledge via `task.cancel` or still resolve via
    // `task.return`.
    requestCancellation() {
      _debugLog('[AsyncTask#requestCancellation()] args', {
        taskID: this.#id,
        componentIdx: this.#componentIdx,
        state: this.#state,
      });
      if (this.isResolvedState() || this.cancelRequested) { return; }
      this.cancelRequested = true;
      if (this.#state === AsyncTask.State.INITIAL) {
        this.#state = AsyncTask.State.CANCEL_PENDING;
        // A task still waiting for backpressure or its
        // initial instance lock has no guest thread to
        // resume. Cancellation is therefore delivered
        // and acknowledged eagerly as
        // CANCELLED_BEFORE_STARTED.
        if (!this.#entered) {
          this.deliverPendingCancel({ cancellable: true });
          this.cancel();
          
          const cstate = getOrCreateAsyncState(this.#componentIdx);
          // `enter()` may already be parked either in the scheduler's
          // explicit-backpressure wait or in the exclusive-lock FIFO.
          // Wake/remove that entry work now so it cannot retain a timer,
          // waiter count, or lock-queue slot after cancellation.
          cstate.resumeTaskByID(this.#id);
          cstate.cancelExclusiveLockWaiter(this.#id);
          
          // No guest thread was registered, so no driver loop will call
          // `exit()`. Retire the task's JS bookkeeping explicitly.
          this.exit({ skipExclusiveLockCheck: true });
          return;
        }
      }
      // Nudge the component's tick loop so that any suspended cancellable
      // wait observes the pending cancellation promptly
      getOrCreateAsyncState(this.#componentIdx).runTickLoop();
    }
    
    cancel(args) {
      _debugLog('[AsyncTask#cancel()] args', { });
      if (this.taskState() !== AsyncTask.State.CANCEL_DELIVERED) {
        throw new Error('`task.cancel` called by task which has not been cancelled');
      }
      this.validateResourceBorrowScope();
      this.cancelled = true;
      // Cancelled tasks resolve with no value (spec: `Task.cancel` calls
      // `on_resolve(None)`); an explicit error is only present on the
      // host-driven rejection path (see `reject()`).
      this.onResolve(args?.error ?? null);
      this.#state = AsyncTask.State.RESOLVED;
      // A task cancelled before entry has no driver loop that can
      // report its exit. Entered tasks notify after releasing their
      // component slice in `exit()`.
      if (!this.#entered) { this.notifyProgress(); }
    }
    
    onResolve(taskValue) {
      const handlers = this.#onResolveHandlers;
      this.#onResolveHandlers = [];
      for (const f of handlers) {
        try {
          f(taskValue);
        } catch (err) {
          _debugLog("[AsyncTask#onResolve] error during task resolve handler", err);
          throw err;
        }
      }
      
      // Rejections are control-flow failures, not canonical ABI results.
      // Propagate them through the subtask chain without running return
      // lowering or post-return hooks for a successful result.
      if (this.#rejected) {
        this.#parentSubtask?.reject(taskValue);
        return;
      }
      
      // NOTE: if the parent subtask has already been resolved (e.g. it was
      // cancelled via `subtask.cancel` while this task was still pending),
      // this task's resolution must be discarded rather than delivered.
      const parentSubtaskPending = this.#parentSubtask && !this.#parentSubtask.isResolved();
      const taskReturned = !this.isCancelled();
      
      if (parentSubtaskPending && taskReturned) {
        const meta = this.#parentSubtask.getCallMetadata();
        // Run the rturn fn if it has not already been called -- this *should* have happened in
        // `task.return`, but some paths do not go through task.return (e.g. async lower of sync fn
        // which goes through prepare + async-start-call)
        if (meta.returnFn && !meta.returnFnCalled) {
          _debugLog('[AsyncTask#onResolve()] running returnFn', {
            componentIdx: this.#componentIdx,
            taskID: this.#id,
            subtaskID: this.#parentSubtask.id(),
          });
          const callerTask = this.#parentSubtask.getParentTask();
          _withGlobalCurrentTaskMeta({
            taskID: callerTask.id(),
            componentIdx: callerTask.componentIdx(),
            fn: () => meta.returnFn.apply(null, [taskValue, meta.resultPtr]),
          });
          meta.returnFnCalled = true;
        }
      }
      
      if (this.#postReturnFn && taskReturned) {
        _debugLog('[AsyncTask#onResolve()] running post return ', {
          componentIdx: this.#componentIdx,
          taskID: this.#id,
        });
        try {
          _withGlobalCurrentTaskMeta({
            taskID: this.#id,
            componentIdx: this.#componentIdx,
            fn: () => this.#postReturnFn(taskValue),
          });
        } catch (err) {
          _debugLog("[AsyncTask#onResolve] error during task resolve handler", err);
          throw err;
        }
      }
      
      if (parentSubtaskPending) {
        this.#parentSubtask.onResolve(taskValue);
      }
    }
    
    registerOnResolveHandler(f) {
      this.#onResolveHandlers.push(f);
    }
    
    isRejected() { return this.#rejected; }
    
    isErrored() { return this.#errored; }
    setErrored(err) {
      // Preserve the originating trap when unwinding through
      // additional guest frames produces secondary traps (often
      // an `unreachable` after a call which was expected to trap).
      if (this.#errored === null) { this.#errored = err; }
    }
    
    reject(taskErr) {
      _debugLog('[AsyncTask#reject()] args', {
        componentIdx: this.#componentIdx,
        taskID: this.#id,
        parentSubtask: this.#parentSubtask,
        parentSubtaskID: this.#parentSubtask?.id(),
        entryFnName: this.entryFnName(),
        callbackFnName: this.#callbackFnName,
        errMsg: taskErr.message,
      });
      
      this.setErrored(taskErr);
      if (this.#rejected) { return; }
      
      // A task may call `task.return` before its callback exits.
      // A trap in cleanup or spawned work must still reject the
      // host call and poison the enclosing task chain.
      if (this.isResolvedState()) {
        this.#rejected = true;
        this.#errored = taskErr;
        const parentTask = this.#parentSubtask?.getParentTask();
        if (parentTask) { parentTask.reject(taskErr); }
        return;
      }
      
      this.#rejected = true;
      this.cancelRequested = true;
      this.#state = AsyncTask.State.CANCEL_PENDING;
      const cancelled = this.deliverPendingCancel({ cancellable: true });
      
      // TODO: do cleanup here to reset the machinery so we can run again?
      
      this.cancel({ error: taskErr });
    }
    
    resolve(results) {
      _debugLog('[AsyncTask#resolve()] args', {
        componentIdx: this.#componentIdx,
        taskID: this.#id,
        entryFnName: this.entryFnName(),
        callbackFnName: this.#callbackFnName,
      });
      
      if (this.#state === AsyncTask.State.RESOLVED) {
        if (this.#errored !== null) { throw this.#errored; }
        throw new Error(`(component [${this.#componentIdx}]) task [${this.#id}]  is already resolved (did you forget to wait for an import?)`);
      }
      
      this.validateResourceBorrowScope();
      
      this.#state = AsyncTask.State.RESOLVED;
      
      switch (results.length) {
        case 0:
        this.onResolve(undefined);
        break;
        case 1:
        this.onResolve(results[0]);
        break;
        default:
        _debugLog('[AsyncTask#resolve()] unexpected number of results', {
          componentIdx: this.#componentIdx,
          results,
          taskID: this.#id,
          subtaskID: this.#parentSubtask?.id(),
          entryFnName: this.#entryFnName,
          callbackFnName: this.#callbackFnName,
        });
        throw new Error('unexpected number of results');
      }
    }
    
    exit(args) {
      _debugLog('[AsyncTask#exit()]', {
        componentIdx: this.#componentIdx,
        taskID: this.#id,
      });
      
      this.endFirstSlice();
      if (this.#exited)  { throw new Error("task has already exited"); }
      
      if (this.#state !== AsyncTask.State.RESOLVED) {
        // (Canonical ABI `Task.exit_implicit_thread`: a task must resolve before it exits)
        throw new WebAssemblyRuntimeError(`(component [${this.#componentIdx}]) task [${this.#id}] exited without resolution`);
      }
      
      this.validateResourceBorrowScope();
      
      const state = getOrCreateAsyncState(this.#componentIdx);
      if (!state) { throw new Error('missing async state for component [' + this.#componentIdx + ']'); }
      
      // Exempt the host from exclusive lock check
      if (this.#componentIdx !== -1 && !args?.skipExclusiveLockCheck && !this.#lockFreeEntry) {
        if (this.needsExclusiveLock() && !state.exclusivelyLockedBy(this.#id)) {
          throw new Error(`task [${this.#id}] exit: component [${this.#componentIdx}] should have been exclusively locked by it`);
        }
      }
      
      // Ownership-checked: releases only this task's own hold (a
      // task exiting while another task's slice holds the lock no
      // longer clears the foreign hold).
      state.exclusiveRelease(this.#id);
      this.notifyProgress();
      
      for (const f of this.#onExitHandlers) {
        try {
          f();
        } catch (err) {
          console.error("error during task exit handler", err);
          throw err;
        }
      }
      
      this.#exited = true;
      clearCurrentTask(this.#componentIdx, this.id());
    }
    
    needsExclusiveLock() {
      // Host (-1) tasks model host-side import handling: there is no
      // guest linear memory or executor state to protect, and host
      // calls from unrelated guest components would contend spuriously.
      if (this.#componentIdx === -1) { return false; }
      // Import-handler tasks (CallInterface) run host code nested
      // inside the calling guest slice, which already holds the
      // lock; only tasks that execute guest slices need it.
      if (!this.#callingWasmExport) { return false; }
      // A sync-lifted callee cannot be reentered until the whole
      // stackful call returns. This is the Component Model's
      // automatic-backpressure rule for async-lowered calls.
      return !this.#isAsync || this.hasCallback() || this.#calleeIsAsync === false;
    }
    
    createSubtask(args) {
      _debugLog('[AsyncTask#createSubtask()] args', args);
      const { componentIdx, childTask, callMetadata, fnName, isAsync, isManualAsync } = args;
      
      const cstate = getOrCreateAsyncState(this.#componentIdx);
      if (!cstate) {
        throw new Error(`invalid/missing async state for component idx [${componentIdx}]`);
      }
      
      const waitable = new Waitable({
        componentIdx: this.#componentIdx,
        target: `subtask (internal ID [${this.#id}])`,
      });
      
      const newSubtask = new AsyncSubtask({
        componentIdx,
        childTask,
        parentTask: this,
        callMetadata,
        isAsync,
        isManualAsync,
        fnName,
        waitable,
      });
      this.#subtasks.push(newSubtask);
      newSubtask.setTarget(`subtask (internal ID [${newSubtask.id()}], waitable [${waitable.idx()}], component [${componentIdx}])`);
      // The subtask gets a handle index in this task's table only once the
      // guest is given it (see `AsyncSubtask#ensureHandle`).
      return newSubtask;
    }
    
    getLatestSubtask() {
      return this.#subtasks.at(-1);
    }
    
    getSubtaskByWaitableRep(rep) {
      if (rep === undefined) { throw new TypeError('missing rep'); }
      return this.#subtasks.find(s => s.waitableRep() === rep);
    }
    
    currentSubtask() {
      _debugLog('[AsyncTask#currentSubtask()]');
      if (this.#subtasks.length === 0) { return undefined; }
      return this.#subtasks.at(-1);
    }
    
    removeSubtask(subtask) {
      if (this.#subtasks.length === 0) {
        throw new Error('cannot end current subtask: no current subtask');
      }
      this.#subtasks = this.#subtasks.filter(t => t !== subtask);
      return subtask;
    }
  }
  
  function createNewCurrentTask(args) {
    _debugLog('[createNewCurrentTask()] args', args);
    const {
      componentIdx,
      isAsync,
      isManualAsync,
      preserveFutureResult,
      entryFnName,
      parentSubtaskID,
      callbackFnName,
      getCallbackFn,
      getParamsFn,
      stringEncoding,
      errHandling,
      getCalleeParamsFn,
      resultPtr,
      callingWasmExport,
    } = args;
    if (componentIdx === undefined || componentIdx === null) {
      throw new Error('missing/invalid component instance index while starting task');
    }
    let taskMetas = ASYNC_TASKS_BY_COMPONENT_IDX.get(componentIdx);
    const callbackFn = getCallbackFn ? getCallbackFn() : null;
    
    const newTask = new AsyncTask({
      componentIdx,
      isAsync,
      isManualAsync,
      preserveFutureResult,
      entryFnName,
      callbackFn,
      callbackFnName,
      stringEncoding,
      getCalleeParamsFn,
      resultPtr,
      errHandling,
      callingWasmExport,
    });
    
    const newTaskID = newTask.id();
    const newTaskMeta = { id: newTaskID, componentIdx, task: newTask };
    
    // NOTE: do not track host tasks
    ASYNC_CURRENT_TASK_IDS.push(newTaskID);
    ASYNC_CURRENT_COMPONENT_IDXS.push(componentIdx);
    
    if (!taskMetas) {
      taskMetas = [newTaskMeta];
      ASYNC_TASKS_BY_COMPONENT_IDX.set(componentIdx, [newTaskMeta]);
    } else {
      taskMetas.push(newTaskMeta);
    }
    
    return [newTask, newTaskID];
  }
  const ASYNC_BLOCKED_CODE = 0xFFFF_FFFF;
  const I32_MAX= 2_147_483_647;
  
  const I32_MIN = -2_147_483_648;
  
  const _typeCheckValidI32 = (n) => typeof n === 'number' && n >= I32_MIN && n <= I32_MAX;
  
  
  function unpackCallbackResult(result) {
    if (!(_typeCheckValidI32(result))) { throw new Error('invalid callback return value [' + result + '], not a valid i32'); }
    const eventCode = result & 0xF;
    if (eventCode < 0 || eventCode > 3) {
      throw new WebAssemblyRuntimeError('invalid async return value [' + eventCode + '], outside callback code range');
    }
    if (result < 0 || result >= 2**32) { throw new WebAssemblyRuntimeError('invalid callback result'); }
    // TODO: table max length check?
    const waitableSetRep = result >> 4;
    return [eventCode, waitableSetRep];
  }
  
  class WaitableSet {
    #componentIdx;
    #waitables = [];
    #pendingEvent = null;
    #waiting = 0;
    
    target;
    
    constructor(componentIdx) {
      if (componentIdx === undefined) { throw new TypeError("missing/invalid component idx"); }
      this.#componentIdx = componentIdx;
      this.target = `component [${this.#componentIdx}] waitable set`;
    }
    
    componentIdx() { return this.#componentIdx; }
    
    numWaitables() { return this.#waitables.length; }
    numWaiting() { return this.#waiting; }
    
    incrementNumWaiting(n) { this.#waiting += n ?? 1; }
    decrementNumWaiting(n) { this.#waiting -= n ?? 1; }
    
    targets() { return this.#waitables.map(w => w.target); }
    
    setTarget(tgt) { this.target = tgt; }
    
    shuffleWaitables() {
      this.#waitables = this.#waitables
      .map(value => ({ value, sort: Math.random() }))
      .sort((a, b) => a.sort - b.sort)
      .map(({ value }) => value);
    }
    
    removeWaitable(waitable) {
      const existing = this.#waitables.find(w => w === waitable);
      if (!existing) { return undefined; }
      this.#waitables = this.#waitables.filter(w => w !== waitable);
      return waitable;
    }
    
    addWaitable(waitable) {
      this.removeWaitable(waitable);
      this.#waitables.push(waitable);
    }
    
    hasPendingEvent() {
      _debugLog('[WaitableSet#hasPendingEvent()] args', {
        componentIdx: this.#componentIdx,
        waitableSet: this,
        waitableSetTargets: this.targets(),
      });
      const waitable = this.#waitables.find(w => w.hasPendingEvent());
      return waitable !== undefined;
    }
    
    getPendingEvent() {
      _debugLog('[WaitableSet#getPendingEvent()] args', {
        componentIdx: this.#componentIdx,
        waitableSet: this,
      });
      for (const waitable of this.#waitables) {
        if (!waitable.hasPendingEvent()) { continue; }
        const event = waitable.getPendingEvent();
        _debugLog('[WaitableSet#getPendingEvent()] found pending event', {
          waitable,
          event,
        });
        return event;
      }
      throw new Error('no waitables had a pending event');
    }
    
    tryWait(opts) {
      _debugLog('[WaitableSet#tryWait()] args', { opts });
      // TODO(threads): this task should be the thread
      const { readyFn, task, cancellable } = opts;
      
      const isReady = () => {
        const hasPendingEvent = this.hasPendingEvent();
        const ready = readyFn();
        return ready && hasPendingEvent;
      };
      const finishWait = (keepGoing) => {
        const event = keepGoing
        ? this.getPendingEvent()
        : {
          code: ASYNC_EVENT_CODE.TASK_CANCELLED,
          payload0: 0,
          payload1: 0,
        };
        return event;
      };
      
      if (task.deliverPendingCancel({ cancellable })) {
        return finishWait(false);
      }
      if (isReady()) { return finishWait(true); }
      return null;
    }
    
    waitUntil(opts) {
      _debugLog('[WaitableSet#waitUntil()] args', { opts });
      const event = this.tryWait(opts);
      if (event !== null) { return event; }
      
      const { readyFn, task, cancellable } = opts;
      const isReady = () => readyFn() && this.hasPendingEvent();
      this.incrementNumWaiting();
      
      return task.suspendUntil({ readyFn: isReady, cancellable }).then(
      (keepGoing) => {
        // Resumed without an event because the task was torn down
        // (e.g. the store trapped): that is not a cancellation the
        // guest may observe and act on.
        if (!keepGoing && task.isErrored()) {
          this.decrementNumWaiting();
          throw task.isErrored();
        }
        const readyEvent = keepGoing
        ? this.getPendingEvent()
        : {
          code: ASYNC_EVENT_CODE.TASK_CANCELLED,
          payload0: 0,
          payload1: 0,
        };
        this.decrementNumWaiting();
        return readyEvent;
      },
      (err) => {
        this.decrementNumWaiting();
        throw err;
      },
      );
    }
    
    waitUntilCallback(opts, onEvent) {
      _debugLog('[WaitableSet#waitUntilCallback()] args', { opts });
      const event = this.tryWait(opts);
      if (event !== null) {
        onEvent(event);
        return;
      }
      
      const { readyFn, task, cancellable } = opts;
      this.incrementNumWaiting();
      task.suspendUntilCallback({
        readyFn: () => readyFn() && this.hasPendingEvent(),
        cancellable,
      }, (keepGoing) => {
        const resumedEvent = keepGoing
        ? this.getPendingEvent()
        : {
          code: ASYNC_EVENT_CODE.TASK_CANCELLED,
          payload0: 0,
          payload1: 0,
        };
        this.decrementNumWaiting();
        onEvent(resumedEvent);
      });
    }
    
  }
  
  function _driverLoop(args) {
    _debugLog('[_driverLoop()] args', args);
    const {
      componentState,
      task,
      fnName,
      isAsync,
    } = args;
    let callbackResult = args.callbackResult;
    
    const callbackFnName = task.getCallbackFnName();
    const componentIdx = task.componentIdx();
    
    if (callbackResult instanceof Promise) {
      throw new Error("callbackResult should be a value, not a promise");
    }
    
    if (callbackResult === undefined) {
      throw new Error("callback result should never be undefined");
    }
    
    let callbackCode;
    let waitableSetRep;
    let unpacked;
    const unpackCallback = (value) => {
      if (!(_typeCheckValidI32(value))) {
        throw new WebAssemblyRuntimeError('invalid callback result [' + value + '], not a number');
      }
      
      unpacked = unpackCallbackResult(value);
      callbackCode = unpacked[0];
      waitableSetRep = unpacked[1];
      if (callbackCode < 0 || callbackCode > 3) {
        throw new WebAssemblyRuntimeError('invalid async return value, outside callback code range');
      }
    };
    
    const cstate = getOrCreateAsyncState(componentIdx);
    
    let eventCode;
    let index;
    let result;
    let asyncRes;
    let wset;
    
    const handleError = (err) => {
      _debugLog('[_driverLoop()] error during async driver loop', {
        fnName,
        callbackFnName,
        componentIdx,
        taskID: task.id(),
        subtaskID: task.getParentSubtask()?.id(),
        parentTaskID: task.getParentSubtask()?.getParentTask()?.id(),
        event: {
          eventCode,
          index,
          result,
        },
        err,
      });
      task.setErrored(err);
      task.reject(err);
      if (!task.isExited()) {
        task.exit({ skipExclusiveLockCheck: true });
      }
    };
    
    const drive = () => {
      try {
        if (callbackCode !== 0) { componentState.exclusiveRelease(task.id()); }
        
        switch (callbackCode) {
          case 0: // EXIT
          _debugLog('[_driverLoop()] async exit indicated', {
            fnName,
            componentIdx,
            callbackFnName,
            taskID: task.id()
          });
          task.exit({ skipExclusiveLockCheck: true });
          return;
          
          case 1: // YIELD
          _debugLog('[_driverLoop()] yield', {
            fnName,
            componentIdx,
            callbackFnName,
            taskID: task.id()
          });
          task.suspendUntilCallback({
            cancellable: true,
            readyFn: () => true,
          }, (keepGoing) => {
            continueWithEvent(keepGoing
            ? {
              code: ASYNC_EVENT_CODE.NONE,
              payload0: 0,
              payload1: 0,
            }
            : {
              code: ASYNC_EVENT_CODE.TASK_CANCELLED,
              payload0: 0,
              payload1: 0,
            });
          });
          task.settleCompletion();
          return;
          
          case 2: // WAIT for a given waitable set
          // (an invalid index traps, like `waitable-set.wait`)
          wset = waitableSetRep === 0 ? undefined : cstate.handles.get(waitableSetRep);
          if (!(wset instanceof WaitableSet)) {
            throw new WebAssemblyRuntimeError(`unknown handle index ${waitableSetRep}`);
          }
          
          _debugLog('[_driverLoop()] waiting for event', {
            fnName,
            componentIdx,
            callbackFnName,
            taskID: task.id(),
            waitableSetRep,
            waitableSetTargets: wset.targets(),
          });
          
          wset.waitUntilCallback({
            readyFn: () => true,
            task,
            cancellable: true,
          }, continueWithEvent);
          task.settleCompletion();
          return;
          
          default:
          throw new Error(`Unrecognized async function result [${callbackCode}]`);
        }
      } catch (err) {
        handleError(err);
      }
    };
    
    const continueWithCallbackResult = (callbackRes) => {
      try {
        unpackCallback(callbackRes);
        
        _debugLog('[_driverLoop()] callback result unpacked', {
          fnName,
          componentIdx,
          callbackFnName,
          callbackRes,
          callbackCode,
          waitableSetRep,
        });
        return drive();
      } catch (err) {
        handleError(err);
      }
    };
    
    const runCallback = () => {
      try {
        // No callback runs once the component instance has trapped.
        if (!task.isRejected()) {
          try {
            componentState.throwIfInterrupted();
          } catch (err) {
            task.setErrored(err);
            task.reject(err);
          }
        }
        if (task.isRejected()) {
          _debugLog('[_driverLoop()] detected task rejection, leaving early');
          componentState.exclusiveRelease(task.id());
          if (!task.isExited()) {
            task.exit({ skipExclusiveLockCheck: true });
          }
          return;
        }
        if (asyncRes.code === undefined) { throw new Error("missing event code from event"); }
        if (asyncRes.payload0 === undefined) { throw new Error("missing payload0 from event"); }
        if (asyncRes.payload1 === undefined) { throw new Error("missing payload1 from event"); }
        
        eventCode = asyncRes.code; // async event enum code
        index = asyncRes.payload0; // varies (e.g. idx of related waitable set)
        result = asyncRes.payload1; // varies (e.g. task state)
        asyncRes = null;
        
        _debugLog('[_driverLoop()] performing callback', {
          fnName,
          componentIdx,
          taskID: task.id(),
          callbackFnName,
          eventCode,
          index,
          result
        });
        
        const callbackRes = task.runCallbackFn(
        toInt32(eventCode),
        toInt32(index),
        toInt32(result),
        );
        if (callbackRes && typeof callbackRes.then === 'function') {
          return callbackRes.then(continueWithCallbackResult, handleError);
        }
        return continueWithCallbackResult(callbackRes);
      } catch (err) {
        handleError(err);
      }
    };
    
    function continueWithEvent(event) {
      asyncRes = event;
      const lock = componentState.acquireExclusiveLock(task.id());
      if (lock && typeof lock.then === 'function') {
        return lock.then(runCallback, handleError);
      }
      return runCallback();
    }
    
    try {
      unpackCallback(callbackResult);
      return drive();
    } catch (err) {
      handleError(err);
    }
  }
  
  function _checkMayLeave(componentIdx) {
    if (INSTANCE_FLAGS.get(componentIdx)?.value !== 1) {
      throw new WebAssemblyRuntimeError('cannot leave component instance');
    }
  }
  
  async function _lowerImport(args) {
    const params = [...arguments].slice(1);
    _debugLog('[_lowerImport()] args', { args, params });
    const {
      functionIdx,
      componentIdx,
      isAsync,
      isManualAsync,
      paramLiftFns,
      resultLowerFns,
      hasResultPointer,
      funcTypeIsAsync,
      metadata,
      memoryIdx,
      getMemoryFn,
      getReallocFn,
      stringEncoding,
      importFn,
    } = args;
    
    _checkMayLeave(componentIdx);
    
    const { taskID } = _getGlobalCurrentTaskMeta(componentIdx);
    
    const taskMeta = getCurrentTask(componentIdx, taskID);
    if (!taskMeta) { throw new Error('invalid/missing async task meta'); }
    
    const task = taskMeta.task;
    if (!task) { throw new Error('invalid/missing async task'); }
    
    const cstate = getOrCreateAsyncState(componentIdx);
    
    if (!task.mayBlock() && funcTypeIsAsync && !isAsync) {
      throw new Error("non async exports cannot synchronously call async functions");
    }
    
    // If there is an existing task, this should be part of a subtask
    const memory = getMemoryFn();
    // Canonical ABI lower appends result storage as a trailing
    // param when async lower has any flat result, or sync lower
    // has more than one flat result.
    const resultPtr = hasResultPointer ? params[params.length - 1] >>> 0 : undefined;
    const subtask = task.createSubtask({
      componentIdx,
      parentTask: task,
      fnName: importFn.fnName,
      isAsync,
      isManualAsync,
      callMetadata: {
        memoryIdx,
        memory,
        realloc: getReallocFn?.(),
        getReallocFn,
        resultPtr,
        lowers: resultLowerFns,
        funcTypeIsAsync,
        stringEncoding,
      }
    });
    task.setReturnMemoryIdx(memoryIdx);
    task.setReturnMemory(getMemoryFn());
    
    subtask.onStart();
    
    // If dealing with a sync lowered sync function, we can directly return results
    //
    // TODO(breaking): remove once we get rid of manual async import specification,
    // as func types cannot be detected in that case only (and we don't need that w/ p3)
    if (!isManualAsync && !isAsync && !funcTypeIsAsync) {
      const res = importFn(...params);
      // TODO(breaking): remove once we get rid of manual async import specification,
      // as func types cannot be detected in that case only (and we don't need that w/ p3)
      if (!funcTypeIsAsync && !subtask.isReturned()) {
        throw new Error('post-execution subtasks must either be async or returned');
      }
      return subtask.getResult();
    }
    
    // Sync-lowered async functions requires async behavior because the callee *can* block,
    // but this call must *act* synchronously and return immediately with the result
    // (i.e. not returning until the work is done)
    //
    // TODO(breaking): remove checking for manual async specification here, once we can go p3-only
    //
    if (!isManualAsync && !isAsync && funcTypeIsAsync) {
      const { promise, resolve, reject } = promiseWithResolvers();
      queueMicrotask(async () => {
        try {
          await _withGlobalCurrentTaskMetaAsync({
            taskID: task.id(),
            componentIdx: task.componentIdx(),
            fn: () => importFn(...params),
          });
          if (!subtask.isResolved()) {
            await task.suspendUntil({ readyFn: () => subtask.isResolved() });
          }
          resolve(subtask.getResult());
        } catch (err) {
          reject(err);
        }
      });
      return promise;
    }
    
    // NOTE: at this point we know that we are working with an async lowered import
    
    subtask.setOnProgressFn(() => {
      subtask.setPendingEvent(() => {
        if (subtask.isResolved()) { subtask.deliverResolve(); }
        const event = {
          code: ASYNC_EVENT_CODE.SUBTASK,
          payload0: subtask.waitableRep(),
          payload1: subtask.getStateNumber(),
        }
        return event;
      });
    });
    
    // This is a hack to maintain backwards compatibility with
    // manually-specified async imports, used in wasm exports that are
    // not actually async (but are specified as so).
    //
    // This is not normal p3 sync behavior but instead anticipating that
    // the caller that is doing manual async will be waiting for a promise that
    // resolves to the *actual* result.
    //
    // TODO(breaking): remove once manually specified async is removed
    //
    // There are a few cases:
    // 1. sync function with async types (e.g. `f: func() -> stream<u32>`)
    // 2. async function with async types (e.g. `f: async func() -> stream<u32>`)
    // 3. async function with sync types (e.g. `f: async func() -> list<u32>`)
    // 4. sync function with non-async types (e.g. `f: func() -> list<u32>`)
    //
    // This hack *only* applies to 4 -- the case where an async JS host function
    // is supplied to a Wasm export which does *not* need to do any async abi
    // lifting/lowering (async ABI did not exist when JSPI integratiton was
    // initially merged to enable asynchronously returning values from the host)
    //
    const requiresManualAsyncResult = !isAsync && !funcTypeIsAsync && isManualAsync;
    let manualAsyncResult;
    if (requiresManualAsyncResult) {
      manualAsyncResult = promiseWithResolvers();
    }
    
    // Build a response that *may* resolve quickly
    
    queueMicrotask(async () => {
      try {
        // The async host call has not started yet. If the
        // enclosing guest task has pending cancellation,
        // leave this subtask for the guest cancellation callback
        // to retire without invoking host code after cancellation.
        // Imports issued by the cancellation callback itself
        // must still run so the guest can finish its cleanup.
        if (subtask.cancellationRequested() || task.taskState() === AsyncTask.State.CANCEL_PENDING) { return; }
        _debugLog('[_lowerImport()] calling lowered import', { importFn, params });
        await _withGlobalCurrentTaskMetaAsync({
          taskID: task.id(),
          componentIdx: task.componentIdx(),
          fn: () => importFn(...params),
        });
        if (requiresManualAsyncResult) {
          manualAsyncResult.resolve(subtask.getResult());
        }
      } catch (err) {
        _debugLog("[_lowerImport()] import fn error:", err);
        if (requiresManualAsyncResult) {
          manualAsyncResult.reject(err);
          return;
        }
        task.setErrored(err);
        task.reject(err);
      }
    });
    
    if (requiresManualAsyncResult) { return manualAsyncResult.promise; }
    
    return new Promise((resolve, reject) => {
      setTimeout(() => {
        // NOTE: whether the import settled before this timer fires is a race
        // between the import's settlement (microtask + any host timers), this
        // setTimeout(0), and JSPI resume scheduling -- engines order these
        // differently (e.g. V8 13.6 vs 14.x). Either outcome is CABI-legal,
        // but the invariants of each branch must hold independently, and this
        // promise must *always* settle (an unhandled throw here would leave a
        // JSPI-suspended guest suspended forever).
        try {
          const subtaskState = subtask.getStateNumber();
          if (subtaskState < 0 || subtaskState >= 2**4) {
            reject(new Error('invalid subtask state, out of valid range'));
            return;
          }
          let res;
          // An async-lowered import whose callee resolved synchronously returns
          // [Subtask.State.RETURNED] only and no subtask handle is exposed.
          if (subtask.isReturned()) {
            // The on-progress handler parked a pending SUBTASK event on the
            // waitable when the import settled. The guest never learns this
            // waitable's rep (we return a bare RETURNED state), so consume the
            // event now -- otherwise a stale event is left parked forever (and
            // the waitable can never be dropped).
            if (subtask.hasPendingEvent()) {
              subtask.getPendingEvent();
            }
            if (!subtask.resolveDelivered()) {
              subtask.deliverResolve();
            }
            if (subtask.waitableRep() !== null) {
              const removed = cstate.handles.remove(subtask.waitableRep());
              if (removed !== subtask) {
                reject(new Error('subtask handle cleanup removed unexpected entry'));
                return;
              }
            }
            subtask.drop();
            res = subtaskState;
          } else {
            res = Number(subtask.ensureHandle()) << 4 | subtaskState;
          }
          _debugLog('[_lowerImport()] async-lowered import return', {
            fnName: importFn.fnName,
            componentIdx,
            subtaskID: subtask.id(),
            waitableRep: subtask.waitableRep(),
            subtaskState,
            eagerReturn: subtask.isReturned(),
            packedResult: res,
          });
          resolve(res);
        } catch (err) {
          reject(err);
        }
      }, 0);
    });
  }
  
  function _setGlobalCurrentTaskMeta(args) {
    if (!args) { throw new TypeError('args missing'); }
    if (args.taskID === undefined) { throw new TypeError('missing task ID'); }
    if (args.componentIdx === undefined) { throw new TypeError('missing component idx'); }
    const { taskID, componentIdx } = args;
    return CURRENT_TASK_META.current =
    CURRENT_TASK_META[componentIdx] = { taskID, componentIdx };
  }
  
  
  async function _clearCurrentTask(args) {
    _debugLog('[_clearCurrentTask()] args', args);
    if (!args) { throw new TypeError('args missing'); }
    if (args.taskID === undefined) { throw new TypeError('missing task ID'); }
    if (args.componentIdx === undefined) { throw new TypeError('missing component idx'); }
    const { taskID, componentIdx } = args;
    
    const meta = CURRENT_TASK_META[componentIdx];
    if (!meta) { throw new Error(`missing current task meta for component idx [${componentIdx}]`); }
    
    if (meta.taskID !== taskID) {
      throw new Error(`task ID [${meta.taskID}] != requested ID [${taskID}]`);
    }
    if (meta.componentIdx !== componentIdx) {
      throw new Error(`component idx [${meta.componentIdx}] != requested idx [${componentIdx}]`);
    }
    
    CURRENT_TASK_META[componentIdx] = null;
    if (CURRENT_TASK_META.current?.taskID === taskID) {
      CURRENT_TASK_META.current = null;
    }
  }
  
  function _lowerImportBackwardsCompat(args) {
    const params = [...arguments].slice(1);
    _debugLog('[_lowerImportBackwardsCompat()] args', { args, params });
    const {
      functionIdx,
      componentIdx,
      isAsync,
      isManualAsync,
      paramLiftFns,
      resultLowerFns,
      hasResultPointer,
      funcTypeIsAsync,
      metadata,
      memoryIdx,
      getMemoryFn,
      getReallocFn,
      importFn,
      stringEncoding,
    } = args;
    
    _checkMayLeave(componentIdx);
    
    const meta = _getGlobalCurrentTaskMeta(componentIdx);
    let taskMeta = meta && getCurrentTask(componentIdx, meta.taskID);
    let createdTask;
    
    // Some components depend on initialization logic (i.e. `_initialize` or some such
    // core wasm export) that is embedded in the component, but is not executed or wizer'd
    // away before the transpiled component is attempted to be used.
    //
    // These components execut their initialization logic *when they are imported* in the
    // transpiled context -- so we may get a call to an export that is lowered without going
    // through `CallWasm` or `CallInterface`.
    //
    // A nested synchronous call can leave global metadata for a task
    // that has already exited. Treat it like a call with no current task.
    if (!taskMeta) {
      if (funcTypeIsAsync || (isAsync && !isManualAsync)) {
        throw new Error('p3 async wasm exports cannot use backwards compat auto-task init');
      }
      
      const [newTask, newTaskID] = createNewCurrentTask({
        componentIdx,
        isAsync,
        isManualAsync,
        callingWasmExport: false,
      });
      createdTask = newTask;
      
      // Since we're managing the task creation ourselves we must clear ourselves
      createdTask.registerOnResolveHandler(() => {
        _clearCurrentTask({
          taskID: task.id(),
          componentIdx: task.componentIdx(),
        });
      });
      
      _setGlobalCurrentTaskMeta({
        componentIdx,
        taskID: newTaskID,
      });
      
      taskMeta = getCurrentTask(componentIdx, newTaskID);
    }
    if (!taskMeta) {
      throw new Error('invalid/missing async task meta');
    }
    
    const task = taskMeta.task;
    if (!task) { throw new Error('invalid/missing async task'); }
    
    const cstate = getOrCreateAsyncState(componentIdx);
    
    if (!task.mayBlock() && funcTypeIsAsync && !isAsync) {
      throw new Error("non async exports cannot synchronously call async functions");
    }
    
    // If there is an existing task, this should be part of a subtask
    const memory = getMemoryFn();
    // Canonical ABI lower appends result storage as a trailing
    // param when async lower has any flat result, or sync lower
    // has more than one flat result.
    const resultPtr = hasResultPointer ? params[params.length - 1] >>> 0 : undefined;
    const subtask = task.createSubtask({
      componentIdx,
      parentTask: task,
      fnName: importFn.fnName,
      isAsync,
      isManualAsync,
      callMetadata: {
        memoryIdx,
        memory,
        realloc: getReallocFn?.(),
        getReallocFn,
        resultPtr,
        lowers: resultLowerFns,
        funcTypeIsAsync,
        stringEncoding,
      }
    });
    task.setReturnMemoryIdx(memoryIdx);
    task.setReturnMemory(getMemoryFn());
    
    subtask.onStart();
    
    // If dealing with a sync lowered sync function, we can directly return results
    //
    // TODO(breaking): remove once we get rid of manual async import specification,
    // as func types cannot be detected in that case only (and we don't need that w/ p3)
    if (!isManualAsync && !isAsync && !funcTypeIsAsync) {
      if (createdTask) { createdTask.enterSync(); }
      
      const res = importFn(...params);
      
      // TODO(breaking): remove once we get rid of manual async import specification,
      // as func types cannot be detected in that case only (and we don't need that w/ p3)
      if (!funcTypeIsAsync && !subtask.isReturned()) {
        throw new Error('post-execution subtasks must either be async or returned');
      }
      
      const syncRes = subtask.getResult();
      if (createdTask) { createdTask.resolve([syncRes]); }
      
      return syncRes;
    }
    
    // Sync-lowered async functions requires async behavior because the callee *can* block,
    // but this call must *act* synchronously and return immediately with the result
    // (i.e. not returning until the work is done)
    //
    // TODO(breaking): remove checking for manual async specification here, once we can go p3-only
    //
    if (!isManualAsync && !isAsync && funcTypeIsAsync) {
      const { promise, resolve, reject } = promiseWithResolvers();
      queueMicrotask(async () => {
        try {
          await importFn(...params);
          if (!subtask.isResolved()) {
            await task.suspendUntil({ readyFn: () => subtask.isResolved() });
          }
          resolve(subtask.getResult());
        } catch (err) {
          reject(err);
        }
      });
      return promise;
    }
    
    // NOTE: at this point we know that we are working with an async lowered import
    
    const subtaskState = subtask.getStateNumber();
    if (subtaskState < 0 || subtaskState >= 2**4) {
      throw new Error('invalid subtask state, out of valid range');
    }
    
    subtask.setOnProgressFn(() => {
      subtask.setPendingEvent(() => {
        if (subtask.isResolved()) { subtask.deliverResolve(); }
        const event = {
          code: ASYNC_EVENT_CODE.SUBTASK,
          payload0: subtask.waitableRep(),
          payload1: subtask.getStateNumber(),
        }
        return event;
      });
    });
    
    // This is a hack to maintain backwards compatibility with
    // manually-specified async imports, used in wasm exports that are
    // not actually async (but are specified as so).
    //
    // This is not normal p3 sync behavior but instead anticipating that
    // the caller that is doing manual async will be waiting for a promise that
    // resolves to the *actual* result.
    //
    // TODO(breaking): remove once manually specified async is removed
    //
    // There are a few cases:
    // 1. sync function with async types (e.g. `f: func() -> stream<u32>`)
    // 2. async function with async types (e.g. `f: async func() -> stream<u32>`)
    // 3. async function with sync types (e.g. `f: async func() -> list<u32>`)
    // 4. sync function with non-async types (e.g. `f: func() -> list<u32>`)
    //
    // This hack *only* applies to 4 -- the case where an async JS host function
    // is supplied to a Wasm export which does *not* need to do any async abi
    // lifting/lowering (async ABI did not exist when JSPI integratiton was
    // initially merged to enable asynchronously returning values from the host)
    //
    const requiresManualAsyncResult = !isAsync && !funcTypeIsAsync && isManualAsync;
    let manualAsyncResult;
    if (requiresManualAsyncResult) {
      manualAsyncResult = promiseWithResolvers();
    }
    
    queueMicrotask(async () => {
      try {
        _debugLog('[_lowerImportBackwardsCompat()] calling lowered import', { importFn, params });
        if (createdTask) { await createdTask.enter(); }
        
        const asyncRes = await importFn(...params);
        if (requiresManualAsyncResult) {
          manualAsyncResult.resolve(subtask.getResult());
        }
        
        if (createdTask) { createdTask.resolve([asyncRes]); }
        
        
      } catch (err) {
        _debugLog("[_lowerImportBackwardsCompat()] import fn error:", err);
        if (requiresManualAsyncResult) {
          manualAsyncResult.reject(err);
          return;
        }
        task.setErrored(err);
        task.reject(err);
      }
    });
    
    if (requiresManualAsyncResult) { return manualAsyncResult.promise; }
    
    _debugLog('[_lowerImportBackwardsCompat()] async-lowered import return', {
      fnName: importFn.fnName,
      componentIdx,
      subtaskID: subtask.id(),
      waitableRep: subtask.waitableRep(),
      subtaskState,
      packedResult: Number(subtask.waitableRep()) << 4 | subtaskState,
    });
    
    return Number(subtask.ensureHandle()) << 4 | subtaskState;
  }
  
  const CURRENT_TASK_MAY_BLOCK= typeof WebAssembly !== 'undefined' ? new WebAssembly.Global({ value: 'i32', mutable: true }, 0) : false;
  
  
  function waitableSetNew(componentIdx) {
    _debugLog('[waitableSetNew()] args', { componentIdx });
    
    const state = getOrCreateAsyncState(componentIdx);
    if (!state) {throw new Error(`missing async state for component idx [${componentIdx}]`); }
    
    const wset = new WaitableSet(componentIdx);
    const rep = state.handles.insert(wset);
    if (typeof rep !== 'number') { throw new Error(`invalid/missing waitable set rep [${rep}]`); }
    
    _debugLog('[waitableSetNew()] created waitable set', { componentIdx, rep });
    return rep;
  }
  
  function _storeEventInComponentMemory(args) {
    _debugLog('[_storeEventInComponentMemory()] args', args);
    const { memory, ptr, event } = args;
    
    if (!memory) { throw new Error('unexpectedly missing memory'); }
    if (ptr === undefined || ptr === null) { throw new Error('unexpectedly missing pointer'); }
    if (!event) { throw new Error('event object missing'); }
    if (event.code === undefined) { throw new Error('invalid event object, missing code'); }
    if (event.payload0 === undefined) { throw new Error('invalid event object, missing payload0'); }
    if (event.payload1 === undefined) { throw new Error('invalid event object, missing payload1'); }
    
    const dv = new DataView(memory.buffer);
    dv.setUint32(ptr >>> 0, event.payload0, true);
    dv.setUint32((ptr >>> 0) + 4, event.payload1, true);
    
    return event.code;
  }
  
  function waitableSetWait(ctx, waitableSetRep, resultPtr, syncOnly = false) {
    _debugLog('[waitableSetWait()] args', { ctx, waitableSetRep, resultPtr });
    const {
      componentIdx,
      isAsync,
      memoryIdx,
      getMemoryFn,
    } = ctx;
    
    const taskMeta = getCurrentTask(componentIdx);
    if (!taskMeta) { throw Error('invalid/missing async task meta'); }
    
    const task = taskMeta.task;
    if (!task) { throw Error('invalid/missing async task'); }
    
    if (task.componentIdx() !== componentIdx) {
      throw Error(`task component [${task.componentIdx}] !== executing component [${componentIdx}]`);
    }
    
    const memory = getMemoryFn();
    
    const cstate = getOrCreateAsyncState(componentIdx);
    const wset = cstate.handles.get(waitableSetRep);
    if (!(wset instanceof WaitableSet)) {
      throw new WebAssemblyRuntimeError(`non-waitable set returned from component state handles @ [${waitableSetRep}]`);
    }
    
    const storeEvent = (event) => _storeEventInComponentMemory({
      memory,
      ptr: resultPtr,
      event,
      componentIdx,
      task,
      memoryIdx,
    });
    // Built-in waits never deliver cancellation. Only the
    // callback event loop's wait is cancellable.
    const waitOpts = { readyFn: () => true, task, cancellable: false };
    const event = syncOnly ? wset.tryWait(waitOpts) : wset.waitUntil(waitOpts);
    if (event === null) { return -1; }
    if (event && typeof event.then === 'function') {
      return event.then(storeEvent);
    }
    return storeEvent(event);
  }
  
  function waitableSetPoll(ctx, waitableSetRep, resultPtr) {
    const { componentIdx, memoryIdx, getMemoryFn, isAsync } = ctx;
    _debugLog('[waitableSetPoll()] args', {
      componentIdx,
      memoryIdx,
      waitableSetRep,
      resultPtr,
    });
    
    const taskMeta = getCurrentTask(componentIdx);
    if (!taskMeta) { throw Error('invalid/missing current task meta'); }
    if (taskMeta.componentIdx !== componentIdx) {
      throw Error('task component idx [' + task.componentIdx + '] != component instance ID [' + componentIdx + ']');
    }
    
    const task = taskMeta.task;
    if (!task) { throw Error('invalid/missing async task in task meta'); }
    
    if (task.componentIdx() !== componentIdx) {
      throw Error(`task component idx [${task.componentIdx()}] does not match generated [${componentIdx}]`);
    }
    
    const cstate = getOrCreateAsyncState(task.componentIdx());
    // (the index must name a waitable set, as for `waitable-set.wait`)
    const wset = waitableSetRep === 0 ? undefined : cstate.handles.get(waitableSetRep);
    if (!(wset instanceof WaitableSet)) {
      throw new WebAssemblyRuntimeError(`unknown handle index ${waitableSetRep}`);
    }
    
    let event;
    if (!wset.hasPendingEvent()) {
      _debugLog('[waitableSetPoll()] no pending event', {
        componentIdx,
        waitableSetRep,
      });
      event = { code: ASYNC_EVENT_CODE.NONE, payload0: 0, payload1: 0 };
    } else {
      _debugLog('[waitableSetPoll()] retrieving waiting pending event', {
        componentIdx,
        waitableSetRep,
      });
      event = wset.getPendingEvent();
    }
    
    const eventCode = _storeEventInComponentMemory({
      event,
      ptr: resultPtr,
      memory: getMemoryFn(),
      componentIdx,
      task,
      memoryIdx,
    });
    
    return eventCode;
  }
  
  function _removeWaitableSet(args) {
    _debugLog('[_removeWaitableSet()] args', args);
    const { state, waitableSetRep } = args;
    if (!state) { throw new TypeError("missing component state"); }
    if (!waitableSetRep) { throw new TypeError("missing component waitableSetRep"); }
    
    const ws = state.handles.get(waitableSetRep);
    if (!ws) {
      throw new WebAssemblyRuntimeError('cannot remove waitable set: no set present with rep [' + waitableSetRep + ']');
    }
    if (ws.hasPendingEvent()) {
      throw new Error('waitable set cannot be removed with pending items remaining');
    }
    
    const waitableSet = state.handles.get(waitableSetRep);
    if (ws.numWaitables() > 0) {
      throw new Error('waitable set still contains waitables');
    }
    if (ws.numWaiting() > 0) {
      throw new Error('cannot drop waitable set with waiters');
    }
    
    state.handles.remove(waitableSetRep);
  }
  
  function waitableSetDrop(componentIdx, waitableSetRep) {
    _debugLog('[waitableSetDrop()] args', { componentIdx, waitableSetRep });
    const task = getCurrentTask(componentIdx);
    
    if (!task) { throw new Error('invalid/missing async task'); }
    if (task.componentIdx !== componentIdx) {
      throw Error('task component idx [' + task.componentIdx + '] != component instance ID [' + componentIdx + ']');
    }
    
    const state = getOrCreateAsyncState(componentIdx);
    if (!state.mayLeave) { throw new Error('component instance is not marked as may leave, cannot be cancelled'); }
    
    _removeWaitableSet({ state, waitableSetRep });
  }
  
  function waitableJoin(componentIdx, waitableRep, waitableSetRep) {
    _debugLog('[waitableJoin()] args', {
      componentIdx,
      waitableSetRep,
      isRemoval: waitableSetRep === 0,
      waitableRep,
    });
    
    const state = getOrCreateAsyncState(componentIdx);
    if (!state) {
      throw new Error(`invalid/missing async state for component instance [${componentIdx}]`);
    }
    
    if (!state.mayLeave) {
      throw new Error('component instance is not marked as may leave, cannot join waitable');
    }
    
    const waitableObj = state.handles.get(waitableRep);
    if (!waitableObj) {
      throw new Error(`missing waitable obj (rep [${waitableRep}]), component idx [${componentIdx}])`);
    }
    const waitable = waitableObj.getWaitable ? waitableObj.getWaitable() : waitableObj;
    if (!waitable.join) {
      throw new Error("invalid waitable object, does not have join()");
    }
    
    const waitableSet = waitableSetRep === 0 ? null : state.handles.get(waitableSetRep);
    if (waitableSetRep !== 0 && !waitableSet) {
      throw new WebAssemblyRuntimeError(`missing waitable set [${waitableSetRep}] in component idx [${componentIdx}]`);
    }
    
    waitable.join(waitableSet);
  }
  
  function _liftFlatU8(ctx) {
    _debugLog('[_liftFlatU8()] args', { ctx });
    let val;
    
    if (ctx.useDirectParams) {
      if (ctx.params.length === 0) { throw new Error('expected at least a single i32 argument'); }
      val = ctx.params[0];
      ctx.params = ctx.params.slice(1);
      return [val, ctx];
    }
    
    if (ctx.storageLen !== undefined && ctx.storageLen < 1) {
      throw new Error(`insufficient storage ([${ctx.storageLen}] bytes) for lift (u8 requires 1 byte)`);
    }
    
    val = new DataView(ctx.memory.buffer).getUint8(ctx.storagePtr, true);
    
    ctx.storagePtr += 1;
    if (ctx.storageLen !== undefined) { ctx.storageLen -= 1; }
    
    return [val, ctx];
  }
  
  
  function _liftFlatU16(ctx) {
    _debugLog('[_liftFlatU16()] args', { ctx });
    let val;
    
    if (ctx.useDirectParams) {
      if (ctx.params.length === 0) { throw new Error('expected at least a single i32 argument'); }
      val = ctx.params[0];
      ctx.params = ctx.params.slice(1);
      return [val, ctx];
    }
    
    if (ctx.storageLen !== undefined && ctx.storageLen < 2) {
      throw new Error(`insufficient storage ([${ctx.storageLen}] bytes) for lift (u16 requires 2 bytes)`);
    }
    
    val = new DataView(ctx.memory.buffer).getUint16(ctx.storagePtr, true);
    
    ctx.storagePtr += 2;
    if (ctx.storageLen !== undefined) { ctx.storageLen -= 2; }
    
    const rem = ctx.storagePtr % 2;
    if (rem !== 0) { ctx.storagePtr += (2 - rem); }
    
    return [val, ctx];
  }
  
  
  function _liftFlatU32(ctx) {
    _debugLog('[_liftFlatU32()] args', { ctx });
    let val;
    
    if (ctx.useDirectParams) {
      if (ctx.params.length === 0) { throw new Error('expected at least a single i34 argument'); }
      // core i32 values arrive as signed numbers
      val = ctx.params[0] >>> 0;
      ctx.params = ctx.params.slice(1);
      return [val, ctx];
    }
    
    if (ctx.storageLen !== undefined && ctx.storageLen < 4) {
      throw new Error(`insufficient storage ([${ctx.storageLen}] bytes) for lift (u32 requires 4 bytes)`);
    }
    val = new DataView(ctx.memory.buffer).getUint32(ctx.storagePtr, true);
    ctx.storagePtr += 4;
    if (ctx.storageLen !== undefined) { ctx.storageLen -= 4; }
    
    return [val, ctx];
  }
  
  
  function _liftFlatU64(ctx) {
    _debugLog('[_liftFlatU64()] args', { ctx });
    let val;
    
    if (ctx.useDirectParams) {
      if (ctx.params.length === 0) { throw new Error('expected at least one single i64 argument'); }
      if (typeof ctx.params[0] !== 'bigint') { throw new Error('expected bigint'); }
      // core i64 values arrive as signed BigInts
      val = BigInt.asUintN(64, ctx.params[0]);
      ctx.params = ctx.params.slice(1);
      return [val, ctx];
    }
    
    if (ctx.storageLen !== undefined && ctx.storageLen < 8) {
      throw new Error(`insufficient storage ([${ctx.storageLen}] bytes) for lift (u64 requires 8 bytes)`);
    }
    
    val = new DataView(ctx.memory.buffer).getBigUint64(ctx.storagePtr, true);
    ctx.storagePtr += 8;
    if (ctx.storageLen !== undefined) { ctx.storageLen -= 8; }
    
    return [val, ctx];
  }
  
  
  function _liftFlatStringUTF8(ctx) {
    _debugLog('[_liftFlatStringUTF8()] args', { ctx });
    let val;
    
    if (ctx.useDirectParams) {
      if (ctx.params.length < 2) { throw new Error('expected at least two u32 arguments'); }
      let offset = ctx.params[0];
      if (typeof offset === 'bigint') { offset = Number(offset); } else { offset >>>= 0; }
      if (!Number.isSafeInteger(offset)) { throw new Error('invalid offset'); }
      const len = ctx.params[1];
      if (!Number.isSafeInteger(len)) {  throw new Error('invalid len'); }
      val = TEXT_DECODER_UTF8.decode(new DataView(ctx.memory.buffer, offset, len));
      ctx.params = ctx.params.slice(2);
      return [val, ctx];
    }
    
    const rem = ctx.storagePtr % 4;
    if (rem !== 0) { ctx.storagePtr += (4 - rem); }
    
    const dv = new DataView(ctx.memory.buffer);
    const start = dv.getUint32(ctx.storagePtr, true);
    const codeUnits = dv.getUint32(ctx.storagePtr + 4, true);
    
    val = TEXT_DECODER_UTF8.decode(new Uint8Array(ctx.memory.buffer, start, codeUnits));
    
    ctx.storagePtr += 8;
    if (ctx.storageLen !== undefined) { ctx.storageLen -= 8; }
    
    return [val, ctx];
  }
  
  function _liftFlatStringUTF16(ctx) {
    _debugLog('[_liftFlatStringUTF16()] args', { ctx });
    let val;
    
    if (ctx.useDirectParams) {
      if (ctx.params.length < 2) { throw new Error('expected at least two u32 arguments'); }
      let offset = ctx.params[0];
      if (typeof offset === 'bigint') { offset = Number(offset); } else { offset >>>= 0; }
      if (!Number.isSafeInteger(offset)) {  throw new Error('invalid offset'); }
      const len = ctx.params[1];
      if (!Number.isSafeInteger(len)) {  throw new Error('invalid len'); }
      val = utf16Decoder.decode(new DataView(ctx.memory.buffer, offset, len * 2));
      ctx.params = ctx.params.slice(2);
      return [val, ctx];
    }
    
    const rem = ctx.storagePtr % 4;
    if (rem !== 0) { ctx.storagePtr += (4 - rem); }
    
    const dv = new DataView(ctx.memory.buffer);
    const start = dv.getUint32(ctx.storagePtr, true);
    const codeUnits = dv.getUint32(ctx.storagePtr + 4, true);
    
    val = utf16Decoder.decode(new DataView(ctx.memory.buffer, start, codeUnits * 2));
    
    ctx.storagePtr += 8;
    if (ctx.storageLen !== undefined) { ctx.storageLen -= 8; }
    
    return [val, ctx];
  }
  
  function _liftFlatStringAny(ctx) {
    switch (ctx.stringEncoding) {
      case 'utf8':
      return _liftFlatStringUTF8(ctx);
      case 'utf16':
      return _liftFlatStringUTF16(ctx);
      default:
      throw new Error(`missing/unrecognized/unsupported string encoding [${ctx.stringEncoding}]`);
    }
  }
  
  function _liftFlatRecord(meta) {
    const { fieldMetas, size32: recordSize32, align32: recordAlign32 } = meta;
    return function _liftFlatRecordInner(ctx) {
      _debugLog('[_liftFlatRecord()] args', { ctx });
      
      const originalPtr = ctx.storagePtr;
      const res = {};
      for (const [key, liftFn, size32, align32] of fieldMetas) {
        let fieldPtr;
        if (ctx.storagePtr !== undefined) {
          const rem = ctx.storagePtr % align32;
          if (rem !== 0) { ctx.storagePtr += align32 - rem; }
          fieldPtr = ctx.storagePtr;
        }
        
        // A field occupies exactly size32 bytes of the record's
        // flat storage. Capture the remaining storage budget before
        // lifting the field and restore it afterwards: a field's own
        // lift fn may repurpose storageLen internally (e.g. a list
        // sets it to the element-buffer length while reading
        // out-of-line data and never restores it), which would
        // otherwise corrupt the budget the next field sees.
        // See https://github.com/bytecodealliance/jco/issues/1585.
        let fieldLen;
        if (ctx.storageLen !== undefined) { fieldLen = ctx.storageLen; }
        
        let [val, newCtx] = liftFn(ctx);
        res[key] = val;
        ctx = newCtx;
        
        if (fieldPtr !== undefined) {
          ctx.storagePtr = Math.max(ctx.storagePtr, fieldPtr + size32);
        }
        if (fieldLen !== undefined) {
          ctx.storageLen = fieldLen - size32;
        }
      }
      
      if (originalPtr !== undefined) {
        ctx.storagePtr = Math.max(ctx.storagePtr, originalPtr + recordSize32);
      }
      
      if (ctx.storagePtr !== undefined) {
        const rem = ctx.storagePtr % recordAlign32;
        if (rem !== 0) { ctx.storagePtr += recordAlign32 - rem; }
      }
      
      return [res, ctx];
    }
  }
  
  const _liftFlatVariantScratch = new DataView(new ArrayBuffer(8));
  
  function _liftFlatVariant(meta) {
    const {
      caseMetas,
      variantSize32,
      variantAlign32,
      variantPayloadOffset32,
      variantFlatCount,
      variantPayloadFlatTypes,
      isEnum,
    } = meta;
    
    return function _liftFlatVariantInner(ctx) {
      _debugLog('[_liftFlatVariant()] args', { ctx });
      const origUseParams = ctx.useDirectParams;
      
      let caseIdx;
      let liftRes;
      const originalPtr = ctx.storagePtr;
      const numCases =  caseMetas.length;
      if (caseMetas.length < 256) {
        liftRes = _liftFlatU8(ctx);
      } else if (numCases >= 256 && numCases < 65536) {
        liftRes = _liftFlatU16(ctx);
      } else if (numCases >= 65536 && numCases < 4_294_967_296) {
        liftRes = _liftFlatU32(ctx);
      } else {
        throw new Error(`unsupported number of variant cases [${numCases}]`);
      }
      caseIdx = liftRes[0];
      ctx = liftRes[1];
      
      const [
      tag,
      liftFn,
      caseSize32,
      caseAlign32,
      caseFlatCount,
      caseFlatTypes,
      ] = caseMetas[caseIdx];
      
      if (variantPayloadOffset32 === undefined) {
        throw new Error('unexpectedly missing payload offset');
      }
      
      if (originalPtr !== undefined) {
        ctx.storagePtr = originalPtr + variantPayloadOffset32;
      }
      
      let val;
      if (liftFn === null) {
        val = { tag };
        // NOTE: here we need to move past the entire object in memory
        // despite moving to the payload which we now know is missing/unnecessary
        if (originalPtr !== undefined) {
          ctx.storagePtr = originalPtr + variantSize32;
        }
      } else {
        // When lifting from direct params, the payload arrives as the
        // *join* of all case flat representations: each slot whose
        // joined core type differs from the selected case's core type
        // must be reinterpreted before the payload lift
        // (see CanonicalABI `lift_flat_variant`)
        if (ctx.useDirectParams) {
          if (!variantPayloadFlatTypes || !caseFlatTypes) {
            throw new Error('missing variant flat type metadata during direct-param lift');
          }
          const scratch = _liftFlatVariantScratch;
          for (let i = 0; i < caseFlatTypes.length; i++) {
            const have = variantPayloadFlatTypes[i];
            const want = caseFlatTypes[i];
            if (have === want) { continue; }
            const val = ctx.params[i];
            if (have === 'i64' && want === 'i32') {
              ctx.params[i] = Number(BigInt.asIntN(32, val));
            } else if (have === 'i64' && want === 'f32') {
              scratch.setInt32(0, Number(BigInt.asIntN(32, val)), true);
              ctx.params[i] = scratch.getFloat32(0, true);
            } else if (have === 'i64' && want === 'f64') {
              scratch.setBigInt64(0, val, true);
              ctx.params[i] = scratch.getFloat64(0, true);
            } else if (have === 'i32' && want === 'f32') {
              scratch.setInt32(0, val, true);
              ctx.params[i] = scratch.getFloat32(0, true);
            } else {
              throw new Error(`invalid variant payload coercion [${have}] -> [${want}]`);
            }
          }
        }
        
        const [newVal, newCtx] = liftFn(ctx);
        val = { tag, val: newVal };
        ctx = newCtx;
      }
      
      if (origUseParams) {
        if (variantFlatCount === undefined || variantFlatCount === null) {
          _debugLog('[_liftFlatVariant()] variant with unknown flat count', { ctx, meta });
          throw new Error('cannot lift variant with unknown flat count');
        }
        if (caseFlatCount === undefined || caseFlatCount === null) {
          _debugLog('[_liftFlatVariant()] case with unknown flat count', { ctx, meta, case: meta.caseMetas[caseIdx] });
          throw new Error('cannot lift case with unknown flat count');
        }
        // NOTE: enums can be tightly packed and do not have a descriminant
        const remainingPayloadParams = variantFlatCount - caseFlatCount - (isEnum ? 0 : 1);
        if (remainingPayloadParams < 0) {
          throw new Error(`invalid variant flat count metadata`);
        }
        if (ctx.params.length < remainingPayloadParams) {
          throw new Error(`expected at least [${remainingPayloadParams}] remaining variant payload params, but got [${ctx.params.length}]`);
        }
        ctx.params = ctx.params.slice(remainingPayloadParams);
      }
      
      if (ctx.storagePtr !== undefined) {
        const rem = ctx.storagePtr % variantAlign32;
        if (rem !== 0) { ctx.storagePtr += variantAlign32 - rem; }
      }
      
      return [val, ctx];
    }
  }
  
  function _liftFlatFlags(meta) {
    const { names, size32, align32, intSizeBytes } = meta;
    
    return function _liftFlatFlagsInner(ctx) {
      _debugLog('[_liftFlatFlags()] args', { ctx });
      
      let val = {};
      
      let liftRes;
      let align;
      switch (intSizeBytes) {
        case 1:
        liftRes = _liftFlatU8(ctx);
        break;
        case 2:
        liftRes = _liftFlatU16(ctx);
        break;
        case 4:
        liftRes = _liftFlatU32(ctx);
        break;
        default:
        throw new Error('invalid flags size');
      }
      let bits = liftRes[0];
      ctx = liftRes[1];
      
      
      for (const name of names) {
        val[name] = (bits & 1) === 1;
        bits >>>= 1;
      }
      
      
      const rem = ctx.storagePtr % align32;
      if (rem !== 0) { ctx.storagePtr += align32 - rem; }
      
      return [val, ctx];
    }
  }
  
  function _liftFlatEnum(meta) {
    meta.isEnum = true;
    const f = _liftFlatVariant(meta);
    return function _liftFlatEnumInner(ctx) {
      _debugLog('[_liftFlatEnum()] args', { ctx });
      const res = f(ctx);
      res[0] = res[0].tag;
      return res;
    }
  }
  
  function _liftFlatOption(meta) {
    const { payloadMaybeNull } = meta;
    const f = _liftFlatVariant(meta);
    return function _liftFlatOptionInner(ctx) {
      _debugLog('[_liftFlatOption()] args', { ctx });
      const res = f(ctx);
      if (!payloadMaybeNull) {
        res[0] = res[0].tag === 'none' ? undefined : res[0].val;
      }
      return res;
    }
  }
  
  function _liftFlatResult(meta) {
    const f = _liftFlatVariant(meta);
    return function _liftFlatResultInner(ctx) {
      _debugLog('[_liftFlatResult()] args', { ctx });
      const res = f(ctx);
      if (!('val' in res[0])) { res[0].val = undefined; }
      return res;
    }
  }
  
  function _liftFlatOwn(meta) {
    const { classNameFn, createResourceFn, componentIdx, tableIdx } = meta;
    
    return function _liftFlatOwnInner(ctx) {
      _debugLog('[_liftFlatOwn()] args', { ctx, className: classNameFn() });
      
      if (ctx.componentIdx !== componentIdx) {
        throw new Error('invalid component for resource lift');
      }
      
      const [handle, newCtx] = _liftFlatU32(ctx);
      const resource = ctx.liftResource
      ? ctx.liftResource(handle, tableIdx)
      : createResourceFn(handle);
      
      return [resource, newCtx];
    }
  }
  
  function _liftFlatBorrow(componentTableIdx, size, memory, vals, storagePtr, storageLen) {
    _debugLog('[_liftFlatBorrow()] args', { size, memory, vals, storagePtr, storageLen });
    throw new Error('flat lift for borrowed resources is not supported!');
  }
  
  
  const FUTURE_TABLES = {};
  
  function getFutureEnd(args) {
    _debugLog('[getFutureEnd()] args', args);
    const { tableIdx, futureEndHandle, futureEndWaitableIdx } = args;
    if (tableIdx === undefined) {
      throw new Error('missing table idx while getting future end');
    }
    
    const { table, componentIdx } = FUTURE_TABLES[tableIdx];
    const cstate = getOrCreateAsyncState(componentIdx);
    
    let futureEnd;
    if (futureEndWaitableIdx !== undefined) {
      futureEnd = cstate.handles.get(futureEndWaitableIdx);
    } else if (futureEndHandle !== undefined) {
      if (!table) { throw new Error(`missing/invalid table [${tableIdx}] while getting future end`); }
      futureEnd = table.get(futureEndHandle);
    } else {
      throw new TypeError("must specify either waitable idx or handle to retrieve future");
    }
    
    if (!futureEnd) {
      throw new WebAssemblyRuntimeError(`missing future end (tableIdx [${tableIdx}], handle [${futureEndHandle}], waitableIdx [${futureEndWaitableIdx}])`);
    }
    if (tableIdx && futureEnd.futureTableIdx() !== tableIdx) {
      throw new Error(`future end table idx [${futureEnd.futureTableIdx()}] does not match [${tableIdx}]`);
    }
    
    return futureEnd;
  }
  
  
  function _liftFlatFuture(meta) {
    const {
      futureTableIdx,
      componentIdx,
    } = meta;
    
    return function _liftFlatFutureInner(ctx) {
      _debugLog('[_liftFlatFuture()] args', { ctx });
      
      const futureMeta = FUTURE_TABLES[futureTableIdx];
      if (futureMeta.componentIdx !== componentIdx) {
        throw new Error('unexpectedly mismatched component idx');
      }
      const { table } = futureMeta;
      if (componentIdx === undefined || !table) {
        throw new Error(`invalid global future table state for table [${tableIdx}]`);
      }
      
      let futureEndWaitableIdx;
      if (ctx.useDirectParams) {
        futureEndWaitableIdx = ctx.params[0];
        ctx.params = ctx.params.slice(1);
      } else {
        const [waitableIdx, newCtx] = _liftFlatU32(ctx);
        ctx = newCtx;
        futureEndWaitableIdx = waitableIdx;
      }
      
      if (futureEndWaitableIdx === undefined) { throw new Error('missing future idx'); }
      
      const cstate = getOrCreateAsyncState(componentIdx);
      if (!cstate) { throw new Error(`missing async state for component [${componentIdx}]`); }
      
      const futureEnd = getFutureEnd({ tableIdx: futureTableIdx, futureEndWaitableIdx });
      if (!futureEnd) {
        throw new Error(`missing future end [${futureEndWaitableIdx}] (table [${futureTableIdx}]) in component [${componentIdx}] during lift`);
      }
      
      if (ctx.isBorrowed) { throw new Error('cannot lift flat future of borrowed type'); }
      if (futureEnd.isWritable()) { throw new Error('only readable futures can be lifted'); }
      if (futureEnd.isDoneState()) {
        throw new WebAssemblyRuntimeError('cannot lift future after previous read succeeded');
      }
      if (!futureEnd.isIdleState()) { throw new Error('futures must be in idle state'); }
      if (futureEnd.isInSet()) { throw new WebAssemblyRuntimeError("cannot lift future while it's in a waitable set"); }
      
      return [ futureEnd.promise(), ctx ];
    };
  }
  
  
  const STREAM_TABLES = {};
  
  function getStreamEnd(args) {
    _debugLog('[getStreamEnd()] args', args);
    const { tableIdx, streamEndHandle, streamEndWaitableIdx } = args;
    if (tableIdx === undefined) {
      throw new Error('missing table idx while getting stream end');
    }
    
    const { table, componentIdx } = STREAM_TABLES[tableIdx];
    const cstate = getOrCreateAsyncState(componentIdx);
    
    let streamEnd;
    if (streamEndWaitableIdx !== undefined) {
      streamEnd = cstate.handles.get(streamEndWaitableIdx);
    } else if (streamEndHandle !== undefined) {
      if (!table) { throw new Error(`missing/invalid table [${tableIdx}] while getting stream end`); }
      streamEnd = table.get(streamEndHandle);
    } else {
      throw new TypeError("must specify either waitable idx or handle to retrieve stream");
    }
    
    if (!streamEnd) {
      throw new WebAssemblyRuntimeError(`missing stream end (tableIdx [${tableIdx}], handle [${streamEndHandle}], waitableIdx [${streamEndWaitableIdx}])`);
    }
    if (tableIdx && streamEnd.streamTableIdx() !== tableIdx) {
      throw new Error(`stream end table idx [${streamEnd.streamTableIdx()}] does not match [${tableIdx}]`);
    }
    
    return streamEnd;
  }
  
  
  const symbolRscRep = Symbol.for('cabiRep');
  const symbolAsyncIterator = Symbol.asyncIterator;
  
  class Stream {
    #globalRep = null;
    #isReadable;
    #isWritable;
    #writeFn;
    #readFn;
    #dropFn;
    
    constructor(args) {
      _debugLog('[Stream#constructor()] args', args);
      
      if (args.globalRep === undefined) { throw new TypeError("missing host stream rep"); }
      this[symbolRscRep] = args.globalRep;
      
      if (args.isReadable === undefined) { throw new TypeError("missing readable setting"); }
      this.#isReadable = args.isReadable;
      
      if (args.isWritable === undefined) { throw new TypeError("missing writable setting"); }
      this.#isWritable = args.isWritable;
      
      if (this.#isWritable && args.writeFn === undefined) { throw new TypeError("missing write fn"); }
      this.#writeFn = args.writeFn;
      
      if (this.#isReadable && args.readFn === undefined) { throw new TypeError("missing read fn"); }
      this.#readFn = args.readFn;
      
      this.#dropFn = args.dropFn;
    }
    
    [symbolAsyncIterator]() { return this; }
    
    async return() {
      this[symbolDispose]();
      return { done: true };
    }
    
    async next() {
      _debugLog('[Stream#next()]');
      return this.read();
    }
    
    async read(opts) {
      _debugLog('[Stream#read()]', { opts });
      if (!this.#isReadable) { throw new Error("stream is not marked as readable and cannot be read from"); }
      const readOpts = this.#readOpts(opts);
      return this.#readFn(readOpts);
    }
    
    #readOpts(opts) {
      const count = opts === undefined ? 1 : typeof opts === "number" ? opts : opts && typeof opts === "object" ? opts.count ?? 1 : undefined;
      const rejectLength = opts && typeof opts === "object" ? opts.rejectLength : undefined;
      if (!Number.isInteger(count) || count < (rejectLength !== undefined ? 0 : 1)) { throw new TypeError(`invalid stream read count [${count}]`); }
      if (rejectLength !== undefined && (!Number.isInteger(rejectLength) || rejectLength < 0)) {
        throw new TypeError(`invalid stream read reject length [${rejectLength}]`);
      }
      const dropAfterCopy = opts && typeof opts === "object" ? opts.dropAfterCopy === true : false;
      return { count, rejectLength, dropAfterCopy };
    }
    
    async write() {
      _debugLog('[Stream#write()]');
      if (!this.#isWritable) { throw new Error("stream is not marked as writable and cannot be written to"); }
      
      const objects = [...arguments];
      if (!objects.length !== 1) {
        throw new Error("only single object writes are currently supported");
      }
      const obj = objects[0];
      
      this.#writeFn(obj);
    }
    
    [symbolDispose]() {
      this.#dropFn?.();
    }
    
  }
  
  function _liftFlatStream(meta) {
    const {
      streamTableIdx,
      componentIdx,
    } = meta;
    
    return function _liftFlatStreamInner(ctx) {
      _debugLog('[_liftFlatStream()] args', { ctx });
      
      const streamMeta = STREAM_TABLES[streamTableIdx];
      if (streamMeta.componentIdx !== componentIdx) {
        throw new Error('unexpectedly mismatched component idx');
      }
      const { table } = streamMeta;
      if (componentIdx === undefined || !table) {
        throw new Error(`invalid global stream table state for table [${tableIdx}]`);
      }
      
      let streamEndWaitableIdx;
      if (ctx.useDirectParams) {
        streamEndWaitableIdx = ctx.params[0];
        ctx.params = ctx.params.slice(1);
      } else {
        const [waitableIdx, newCtx] = _liftFlatU32(ctx);
        ctx = newCtx;
        streamEndWaitableIdx = waitableIdx;
      }
      
      if (!streamEndWaitableIdx) { throw new Error('missing stream idx'); }
      
      const cstate = getOrCreateAsyncState(componentIdx);
      if (!cstate) { throw new Error(`missing async state for component [${componentIdx}]`); }
      
      const streamEnd = getStreamEnd({ tableIdx: streamTableIdx, streamEndWaitableIdx });
      if (!streamEnd) {
        throw new Error(`missing stream end [${streamEndWaitableIdx}] (table [${streamTableIdx}]) in component [${componentIdx}] during lift`);
      }
      
      if (ctx.isBorrowed) { throw new Error('cannot lift flat stream of borrowed type'); }
      if (streamEnd.isWritable()) { throw new Error('only readable streams can be lifted'); }
      if (streamEnd.isDoneState()) {
        throw new WebAssemblyRuntimeError('cannot lift stream after being notified that the writable end dropped');
      }
      if (!streamEnd.isIdleState()) { throw new Error('streams must be in idle state'); }
      if (streamEnd.isInSet()) { throw new WebAssemblyRuntimeError("cannot lift stream while it's in a waitable set"); }
      
      const stream = new Stream({
        globalRep: streamEnd.globalStreamMapRep(),
        isReadable: streamEnd.isReadable(),
        isWritable: streamEnd.isWritable(),
        writeFn: (v) => { return streamEnd.write(v); },
        readFn: (opts) => { return streamEnd.read(opts); },
        // A host can dispose an in-flight read after its event has
        // been published but before its polling continuation consumes
        // it. Detach the endpoint without discarding that completion.
        dropFn: () => { return streamEnd.drop({ allowPendingEvent: true }); },
      });
      
      return [ stream, ctx ];
    }
  }
  
  function _lowerFlatU8(ctx) {
    _debugLog('[_lowerFlatU8()] args', ctx);
    
    if (ctx.vals.length !== 1) {
      throw new Error(`unexpected number [${ctx.vals.length}] of vals (expected 1)`);
    }
    
    
    
    if (!ctx.memory) { throw new Error("missing memory for lower"); }
    new DataView(ctx.memory.buffer).setUint8(ctx.storagePtr, ctx.vals[0]);
    
    ctx.storagePtr += 1;
  }
  
  function _lowerFlatU16(ctx) {
    _debugLog('[_lowerFlatU16()] args', { ctx });
    
    if (!ctx.memory) { throw new Error("missing memory for lower"); }
    if (ctx.vals.length !== 1) {
      throw new Error(`unexpected number [${ctx.vals.length}] of vals (expected 1)`);
    }
    
    const rem = ctx.storagePtr % 2;
    if (rem !== 0) { ctx.storagePtr += (2 - rem); }
    
    
    new DataView(ctx.memory.buffer).setUint16(ctx.storagePtr, ctx.vals[0], true);
    
    ctx.storagePtr += 2;
  }
  
  function _lowerFlatU32(ctx) {
    _debugLog('[_lowerFlatU32()] args', { ctx });
    
    if (ctx.vals.length !== 1) {
      throw new Error(`expected single value to lower, got [${ctx.vals.length}]`);
    }
    
    const rem = ctx.storagePtr % 4;
    if (rem !== 0) { ctx.storagePtr += (4 - rem); }
    
    
    new DataView(ctx.memory.buffer).setUint32(ctx.storagePtr, ctx.vals[0], true);
    
    ctx.storagePtr += 4;
  }
  
  function _lowerFlatS64(ctx) {
    _debugLog('[_lowerFlatS64()] args', { ctx });
    
    if (ctx.vals.length !== 1) { throw new Error('unexpected number of vals'); }
    
    const rem = ctx.storagePtr % 8;
    if (rem !== 0) { ctx.storagePtr += (8 - rem); }
    
    
    new DataView(ctx.memory.buffer).setBigInt64(ctx.storagePtr, ctx.vals[0], true);
    
    
    ctx.storagePtr += 8;
  }
  
  function _lowerFlatU64(ctx) {
    _debugLog('[_lowerFlatU64()] args', { ctx });
    
    if (ctx.vals.length !== 1) { throw new Error('unexpected number of vals'); }
    
    const rem = ctx.storagePtr % 8;
    if (rem !== 0) { ctx.storagePtr += (8 - rem); }
    
    
    new DataView(ctx.memory.buffer).setBigUint64(ctx.storagePtr, ctx.vals[0], true);
    
    ctx.storagePtr += 8;
  }
  
  function _lowerFlatStringUTF8(ctx) {
    _debugLog('[_lowerFlatStringUTF8()] args', ctx);
    if (!ctx.realloc) { throw new Error('missing realloc during flat string lower'); }
    
    const { ptr, len } = _utf8AllocateAndEncode(ctx.vals[0], ctx.realloc, ctx.memory);
    
    const view = new DataView(ctx.memory.buffer);
    view.setUint32(ctx.storagePtr, ptr, true);
    view.setUint32(ctx.storagePtr + 4, len, true);
    
    ctx.storagePtr += 8;
  }
  
  function _lowerFlatStringUTF16(ctx) {
    _debugLog('[_lowerFlatStringUTF16()] args', { ctx });
    if (!ctx.realloc) { throw new Error('missing realloc during flat string lower'); }
    
    const { ptr, len } = _utf16AllocateAndEncode(ctx.vals[0], ctx.realloc, ctx.memory);
    
    const view = new DataView(ctx.memory.buffer);
    view.setUint32(ctx.storagePtr, ptr, true);
    view.setUint32(ctx.storagePtr + 4, len, true);
    
    ctx.storagePtr += 8;
  }
  
  function _lowerFlatStringAny(ctx) {
    switch (ctx.stringEncoding) {
      case 'utf8':
      return _lowerFlatStringUTF8(ctx);
      case 'utf16':
      return _lowerFlatStringUTF16(ctx);
      default:
      throw new Error(`missing/unrecognized/unsupported string encoding [${ctx.stringEncoding}]`);
    }
  }
  
  function _lowerFlatRecord(meta) {
    const { fieldMetas, size32: recordSize32, align32: recordAlign32 } = meta;
    return function _lowerFlatRecordInner(ctx) {
      _debugLog('[_lowerFlatRecord()] args', { ctx });
      
      const originalPtr = ctx.storagePtr;
      const r = ctx.vals[0];
      for (const [tag, lowerFn, size32, align32 ] of fieldMetas) {
        const rem = ctx.storagePtr % align32;
        if (rem !== 0) { ctx.storagePtr += align32 - rem; }
        
        const fieldPtr = ctx.storagePtr;
        ctx.vals = [r[tag]];
        lowerFn(ctx);
        
        ctx.storagePtr = Math.max(ctx.storagePtr, fieldPtr + size32);
      }
      
      ctx.storagePtr = Math.max(ctx.storagePtr, originalPtr + recordSize32);
      
      const rem = ctx.storagePtr % recordAlign32;
      if (rem !== 0) {
        ctx.storagePtr += recordAlign32 - rem;
      }
    }
  }
  
  function _lowerFlatVariant(meta) {
    const { variantSize32, variantAlign32, variantPayloadOffset32, caseMetas } = meta;
    
    let caseLookup = {};
    for (const [idx, meta] of caseMetas.entries()) {
      let tag = meta[0];
      caseLookup[tag] = { discriminant: idx, meta };
    }
    
    return function _lowerFlatVariantInner(ctx) {
      _debugLog('[_lowerFlatVariant()] args', { ctx });
      
      const { tag, val } = ctx.vals[0];
      const variantCase = caseLookup[tag];
      if (!variantCase) {
        throw new Error(`missing tag [${tag}] (valid tags: ${Object.keys(caseLookup)})`);
      }
      
      const [ _tag, lowerFn, caseSize32, caseAlign32, caseFlatCount ] = variantCase.meta;
      
      const originalPtr = ctx.storagePtr;
      ctx.vals = [variantCase.discriminant];
      let discLowerRes;
      if (caseMetas.length < 256) {
        discLowerRes = _lowerFlatU8(ctx);
      } else if (caseMetas.length >= 256 && caseMetas.length < 65536) {
        discLowerRes = _lowerFlatU16(ctx);
      } else if (caseMetas.length >= 65536 && caseMetas.length < 4_294_967_296) {
        discLowerRes = _lowerFlatU32(ctx);
      } else {
        throw new Error(`unsupported number of cases [${caseMetas.length}]`);
      }
      
      const payloadOffsetPtr = originalPtr + variantPayloadOffset32;
      ctx.storagePtr = payloadOffsetPtr;
      ctx.vals = [val];
      if (lowerFn) { lowerFn(ctx); }
      
      ctx.storagePtr = Math.max(ctx.storagePtr, originalPtr + variantSize32);
      
      const rem = ctx.storagePtr % variantAlign32;
      if (rem !== 0) { ctx.storagePtr += variantAlign32 - rem; }
    }
  }
  
  function _lowerFlatList(meta) {
    const {
      elemLowerFn,
      knownLen,
      size32,
      align32,
      elemSize32,
      elemAlign32,
    } = meta;
    
    if (!elemLowerFn) { throw new TypeError("missing/invalid element lower fn for list"); }
    
    return function _lowerFlatListInner(ctx) {
      _debugLog('[_lowerFlatList()] args', { ctx });
      
      if (ctx.useDirectParams) {
        if (ctx.params.length < 2) { throw new Error('insufficient params left to lower list'); }
        const storagePtr = ctx.params[0] >>> 0;
        const elemCount = ctx.params[1];
        ctx.params = ctx.params.slice(2);
        
        const list = ctx.vals[0];
        if (!list) { throw new Error("missing direct param value"); }
        
        const lowerCtx = {
          storagePtr,
          memory: ctx.memory,
          stringEncoding: ctx.stringEncoding,
        };
        for (let idx = 0; idx < list.length; idx++) {
          const elemPtr = storagePtr + idx * elemSize32;
          lowerCtx.storagePtr = elemPtr;
          lowerCtx.vals = list.slice(idx, idx+1);
          elemLowerFn(lowerCtx);
          lowerCtx.storagePtr = Math.max(lowerCtx.storagePtr, elemPtr + elemSize32);
        }
        ctx.storagePtr = lowerCtx.storagePtr;
        
        // TODO: implement parma-only known-length processing
        
        return;
      }
      
      // TODO(fix): is it possible to get a vals that are a addr and length here from
      // a component lower?
      
      const elems = ctx.vals[0];
      if (knownLen === undefined) {
        // unknown length
        if (!ctx.realloc) { throw new Error('missing realloc during flat string lower'); }
        const dataPtr = ctx.realloc(0, 0, elemAlign32, elemSize32 * elems.length);
        
        ctx.vals[0] = dataPtr;
        _lowerFlatU32(ctx);
        
        ctx.vals[0] = elems.length;
        _lowerFlatU32(ctx);
        
        const origPtr = ctx.storagePtr;
        ctx.storagePtr = dataPtr;
        
        for (const [idx, elem] of elems.entries()) {
          const elemPtr = dataPtr + idx * elemSize32;
          ctx.storagePtr = elemPtr;
          ctx.vals = [elem];
          elemLowerFn(ctx);
          ctx.storagePtr = Math.max(ctx.storagePtr, elemPtr + elemSize32);
        }
        
        ctx.storagePtr = origPtr;
        
      } else {
        // known length
        
        if (elems.length !== knownLen) {
          throw new TypeError(`invalid list input of length [${elems.length}], must be length [${knownLen}]`);
        }
        
        const originalPtr = ctx.storagePtr;
        for (const [idx, elem] of elems.entries()) {
          const elemPtr = originalPtr + idx * elemSize32;
          ctx.storagePtr = elemPtr;
          ctx.vals = [elem];
          elemLowerFn(ctx);
          ctx.storagePtr = Math.max(ctx.storagePtr, elemPtr + elemSize32);
        }
      }
      
      // TODO(fix): special case for u8/u16/etc, we can do a direct copy
      
      const totalSizeBytes = elems.length * size32;
      if (ctx.storageLen !== undefined && totalSizeBytes > ctx.storageLen) {
        throw new Error('not enough storage remaining for list flat lower');
      }
    }
  }
  
  function _lowerFlatTuple(meta) {
    const { elemLowerMetas, size32: tupleSize32, align32: tupleAlign32 } = meta;
    return function _lowerFlatTupleInner(ctx) {
      _debugLog('[_lowerFlatTuple()] args', { ctx });
      const originalPtr = ctx.storagePtr;
      const tuple = ctx.vals[0];
      for (const [idx, [ lowerFn, size32, align32 ]]  of elemLowerMetas.entries()) {
        const rem = ctx.storagePtr % align32;
        if (rem !== 0) { ctx.storagePtr += align32 - rem; }
        
        const elemPtr = ctx.storagePtr;
        ctx.vals = [tuple[idx]];
        lowerFn(ctx);
        ctx.storagePtr = Math.max(ctx.storagePtr, elemPtr + size32);
      }
      
      ctx.storagePtr = Math.max(ctx.storagePtr, originalPtr + tupleSize32);
      
      const rem = ctx.storagePtr % tupleAlign32;
      if (rem !== 0) {
        ctx.storagePtr += tupleAlign32 - rem;
      }
    }
  }
  
  function _lowerFlatEnum(meta) {
    const f = _lowerFlatVariant(meta);
    return function _lowerFlatEnumInner(ctx) {
      _debugLog('[_lowerFlatEnum()] args', { ctx });
      
      const v = ctx.vals[0];
      const isNotEnumObject = typeof v !== 'object'
      || Object.keys(v).length !== 2
      || !('tag' in v);
      if (isNotEnumObject) {
        ctx.vals[0] = { tag: v };
      }
      
      f(ctx);
    }
  }
  
  function _lowerFlatOption(meta) {
    const { payloadMaybeNull } = meta;
    const f = _lowerFlatVariant(meta);
    return function _lowerFlatOptionInner(ctx) {
      _debugLog('[_lowerFlatOption()] args', { ctx });
      
      const v = ctx.vals[0];
      if (v === null || v === undefined) {
        ctx.vals[0] = { tag: 'none' };
      } else if (payloadMaybeNull) {
        const isNotOptionObject = typeof v !== 'object'
        || Object.keys(v).length !== 2
        || !('tag' in v)
        || !(v.tag === 'some' || v.tag === 'none')
        || !('val' in v);
        if (isNotOptionObject) {
          ctx.vals[0] = { tag: 'some', val: v };
        }
      } else {
        ctx.vals[0] = { tag: 'some', val: v };
      }
      
      f(ctx);
    }
  }
  
  function _lowerFlatResult(meta) {
    const f = _lowerFlatVariant(meta);
    return function _lowerFlatResultInner(ctx) {
      _debugLog('[_lowerFlatResult()] args', { ctx });
      
      const v = ctx.vals[0];
      const isNotResultObject = typeof v !== 'object'
      || Object.keys(v).length !== 2
      || !('tag' in v)
      || !('ok' === v.tag || 'err' === v.tag)
      || !('val' in v);
      if (isNotResultObject) {
        ctx.vals[0] = { tag: 'ok', val: v };
      }
      
      f(ctx);
    };
  }
  
  function _lowerFlatOwn(meta) {
    const { lowerFn, componentIdx, tableIdx } = meta;
    
    return function _lowerFlatOwnInner(ctx) {
      _debugLog('[_lowerFlatOwn()] args', { ctx });
      const { createFn } = ctx;
      
      if (ctx.componentIdx !== componentIdx) {
        throw new Error(`component index mismatch (expected [${componentIdx}], lift called from [${ctx.componentIdx}])`);
      }
      
      const obj = ctx.vals[0];
      if (obj === undefined || obj === null) { throw new Error('missing resource'); }
      const handle = ctx.lowerResource
      ? ctx.lowerResource(obj, tableIdx)
      : lowerFn(obj);
      
      ctx.vals[0] = handle;
      _lowerFlatU32(ctx);
    };
  }
  
  const FUTURES = new RepTable({ target: 'global future map' });
  
  const NESTED_FUTURE_SYMBOL = Symbol.for('nested-future');
  
  class FutureEnd{
    static CopyResult = {
      COMPLETED: 0,
      DROPPED: 1,
      CANCELLED: 2,
    };
    
    static CopyState = {
      IDLE: 1,
      SYNC_COPYING: 2,
      ASYNC_COPYING: 3,
      CANCELLING_COPY: 4,
      DONE: 5,
    };
    
    #pendingBufferMeta;
    #waitable;
    #copyState = FutureEnd.CopyState.IDLE;
    
    #dropped = false;
    #isPeerDroppedFn;
    #notifyPeerDroppedFn;
    
    constructor(args) {
      _debugLog('[FutureEnd#constructor()] args', args);
      
      if (!args.pendingBufferMeta) { throw new Error("missing pending buffer"); }
      this.#pendingBufferMeta = args.pendingBufferMeta;
      
      if (!args.waitable) { throw new Error("missing pending buffer"); }
      this.#waitable = args.waitable;
      
      if (args.isPeerDroppedFn !== undefined && typeof args.isPeerDroppedFn !== 'function') {
        throw new TypeError('isPeerDroppedFn must be a function');
      }
      this.#isPeerDroppedFn = args.isPeerDroppedFn ?? (() => false);
      if (args.notifyPeerDroppedFn !== undefined && typeof args.notifyPeerDroppedFn !== 'function') {
        throw new TypeError('notifyPeerDroppedFn must be a function');
      }
      this.#notifyPeerDroppedFn = args.notifyPeerDroppedFn ?? (() => {});
    }
    
    getWaitable() { return this.#waitable; }
    setWaitable(w) { this.#waitable = w; }
    
    setCopyState(state) { this.#copyState = state; }
    getCopyState() { return this.#copyState; }
    
    isDoneState() { return this.getCopyState() === FutureEnd.CopyState.DONE; }
    isCancelledState() { return this.getCopyState() === FutureEnd.CopyState.CANCELLED; }
    isIdleState() { return this.getCopyState() === FutureEnd.CopyState.IDLE; }
    
    isCopying() {
      switch (this.#copyState) {
        case FutureEnd.CopyState.IDLE:
        case FutureEnd.CopyState.DONE:
        return false;
        break;
        case FutureEnd.CopyState.SYNC_COPYING:
        case FutureEnd.CopyState.ASYNC_COPYING:
        case FutureEnd.CopyState.CANCELLING_COPY:
        return true;
        break;
        default:
        throw new Error('invalid/unknown copying state');
      }
    }
    
    setPendingBufferMeta(args) {
      const { componentIdx, buffer, isWrite, onCopyDoneFn } = args;
      this.#pendingBufferMeta.componentIdx = componentIdx;
      this.#pendingBufferMeta.buffer = buffer;
      this.#pendingBufferMeta.isWrite = isWrite;
      this.#pendingBufferMeta.onCopyDoneFn = onCopyDoneFn;
    }
    
    resetPendingBufferMeta() {
      this.setPendingBufferMeta({ componentIdx: null, buffer: null, isWrite: null, onCopyDoneFn: null });
    }
    
    getPendingBufferMeta() { return this.#pendingBufferMeta; }
    
    resetAndNotifyPending(result) {
      const f = this.#pendingBufferMeta.onCopyDoneFn;
      this.resetPendingBufferMeta();
      if (f) { f(result); }
    }
    
    setPendingEvent(fn) {
      if (!this.#waitable) { throw new Error('missing/invalid waitable'); }
      _debugLog('[FutureEnd#setPendingEvent()]', {
        waitable: this.#waitable,
        waitableinSet: this.#waitable.isInSet(),
        componentIdx: this.#waitable.componentIdx(),
      });
      this.#waitable.setPendingEvent(fn);
    }
    
    hasPendingEvent() {
      if (!this.#waitable) { throw new Error('missing/invalid waitable'); }
      return this.#waitable.hasPendingEvent();
    }
    
    isInSet() {
      if (!this.#waitable) { throw new Error('missing/invalid waitable'); }
      return this.#waitable.isInSet();
    }
    
    getPendingEvent() {
      if (!this.#waitable) { throw new Error('missing/invalid waitable'); }
      _debugLog('[FutureEnd#getPendingEvent()]', {
        waitable: this.#waitable,
        waitableinSet: this.#waitable.isInSet(),
        componentIdx: this.#waitable.componentIdx(),
      });
      const event = this.#waitable.getPendingEvent();
      return event;
    }
    
    isDropped() { return this.#dropped; }
    isPeerDropped() { return this.#isPeerDroppedFn(); }
    
    notifyDropped() {
      if (this.isDropped() || this.isDoneState() || this.hasPendingEvent()) { return; }
      const eventCode = this.isReadable()
      ? ASYNC_EVENT_CODE.FUTURE_READ
      : ASYNC_EVENT_CODE.FUTURE_WRITE;
      this.setPendingEvent(() => {
        this.setCopyState(FutureEnd.CopyState.DONE);
        return {
          code: eventCode,
          payload0: this.waitableIdx(),
          payload1: FutureEnd.CopyResult.DROPPED,
        };
      });
    }
    
    drop() {
      if (this.isDropped()) { throw new Error('future already dropped'); }
      
      if (this.#pendingBufferMeta.buffer) {
        if (!this.#pendingBufferMeta.isWrite) {
          throw new Error('non-writable pending buffer during drop (reader blocked)');
        }
        this.resetAndNotifyPending(FutureEnd.CopyResult.DROPPED);
      }
      
      this.#dropped = true;
      this.#notifyPeerDroppedFn();
      this.#waitable.drop();
    }
    
  }
  
  
  const HANDLE_TABLES= [];
  
  
  class ManagedBuffer {
    static MAX_LENGTH = 2**28 - 1;
    #componentIdx;
    #memory;
    
    #elemMeta = null;
    
    #start;
    #ptr;
    capacity;
    processed = 0;
    
    #hostOnlyData; // initial data (only filled out for host-owned)
    
    target;
    
    constructor(args) {
      if (args.capacity > ManagedBuffer.MAX_LENGTH) {
        throw new Error(`buffer size [${args.capacity}] greater than max length`);
      }
      if (args.componentIdx === undefined) { throw new TypeError('missing/invalid component idx'); }
      if (args.capacity === undefined) { throw new TypeError('missing/invalid capacity'); }
      if (!args.elemMeta || typeof args.elemMeta.align32 !== 'number') {
        throw new TypeError('missing/invalid element metadata');
      }
      
      if (!args.memory && args.start === undefined && args.data === undefined) {
        throw new TypeError('either memory and start ptr or data must be provided for managed buffers');
      }
      
      if (args.memory && args.start == undefined) {
        throw new TypeError('missing/invalid start ptr, depsite memory being present');
      }
      
      if (!args.elemMeta.isNone && args.capacity > 0) {
        if (args.start && args.start % args.elemMeta.align32 !== 0) {
          throw new Error(`invalid alignment: type with 32bit alignment [${args.elemMeta.align32}] at starting pointer [${args.start}]`);
        }
        // TODO: memory lenght bounds check
      }
      
      this.#componentIdx = args.componentIdx;
      this.#memory = args.memory;
      this.#start = args.start;
      this.#ptr = this.#start;
      this.capacity = args.capacity;
      this.#elemMeta = args.elemMeta;
      
      if (args.data !== undefined && !Array.isArray(args.data)) {
        throw new TypeError('host-only data must be an array');
      }
      this.#hostOnlyData = args.data;
      
      this.target = args.target;
    }
    
    setTarget(tgt) { this.target = tgt; }
    
    remaining() {
      return this.capacity - this.processed;
    }
    
    componentIdx() { return this.#componentIdx; }
    
    getElemMeta() { return this.#elemMeta; }
    
    isHostOwned() { return !this.#memory; }
    
    read(count, opts = {}) {
      _debugLog('[ManagedBuffer#read()] args', { count });
      if (count === undefined || count <= 0) {
        throw new TypeError(`missing/invalid count [${count}]`);
      }
      
      const cap = this.capacity;
      if (count > cap) {
        throw new Error(`cannot read [${count}] elements from buffer with capacity [${cap}]`);
      }
      
      let values = [];
      if (this.#elemMeta.isNone) {
        values = [...new Array(count)].map(() => null);
      } else {
        if (this.isHostOwned()) {
          values = this.#hostOnlyData.slice(0, count);
          this.#hostOnlyData = this.#hostOnlyData.slice(count);
        } else if (this.#elemMeta.payloadTypeName === 'U8') {
          values = Array.from(new Uint8Array(this.#memory.buffer, this.#ptr, count));
          this.#ptr += count;
        } else {
          let currentCount = count;
          let startPtr = this.#ptr;
          if (this.#elemMeta.stringEncoding === undefined) {
            throw new Error('string encoding unknown during read');
          }
          let liftCtx = {
            storagePtr: startPtr,
            memory: this.#memory,
            componentIdx: this.#componentIdx,
            stringEncoding: this.#elemMeta.stringEncoding,
            liftResource: opts.transferResources ? (handle, tableIdx) => {
              const { rep } = rscTableRemove(HANDLE_TABLES[tableIdx], handle);
              return { rep };
            } : undefined,
          };
          if (currentCount < 0) { throw new Error('unexpectedly invalid count'); }
          while (currentCount > 0) {
            const [value, _ctx] = this.#elemMeta.liftFn(liftCtx);
            values.push(value);
            currentCount -= 1;
          }
          this.#ptr = liftCtx.storagePtr;
        }
      }
      
      this.processed += count;
      return values;
    }
    
    write(values, opts = {}) {
      _debugLog('[ManagedBuffer#write()] args', { values });
      
      if (!Array.isArray(values)) { throw new TypeError('values input to write() must be an array'); }
      let rc = this.remaining();
      if (values.length > rc) {
        throw new Error(`cannot write [${values.length}] elements to managed buffer with remaining capacity [${rc}]`);
      }
      
      if (this.#elemMeta.isNone) {
        if (!values.every(v => v === null)) {
          throw new Error('non-null values in write() to unit managed buffer');
        }
      } else {
        if (this.isHostOwned()) {
          this.#hostOnlyData = this.#hostOnlyData.concat(values);
        } else if (this.#elemMeta.payloadTypeName === 'U8') {
          new Uint8Array(this.#memory.buffer, this.#ptr, values.length).set(values);
          this.#ptr += values.length;
        } else {
          let startPtr = this.#ptr;
          if (this.#elemMeta.stringEncoding === undefined) {
            throw new Error('string encoding unknown during write');
          }
          
          const lowerCtx = {
            memory: this.#memory,
            storagePtr: startPtr,
            componentIdx: this.#componentIdx,
            stringEncoding: this.#elemMeta.stringEncoding,
            realloc: this.#elemMeta.getReallocFn?.(),
            getReallocFn: this.#elemMeta.getReallocFn,
            lowerResource: opts.transferResources ? (resource, tableIdx) => {
              let table = HANDLE_TABLES[tableIdx];
              if (!table) {
                table = [T_FLAG, 0];
                table._createdReps = new Set();
                HANDLE_TABLES[tableIdx] = table;
              }
              return rscTableCreateOwn(table, resource.rep);
            } : undefined,
          }
          for (const v of values) {
            lowerCtx.vals = [v];
            this.#elemMeta.lowerFn(lowerCtx);
          }
          
          this.#ptr = lowerCtx.storagePtr;
        }
      }
      
      this.processed += values.length;
    }
    
  }
  
  class BufferManager {
    #buffers = new Map();
    #bufferIDs = new Map();
    
    // NOTE: componentIdx === -1 indicates the host
    getNextBufferID(componentIdx) {
      const current = this.#bufferIDs.get(componentIdx);
      if (current === undefined) {
        this.#bufferIDs.set(componentIdx, 1n);
        return 1n;
      }
      const next = current + 1n;
      this.#bufferIDs.set(componentIdx, next);
      return next;
    }
    
    getBuffer(componentIdx, bufferID) {
      _debugLog('[BufferManager#getBuffer()] args', { componentIdx, bufferID });
      return this.#buffers.get(componentIdx)?.get(bufferID);
    }
    
    createBuffer(args) {
      _debugLog('[BufferManager#createBuffer()] args', args);
      if (!args || typeof args !== 'object') { throw new TypeError('missing/invalid argument object'); }
      
      if (args.start === undefined && args.data === undefined) {
        throw new  TypeError('either a starting pointer or initial values must be provided');
      }
      
      if (args.start !== undefined && args.componentIdx === undefined) { throw new TypeError('missing/invalid component idx'); }
      if (args.count === undefined) { throw new TypeError('missing/invalid obj count'); }
      if (!args.elemMeta) { throw new TypeError('missing/invalid element metadata for use with managed buffer'); }
      
      const { componentIdx, data, start, count } = args;
      
      if (!this.#buffers.has(componentIdx)) { this.#buffers.set(componentIdx, new Map()); }
      const instanceBuffers = this.#buffers.get(componentIdx);
      
      const nextBufID = this.getNextBufferID(componentIdx);
      
      const buffer = new ManagedBuffer({
        componentIdx,
        memory: args.memory,
        start: args.start,
        capacity: args.count,
        elemMeta: args.elemMeta,
        data: args.data,
        target: args.target,
        stringEncoding: args.stringEncoding,
      });
      
      if (instanceBuffers.has(nextBufID)) {
        throw new Error(`managed buffer with ID [${nextBufID}] already exists`);
      }
      instanceBuffers.set(nextBufID, buffer);
      
      return { id: nextBufID, buffer };
    }
    
    deleteBuffer(componentIdx, bufferID) {
      _debugLog('[BufferManager#deleteBuffer()] args', { componentIdx, bufferID });
      return this.#buffers.get(componentIdx)?.delete(bufferID);
    }
    
  }
  const BUFFER_MGR = new BufferManager();
  class FutureWritableEnd extends FutureEnd{
    #globalFutureMapRep;
    #futureTableIdx;
    #isHostOwned;
    #hostInjectFn;
    #elemMeta;
    #handle;
    #promise;
    
    target;
    
    constructor(args) {
      _debugLog('[FutureWritableEnd#constructor()] args', args);
      super(args);
      
      if (!args.elemMeta) { throw new Error('missing/invalid element meta'); }
      this.#elemMeta = args.elemMeta;
      
      if (args.tableIdx === undefined) { throw new Error('missing index for future table idx'); }
      this.#futureTableIdx = args.tableIdx;
      
      this.#hostInjectFn = args.hostInjectFn;
      this.#isHostOwned = args.hostOwned;
    }
    
    
    isReadable() { return false; }
    isWritable() { return true; }
    
    
    setTarget(tgt) { this.target = tgt; }
    
    getElemMeta() { return {...this.#elemMeta}; }
    futureTableIdx() { return this.#futureTableIdx; }
    setFutureTableIdx(idx) { this.#futureTableIdx = idx; }
    
    globalFutureMapRep() { return this.#globalFutureMapRep; }
    setGlobalFutureMapRep(rep) { this.#globalFutureMapRep = rep; }
    
    waitableIdx() { return this.getWaitable().idx(); }
    setWaitableIdx(idx) {
      const w = this.getWaitable();
      w.setIdx(idx);
      w.setTarget(`waitable for FutureWritableEnd(waitable [${idx}])`);
    }
    
    handle() { return this.#handle; }
    setHandle(h) { this.#handle = h; }
    
    setHostInjectFn(f) {
      if (this.#hostInjectFn) { throw new Error('host injection fn is already set'); }
      this.#hostInjectFn = f;
    }
    
    promise() {
      if (this.#promise) { return this.#promise; }
      // NOTE: we return a "thenable" here to ensure that simply lifting the future does
      // not trigger a host read.
      
      this.#promise = new FutureValue(
      () => this.hostRead({ stringEncoding: 'utf8' })
      );
      return this.#promise;
    }
    
    cancel() {
      _debugLog('[FutureEnd#cancel()]');
      this.resetAndNotifyPending(FutureEnd.CopyResult.CANCELLED);
    }
    
    
    _write(args) {
      const { buffer, onCopyDoneFn, componentIdx } = args;
      if (!buffer) { throw new Error('missing buffer for future write'); }
      
      if (buffer.remaining() !== 1) {
        throw new Error("invalid remaining capacity for pending buffer");
      }
      
      if (this.isDropped()) {
        throw new Error('cannot write to dropped future');
      }
      
      if (this.isPeerDropped()) {
        onCopyDoneFn(FutureEnd.CopyResult.DROPPED);
        return;
      }
      
      const meta = this.getPendingBufferMeta();
      if (!meta) { throw new Error("missing pending buffer metadata"); }
      if (!meta.buffer) {
        this.setPendingBufferMeta({
          buffer,
          componentIdx,
          isWrite: true,
          onCopyDoneFn,
        });
        return;
      }
      
      if (componentIdx === meta.componentIdx && componentIdx !== -1 && !(this.#elemMeta.isNone || this.#elemMeta.isNumeric)) {
        throw new WebAssemblyRuntimeError('cannot read from and write to intra-component future');
      }
      
      meta.buffer.write(buffer.read(1));
      this.resetAndNotifyPending(FutureEnd.CopyResult.COMPLETED);
      onCopyDoneFn(FutureEnd.CopyResult.COMPLETED);
    }
    
    
    guestWrite(args) {
      _debugLog('[FutureWritableEnd#guestWrite()] args', args);
      const {
        componentIdx,
        stringEncoding,
        getReallocFn,
        isAsync,
        memory,
        realloc,
        ptr,
        data,
      } = args;
      
      if (this.#elemMeta.stringEncoding === undefined && stringEncoding) {
        this.#elemMeta.stringEncoding = stringEncoding;
      }
      
      if (args.getReallocFn && this.#elemMeta.getReallocFn === undefined) {
        this.#elemMeta.getReallocFn = getReallocFn;
      }
      
      const elemMeta = this.#elemMeta;
      
      if (this.#elemMeta.isBorrowed) {
        throw new Error('cannot call future.read on a borrow');
      }
      
      let buffer = args.buffer;
      if (!buffer) {
        const createBufferRes = BUFFER_MGR.createBuffer({
          componentIdx,
          memory,
          realloc,
          start: ptr,
          data,
          count: 1,
          isReadable: this.isWritable(),
          isWritable: this.isReadable(),
          elemMeta: this.#elemMeta,
        });
        buffer = createBufferRes.buffer;
      }
      
      const futureEvent = (res) => {
        if (buffer.remaining() === 0) {
          if (res !== FutureEnd.CopyResult.COMPLETED) {
            throw new Error('invalid buffer state, expected zero remaining post-completion');
          }
        } else {
          if (res === FutureEnd.CopyResult.COMPLETED) {
            throw new Error('invalid buffer state, expected 1 remaining post-completion');
          }
        }
        if (res === FutureEnd.CopyResult.DROPPED || res === FutureEnd.CopyResult.COMPLETED) {
          this.setCopyState(FutureEnd.CopyState.DONE);
        } else {
          this.setCopyState(FutureEnd.CopyState.IDLE);
        }
        return { code: ASYNC_EVENT_CODE.FUTURE_WRITE, payload0: this.waitableIdx(), payload1: res };
      };
      
      const onCopyDoneFn = (res) => {
        this.setPendingEvent(() => futureEvent(res));
      };
      
      this._write({
        buffer,
        onCopyDoneFn,
        componentIdx,
      });
      
      return { buffer };
    }
    
    
    async hostWrite(args) {
      const { stringEncoding, value, getReallocFn } = args;
      
      const { buffer } = await this.guestWrite({
        stringEncoding,
        getReallocFn,
        // TODO: support sync host writes
        isAsync: true,
        data: [value],
        componentIdx: -1,
        componentIdx: -1,
      });
      
      if (!this.hasPendingEvent()) {
        this.setCopyState(FutureEnd.CopyState.ASYNC_COPYING);
        
        // Wait for the write to complete
        await new Promise((resolve) => {
          let waitInterval = setInterval(() => {
            if (!this.hasPendingEvent()) { return; }
            clearInterval(waitInterval);
            resolve();
          });
        });
        
        if (!this.hasPendingEvent()) {
          throw new Error("missing pending event after blocked future write");
        }
      }
      
      const { code, payload0: index, payload1: payload } = this.getPendingEvent();
      if (code !== ASYNC_EVENT_CODE.FUTURE_WRITE) {
        throw new Error(`mismatched event code [${code}] for host future write`);
      }
      if (index !== this.waitableIdx()) { throw new Error('mismatched future end index'); }
      // Whether the value was delivered to the reader (rather than the reader being dropped)
      return payload === FutureEnd.CopyResult.COMPLETED;
    }
    
    
    drop() {
      
      if (this.isWritable() && !this.isDoneState()) {
        throw new WebAssemblyRuntimeError('cannot drop future write end without first writing a value');
      }
      
      super.drop();
      // Let a host-provided future know if its value was discarded
      this.#hostInjectFn?.drop?.();
    }
  }
  
  
  class FutureReadableEnd extends FutureEnd{
    #globalFutureMapRep;
    #futureTableIdx;
    #isHostOwned;
    #hostInjectFn;
    #elemMeta;
    #handle;
    #promise;
    
    target;
    
    constructor(args) {
      _debugLog('[FutureReadableEnd#constructor()] args', args);
      super(args);
      
      if (!args.elemMeta) { throw new Error('missing/invalid element meta'); }
      this.#elemMeta = args.elemMeta;
      
      if (args.tableIdx === undefined) { throw new Error('missing index for future table idx'); }
      this.#futureTableIdx = args.tableIdx;
      
      this.#hostInjectFn = args.hostInjectFn;
      this.#isHostOwned = args.hostOwned;
    }
    
    
    isReadable() { return true; }
    isWritable() { return false; }
    
    
    setTarget(tgt) { this.target = tgt; }
    
    getElemMeta() { return {...this.#elemMeta}; }
    futureTableIdx() { return this.#futureTableIdx; }
    setFutureTableIdx(idx) { this.#futureTableIdx = idx; }
    
    globalFutureMapRep() { return this.#globalFutureMapRep; }
    setGlobalFutureMapRep(rep) { this.#globalFutureMapRep = rep; }
    
    waitableIdx() { return this.getWaitable().idx(); }
    setWaitableIdx(idx) {
      const w = this.getWaitable();
      w.setIdx(idx);
      w.setTarget(`waitable for FutureReadableEnd(waitable [${idx}])`);
    }
    
    handle() { return this.#handle; }
    setHandle(h) { this.#handle = h; }
    
    setHostInjectFn(f) {
      if (this.#hostInjectFn) { throw new Error('host injection fn is already set'); }
      this.#hostInjectFn = f;
    }
    
    promise() {
      if (this.#promise) { return this.#promise; }
      // NOTE: we return a "thenable" here to ensure that simply lifting the future does
      // not trigger a host read.
      
      this.#promise = new FutureValue(
      () => this.hostRead({ stringEncoding: 'utf8' })
      );
      return this.#promise;
    }
    
    cancel() {
      _debugLog('[FutureEnd#cancel()]');
      this.resetAndNotifyPending(FutureEnd.CopyResult.CANCELLED);
    }
    
    
    _read(args) {
      const { buffer, onCopyDoneFn, componentIdx } = args;
      if (!buffer) { throw new Error('missing buffer for future read'); }
      
      if (this.isDropped()) { throw new Error('cannot read from dropped future'); }
      if (buffer.remaining() !== 1) {
        throw new Error(`invalid remaining values in buffer (expecetd one, received [${buffer.remaining()}]`);
      }
      
      const meta = this.getPendingBufferMeta();
      if (!meta) { throw new Error("missing pending buffer metadata"); }
      if (!meta.buffer) {
        this.setPendingBufferMeta({
          buffer,
          componentIdx,
          isWrite: false,
          onCopyDoneFn,
        });
        return;
      }
      
      if (componentIdx === meta.componentIdx && componentIdx !== -1 && !(this.#elemMeta.isNone || this.#elemMeta.isNumeric)) {
        throw new WebAssemblyRuntimeError('cannot read from and write to intra-component future');
      }
      
      buffer.write(meta.buffer.read(1));
      this.resetAndNotifyPending(FutureEnd.CopyResult.COMPLETED);
      onCopyDoneFn(FutureEnd.CopyResult.COMPLETED);
    }
    
    
    // TODO: rename, guestRead also handles host reads (when data is present)...
    guestRead(args) {
      _debugLog('[FutureReadableEnd#guestRead()] args', args);
      const {
        componentIdx,
        stringEncoding,
        memory,
        realloc,
        ptr,
        data,
      } = args;
      
      if (this.#elemMeta.stringEncoding === undefined && stringEncoding) {
        this.#elemMeta.stringEncoding = stringEncoding;
      }
      
      if (args.getReallocFn && this.#elemMeta.getReallocFn === undefined) {
        this.#elemMeta.getReallocFn = args.getReallocFn;
      }
      
      const elemMeta = this.#elemMeta;
      
      if (this.#elemMeta.isBorrowed) {
        throw new Error('cannot call future.read on a borrow');
      }
      
      let buffer = args.buffer;
      if (!buffer) {
        const createBufferRes = BUFFER_MGR.createBuffer({
          componentIdx,
          memory,
          realloc,
          start: ptr,
          data,
          count: 1,
          isReadable: this.isWritable(),
          isWritable: this.isReadable(),
          elemMeta: this.#elemMeta,
        });
        buffer = createBufferRes.buffer;
      }
      
      const futureEvent = (res) => {
        if (buffer.remaining() === 0) {
          if (res !== FutureEnd.CopyResult.COMPLETED) {
            throw new Error('invalid buffer state, expected zero remaining post-completion');
          }
        } else {
          if (res === FutureEnd.CopyResult.COMPLETED) {
            throw new Error('invalid buffer state, expected 1 remaining post-completion');
          }
        }
        if (res === FutureEnd.CopyResult.DROPPED || res === FutureEnd.CopyResult.COMPLETED) {
          this.setCopyState(FutureEnd.CopyState.DONE);
        } else {
          this.setCopyState(FutureEnd.CopyState.IDLE);
        }
        return { code: ASYNC_EVENT_CODE.FUTURE_READ, payload0: this.waitableIdx(), payload1: res };
      };
      
      const isReadableEnd = this.isReadable();
      const onCopyDoneFn = (res) => {
        if (res === FutureEnd.CopyResult.DROPPED && isReadableEnd) {
          throw new Error('cannot read from a dropped future');
        }
        this.setPendingEvent(() => futureEvent(res));
      };
      
      
      // Before performing this read, if we're dealing with a host-controlled
      // future, start injecting the write. The injection may depend on sibling
      // guest work running, so cleanup is attached without awaiting here; the
      // canonical read must be able to return BLOCKED first.
      let injectedWritePromise;
      if (this.#hostInjectFn) {
        injectedWritePromise = this.#hostInjectFn({ count: 1 });
      }
      
      this._read({
        buffer,
        onCopyDoneFn,
        componentIdx,
      });
      
      if (injectedWritePromise) {
        injectedWritePromise.then(
        cleanupFn => cleanupFn(),
        err => this.setPendingEvent(() => { throw err; }),
        );
      }
      
      return { buffer };
    }
    
    
    async hostRead(args) {
      const { stringEncoding } = args;
      
      const { buffer } = await this.guestRead({
        stringEncoding,
        isAsync: true,
        data: [],
        componentIdx: -1,
      });
      
      if (!this.hasPendingEvent()) {
        this.setCopyState(FutureEnd.CopyState.ASYNC_COPYING);
        
        // Wait for the write to complete
        await new Promise((resolve) => {
          let waitInterval = setInterval(() => {
            if (!this.hasPendingEvent()) { return; }
            clearInterval(waitInterval);
            resolve();
          });
        });
        
        if (!this.hasPendingEvent()) {
          throw new Error("missing pending event after blocked future read");
        }
      }
      
      const { code, payload0: index, payload1: payload } = this.getPendingEvent();
      if (code !== ASYNC_EVENT_CODE.FUTURE_READ) {
        throw new Error(`mismatched event code [${code}] for host future read`);
      }
      if (index !== this.waitableIdx()) { throw new Error('mismatched future end index'); }
      
      const vs = buffer.read(1);
      if (vs.length !== 1) { throw new Error('multiple results from future'); }
      
      // The copy event is published from inside the guest's current
      // callback slice.
      //
      // Here we avoid exposing the lifted value to host code
      // until that slice has returned and released the instance lock, because
      // the consumer could immediately make a synchronous call on the lifted value
      // (e.g. if it's a resource)
      const componentIdx = this.getWaitable().componentIdx();
      if (componentIdx !== -1) {
        await getOrCreateAsyncState(componentIdx).waitForExclusiveRelease();
      }
      
      return { value: vs[0] };
    }
    
    
    drop() {
      
      super.drop();
      // Let a host-provided future know if its value was discarded
      this.#hostInjectFn?.drop?.();
    }
  }
  
  
  class InternalFuture{
    #globalFutureMapRep;
    #pendingBufferMeta = {}; // Shared between read and write ends
    #elemMeta;
    
    #readEnd;
    #writeEnd;
    
    constructor(args) {
      _debugLog('[InternalFuture#constructor()] args', args);
      if (!args.elemMeta) { throw new Error('missing/invalid future element metadata'); }
      if (args.tableIdx === undefined) { throw new Error('missing/invalid future table idx'); }
      if (!args.readWaitable) { throw new Error('missing/invalid read waitable'); }
      if (!args.writeWaitable) { throw new Error('missing/invalid write waitable'); }
      const {
        tableIdx,
        elemMeta,
        readWaitable,
        writeWaitable,
      } = args;
      
      this.#elemMeta = args.elemMeta;
      
      this.#readEnd = new FutureReadableEnd({
        tableIdx,
        elemMeta: this.#elemMeta,
        pendingBufferMeta: this.#pendingBufferMeta,
        target: "future read end (@ init)",
        waitable: readWaitable,
        // Only in-component read-ends need the host inject fn if provided,
        // as that function will *inject* a write when the future is checked
        // from inside the guest.
        hostInjectFn: args.hostInjectFn,
        isPeerDroppedFn: () => this.#writeEnd?.isDropped() ?? false,
        notifyPeerDroppedFn: () => this.#writeEnd?.notifyDropped(),
      });
      
      this.#writeEnd = new FutureWritableEnd({
        tableIdx,
        elemMeta: this.#elemMeta,
        pendingBufferMeta: this.#pendingBufferMeta,
        target: "future write end (@ init)",
        waitable: writeWaitable,
        hostOwned: true,
        isPeerDroppedFn: () => this.#readEnd.isDropped(),
        notifyPeerDroppedFn: () => this.#readEnd.notifyDropped(),
      });
    }
    
    elemMeta() { return this.#elemMeta; }
    readEnd() { return this.#readEnd; }
    writeEnd() { return this.#writeEnd; }
    
    globalFutureMapRep() { return this.#globalFutureMapRep; }
    setGlobalFutureMapRep(rep) {
      this.#globalFutureMapRep = rep;
      this.#readEnd.setGlobalFutureMapRep(rep);
      this.#writeEnd.setGlobalFutureMapRep(rep);
    }
  }
  
  
  function createFuture(cstate, args) {
    _debugLog('[createFuture()] args', args);
    const { tableIdx, elemMeta, hostInjectFn } = args;
    if (tableIdx === undefined) { throw new Error("missing table idx while adding future"); }
    if (elemMeta === undefined) { throw new Error("missing element metadata while adding future"); }
    
    const { table: futureTable, componentIdx } = FUTURE_TABLES[tableIdx];
    if (!futureTable) {
      throw new Error(`missing global future table lookup for table [${tableIdx}] while creating future`);
    }
    if (componentIdx !== cstate.componentIdx()) {
      throw new Error('component idx mismatch while creating future');
    }
    
    const readWaitable = cstate.createWaitable();
    const writeWaitable = cstate.createWaitable();
    
    const future = new InternalFuture({
      tableIdx,
      componentIdx: cstate.componentIdx(),
      elemMeta,
      readWaitable,
      writeWaitable,
      hostInjectFn,
    });
    future.setGlobalFutureMapRep(FUTURES.insert(future));
    
    const readEnd = future.readEnd();
    readEnd.setWaitableIdx(cstate.handles.insert(readEnd));
    readEnd.setHandle(futureTable.insert(readEnd));
    if (readEnd.futureTableIdx() !== tableIdx) { throw new Error("unexpectedly mismatched future table"); }
    
    const readEndWaitableIdx = readEnd.waitableIdx();
    const readEndHandle = readEnd.handle();
    readWaitable.setTarget(`waitable for read end (waitable [${readEndWaitableIdx}])`);
    readEnd.setTarget(`future read end (waitable [${readEndWaitableIdx}])`);
    
    const writeEnd = future.writeEnd();
    writeEnd.setWaitableIdx(cstate.handles.insert(writeEnd));
    writeEnd.setHandle(futureTable.insert(writeEnd));
    if (writeEnd.futureTableIdx() !== tableIdx) { throw new Error("unexpectedly mismatched future table"); }
    
    const writeEndWaitableIdx = writeEnd.waitableIdx();
    const writeEndHandle = writeEnd.handle();
    writeWaitable.setTarget(`waitable for future write end (waitable [${writeEndWaitableIdx}])`);
    writeEnd.setTarget(`future write end (waitable [${writeEndWaitableIdx}])`);
    
    return {
      writeEnd,
      writeEndWaitableIdx,
      writeEndHandle,
      readEndWaitableIdx,
      readEndHandle,
      readEnd,
    };
  }
  
  
  function _trackHostOperation(operation) {
    const result = operation();
    if (result === null ||
    (typeof result !== 'object' && typeof result !== 'function') ||
    typeof result.then !== 'function') {
      return result;
    }
    
    STORE_ASYNC_STATE.pendingHostOperations++;
    const tracked = Promise.resolve(result).finally(() => {
      STORE_ASYNC_STATE.pendingHostOperations--;
      if (STORE_ASYNC_STATE.pendingHostOperations < 0) {
        throw new Error('negative pending host operation count');
      }
      for (const state of ASYNC_STATE.values()) { state.runTickLoop(); }
      _checkForDeadlock();
    });
    
    // Forward disposal to the host's value, so it is notified if a guest
    // discards the value (e.g. a future) produced from this operation
    for (const sym of [Symbol.asyncDispose, symbolDispose]) {
      if (typeof sym === 'symbol' && typeof result[sym] === 'function') {
        tracked[sym] = () => result[sym]();
      }
    }
    
    return tracked;
  }
  
  const hasOwnProperty = Object.prototype.hasOwnProperty;
  
  function getErrorPayload(e) {
    if (e && hasOwnProperty.call(e, 'payload')) return e.payload;
    if (e instanceof Error) throw e;
    return e;
  }
  
  function _genFutureHostInjectFn(genArgs) {
    const { promise, hostWriteEnd, stringEncoding, getReallocFn } = genArgs;
    if (promise instanceof Promise) {
      promise.catch(() => {});
    }
    let done;
    let delivered = false;
    
    const inject = async function generateFutureHostInject(args) {
      let { count } = args;
      if (count !== 1) { throw new Error('invalid count'); }
      
      // Futures should only be completed once
      if (done) {
        return () => { throw new Error('cannot inject write: future already completed'); }
      }
      
      // The host *must* write something to this channel before closing it
      if (hostWriteEnd.isDoneState()) {
        return () => { throw new Error('cannot inject write: host must write to future before closing'); }
      }
      
      let value;
      try {
        value = await _trackHostOperation(() => promise);
      } catch (err) {
        // The reader was dropped (and the promise disposed) while it was pending,
        // so a rejection (e.g. from handling disposal) has nowhere to go
        if (hostWriteEnd.isPeerDropped()) { return () => {}; }
        const elemMeta = hostWriteEnd.getElemMeta();
        if (!elemMeta.payloadTypeName?.startsWith('Result(')) {
          _debugLog("failed to inject host write", err);
          throw new Error("cannot inject write: promise failed");
        }
        value = { tag: 'err', val: getErrorPayload(err) };
      }
      
      // A value produced after the reader was dropped is never delivered
      if (hostWriteEnd.isPeerDropped()) { return () => {}; }
      
      try {
        // If we've read a nested promise from the outside,
        // we must convert the value that we get back into a future,
        // because we are not at the lowest level yet.
        if (value && typeof value === 'object' && value[NESTED_FUTURE_SYMBOL]) {
          value = Promise.resolve(value);
        }
        
        delivered = await hostWriteEnd.hostWrite({ stringEncoding, value, getReallocFn });
      } catch (err) {
        _debugLog("failed to inject host write", err);
        throw new Error("cannot inject write: promise failed");
      }
      
      hostWriteEnd.getPendingEvent();
      hostWriteEnd.drop();
      
      return () => {
        // After the write is finished, we consume the event that was generated
        // by the just-in-time write (and the subsequent read), if one was generated
        if (hostWriteEnd.hasPendingEvent()) { hostWriteEnd.getPendingEvent(); }
      };
    };
    
    // Called when the guest drops the read end: a value that was never delivered
    // was discarded, so the host promise is disposed
    inject.drop = () => {
      if (!delivered) { _disposeHostValue(promise); }
    };
    
    return inject;
  }
  
  
  function _isFutureLowerableObject(obj) {
    if (typeof obj !== 'object') { return false; }
    return obj instanceof Promise
    || 'then' in obj && typeof obj.then === 'function';
  }
  
  function _lowerFlatFuture(meta) {
    const {
      componentIdx,
      futureTableIdx,
      elemMeta,
      futureNestingLevel,
    } = meta;
    
    return function _lowerFlatFutureInner(ctx) {
      _debugLog('[_lowerFlatFuture()] args', { ctx });
      
      let future = ctx.vals[0];
      if (!future) { throw new Error("missing external future value"); }
      
      if (!_isFutureLowerableObject(future)) {
        // A native async host function cannot return a thenable
        // without assimilating it. Preserve compatibility for a
        // single lowered layer by treating that result as already
        // settled; nested layers still arrive as FutureValue.
        future = Promise.resolve(future);
      }
      
      let globalRep = future[symbolRscRep];
      let waitableIdx;
      if (globalRep) {
        const hostFuture = FUTURES.get(globalRep);
        if (!hostFuture) {
          throw new Error(`missing host future with global rep [${globalRep}]`);
        }
        waitableIdx = hostFuture.getFutureEndWaitableIdx();
      } else {
        const cstate = getOrCreateAsyncState(componentIdx);
        if (!cstate) {
          throw new Error(`missing async state for component [${componentIdx}]`);
        }
        
        elemMeta.stringEncoding = 'utf8';
        
        let outermostReadEnd;
        // Lower one layer. A future-valued payload is lowered
        // recursively by elemMeta.lowerFn when this layer settles.
        let nestingLevel = 0;
        while (nestingLevel >= 0) {
          const { writeEnd, writeEndWaitableIdx, readEnd, readEndWaitableIdx } = createFuture(cstate, {
            tableIdx: futureTableIdx,
            elemMeta,
          });
          
          const hostInjectFn = _genFutureHostInjectFn({
            promise: future,
            stringEncoding: elemMeta.stringEncoding,
            hostWriteEnd: writeEnd,
          });
          readEnd.setHostInjectFn(hostInjectFn);
          
          outermostReadEnd = readEnd;
          future = {
            [NESTED_FUTURE_SYMBOL]: true,
            readEndWaitableIdx,
            writeEndWaitableIdx,
            futureTableIdx,
            componentIdx,
          };
          
          nestingLevel--;
        }
        
        waitableIdx = outermostReadEnd.waitableIdx();
      }
      
      // Write the idx of the waitable to memory (a waiting async task or caller)
      if (ctx.storagePtr) {
        ctx.vals[0] = waitableIdx;
        _lowerFlatU32(ctx);
      }
      
      return waitableIdx;
    }
  }
  
  
  const STREAMS = new RepTable({ target: 'global stream map' });
  
  class StreamEnd {
    static CopyResult = {
      COMPLETED: 0,
      DROPPED: 1,
      CANCELLED: 2,
    };
    
    static CopyState = {
      IDLE: 1,
      SYNC_COPYING: 2,
      ASYNC_COPYING: 3,
      CANCELLING_COPY: 4,
      DONE: 5,
    };
    
    #waitable = null;
    
    #tableIdx = null; // stream table that contains the stream end
    #idx = null; // stream end index in the table
    
    #componentIdx = null;
    
    #copyState = StreamEnd.CopyState.IDLE;
    
    #dropped = false;
    #isPeerDroppedFn;
    #notifyPeerDroppedFn;
    
    target;
    
    constructor(args) {
      const { tableIdx, componentIdx } = args;
      if (tableIdx === undefined || typeof tableIdx !== 'number') {
        throw new TypeError(`missing table idx [${tableIdx}]`);
      }
      if (tableIdx < 0 || tableIdx > 2_147_483_647) {
        throw new TypeError(`invalid  tableIdx [${tableIdx}]`);
      }
      if (!args.waitable) { throw new Error('missing/invalid waitable'); }
      
      this.#tableIdx = args.tableIdx;
      this.#waitable = args.waitable;
      
      if (args.isPeerDroppedFn !== undefined && typeof args.isPeerDroppedFn !== 'function') {
        throw new TypeError('isPeerDroppedFn must be a function');
      }
      if (args.notifyPeerDroppedFn !== undefined && typeof args.notifyPeerDroppedFn !== 'function') {
        throw new TypeError('notifyPeerDroppedFn must be a function');
      }
      this.#isPeerDroppedFn = args.isPeerDroppedFn ?? (() => false);
      this.#notifyPeerDroppedFn = args.notifyPeerDroppedFn ?? (() => {});
      
      this.target = args.target;
    }
    
    tableIdx() { return this.#tableIdx; }
    
    idx() { return this.#idx; }
    setIdx(idx) { this.#idx = idx; }
    
    setTarget(tgt) { this.target = tgt; }
    
    getWaitable() { return this.#waitable; }
    setWaitable(w) { this.#waitable = w; }
    
    setCopyState(state) { this.#copyState = state; }
    getCopyState() { return this.#copyState; }
    
    isCopying() {
      switch (this.#copyState) {
        case StreamEnd.CopyState.IDLE:
        case StreamEnd.CopyState.DONE:
        return false;
        break;
        case StreamEnd.CopyState.SYNC_COPYING:
        case StreamEnd.CopyState.ASYNC_COPYING:
        case StreamEnd.CopyState.CANCELLING_COPY:
        return true;
        break;
        default:
        throw new Error('invalid/unknown copying state');
      }
    }
    
    setPendingEvent(fn) {
      if (!this.#waitable) { throw new Error('missing/invalid waitable'); }
      _debugLog('[StreamEnd#setPendingEvent()]', {
        waitable: this.#waitable,
        waitableinSet: this.#waitable.isInSet(),
        componentIdx: this.#waitable.componentIdx(),
      });
      this.#waitable.setPendingEvent(fn);
    }
    
    hasPendingEvent() {
      if (!this.#waitable) { throw new Error('missing/invalid waitable'); }
      return this.#waitable.hasPendingEvent();
    }
    
    isInSet() {
      if (!this.#waitable) { throw new Error('missing/invalid waitable'); }
      return this.#waitable.isInSet();
    }
    
    getPendingEvent() {
      if (!this.#waitable) { throw new Error('missing/invalid waitable'); }
      _debugLog('[StreamEnd#getPendingEvent()]', {
        waitable: this.#waitable,
        waitableinSet: this.#waitable.isInSet(),
        componentIdx: this.#waitable.componentIdx(),
      });
      const event = this.#waitable.getPendingEvent();
      return event;
    }
    
    isDropped() { return this.#dropped; }
    isPeerDropped() { return this.#isPeerDroppedFn(); }
    
    notifyDropped() {
      if (this.isDropped() || this.isDoneState() || this.hasPendingEvent()) { return; }
      const eventCode = this.isReadable()
      ? ASYNC_EVENT_CODE.STREAM_READ
      : ASYNC_EVENT_CODE.STREAM_WRITE;
      this.setPendingEvent(() => {
        this.setCopyState(StreamEnd.CopyState.DONE);
        return {
          code: eventCode,
          payload0: this.waitableIdx(),
          payload1: StreamEnd.CopyResult.DROPPED,
        };
      });
    }
    
    drop(opts = {}) {
      _debugLog('[StreamEnd#drop()]', {
        waitable: this.#waitable,
        waitableinSet: this.#waitable.isInSet(),
        componentIdx: this.#waitable.componentIdx(),
      });
      
      if (this.isDropped()) {
        _debugLog('[StreamEnd#drop()] already dropped', {
          waitable: this.#waitable,
          waitableinSet: this.#waitable.isInSet(),
          componentIdx: this.#waitable.componentIdx(),
        });
        return;
      }
      
      this.#dropped = true;
      this.#notifyPeerDroppedFn();
      if (this.#waitable) {
        const w = this.#waitable;
        if (opts.allowPendingEvent) {
          // A lifted host read can still be observing this event.
          // Detach it from any guest waitable set, but leave the
          // event available for the in-flight host read to consume.
          w.join(null);
        } else {
          w.drop();
        }
      }
    }
  }
  
  class StreamReadableEnd extends StreamEnd {
    #copying = false;
    #done = false;
    
    #elemMeta = null;
    // held by both write and read ends
    #pendingBufferMeta = null;
    
    // table index that the stream is in (can change after a stream transfer)
    #streamTableIdx;
    // handle (index) inside the given table (can change after a stream transfer)
    #handle;
    
    // internal stream (which has both ends) rep
    #globalStreamMapRep;
    
    // only populated for lowered (read) stream ends
    #hostInjectFn;
    #hostDropFn;
    #hostCancelFn;
    // only populated for the write side of a lowered read stream end
    #isHostOwned;
    
    #result = null;
    #sourceRebufferFn = null;
    
    #endOfStream = false;
    #rejectedLength = null;
    
    constructor(args) {
      _debugLog('[StreamReadableEnd#constructor()] args', args);
      super(args);
      
      if (!args.elemMeta) { throw new Error('missing/invalid element meta'); }
      this.#elemMeta = args.elemMeta;
      
      if (!args.pendingBufferMeta) { throw new Error('missing/invalid shared pending buffer meta'); }
      this.#pendingBufferMeta = args.pendingBufferMeta;
      
      if (args.tableIdx === undefined) { throw new Error('missing index for stream table idx'); }
      this.#streamTableIdx = args.tableIdx;
      
      this.#hostInjectFn = args.hostInjectFn;
      this.#isHostOwned = args.hostOwned;
    }
    
    streamTableIdx() { return this.#streamTableIdx; }
    setStreamTableIdx(idx) { this.#streamTableIdx = idx; }
    
    handle() { return this.#handle; }
    setHandle(h) { this.#handle = h; }
    
    globalStreamMapRep() { return this.#globalStreamMapRep; }
    setGlobalStreamMapRep(rep) { this.#globalStreamMapRep = rep; }
    
    waitableIdx() { return this.getWaitable().idx(); }
    setWaitableIdx(idx) {
      const w = this.getWaitable();
      w.setIdx(idx);
      w.setTarget(`waitable for read end (waitable [${idx}])`);
    }
    
    setHostInjectFn(f) {
      if (this.#hostInjectFn) { throw new Error('host injection fn is already set'); }
      this.#hostInjectFn = f;
    }
    setHostDropFn(f) {
      if (this.#hostDropFn) { throw new Error('host drop fn is already set'); }
      this.#hostDropFn = f;
    }
    setHostCancelFn(f) { this.#hostCancelFn = f; }
    hasHostInject() { return !!this.#hostInjectFn; }
    setSourceRebufferFn(f) { this.#sourceRebufferFn = f; }
    
    getElemMeta() { return {...this.#elemMeta}; }
    
    
    isReadable() { return true; }
    isWritable() { return false; }
    
    
    isDoneState() { return this.getCopyState() === StreamEnd.CopyState.DONE; }
    isCancelledState() { return this.getCopyState() === StreamEnd.CopyState.CANCELLED; }
    isIdleState() { return this.getCopyState() === StreamEnd.CopyState.IDLE; }
    
    
    async read(opts = 1) {
      _debugLog('[StreamReadableEnd#read()]');
      
      if (this.#endOfStream) {
        return { value: undefined, done: true };
      }
      let { count, rejectLength, dropAfterCopy } = this.#readOpts(opts);
      
      // Wait for an existing read operation to end, if present,
      // otherwise register this read for any future operations.
      //
      // NOTE: this complexity below is an attempt to sequence operations
      // to ensure consecutive reads only wait on their direct predecessors,
      // (i.e. read #3 must wait on read #2, *not* read #1)
      //
      const newResult = promiseWithResolvers();
      if (this.#result) {
        try {
          const p = this.#result.promise;
          this.#result = newResult;
          await p;
        } catch (err) {
          _debugLog('[StreamReadableEnd#read()] error waiting for previous read', err);
          // If the previous write we were waiting on errors for any reason,
          // we can ignore it and attempt to continue with this read
          // which may also fail for a similar reason
        }
      } else {
        this.#result = newResult;
      }
      const { promise, resolve, reject } = newResult;
      
      // TODO(fix): when we do a read, we need to GET the string encoding from the
      // other side, via the lift/lower fn?
      
      count = Math.min(count, ManagedBuffer.MAX_LENGTH);
      try {
        const { id: bufferID, buffer } = BUFFER_MGR.createBuffer({
          componentIdx: -1, // componentIdx of -1 indicates the host
          count,
          isReadable: false,
          isWritable: true, // we need to write out the pending buffer (if present)
          elemMeta: this.#elemMeta,
          data: [],
        });
        buffer.setTarget(`host stream read buffer (id [${bufferID}], count [${count}])`);
        
        let packedResult;
        packedResult = await this.copy({
          isAsync: true,
          count,
          bufferID,
          buffer,
          eventCode: ASYNC_EVENT_CODE.STREAM_READ,
          componentIdx: -1,
          rejectLength,
          dropAfterCopy,
        });
        
        if (packedResult === ASYNC_BLOCKED_CODE) {
          // If the read was blocked, the pending event produced by the
          // write side represents the completed copy.
          
          await new Promise((resolve) => {
            let waitInterval = setInterval(() => {
              if (!this.hasPendingEvent()) { return; }
              clearInterval(waitInterval);
              resolve();
            });
          });
          
          if (!this.hasPendingEvent()) {
            throw new Error("missing pending event after blocked stream read");
          }
          
          const event = this.getPendingEvent();
          if (!event) { throw new Error("missing pending event after blocked stream read"); }
          
          const { code, payload0: index, payload1: payload } = event;
          
          if (code !== ASYNC_EVENT_CODE.STREAM_READ) {
            throw new Error(`mismatched event code [${code}] for host stream read`);
          }
          
          if (index !== this.waitableIdx()) { throw new Error('invalid stream end index'); }
          if (event.rejectedLength !== undefined) {
            this.#rejectedLength = event.rejectedLength;
          }
          packedResult = payload;
          
          if (packedResult === ASYNC_BLOCKED_CODE) {
            throw new Error("unexpected double block during read");
          }
        }
        
        const resultKind = packedResult & 0xF;
        const transferred = packedResult >> 4;
        
        // The copy event is published from inside the guest's current
        // callback slice. Do not expose lifted values to host code until
        // that slice has returned and released the instance lock: the
        // consumer may immediately make a synchronous call on a lifted
        // resource, which cannot itself wait for a contended lock.
        const componentIdx = this.getWaitable().componentIdx();
        if (componentIdx !== -1) {
          await getOrCreateAsyncState(componentIdx).waitForExclusiveRelease();
        }
        
        if (resultKind === StreamEnd.CopyResult.DROPPED) {
          this.#endOfStream = true;
        }
        
        if (transferred > 0) {
          const values = buffer.read(transferred);
          const { typedArray } = this.#elemMeta;
          const value = typedArray === undefined ? count === 1 ? values[0] : values : new typedArray(values);
          this.#result = null;
          // An option's none value is undefined, but still an item.
          resolve({ value, done: false });
        } else {
          this.#result = null;
          resolve({ value: undefined, done: true });
        }
        
      } catch (err) {
        _debugLog('[StreamReadableEnd#read()] error', err);
        reject(err);
      }
      
      const result = await promise;
      const rejectedLength = this.#rejectedLength;
      this.#rejectedLength = null;
      if (rejectedLength !== null) {
        result.rejectedLength = rejectedLength;
      }
      return result;
    }
    
    #readOpts(opts) {
      const count = opts === undefined ? 1 : typeof opts === "number" ? opts : opts && typeof opts === "object" ? opts.count ?? 1 : undefined;
      const rejectLength = opts && typeof opts === "object" ? opts.rejectLength : undefined;
      if (!Number.isInteger(count) || count < (rejectLength !== undefined ? 0 : 1)) {
        throw new TypeError(`invalid stream read count [${count}]`);
      }
      if (rejectLength !== undefined && (!Number.isInteger(rejectLength) || rejectLength < 0)) {
        throw new TypeError(`invalid stream read reject length [${rejectLength}]`);
      }
      const dropAfterCopy = opts && typeof opts === "object" ? opts.dropAfterCopy === true : false;
      return { count, rejectLength, dropAfterCopy };
    }
    
    
    _read(args) {
      const { buffer, onCopyDoneFn, onCopyFn, componentIdx, rejectLength, dropAfterCopy } = args;
      if (this.isDropped()) {
        onCopyDoneFn(StreamEnd.CopyResult.DROPPED);
        return;
      }
      
      if (!this.#pendingBufferMeta.buffer) {
        this.setPendingBufferMeta({
          componentIdx,
          buffer,
          onCopyFn,
          onCopyDoneFn,
          rejectLength,
          dropAfterCopy,
        });
        return;
      }
      
      const pendingElemMeta = this.#pendingBufferMeta.buffer.getElemMeta();
      const newBufferElemMeta = buffer.getElemMeta();
      if (pendingElemMeta.payloadTypeName !== newBufferElemMeta.payloadTypeName) {
        throw new WebAssemblyRuntimeError("stream end type does not match internal buffer");
      }
      
      // Since we do not know the string encoding until a write is performed, it is possible that
      // one end (i.e. the read end) does not yet know the appropriate string encoding to use when
      // lifting/lowering.
      if (newBufferElemMeta.stringEncoding === undefined || pendingElemMeta.stringEncoding === undefined) {
        const encoding = pendingElemMeta.stringEncoding ?? newBufferElemMeta.stringEncoding;
        if (encoding === undefined) { throw new Error('both writer & reader missing string encoding'); }
        newBufferElemMeta.stringEncoding = encoding;
        pendingElemMeta.stringEncoding = encoding;
      }
      
      // If the buffer came from the same component that is currently doing the operation
      // we're doing a inter-component read, and only unit or numeric types are allowed
      const pendingElemIsNoneOrNumeric = pendingElemMeta.isNone || pendingElemMeta.isNumeric;
      // (Canonical ABI `End.copy`: only when both sides have elements to
      // copy; zero-length reads and writes complete without copying.)
      if (this.#pendingBufferMeta.componentIdx === buffer.componentIdx() && buffer.componentIdx() !== -1 && !pendingElemIsNoneOrNumeric
      && buffer.remaining() > 0 && this.#pendingBufferMeta.buffer.remaining() > 0) {
        throw new WebAssemblyRuntimeError(`cannot stream non-numeric types within the same component (component [${buffer.componentIdx()}] read)`);
      }
      
      const pendingRemaining = this.#pendingBufferMeta.buffer.remaining();
      const shouldDropAfterCopy = dropAfterCopy || this.#pendingBufferMeta.dropAfterCopy;
      let transferred = false;
      if (pendingRemaining > 0) {
        const bufferRemaining = buffer.remaining();
        if (rejectLength !== undefined && pendingRemaining > rejectLength) {
          this.resetAndNotifyPending(StreamEnd.CopyResult.DROPPED);
          onCopyDoneFn(StreamEnd.CopyResult.DROPPED, pendingRemaining);
          return;
        }
        if (bufferRemaining > 0) {
          const count = Math.min(pendingRemaining, bufferRemaining);
          const transferResources = buffer.componentIdx() !== -1
          && this.#pendingBufferMeta.buffer.componentIdx() !== -1;
          buffer.write(
          this.#pendingBufferMeta.buffer.read(count, { transferResources }),
          { transferResources },
          );
          this.#pendingBufferMeta.onCopyFn(
          () => this.resetPendingBufferMeta(),
          shouldDropAfterCopy
          ? StreamEnd.CopyResult.DROPPED
          : StreamEnd.CopyResult.COMPLETED,
          );
          transferred = true;
        }
        
        onCopyDoneFn(
        shouldDropAfterCopy
        ? StreamEnd.CopyResult.DROPPED
        : StreamEnd.CopyResult.COMPLETED,
        );
        
        return;
      }
      
      this.resetAndNotifyPending(StreamEnd.CopyResult.COMPLETED);
      this.setPendingBufferMeta({ componentIdx, buffer, onCopyFn, onCopyDoneFn, rejectLength, dropAfterCopy });
    }
    
    
    setupCopy(args) {
      const {
        memory,
        ptr,
        count,
        eventCode,
        componentIdx,
        skipStateCheck,
      } = args;
      if (eventCode === undefined) { throw new Error("missing/invalid event code"); }
      
      let buffer = args.buffer;
      let bufferID = args.bufferID;
      
      // Only check invariants if we are *not* doing a follow-up/post-blocked read
      if (!skipStateCheck) {
        if (this.isCopying()) {
          throw new WebAssemblyRuntimeError("cannot have concurrent operations active on a future/stream");
        }
        if (this.getCopyState() !== StreamEnd.CopyState.IDLE) {
          throw new Error(`stream copy state is not idle`);
        }
      }
      
      const elemMeta = args.elemMeta ?? this.getElemMeta();
      if (elemMeta.isBorrowed) { throw new Error('borrowed types cannot be sent over streams'); }
      
      // If we already have a managed buffer (likely host case), we can use that, otherwise we must
      // create a buffer (likely in the guest case)
      if (!buffer) {
        const newBufferMeta = BUFFER_MGR.createBuffer({
          componentIdx,
          memory,
          start: ptr,
          count,
          // If creating a buffer for a write operation, the buffer we are encapsulating
          // is a *readable* buffer from the view of the component (as it has written to that buffer data that)
          // should be sent out
          isReadable: this.isWritable(),
          // If creating a buffer for a read operation, the buffer we are encapsulating
          // is a *writable* buffer from the view of the component (as it has prepared space to receive data)
          isWritable: this.isReadable(),
          elemMeta,
        });
        bufferID = newBufferMeta.id;
        buffer = newBufferMeta.buffer;
        buffer.setTarget(`component [${componentIdx}] StreamReadableEnd buffer (id [${bufferID}], count [${count}], eventCode [${eventCode}])`);
      }
      
      const streamEnd = this;
      const processFn = (result, reclaimBufferFn, rejectedLength) => {
        if (reclaimBufferFn) { reclaimBufferFn(); }
        
        // Copy events are materialized lazily. Cancellation may begin
        // after progress queued a COMPLETED event but before the guest
        // consumed it; preserve the count and report the cancellation.
        if (result === StreamEnd.CopyResult.COMPLETED
        && streamEnd.getCopyState() === StreamEnd.CopyState.CANCELLING_COPY
        && !streamEnd.hasHostInject()) {
          result = StreamEnd.CopyResult.CANCELLED;
        }
        
        if (result === StreamEnd.CopyResult.DROPPED) {
          streamEnd.setCopyState(StreamEnd.CopyState.DONE);
        } else {
          streamEnd.setCopyState(StreamEnd.CopyState.IDLE);
        }
        
        if (result < 0 || result >= 16) {
          throw new Error(`unsupported stream copy result [${result}]`);
        }
        if (buffer.processed >= ManagedBuffer.MAX_LENGTH) {
          throw new Error(`processed count [${buf.length}] greater than max length`);
        }
        if (buffer.length > 2**28) { throw new Error('buffer uses reserved space'); }
        
        const packedResult = (Number(buffer.processed) << 4) | result;
        const event = { code: eventCode, payload0: streamEnd.waitableIdx(), payload1: packedResult };
        if (rejectedLength !== undefined) {
          event.rejectedLength = rejectedLength;
        }
        
        return event;
      };
      
      const onCopyFn = (reclaimBufferFn, result = StreamEnd.CopyResult.COMPLETED) => {
        streamEnd.setPendingEvent(() => {
          return processFn(result, reclaimBufferFn);
        });
      };
      
      const onCopyDoneFn = (result, rejectedLength) => {
        streamEnd.setPendingEvent(() => {
          return processFn(result, undefined, rejectedLength);
        });
      };
      
      return { bufferID, buffer, onCopyFn, onCopyDoneFn };
    }
    
    
    copy(args) {
      const {
        isAsync,
        memory,
        componentIdx,
        ptr,
        count,
        eventCode,
        initial,
        skipStateCheck,
        stringEncoding,
        reallocFn,
        rejectLength,
        elemMeta,
        dropAfterCopy,
        deferSyncFinish,
      } = args;
      if (eventCode === undefined) { throw new TypeError('missing/invalid event code'); }
      
      // The operation's metadata supplies the current component's
      // lift/lower functions, while the stream's metadata supplies
      // the canonical payload identity shared across components.
      const copyElemMeta = elemMeta
      ? { ...elemMeta, payloadTypeName: this.#elemMeta.payloadTypeName }
      : this.#elemMeta;
      if (copyElemMeta.stringEncoding === undefined && stringEncoding) {
        copyElemMeta.stringEncoding = stringEncoding;
      }
      if (copyElemMeta.stringEncoding && stringEncoding && copyElemMeta.stringEncoding !== stringEncoding) {
        throw new Error(`inconsistent string encoding (previously [${copyElemMeta.stringEncoding}], now [${stringEncoding}])`);
      }
      
      if (args.getReallocFn && copyElemMeta.getReallocFn === undefined) {
        copyElemMeta.getReallocFn = args.getReallocFn;
      }
      
      if (this.hasPendingEvent()) {
        const event = this.getPendingEvent();
        if (event.code !== eventCode || event.payload0 !== this.waitableIdx()) {
          throw new Error("invalid pending event during stream operation");
        }
        if (this.isWritable() && this.isPeerDropped()) {
          this.setCopyState(StreamEnd.CopyState.DONE);
          return (event.payload1 & ~0xf) | StreamEnd.CopyResult.DROPPED;
        }
        return event.payload1;
      }
      
      if (this.isDropped() || this.isPeerDropped()) {
        if (this.#pendingBufferMeta?.onCopyDoneFn) {
          const f = this.#pendingBufferMeta.onCopyDoneFn;
          this.#pendingBufferMeta.onCopyDoneFn = null;
          f(StreamEnd.CopyResult.DROPPED);
        }
        this.setCopyState(StreamEnd.CopyState.DONE);
        return StreamEnd.CopyResult.DROPPED;
      }
      
      const { buffer, onCopyFn, onCopyDoneFn } = this.setupCopy({
        memory,
        eventCode,
        componentIdx,
        ptr,
        count,
        buffer: args.buffer,
        bufferID: args.bufferID,
        initial,
        skipStateCheck,
        elemMeta: copyElemMeta,
      });
      
      // If the stream is readable and was lowered from the host, the
      // writer is host-side. Register the read first; host injection
      // will no-op if the read already produced a pending event.
      const injectHostWrite = this.isReadable() && !!this.#hostInjectFn;
      
      // Perform the read/write
      this._read({
        buffer,
        onCopyFn,
        onCopyDoneFn,
        componentIdx,
        rejectLength,
        dropAfterCopy,
      });
      
      let injectedWritePromise;
      if (injectHostWrite) {
        injectedWritePromise = this.#hostInjectFn({ count });
      }
      
      const finishCopy = () => {
        const event = this.getPendingEvent();
        if (!event) { throw new Error("unexpectedly missing pending event"); }
        if (event.code === undefined || event.payload0 === undefined || event.payload1 === undefined) {
          throw new Error("unexpectedly malformed event");
        }
        
        const { code, payload0: index, payload1: payload } = event;
        
        const waitableIdx = this.getWaitable().idx();
        if (code !== eventCode  || index !== waitableIdx || payload === ASYNC_BLOCKED_CODE) {
          const errMsg = "invalid event code/event during stream operation";
          _debugLog(errMsg, {
            event,
            payload,
            payloadIsBlockedConst: payload === ASYNC_BLOCKED_CODE,
            code,
            eventCode,
            codeDoesNotMatchEventCode: code !== eventCode,
            index,
            internalEndIdx: waitableIdx,
            indexDoesNotMatch: index !== waitableIdx,
          });
          throw new Error(errMsg);
        }
        
        if (event.rejectedLength !== undefined) {
          this.#rejectedLength = event.rejectedLength;
        }
        if (this.isWritable() && this.isPeerDropped()) {
          this.setCopyState(StreamEnd.CopyState.DONE);
          return (payload & ~0xf) | StreamEnd.CopyResult.DROPPED;
        }
        return payload;
      };
      
      if (!this.hasPendingEvent()) {
        if (isAsync) {
          this.setCopyState(StreamEnd.CopyState.ASYNC_COPYING);
          _debugLog('[StreamEnd#copy()] blocked', { componentIdx, eventCode, self: this });
          if (injectedWritePromise) {
            // Do not await here: the injected write may depend on sibling
            // guest work running, so the canonical read must return BLOCKED.
            injectedWritePromise.then(
            cleanupFn => cleanupFn(),
            err => this.setPendingEvent(() => { throw err; }),
            );
          }
          return ASYNC_BLOCKED_CODE;
        } else {
          this.setCopyState(StreamEnd.CopyState.SYNC_COPYING);
          
          const taskMeta = getCurrentTask(componentIdx);
          if (!taskMeta) { throw new Error(`missing task meta for component idx [${componentIdx}]`); }
          
          const task = taskMeta.task;
          if (!task) { throw new Error('missing task task from task meta'); }
          
          const streamEnd = this;
          return task.suspendUntil({
            readyFn: () => streamEnd.hasPendingEvent(),
          }).then(async () => {
            if (deferSyncFinish) { await Promise.resolve(); }
            if (!injectedWritePromise) { return finishCopy(); }
            return injectedWritePromise.then(cleanupFn => {
              cleanupFn();
              return finishCopy();
            });
          });
        }
      }
      
      if (!injectedWritePromise) { return finishCopy(); }
      if (isAsync) {
        injectedWritePromise.then(
        cleanupFn => cleanupFn(),
        err => this.setPendingEvent(() => { throw err; }),
        );
        return finishCopy();
      }
      return injectedWritePromise.then(cleanupFn => {
        cleanupFn();
        return finishCopy();
      });
    }
    
    
    setPendingBufferMeta(args) {
      const { componentIdx, buffer, onCopyFn, onCopyDoneFn, rejectLength, dropAfterCopy } = args;
      this.#pendingBufferMeta.componentIdx = componentIdx;
      this.#pendingBufferMeta.buffer = buffer;
      this.#pendingBufferMeta.onCopyFn = onCopyFn;
      this.#pendingBufferMeta.onCopyDoneFn = onCopyDoneFn;
      this.#pendingBufferMeta.rejectLength = rejectLength;
      this.#pendingBufferMeta.dropAfterCopy = dropAfterCopy;
    }
    
    resetPendingBufferMeta() {
      this.setPendingBufferMeta({ componentIdx: null, buffer: null, onCopyFn: null, onCopyDoneFn: null, rejectLength: undefined, dropAfterCopy: false });
    }
    
    getPendingBufferMeta() { return this.#pendingBufferMeta; }
    hasPendingBuffer() { return !!this.#pendingBufferMeta?.buffer; }
    
    resetAndNotifyPending(result) {
      const f = this.#pendingBufferMeta.onCopyDoneFn;
      this.resetPendingBufferMeta();
      if (f) { f(result); }
    }
    
    cancel() {
      _debugLog('[StreamEnd#cancel()]');
      const completeCancel = () => {
        if (this.isDropped()) { return; }
        // Host injection may complete the copy before this deferred
        // cancellation runs. Preserve that completion event instead of
        // cancelling the next operation or starting a duplicate write.
        if (this.hasPendingEvent()) { return; }
        if (this.#hostCancelFn?.()) { return; }
        this.resetAndNotifyPending(StreamEnd.CopyResult.CANCELLED);
      };
      if (this.#hostInjectFn) {
        // The deferral is runtime work the guest is waiting on: a task
        // suspended in a synchronous cancel resumes only when it runs.
        // Count it like a host operation so a deadlock check scheduled
        // before this timer does not report the wait as a deadlock.
        _trackHostOperation(() => new Promise((resolve) => {
          setTimeout(() => {
            try { completeCancel(); } finally { resolve(); }
          }, 0);
        }));
      } else {
        completeCancel();
      }
    }
    
    drop(opts = {}) {
      _debugLog('[StreamEnd#drop()]');
      if (this.isDropped()) { return; }
      const hostDropFn = this.#hostDropFn;
      this.#hostDropFn = null;
      super.drop(opts);
      // A source drop hook can re-enter the component, so both ends must
      // observe the drop before the hook (which is deferred) wakes a waiting writer.
      if (hostDropFn) { hostDropFn(); }
      if (this.#pendingBufferMeta) {
        this.resetAndNotifyPending(StreamEnd.CopyResult.DROPPED);
      }
    }
  }
  
  class StreamWritableEnd extends StreamEnd {
    #copying = false;
    #done = false;
    
    #elemMeta = null;
    // held by both write and read ends
    #pendingBufferMeta = null;
    
    // table index that the stream is in (can change after a stream transfer)
    #streamTableIdx;
    // handle (index) inside the given table (can change after a stream transfer)
    #handle;
    
    // internal stream (which has both ends) rep
    #globalStreamMapRep;
    
    // only populated for lowered (read) stream ends
    #hostInjectFn;
    #hostDropFn;
    #hostCancelFn;
    // only populated for the write side of a lowered read stream end
    #isHostOwned;
    
    #result = null;
    #sourceRebufferFn = null;
    
    #endOfStream = false;
    #rejectedLength = null;
    
    constructor(args) {
      _debugLog('[StreamWritableEnd#constructor()] args', args);
      super(args);
      
      if (!args.elemMeta) { throw new Error('missing/invalid element meta'); }
      this.#elemMeta = args.elemMeta;
      
      if (!args.pendingBufferMeta) { throw new Error('missing/invalid shared pending buffer meta'); }
      this.#pendingBufferMeta = args.pendingBufferMeta;
      
      if (args.tableIdx === undefined) { throw new Error('missing index for stream table idx'); }
      this.#streamTableIdx = args.tableIdx;
      
      this.#hostInjectFn = args.hostInjectFn;
      this.#isHostOwned = args.hostOwned;
    }
    
    streamTableIdx() { return this.#streamTableIdx; }
    setStreamTableIdx(idx) { this.#streamTableIdx = idx; }
    
    handle() { return this.#handle; }
    setHandle(h) { this.#handle = h; }
    
    globalStreamMapRep() { return this.#globalStreamMapRep; }
    setGlobalStreamMapRep(rep) { this.#globalStreamMapRep = rep; }
    
    waitableIdx() { return this.getWaitable().idx(); }
    setWaitableIdx(idx) {
      const w = this.getWaitable();
      w.setIdx(idx);
      w.setTarget(`waitable for write end (waitable [${idx}])`);
    }
    
    setHostInjectFn(f) {
      if (this.#hostInjectFn) { throw new Error('host injection fn is already set'); }
      this.#hostInjectFn = f;
    }
    setHostDropFn(f) {
      if (this.#hostDropFn) { throw new Error('host drop fn is already set'); }
      this.#hostDropFn = f;
    }
    setHostCancelFn(f) { this.#hostCancelFn = f; }
    hasHostInject() { return !!this.#hostInjectFn; }
    setSourceRebufferFn(f) { this.#sourceRebufferFn = f; }
    
    getElemMeta() { return {...this.#elemMeta}; }
    
    
    isReadable() { return false; }
    isWritable() { return true; }
    
    
    isDoneState() { return this.getCopyState() === StreamEnd.CopyState.DONE; }
    isCancelledState() { return this.getCopyState() === StreamEnd.CopyState.CANCELLED; }
    isIdleState() { return this.getCopyState() === StreamEnd.CopyState.IDLE; }
    
    
    async write(v) {
      _debugLog('[StreamWritableEnd#write()] args', { v });
      
      let data;
      if (this.#elemMeta.isNumeric) {
        if (v instanceof ArrayBuffer) {
          v = new Uint8Array(v);
        }
        data = Array.isArray(v) || (ArrayBuffer.isView(v) && typeof v.length === 'number') ? Array.from(v) : [v];
      } else {
        data = [v];
      }
      return this.writeMany(data);
    }
    
    async writeMany(values, opts = {}) {
      _debugLog('[StreamWritableEnd#writeMany()] args', { values });
      if (!Array.isArray(values)) { throw new TypeError("writeMany values must be an array"); }
      
      // Wait for an existing write operation to end, if present,
      // otherwise register this write for any future operations.
      //
      // NOTE: this complexity below is an attempt to sequence operations
      // to ensure consecutive writes only wait on their direct predecessors,
      // (i.e. write #3 must wait on write #2, *not* write #1)
      //
      let newResult = promiseWithResolvers();
      if (this.#result && !this.#isHostOwned) {
        try {
          const p = this.#result.promise;
          this.#result = newResult;
          await p;
        } catch (err) {
          _debugLog('[StreamWritableEnd#writeMany()] error waiting for previous write', err);
          // If the previous write we were waiting on errors for any reason,
          // we can ignore it and attempt to continue with this write
          // which may also fail for a similar reason
        }
      } else {
        this.#result = newResult;
      }
      const { promise, resolve, reject } = newResult;
      
      const data = values;
      const count = data.length;
      if (this.#elemMeta.stringEncoding === undefined) {
        this.#elemMeta.string = 'utf8';
      }
      
      try {
        const { id: bufferID, buffer } = BUFFER_MGR.createBuffer({
          componentIdx: -1,
          count,
          isReadable: true, // we need to read from this buffer later
          isWritable: false,
          elemMeta: this.#elemMeta,
          data,
        });
        buffer.setTarget(`host stream write buffer (id [${bufferID}], count [${count}], data len [${data.length}])`);
        
        let packedResult;
        const copyPromise = this.copy({
          isAsync: true,
          count,
          bufferID,
          buffer,
          eventCode: ASYNC_EVENT_CODE.STREAM_WRITE,
          componentIdx: -1,
          dropAfterCopy: opts.dropAfterCopy === true,
        });
        if (this.#isHostOwned && this.hasPendingEvent()) {
          // Host owned writes are just-in-time writes for an already pending guest read.
          // The guest read path consumes the pending event, so waiting here can deadlock.
          copyPromise.catch(err => reject(err));
          this.#result = null;
          resolve();
          return await promise;
        }
        packedResult = await copyPromise;
        
        // If we are dealing with a blocked component write operation, we do an immedaite wait
        // on the host side to pause the host until the write can be completed.
        //
        // We do not do this if we're dealing with a host injection,
        // (i.e. a lowered read end into a component does a read() and forces
        // data to be read from the host side), we must signal the write is completed
        // and we are waiting for the read.
        //
        //  In the host injection case, it is OK that the write is blocked, because we
        //  know the read is about to occur (we control the writes to the stream to be
        // just-before reads, no matter what the user does on the other end).
        //
        if (packedResult === ASYNC_BLOCKED_CODE && !this.#isHostOwned) {
          // If the write was blocked, the pending event produced by the
          // read side represents the completed copy.
          
          await new Promise((resolve) => {
            let waitInterval = setInterval(async () => {
              if (!this.hasPendingEvent()) { return; }
              clearInterval(waitInterval);
              resolve();
            });
          });
          
          if (!this.hasPendingEvent()) {
            throw new Error("missing pending event after blocked stream write");
          }
          
          const event = this.getPendingEvent();
          if (!event) { throw new Error("missing pending event after blocked stream write"); }
          
          const { code, payload0: index, payload1: payload } = event;
          
          if (code !== ASYNC_EVENT_CODE.STREAM_WRITE) {
            throw new Error(`mismatched event code [${code}] for host stream write`);
          }
          
          if (index !== this.waitableIdx()) { throw new Error('invalid stream end index'); }
          packedResult = payload;
          
          const copied = packedResult >> 4;
          if (copied === 0 && this.isDoneState()) {
            reject(new Error("read end dropped during write"));
          }
          
          if (packedResult === ASYNC_BLOCKED_CODE) {
            throw new Error("unexpected double block during write");
          }
        }
        
        
        // Host owned writes were not necessarily unblocked, but are always blocked
        // because they happen just-before a component read (via a lowered end).
        //
        // In this case, we cant to declare the copy state back to idle
        // for the next write that is performed, assuming there may be more writes
        // to do.
        //
        // if (this.#hostOwned) {
          //    this.setCopyState(StreamEnd.CopyState.IDLE);
          // }
          
          // If the write was not blocked, we can resolve right away
          this.#result = null;
          resolve();
          
        } catch (err) {
          _debugLog('[StreamWritableEnd#write()] error', err);
          reject(err);
        }
        
        return await promise;
      }
      
      
      _write(args) {
        const { buffer, onCopyFn, onCopyDoneFn, componentIdx, dropAfterCopy } = args;
        if (!buffer) { throw new TypeError('missing/invalid buffer'); }
        if (!onCopyFn) { throw new TypeError("missing/invalid onCopy handler"); }
        if (!onCopyDoneFn) { throw new TypeError("missing/invalid onCopyDone handler"); }
        if (this.isDropped()) {
          onCopyDoneFn(StreamEnd.CopyResult.DROPPED);
          return;
        }
        
        if (!this.#pendingBufferMeta.buffer) {
          // A just-in-time host-injected write found no reader buffer: the
          // target read was cancelled. Return the undelivered items to the
          // source (redelivered by a later read) instead of stranding
          // (which blocks on a future read -- can deadlock a stream whose
          // write waits on its reader -- or is dropped at stream end).
          if (this.#sourceRebufferFn && buffer.isHostOwned()) {
            const remaining = buffer.remaining();
            if (remaining > 0) { this.#sourceRebufferFn(buffer.read(remaining)); }
            onCopyDoneFn(StreamEnd.CopyResult.COMPLETED);
            return;
          }
          this.setPendingBufferMeta({ componentIdx, buffer, onCopyFn, onCopyDoneFn, dropAfterCopy });
          return;
        }
        
        const pendingElemMeta = this.#pendingBufferMeta.buffer.getElemMeta();
        const newBufferElemMeta = buffer.getElemMeta();
        if (pendingElemMeta.payloadTypeName !== newBufferElemMeta.payloadTypeName) {
          throw new WebAssemblyRuntimeError("stream end type does not match internal buffer");
        }
        
        // If the buffer came from the same component that is currently doing the operation
        // we're doing a inter-component write, and only unit or numeric types are allowed
        const pendingElemIsNoneOrNumeric = pendingElemMeta.isNone || pendingElemMeta.isNumeric;
        // (Canonical ABI `End.copy`: only when both sides have elements to
        // copy; zero-length reads and writes complete without copying.)
        if (this.#pendingBufferMeta.componentIdx === buffer.componentIdx() && buffer.componentIdx() !== -1 && !pendingElemIsNoneOrNumeric
        && buffer.remaining() > 0 && this.#pendingBufferMeta.buffer.remaining() > 0) {
          throw new WebAssemblyRuntimeError(`cannot stream non-numeric types within the same component (component [${buffer.componentIdx()}], send)`);
        }
        
        // If original capacities were zero, we're dealing with a unit stream,
        // a write to the unit stream is instantly copied without any work.
        if (buffer.capacity === 0 && this.#pendingBufferMeta.buffer.capacity === 0) {
          onCopyDoneFn(StreamEnd.CopyResult.COMPLETED);
          return;
        }
        
        // If the internal buffer has no space left to take writes,
        // the write is complete, we must reset and wait for another read
        // to clear up space in the buffer.
        if (this.#pendingBufferMeta.buffer.remaining() === 0) {
          this.resetAndNotifyPending(StreamEnd.CopyResult.COMPLETED);
          this.setPendingBufferMeta({ componentIdx, buffer, onCopyFn, onCopyDoneFn, dropAfterCopy });
          return;
        }
        
        const shouldDropAfterCopy = dropAfterCopy || this.#pendingBufferMeta.dropAfterCopy;
        
        // At this point it is implied that remaining is > 0,
        // so if there is still remaining capacity in the incoming buffer, perform copy of values
        // to the internal buffer from the incoming buffer
        let transferred = false;
        if (buffer.remaining() > 0) {
          const rejectLength = this.#pendingBufferMeta.rejectLength;
          if (rejectLength !== undefined && buffer.remaining() > rejectLength) {
            const pendingOnCopyDoneFn = this.#pendingBufferMeta.onCopyDoneFn;
            this.resetPendingBufferMeta();
            pendingOnCopyDoneFn(StreamEnd.CopyResult.DROPPED, buffer.remaining());
            onCopyDoneFn(StreamEnd.CopyResult.DROPPED);
            return;
          }
          const numElements = Math.min(buffer.remaining(), this.#pendingBufferMeta.buffer.remaining());
          const transferResources = buffer.componentIdx() !== -1
          && this.#pendingBufferMeta.buffer.componentIdx() !== -1;
          this.#pendingBufferMeta.buffer.write(
          buffer.read(numElements, { transferResources }),
          { transferResources },
          );
          this.#pendingBufferMeta.onCopyFn(
          () => this.resetPendingBufferMeta(),
          shouldDropAfterCopy
          ? StreamEnd.CopyResult.DROPPED
          : StreamEnd.CopyResult.COMPLETED,
          );
          transferred = true;
        }
        
        onCopyDoneFn(
        shouldDropAfterCopy
        ? StreamEnd.CopyResult.DROPPED
        : StreamEnd.CopyResult.COMPLETED,
        );
      }
      
      
      setupCopy(args) {
        const {
          memory,
          ptr,
          count,
          eventCode,
          componentIdx,
          skipStateCheck,
        } = args;
        if (eventCode === undefined) { throw new Error("missing/invalid event code"); }
        
        let buffer = args.buffer;
        let bufferID = args.bufferID;
        
        // Only check invariants if we are *not* doing a follow-up/post-blocked read
        if (!skipStateCheck) {
          if (this.isCopying()) {
            throw new WebAssemblyRuntimeError("cannot have concurrent operations active on a future/stream");
          }
          if (this.getCopyState() !== StreamEnd.CopyState.IDLE) {
            throw new Error(`stream copy state is not idle`);
          }
        }
        
        const elemMeta = args.elemMeta ?? this.getElemMeta();
        if (elemMeta.isBorrowed) { throw new Error('borrowed types cannot be sent over streams'); }
        
        // If we already have a managed buffer (likely host case), we can use that, otherwise we must
        // create a buffer (likely in the guest case)
        if (!buffer) {
          const newBufferMeta = BUFFER_MGR.createBuffer({
            componentIdx,
            memory,
            start: ptr,
            count,
            // If creating a buffer for a write operation, the buffer we are encapsulating
            // is a *readable* buffer from the view of the component (as it has written to that buffer data that)
            // should be sent out
            isReadable: this.isWritable(),
            // If creating a buffer for a read operation, the buffer we are encapsulating
            // is a *writable* buffer from the view of the component (as it has prepared space to receive data)
            isWritable: this.isReadable(),
            elemMeta,
          });
          bufferID = newBufferMeta.id;
          buffer = newBufferMeta.buffer;
          buffer.setTarget(`component [${componentIdx}] StreamWritableEnd buffer (id [${bufferID}], count [${count}], eventCode [${eventCode}])`);
        }
        
        const streamEnd = this;
        const processFn = (result, reclaimBufferFn, rejectedLength) => {
          if (reclaimBufferFn) { reclaimBufferFn(); }
          
          // Copy events are materialized lazily. Cancellation may begin
          // after progress queued a COMPLETED event but before the guest
          // consumed it; preserve the count and report the cancellation.
          if (result === StreamEnd.CopyResult.COMPLETED
          && streamEnd.getCopyState() === StreamEnd.CopyState.CANCELLING_COPY
          && !streamEnd.hasHostInject()) {
            result = StreamEnd.CopyResult.CANCELLED;
          }
          
          if (result === StreamEnd.CopyResult.DROPPED) {
            streamEnd.setCopyState(StreamEnd.CopyState.DONE);
          } else {
            streamEnd.setCopyState(StreamEnd.CopyState.IDLE);
          }
          
          if (result < 0 || result >= 16) {
            throw new Error(`unsupported stream copy result [${result}]`);
          }
          if (buffer.processed >= ManagedBuffer.MAX_LENGTH) {
            throw new Error(`processed count [${buf.length}] greater than max length`);
          }
          if (buffer.length > 2**28) { throw new Error('buffer uses reserved space'); }
          
          const packedResult = (Number(buffer.processed) << 4) | result;
          const event = { code: eventCode, payload0: streamEnd.waitableIdx(), payload1: packedResult };
          if (rejectedLength !== undefined) {
            event.rejectedLength = rejectedLength;
          }
          
          return event;
        };
        
        const onCopyFn = (reclaimBufferFn, result = StreamEnd.CopyResult.COMPLETED) => {
          streamEnd.setPendingEvent(() => {
            return processFn(result, reclaimBufferFn);
          });
        };
        
        const onCopyDoneFn = (result, rejectedLength) => {
          streamEnd.setPendingEvent(() => {
            return processFn(result, undefined, rejectedLength);
          });
        };
        
        return { bufferID, buffer, onCopyFn, onCopyDoneFn };
      }
      
      
      copy(args) {
        const {
          isAsync,
          memory,
          componentIdx,
          ptr,
          count,
          eventCode,
          initial,
          skipStateCheck,
          stringEncoding,
          reallocFn,
          rejectLength,
          elemMeta,
          dropAfterCopy,
          deferSyncFinish,
        } = args;
        if (eventCode === undefined) { throw new TypeError('missing/invalid event code'); }
        
        // The operation's metadata supplies the current component's
        // lift/lower functions, while the stream's metadata supplies
        // the canonical payload identity shared across components.
        const copyElemMeta = elemMeta
        ? { ...elemMeta, payloadTypeName: this.#elemMeta.payloadTypeName }
        : this.#elemMeta;
        if (copyElemMeta.stringEncoding === undefined && stringEncoding) {
          copyElemMeta.stringEncoding = stringEncoding;
        }
        if (copyElemMeta.stringEncoding && stringEncoding && copyElemMeta.stringEncoding !== stringEncoding) {
          throw new Error(`inconsistent string encoding (previously [${copyElemMeta.stringEncoding}], now [${stringEncoding}])`);
        }
        
        if (args.getReallocFn && copyElemMeta.getReallocFn === undefined) {
          copyElemMeta.getReallocFn = args.getReallocFn;
        }
        
        if (this.hasPendingEvent()) {
          const event = this.getPendingEvent();
          if (event.code !== eventCode || event.payload0 !== this.waitableIdx()) {
            throw new Error("invalid pending event during stream operation");
          }
          if (this.isWritable() && this.isPeerDropped()) {
            this.setCopyState(StreamEnd.CopyState.DONE);
            return (event.payload1 & ~0xf) | StreamEnd.CopyResult.DROPPED;
          }
          return event.payload1;
        }
        
        if (this.isDropped() || this.isPeerDropped()) {
          if (this.#pendingBufferMeta?.onCopyDoneFn) {
            const f = this.#pendingBufferMeta.onCopyDoneFn;
            this.#pendingBufferMeta.onCopyDoneFn = null;
            f(StreamEnd.CopyResult.DROPPED);
          }
          this.setCopyState(StreamEnd.CopyState.DONE);
          return StreamEnd.CopyResult.DROPPED;
        }
        
        const { buffer, onCopyFn, onCopyDoneFn } = this.setupCopy({
          memory,
          eventCode,
          componentIdx,
          ptr,
          count,
          buffer: args.buffer,
          bufferID: args.bufferID,
          initial,
          skipStateCheck,
          elemMeta: copyElemMeta,
        });
        
        // If the stream is readable and was lowered from the host, the
        // writer is host-side. Register the read first; host injection
        // will no-op if the read already produced a pending event.
        const injectHostWrite = this.isReadable() && !!this.#hostInjectFn;
        
        // Perform the read/write
        this._write({
          buffer,
          onCopyFn,
          onCopyDoneFn,
          componentIdx,
          rejectLength,
          dropAfterCopy,
        });
        
        let injectedWritePromise;
        if (injectHostWrite) {
          injectedWritePromise = this.#hostInjectFn({ count });
        }
        
        const finishCopy = () => {
          const event = this.getPendingEvent();
          if (!event) { throw new Error("unexpectedly missing pending event"); }
          if (event.code === undefined || event.payload0 === undefined || event.payload1 === undefined) {
            throw new Error("unexpectedly malformed event");
          }
          
          const { code, payload0: index, payload1: payload } = event;
          
          const waitableIdx = this.getWaitable().idx();
          if (code !== eventCode  || index !== waitableIdx || payload === ASYNC_BLOCKED_CODE) {
            const errMsg = "invalid event code/event during stream operation";
            _debugLog(errMsg, {
              event,
              payload,
              payloadIsBlockedConst: payload === ASYNC_BLOCKED_CODE,
              code,
              eventCode,
              codeDoesNotMatchEventCode: code !== eventCode,
              index,
              internalEndIdx: waitableIdx,
              indexDoesNotMatch: index !== waitableIdx,
            });
            throw new Error(errMsg);
          }
          
          if (event.rejectedLength !== undefined) {
            this.#rejectedLength = event.rejectedLength;
          }
          if (this.isWritable() && this.isPeerDropped()) {
            this.setCopyState(StreamEnd.CopyState.DONE);
            return (payload & ~0xf) | StreamEnd.CopyResult.DROPPED;
          }
          return payload;
        };
        
        if (!this.hasPendingEvent()) {
          if (isAsync) {
            this.setCopyState(StreamEnd.CopyState.ASYNC_COPYING);
            _debugLog('[StreamEnd#copy()] blocked', { componentIdx, eventCode, self: this });
            if (injectedWritePromise) {
              // Do not await here: the injected write may depend on sibling
              // guest work running, so the canonical read must return BLOCKED.
              injectedWritePromise.then(
              cleanupFn => cleanupFn(),
              err => this.setPendingEvent(() => { throw err; }),
              );
            }
            return ASYNC_BLOCKED_CODE;
          } else {
            this.setCopyState(StreamEnd.CopyState.SYNC_COPYING);
            
            const taskMeta = getCurrentTask(componentIdx);
            if (!taskMeta) { throw new Error(`missing task meta for component idx [${componentIdx}]`); }
            
            const task = taskMeta.task;
            if (!task) { throw new Error('missing task task from task meta'); }
            
            const streamEnd = this;
            return task.suspendUntil({
              readyFn: () => streamEnd.hasPendingEvent(),
            }).then(async () => {
              if (deferSyncFinish) { await Promise.resolve(); }
              if (!injectedWritePromise) { return finishCopy(); }
              return injectedWritePromise.then(cleanupFn => {
                cleanupFn();
                return finishCopy();
              });
            });
          }
        }
        
        if (!injectedWritePromise) { return finishCopy(); }
        if (isAsync) {
          injectedWritePromise.then(
          cleanupFn => cleanupFn(),
          err => this.setPendingEvent(() => { throw err; }),
          );
          return finishCopy();
        }
        return injectedWritePromise.then(cleanupFn => {
          cleanupFn();
          return finishCopy();
        });
      }
      
      
      setPendingBufferMeta(args) {
        const { componentIdx, buffer, onCopyFn, onCopyDoneFn, rejectLength, dropAfterCopy } = args;
        this.#pendingBufferMeta.componentIdx = componentIdx;
        this.#pendingBufferMeta.buffer = buffer;
        this.#pendingBufferMeta.onCopyFn = onCopyFn;
        this.#pendingBufferMeta.onCopyDoneFn = onCopyDoneFn;
        this.#pendingBufferMeta.rejectLength = rejectLength;
        this.#pendingBufferMeta.dropAfterCopy = dropAfterCopy;
      }
      
      resetPendingBufferMeta() {
        this.setPendingBufferMeta({ componentIdx: null, buffer: null, onCopyFn: null, onCopyDoneFn: null, rejectLength: undefined, dropAfterCopy: false });
      }
      
      getPendingBufferMeta() { return this.#pendingBufferMeta; }
      hasPendingBuffer() { return !!this.#pendingBufferMeta?.buffer; }
      
      resetAndNotifyPending(result) {
        const f = this.#pendingBufferMeta.onCopyDoneFn;
        this.resetPendingBufferMeta();
        if (f) { f(result); }
      }
      
      cancel() {
        _debugLog('[StreamEnd#cancel()]');
        const completeCancel = () => {
          if (this.isDropped()) { return; }
          // Host injection may complete the copy before this deferred
          // cancellation runs. Preserve that completion event instead of
          // cancelling the next operation or starting a duplicate write.
          if (this.hasPendingEvent()) { return; }
          if (this.#hostCancelFn?.()) { return; }
          this.resetAndNotifyPending(StreamEnd.CopyResult.CANCELLED);
        };
        if (this.#hostInjectFn) {
          // The deferral is runtime work the guest is waiting on: a task
          // suspended in a synchronous cancel resumes only when it runs.
          // Count it like a host operation so a deadlock check scheduled
          // before this timer does not report the wait as a deadlock.
          _trackHostOperation(() => new Promise((resolve) => {
            setTimeout(() => {
              try { completeCancel(); } finally { resolve(); }
            }, 0);
          }));
        } else {
          completeCancel();
        }
      }
      
      drop(opts = {}) {
        _debugLog('[StreamEnd#drop()]');
        if (this.isDropped()) { return; }
        const hostDropFn = this.#hostDropFn;
        this.#hostDropFn = null;
        super.drop(opts);
        // A source drop hook can re-enter the component, so both ends must
        // observe the drop before the hook (which is deferred) wakes a waiting writer.
        if (hostDropFn) { hostDropFn(); }
        if (this.#pendingBufferMeta) {
          this.resetAndNotifyPending(StreamEnd.CopyResult.DROPPED);
        }
      }
    }
    
    class InternalStream {
      #pendingBufferMeta = {}; // shared between read/write ends
      #elemMeta;
      
      #globalStreamMapRep;
      
      #readEnd;
      #writeEnd;
      
      constructor(args) {
        _debugLog('[InternalStream#constructor()] args', args);
        if (!args.elemMeta) { throw new Error('missing/invalid stream element metadata'); }
        if (args.tableIdx === undefined) { throw new Error('missing/invalid stream table idx'); }
        if (!args.readWaitable) { throw new Error('missing/invalid read waitable'); }
        if (!args.writeWaitable) { throw new Error('missing/invalid write waitable'); }
        const { tableIdx, elemMeta, readWaitable, writeWaitable, } = args;
        
        this.#elemMeta = elemMeta;
        
        this.#readEnd = new StreamReadableEnd({
          tableIdx,
          elemMeta: this.#elemMeta,
          pendingBufferMeta: this.#pendingBufferMeta,
          target: "stream read end (@ init)",
          waitable: readWaitable,
          // Only in-component read-ends need the host inject fn if provided,
          // as that function will *inject* a write when a read is performed
          // from inside the guest.
          hostInjectFn: args.hostInjectFn,
          isPeerDroppedFn: () => this.#writeEnd?.isDropped() ?? false,
          notifyPeerDroppedFn: () => this.#writeEnd?.notifyDropped(),
        });
        
        this.#writeEnd = new StreamWritableEnd({
          tableIdx,
          elemMeta: this.#elemMeta,
          pendingBufferMeta: this.#pendingBufferMeta,
          target: "stream write end (@ init)",
          waitable: writeWaitable,
          hostOwned: true,
          isPeerDroppedFn: () => this.#readEnd.isDropped(),
          notifyPeerDroppedFn: () => this.#readEnd.notifyDropped(),
        });
      }
      
      elemMeta() { return this.#elemMeta; }
      
      globalStreamMapRep() { return this.#globalStreamMapRep; }
      setGlobalStreamMapRep(rep) {
        this.#globalStreamMapRep = rep;
        this.#readEnd.setGlobalStreamMapRep(rep);
        this.#writeEnd.setGlobalStreamMapRep(rep);
      }
      
      readEnd() { return this.#readEnd; }
      writeEnd() { return this.#writeEnd; }
    }
    
    function createStream(cstate, args) {
      _debugLog('[createStream()] args', args);
      const { tableIdx, elemMeta, hostInjectFn } = args;
      if (tableIdx === undefined) { throw new Error("missing table idx while adding stream"); }
      if (elemMeta === undefined) { throw new Error("missing element metadata while adding stream"); }
      
      const { table: localStreamTable, componentIdx } = STREAM_TABLES[tableIdx];
      if (!localStreamTable) {
        throw new Error(`missing global stream table lookup for table [${tableIdx}] while creating stream`);
      }
      if (componentIdx !== cstate.componentIdx()) {
        throw new Error('component idx mismatch while creating stream');
      }
      
      const readWaitable = cstate.createWaitable();
      const writeWaitable = cstate.createWaitable();
      
      const stream = new InternalStream({
        tableIdx,
        elemMeta,
        readWaitable,
        writeWaitable,
        hostInjectFn,
      });
      stream.setGlobalStreamMapRep(STREAMS.insert(stream));
      
      const readEnd = stream.readEnd();
      readEnd.setWaitableIdx(cstate.handles.insert(readEnd));
      readEnd.setHandle(localStreamTable.insert(readEnd));
      if (readEnd.streamTableIdx() !== tableIdx) { throw new Error("unexpectedly mismatched stream table"); }
      
      const readEndWaitableIdx = readEnd.waitableIdx();
      const readEndHandle = readEnd.handle();
      readWaitable.setTarget(`waitable for read end (waitable [${readEndWaitableIdx}])`);
      readEnd.setTarget(`stream read end (waitable [${readEndWaitableIdx}])`);
      
      const writeEnd = stream.writeEnd();
      writeEnd.setWaitableIdx(cstate.handles.insert(writeEnd));
      writeEnd.setHandle(localStreamTable.insert(writeEnd));
      if (writeEnd.streamTableIdx() !== tableIdx) { throw new Error("unexpectedly mismatched stream table"); }
      
      const writeEndWaitableIdx = writeEnd.waitableIdx();
      const writeEndHandle = writeEnd.handle();
      writeWaitable.setTarget(`waitable for stream write end (waitable [${writeEndWaitableIdx}])`);
      writeEnd.setTarget(`stream write end (waitable [${writeEndWaitableIdx}])`);
      
      return {
        writeEnd,
        writeEndWaitableIdx,
        writeEndHandle,
        readEndWaitableIdx,
        readEndHandle,
        readEnd,
      };
    }
    
    const symbolIterator = Symbol.iterator;
    
    if (!ReadableStream) {
      throw new Error('builtin stream class [ReadableStream] is not available');
    }
    const _PlatformReadableStream= ReadableStream;
    
    
    function _isStreamLowerableObject(obj) {
      if (typeof obj !== 'object') { return false; }
      return obj instanceof Stream
      || symbolAsyncIterator in obj
      || symbolIterator in obj
      || obj instanceof _PlatformReadableStream;
    }
    
    class PendingValueQueue {
      #readFn;
      #elemMeta;
      #done = false;
      #sourceReadPromise = null;
      #chunks = [];
      #offset = 0;
      #length = 0;
      
      constructor(readFn, elemMeta) {
        this.#readFn = readFn;
        this.#elemMeta = elemMeta;
      }
      
      get length() { return this.#length; }
      get done() { return this.#done; }
      get sourceIsSync() { return !!this.#readFn.sourceIsSync; }
      
      push(source) {
        if (source.length === 0) { return 0; }
        this.#chunks.push(source);
        this.#length += source.length;
        return source.length;
      }
      
      appendReadValue(value) {
        if (value === undefined) { return 0; }
        if (this.#elemMeta.isNumeric) {
          if (value instanceof ArrayBuffer) {
            value = new Uint8Array(value);
          }
          if (Array.isArray(value) || (ArrayBuffer.isView(value) && typeof value.length === 'number')) {
            return this.push(value);
          }
        }
        return this.push([value]);
      }
      
      async readSource() {
        if (!this.#sourceReadPromise) {
          this.#sourceReadPromise = (async () => {
            const res = await _trackHostOperation(() => this.#readFn());
            const appended = this.appendReadValue(res.value);
            this.#done = res.done;
            return appended;
          })().finally(() => {
            this.#sourceReadPromise = null;
          });
        }
        return this.#sourceReadPromise;
      }
      
      prepend(source) {
        if (source.length === 0) { return; }
        if (this.#offset !== 0 && this.#chunks.length > 0) {
          this.#chunks[0] = this.#chunks[0].slice(this.#offset);
          this.#offset = 0;
        }
        this.#chunks.unshift(source);
        this.#length += source.length;
      }
      
      drainInto(target, maxCount) {
        let transferred = 0;
        let remaining = Math.min(maxCount, this.#length);
        while (remaining > 0) {
          const chunk = this.#chunks[0];
          const transfer = Math.min(remaining, chunk.length - this.#offset);
          for (let i = 0; i < transfer; i++) {
            target.push(chunk[this.#offset + i]);
          }
          this.#offset += transfer;
          this.#length -= transfer;
          transferred += transfer;
          remaining -= transfer;
          if (this.#offset === chunk.length) {
            this.#chunks.shift();
            this.#offset = 0;
          }
        }
        return transferred;
      }
    }
    
    function _genStreamHostInjectFn(genArgs) {
      const { readFn, hostWriteEnd, readEnd } = genArgs;
      if (!readEnd) { throw new TypeError('missing read end'); }
      const doNothingFn = () => {};
      const resetWriteEndToIdleFn = () => {
        // After the write is finished, we consume the event that was generated
        // by the just-in-time write (and the subsequent read), if one was generated
        if (hostWriteEnd.hasPendingEvent()) { hostWriteEnd.getPendingEvent(); }
      };
      
      const elemMeta = hostWriteEnd.getElemMeta();
      
      const pendingValues = new PendingValueQueue(readFn, elemMeta);
      hostWriteEnd.setSourceRebufferFn?.((items) => pendingValues.prepend(items));
      
      return async function generatedStreamHostInject(args) {
        let { count } = args;
        if (count < 0) { throw new Error('invalid count'); }
        if (readEnd.hasPendingEvent()) { return resetWriteEndToIdleFn; }
        
        if (hostWriteEnd.isDoneState()) {
          return doNothingFn;
        }
        
        const values = [];
        const hasPendingReadBuffer = () => !!readEnd.getPendingBufferMeta?.().buffer;
        
        const drainPendingValues = () => {
          count -= pendingValues.drainInto(values, count);
        };
        
        const writeValues = async (writeValues, dropAfterCopy = false) => {
          // The previous injected write's completion event is consumed lazily,
          // and consuming it is what returns the write end to idle. A guest
          // that issues reads back to back within one slice can start the next
          // injected write before that happens, which would fail as a
          // concurrent operation and leave the read with no completion.
          resetWriteEndToIdleFn();
          const writePromise = hostWriteEnd.writeMany(writeValues, { dropAfterCopy });
          if (hostWriteEnd.hasPendingEvent()) {
            void writePromise.catch(() => {});
          } else {
            await writePromise;
          }
          resetWriteEndToIdleFn();
        };
        
        const bail = () => {
          pendingValues.prepend(values);
          return doNothingFn;
        };
        
        readEnd.setHostCancelFn?.(() => {
          const buffer = readEnd.getPendingBufferMeta?.().buffer;
          if (!buffer || pendingValues.length === 0) { return false; }
          const cancelValues = [];
          pendingValues.drainInto(cancelValues, buffer.remaining());
          if (cancelValues.length === 0) { return false; }
          resetWriteEndToIdleFn();
          const writePromise = hostWriteEnd.writeMany(cancelValues);
          if (!hostWriteEnd.hasPendingEvent()) {
            pendingValues.prepend(cancelValues);
            return false;
          }
          void writePromise.catch(() => {});
          resetWriteEndToIdleFn();
          return true;
        });
        
        if (!hasPendingReadBuffer()) { return doNothingFn; }
        if (count === 0) {
          if (pendingValues.length === 0 && !pendingValues.done) {
            await pendingValues.readSource();
            if (readEnd.hasPendingEvent() || !hasPendingReadBuffer()) { return doNothingFn; }
          }
          if (pendingValues.length > 0) {
            // Readiness signal for a zero-length read: complete it with zero
            // items rather than draining/buffering one (which the wasmtime
            // host contract warns can be lost, and which stores a pending
            // write that corrupts the next read's rendezvous).
            readEnd.resetAndNotifyPending(readEnd.constructor.CopyResult.COMPLETED);
          } else if (pendingValues.done) {
            hostWriteEnd.getPendingEvent();
            hostWriteEnd.drop();
          }
          return doNothingFn;
        }
        drainPendingValues();
        
        while (count > 0 && !pendingValues.done) {
          const appended = await pendingValues.readSource();
          if (readEnd.hasPendingEvent()) { return bail(); }
          if (!hasPendingReadBuffer()) { return bail(); }
          drainPendingValues();
          // Deliver data as soon as any is available rather than
          // waiting on the source for a full count -- except for
          // synchronous sources, which can be drained eagerly
          // without waiting
          if (values.length > 0 && !pendingValues.sourceIsSync) { break; }
          if (appended === 0 && !pendingValues.done) { count -= 1; }
          if (pendingValues.done) { break; }
        }
        
        // Iterator provided `done: true` with no final value
        if (pendingValues.done && values.length === 0 && pendingValues.length > 0 && hasPendingReadBuffer()) {
          drainPendingValues();
        }
        if (pendingValues.done && values.length === 0) {
          hostWriteEnd.getPendingEvent();
          hostWriteEnd.drop();
          return doNothingFn;
        }
        
        if (!hasPendingReadBuffer()) { return bail(); }
        await writeValues(values, pendingValues.done);
        
        return doNothingFn;
      };
    }
    
    function _genReadFnFromLowerableStream(stream) {
      if (!_isStreamLowerableObject(stream)) {
        throw new Error("cannot generate read fn: object is not a stream lowerable object");
      }
      
      let readFn;
      if (symbolAsyncIterator in stream) {
        let asyncIterator = stream[symbolAsyncIterator]();
        readFn = () => asyncIterator.next();
        readFn.drop = (reason) => asyncIterator.return
        ? _disposeHostValue(asyncIterator, () => asyncIterator.return(reason))
        : _disposeHostValue(stream);
      } else if (symbolIterator in stream) {
        let iterator = stream[symbolIterator]();
        readFn = async () => iterator.next();
        readFn.drop = (reason) => iterator.return
        ? _disposeHostValue(iterator, () => iterator.return(reason))
        : _disposeHostValue(stream);
        // Synchronous sources can be drained eagerly (up to a
        // requested count) without risking an indefinite wait
        readFn.sourceIsSync = true;
      } else if (stream instanceof _PlatformReadableStream) {
        // At this point we're dealing with a readable stream that *somehow *does not*
        // implement the async iterator protocol.
        const lockedReader = stream.getReader();
        readFn = () => lockedReader.read();
        readFn.drop = (reason) => _disposeHostValue(
        lockedReader,
        () => lockedReader.cancel(reason).finally(() => lockedReader.releaseLock()),
        );
      } else {
        throw new Error("invalid stream object, cannot generate read fn");
      }
      
      return readFn;
    }
    
    function _lowerFlatStream(meta) {
      const {
        componentIdx,
        streamTableIdx,
        elemMeta,
      } = meta;
      
      return function _lowerFlatStreamInner(ctx) {
        _debugLog('[_lowerFlatStream()] args', { ctx });
        
        const stream = ctx.vals[0];
        if (!stream) { throw new Error("missing external stream value"); }
        
        let globalRep;
        let waitableIdx;
        if (stream instanceof Stream) {
          globalRep = stream[symbolRscRep];
          const internalStream = STREAMS.get(globalRep);
          if (!internalStream || !(internalStream instanceof InternalStream)) {
            throw new Error(`failed to find internal stream with rep [${globalRep}]`);
          }
          waitableIdx = internalStream.readEnd().waitableIdx();
        } else if (_isStreamLowerableObject(stream)) {
          globalRep = stream[symbolRscRep];
          
          if (globalRep) {
            const hostStream = STREAMS.get(globalRep);
            if (!hostStream) {
              throw new Error(`missing host stream with global rep [${globalRep}]`);
            }
            waitableIdx = hostStream.getStreamEndWaitableIdx();
          } else {
            const cstate = getOrCreateAsyncState(componentIdx);
            if (!cstate) {
              throw new Error(`missing async state for component [${componentIdx}]`);
            }
            
            const { writeEnd, readEnd } = createStream(cstate, {
              tableIdx: streamTableIdx,
              elemMeta,
            });
            
            const readFn = _genReadFnFromLowerableStream(stream);
            const hostInjectFn = _genStreamHostInjectFn({
              readFn,
              hostWriteEnd: writeEnd,
              readEnd,
            });
            readEnd.setHostInjectFn(hostInjectFn);
            readEnd.setHostDropFn(readFn.drop);
            
            waitableIdx = readEnd.waitableIdx();
          }
        } else {
          throw new Error('object does not conform to supported stream interfaces');
        }
        
        // Write the idx of the waitable to memory (a waiting async task or caller)
        if (ctx.storagePtr) {
          ctx.vals[0] = waitableIdx;
          _lowerFlatU32(ctx);
        }
        
        return waitableIdx;
      }
    }
    
    function deleteStreamEnd(args) {
      _debugLog('[deleteStreamEnd()] args', args);
      const { tableIdx, streamEndWaitableIdx } = args;
      if (tableIdx === undefined) { throw new Error("missing table idx while removing stream end"); }
      if (streamEndWaitableIdx === undefined) { throw new Error("missing stream idx while removing stream end"); }
      
      const { table, componentIdx } = STREAM_TABLES[tableIdx];
      const cstate = getOrCreateAsyncState(componentIdx);
      
      const streamEnd = cstate.handles.get(streamEndWaitableIdx);
      if (!streamEnd) {
        throw new Error(`missing stream end [${streamEndWaitableIdx}] in component handles while deleting stream`);
      }
      if (streamEnd.streamTableIdx() !== tableIdx) {
        throw new Error(`stream end table idx [${streamEnd.streamTableIdx()}] does not match [${tableIdx}]`);
      }
      
      let removed = cstate.handles.remove(streamEnd.waitableIdx());
      if (!removed) {
        throw new Error(`failed to remove stream end [${streamEndWaitableIdx}] waitable obj in component [${componentIdx}]`);
      }
      
      removed = table.remove(streamEnd.handle());
      if (!removed) {
        throw new Error(`failed to remove stream end with handle [${streamEnd.handle()}] from stream table [${tableIdx}] in component [${componentIdx}]`);
      }
      
      return streamEnd;
    }
    
    
    class HostStream {
      #componentIdx;
      #streamEndWaitableIdx;
      #streamTableIdx;
      
      #payloadLiftFn;
      #payloadLowerFn;
      
      #userStream;
      
      #rep = null;
      
      constructor(args) {
        _debugLog('[HostStream#constructor()] args', args);
        if (args.componentIdx === undefined) { throw new TypeError("missing component idx"); }
        this.#componentIdx = args.componentIdx;
        
        if (!args.payloadLiftFn) { throw new TypeError("missing payload lift fn"); }
        this.#payloadLiftFn = args.payloadLiftFn;
        
        if (!args.payloadLowerFn) { throw new TypeError("missing payload lower fn"); }
        this.#payloadLowerFn = args.payloadLowerFn;
        
        if (args.streamEndWaitableIdx === undefined) { throw new Error("missing stream idx"); }
        if (args.streamTableIdx === undefined) { throw new Error("missing stream table idx"); }
        this.#streamEndWaitableIdx = args.streamEndWaitableIdx;
        this.#streamTableIdx = args.streamTableIdx;
      }
      
      setRep(rep) { this.#rep = rep; }
      getStreamEndWaitableIdx() { return this.#streamEndWaitableIdx; }
      
      createUserStream() {
        if (this.#userStream) { return this.#userStream; }
        if (this.#rep === null) { throw new Error("unexpectedly missing rep for host stream"); }
        
        const cstate = getOrCreateAsyncState(this.#componentIdx);
        if (!cstate) { throw new Error(`missing async state for component [${this.#componentIdx}]`); }
        
        const streamEnd = getStreamEnd({
          tableIdx: this.#streamTableIdx,
          streamEndWaitableIdx: this.#streamEndWaitableIdx
        });
        if (!streamEnd) {
          throw new Error(`missing stream [${this.#streamEndWaitableIdx}] (table [${this.#streamTableIdx}], component [${this.#componentIdx}]`);
        }
        if (streamEnd.isDoneState()) {
          throw new WebAssemblyRuntimeError('cannot lift stream after being notified that the writable end dropped');
        }
        if (streamEnd.isInSet()) { throw new WebAssemblyRuntimeError("cannot lift stream while it's in a waitable set"); }
        
        return new Stream({
          isReadable: streamEnd.isReadable(),
          isWritable: streamEnd.isWritable(),
          globalRep: this.#rep,
          readFn: async (opts) => {
            return await streamEnd.read(opts);
          },
          writeFn: async (v) => {
            await streamEnd.write(v);
          },
          // The host may dispose while an already-completed read is
          // between event publication and its polling continuation.
          // Preserve that event for the in-flight host promise.
          dropFn: () => streamEnd.drop({ allowPendingEvent: true }),
        });
      }
    }
    
    function streamNew(ctx) {
      _debugLog('[streamNew()] args', { ctx });
      const {
        streamTableIdx,
        callerComponentIdx,
        elemMeta,
      } = ctx;
      if (callerComponentIdx === undefined) { throw new Error("missing caller component idx during stream.new"); }
      
      const taskMeta = getCurrentTask(callerComponentIdx);
      if (!taskMeta) { throw new Error('missing async task metadata during stream.new'); }
      
      const task = taskMeta.task
      if (!task) { throw new Error('invalid/missing async task during stream.new'); }
      
      if (task.componentIdx() !== callerComponentIdx) {
        throw new Error(`task component idx [${task.componentIdx()}] does not match stream new intrinsic component idx [${callerComponentIdx}]`);
      }
      
      const cstate = getOrCreateAsyncState(callerComponentIdx);
      if (!cstate.mayLeave) {
        throw new Error('component instance is not marked as may leave during stream.new');
      }
      
      const { writeEndWaitableIdx, readEndWaitableIdx, writeEndHandle, readEndHandle } = createStream(cstate, {
        tableIdx: streamTableIdx,
        elemMeta,
      });
      
      _debugLog('[streamNew()] created stream ends', {
        writeEnd: {
          waitableIdx: writeEndWaitableIdx,
          handle: writeEndHandle,
        },
        readEnd: {
          waitableIdx: readEndWaitableIdx,
          handle: readEndHandle,
        },
        streamTableIdx,
        callerComponentIdx,
      });
      
      return (BigInt(writeEndWaitableIdx) << 32n) | BigInt(readEndWaitableIdx);
    }
    
    function streamNewFromLift(ctx) {
      _debugLog('[streamNewFromLift()] args', { ctx });
      const {
        componentIdx,
        streamEndWaitableIdx,
        streamTableIdx,
        payloadLiftFn,
        payloadTypeSize32,
        payloadLowerFn,
      } = ctx;
      
      const stream = new HostStream({
        componentIdx,
        streamEndWaitableIdx,
        streamTableIdx,
        payloadLiftFn: payloadLiftFn,
        payloadLowerFn: payloadLowerFn,
      });
      
      const rep = STREAMS.insert(stream);
      stream.setRep(rep);
      
      return stream.createUserStream();
    }
    
    function streamRead(
    ctx,
    streamEndWaitableIdx,
    ptr,
    count,
    ) {
      _debugLog('[streamRead()] args', { ctx, streamEndWaitableIdx, ptr, count });
      const {
        componentIdx,
        memoryIdx,
        getMemoryFn,
        reallocIdx,
        getReallocFn,
        stringEncoding,
        isAsync,
        streamTableIdx,
        elemMeta,
        syncFastOnly,
        deferSyncFinish,
      } = ctx;
      
      if (componentIdx === undefined) { throw new TypeError("missing/invalid component idx"); }
      if (streamTableIdx === undefined) { throw new TypeError("missing/invalid stream table idx"); }
      if (streamEndWaitableIdx === undefined) { throw new TypeError("missing/invalid stream end idx"); }
      
      // pointers at or above 2GiB come in as negative values
      ptr >>>= 0;
      
      // count may come in as u32::MAX which is mangled by JS into a negative value
      count = Math.min(count >>> 0, ManagedBuffer.MAX_LENGTH);
      
      const cstate = getOrCreateAsyncState(componentIdx);
      if (!cstate.mayLeave) { throw new Error('component instance is not marked as may leave'); }
      
      if (!CURRENT_TASK_MAY_BLOCK && !isAsync) {
        throw new WebAssemblyRuntimeError('only async tasks or otherwise blocking-allowed tasks my stream.streamRead');
      }
      
      const streamEnd = getStreamEnd({ tableIdx: streamTableIdx, streamEndWaitableIdx });
      if (!streamEnd) {
        throw new WebAssemblyRuntimeError(`missing stream end [${streamEndWaitableIdx}] (table [${streamTableIdx}], component [${componentIdx}])`);
      }
      if (!(streamEnd instanceof StreamReadableEnd)) {
        throw new WebAssemblyRuntimeError('invalid stream type, expected StreamReadableEnd');
      }
      if (streamEnd.streamTableIdx() !== streamTableIdx) {
        throw new Error(`stream end table idx [${streamEnd.streamTableIdx()}] != operation table idx [${streamTableIdx}]`);
      }
      if (streamEnd.isDoneState()) {
        const message = streamEnd.isWritable()
        ? 'cannot write to stream after being notified that the readable end dropped'
        : 'cannot read from stream after being notified that the writable end dropped';
        throw new WebAssemblyRuntimeError(message);
      }
      
      // A synchronous canonical operation is exposed through a
      // plain Wasm fast path so an already-queued event can be
      // consumed without entering JSPI. If it would block, the
      // generated conditional trampoline retries on its
      // suspending slow path.
      if (syncFastOnly
      && !streamEnd.hasPendingEvent()
      && !streamEnd.isPeerDropped()
      && !streamEnd.hasPendingBuffer()) {
        // -2 tells the conditional trampoline to take its suspending
        // slow path (a synchronous copy must block, never report BLOCKED).
        return 0xFFFFFFFE;
      }
      
      return streamEnd.copy({
        isAsync,
        memory: getMemoryFn?.(),
        ptr,
        count,
        eventCode: ASYNC_EVENT_CODE.STREAM_READ,
        componentIdx,
        stringEncoding,
        realloc: getReallocFn?.(),
        getReallocFn,
        elemMeta,
        deferSyncFinish,
      });
    }
    
    function streamWrite(
    ctx,
    streamEndWaitableIdx,
    ptr,
    count,
    ) {
      _debugLog('[streamWrite()] args', { ctx, streamEndWaitableIdx, ptr, count });
      const {
        componentIdx,
        memoryIdx,
        getMemoryFn,
        reallocIdx,
        getReallocFn,
        stringEncoding,
        isAsync,
        streamTableIdx,
        elemMeta,
        syncFastOnly,
        deferSyncFinish,
      } = ctx;
      
      if (componentIdx === undefined) { throw new TypeError("missing/invalid component idx"); }
      if (streamTableIdx === undefined) { throw new TypeError("missing/invalid stream table idx"); }
      if (streamEndWaitableIdx === undefined) { throw new TypeError("missing/invalid stream end idx"); }
      
      // pointers at or above 2GiB come in as negative values
      ptr >>>= 0;
      
      // count may come in as u32::MAX which is mangled by JS into a negative value
      count = Math.min(count >>> 0, ManagedBuffer.MAX_LENGTH);
      
      const cstate = getOrCreateAsyncState(componentIdx);
      if (!cstate.mayLeave) { throw new Error('component instance is not marked as may leave'); }
      
      if (!CURRENT_TASK_MAY_BLOCK && !isAsync) {
        throw new WebAssemblyRuntimeError('only async tasks or otherwise blocking-allowed tasks my stream.streamWrite');
      }
      
      const streamEnd = getStreamEnd({ tableIdx: streamTableIdx, streamEndWaitableIdx });
      if (!streamEnd) {
        throw new WebAssemblyRuntimeError(`missing stream end [${streamEndWaitableIdx}] (table [${streamTableIdx}], component [${componentIdx}])`);
      }
      if (!(streamEnd instanceof StreamWritableEnd)) {
        throw new WebAssemblyRuntimeError('invalid stream type, expected StreamWritableEnd');
      }
      if (streamEnd.streamTableIdx() !== streamTableIdx) {
        throw new Error(`stream end table idx [${streamEnd.streamTableIdx()}] != operation table idx [${streamTableIdx}]`);
      }
      if (streamEnd.isDoneState()) {
        const message = streamEnd.isWritable()
        ? 'cannot write to stream after being notified that the readable end dropped'
        : 'cannot read from stream after being notified that the writable end dropped';
        throw new WebAssemblyRuntimeError(message);
      }
      
      // A synchronous canonical operation is exposed through a
      // plain Wasm fast path so an already-queued event can be
      // consumed without entering JSPI. If it would block, the
      // generated conditional trampoline retries on its
      // suspending slow path.
      if (syncFastOnly
      && !streamEnd.hasPendingEvent()
      && !streamEnd.isPeerDropped()
      && !streamEnd.hasPendingBuffer()) {
        // -2 tells the conditional trampoline to take its suspending
        // slow path (a synchronous copy must block, never report BLOCKED).
        return 0xFFFFFFFE;
      }
      
      return streamEnd.copy({
        isAsync,
        memory: getMemoryFn?.(),
        ptr,
        count,
        eventCode: ASYNC_EVENT_CODE.STREAM_WRITE,
        componentIdx,
        stringEncoding,
        realloc: getReallocFn?.(),
        getReallocFn,
        elemMeta,
        deferSyncFinish,
      });
    }
    
    function streamCancelRead(ctx, streamEndWaitableIdx) {
      _debugLog('[streamCancelRead()] args', { ctx, streamEndWaitableIdx });
      const { streamTableIdx, isAsync, componentIdx } = ctx;
      
      const cstate = getOrCreateAsyncState(componentIdx);
      if (!cstate.mayLeave) { throw new Error('component instance is not marked as may leave'); }
      
      const streamEnd = getStreamEnd({ streamEndWaitableIdx, tableIdx: streamTableIdx });
      if (!streamEnd) { throw new WebAssemblyRuntimeError('missing stream end with idx [' + streamEndWaitableIdx + ']'); }
      if (!(streamEnd instanceof StreamReadableEnd)) { throw new Error('invalid stream end, expected value of type [StreamReadableEnd]'); }
      
      if (!streamEnd.isCopying()) { throw new Error('stream end is not copying, cannot cancel'); }
      
      streamEnd.setCopyState(StreamReadableEnd.CopyState.CANCELLING_COPY);
      
      const finishCancel = () => {
        const event = streamEnd.getPendingEvent();
        const { code, payload0: index, payload1: payload } = event;
        if (streamEnd.isCopying()) {
          throw new Error(`stream end (idx [${streamEndWaitableIdx}]) is still in copying state`);
        }
        if (code !== ASYNC_EVENT_CODE.STREAM_READ) {
          throw new Error(`unexpected event code [${code}], expected [ASYNC_EVENT_CODE.STREAM_READ]`);
        }
        if (index !== streamEnd.waitableIdx()) { throw new Error('event index does not match stream end'); }
        
        _debugLog('[streamCancelRead()] successful cancel', { ctx, streamEndWaitableIdx, streamEnd, event });
        return payload;
      };
      
      if (!streamEnd.hasPendingEvent()) {
        streamEnd.cancel();
        
        if (!streamEnd.hasPendingEvent()) {
          if (isAsync) { return ASYNC_BLOCKED_CODE; }
          
          const taskMeta = getCurrentTask(componentIdx);
          if (!taskMeta) { throw new Error('missing current task metadata while doing stream transfer'); }
          const task = taskMeta.task;
          if (!task) { throw new Error('missing task while doing stream transfer'); }
          return task.suspendUntil({
            readyFn: () => streamEnd.hasPendingEvent(),
          }).then(finishCancel);
        }
      }
      
      return finishCancel();
    }
    
    function streamCancelWrite(ctx, streamEndWaitableIdx) {
      _debugLog('[streamCancelWrite()] args', { ctx, streamEndWaitableIdx });
      const { streamTableIdx, isAsync, componentIdx } = ctx;
      
      const cstate = getOrCreateAsyncState(componentIdx);
      if (!cstate.mayLeave) { throw new Error('component instance is not marked as may leave'); }
      
      const streamEnd = getStreamEnd({ streamEndWaitableIdx, tableIdx: streamTableIdx });
      if (!streamEnd) { throw new WebAssemblyRuntimeError('missing stream end with idx [' + streamEndWaitableIdx + ']'); }
      if (!(streamEnd instanceof StreamWritableEnd)) { throw new Error('invalid stream end, expected value of type [StreamWritableEnd]'); }
      
      if (!streamEnd.isCopying()) { throw new Error('stream end is not copying, cannot cancel'); }
      
      streamEnd.setCopyState(StreamWritableEnd.CopyState.CANCELLING_COPY);
      
      const finishCancel = () => {
        const event = streamEnd.getPendingEvent();
        const { code, payload0: index, payload1: payload } = event;
        if (streamEnd.isCopying()) {
          throw new Error(`stream end (idx [${streamEndWaitableIdx}]) is still in copying state`);
        }
        if (code !== ASYNC_EVENT_CODE.STREAM_WRITE) {
          throw new Error(`unexpected event code [${code}], expected [ASYNC_EVENT_CODE.STREAM_WRITE]`);
        }
        if (index !== streamEnd.waitableIdx()) { throw new Error('event index does not match stream end'); }
        
        _debugLog('[streamCancelWrite()] successful cancel', { ctx, streamEndWaitableIdx, streamEnd, event });
        return payload;
      };
      
      if (!streamEnd.hasPendingEvent()) {
        streamEnd.cancel();
        
        if (!streamEnd.hasPendingEvent()) {
          if (isAsync) { return ASYNC_BLOCKED_CODE; }
          
          const taskMeta = getCurrentTask(componentIdx);
          if (!taskMeta) { throw new Error('missing current task metadata while doing stream transfer'); }
          const task = taskMeta.task;
          if (!task) { throw new Error('missing task while doing stream transfer'); }
          return task.suspendUntil({
            readyFn: () => streamEnd.hasPendingEvent(),
          }).then(finishCancel);
        }
      }
      
      return finishCancel();
    }
    
    function streamDropReadable(ctx, streamEndWaitableIdx) {
      _debugLog('[streamDropReadable()] args', { ctx, streamEndWaitableIdx });
      const { streamTableIdx, componentIdx } = ctx;
      
      const task = getCurrentTask(componentIdx);
      if (!task) { throw new Error('invalid/missing async task'); }
      
      const cstate = getOrCreateAsyncState(componentIdx);
      if (!cstate) { throw new Error(`missing component state for component idx [${componentIdx}]`); }
      
      const streamEnd = getStreamEnd({ tableIdx: streamTableIdx, streamEndWaitableIdx });
      if (!streamEnd) {
        throw new Error(`missing stream (waitable [${streamEndWaitableIdx}], table [${streamTableIdx}], component [${componentIdx}])`);
      }
      
      if (!(streamEnd instanceof StreamReadableEnd)) {
        throw new Error('invalid stream end class, expected [StreamReadableEnd]');
      }
      
      if (streamEnd.isCopying()) {
        throw new WebAssemblyRuntimeError('cannot remove busy stream');
      }
      
      const removedStreamEnd = deleteStreamEnd({ tableIdx: streamTableIdx, streamEndWaitableIdx });
      if (removedStreamEnd !== streamEnd) {
        throw new Error('removed stream end does not match validated stream end');
      }
      streamEnd.drop();
    }
    
    function streamDropWritable(ctx, streamEndWaitableIdx) {
      _debugLog('[streamDropWritable()] args', { ctx, streamEndWaitableIdx });
      const { streamTableIdx, componentIdx } = ctx;
      
      const task = getCurrentTask(componentIdx);
      if (!task) { throw new Error('invalid/missing async task'); }
      
      const cstate = getOrCreateAsyncState(componentIdx);
      if (!cstate) { throw new Error(`missing component state for component idx [${componentIdx}]`); }
      
      const streamEnd = getStreamEnd({ tableIdx: streamTableIdx, streamEndWaitableIdx });
      if (!streamEnd) {
        throw new Error(`missing stream (waitable [${streamEndWaitableIdx}], table [${streamTableIdx}], component [${componentIdx}])`);
      }
      
      if (!(streamEnd instanceof StreamWritableEnd)) {
        throw new Error('invalid stream end class, expected [StreamWritableEnd]');
      }
      
      if (streamEnd.isCopying()) {
        throw new WebAssemblyRuntimeError('cannot drop busy stream');
      }
      
      const removedStreamEnd = deleteStreamEnd({ tableIdx: streamTableIdx, streamEndWaitableIdx });
      if (removedStreamEnd !== streamEnd) {
        throw new Error('removed stream end does not match validated stream end');
      }
      streamEnd.drop();
    }
    
    function removeFutureEndFromTable(args) {
      _debugLog('[removeFutureEndFromTable()] args', args);
      const { tableIdx, futureWaitableIdx } = args;
      if (tableIdx === undefined) { throw new Error("missing table idx while removing future end"); }
      if (futureWaitableIdx === undefined) {
        throw new Error("missing future end waitable idx while removing future end");
      }
      
      const { table, componentIdx } = FUTURE_TABLES[tableIdx];
      if (!table) { throw new Error(`missing/invalid table [${tableIdx}] while removing future end`); }
      
      const cstate = getOrCreateAsyncState(componentIdx);
      
      const futureEnd = cstate.handles.get(futureWaitableIdx);
      if (!futureEnd) {
        throw new Error(`missing future end (handle [${futureWaitableIdx}], table [${tableIdx}])`);
      }
      const handle = futureEnd.handle();
      
      let removed = cstate.handles.remove(futureWaitableIdx);
      if (!removed) {
        throw new Error(`failed to remove futureEnd from handles (waitable idx [${futureWaitableIdx}]), component [${componentIdx}])`);
      }
      
      removed = table.remove(handle);
      if (!removed) {
        throw new Error(`failed to remove futureEnd from table (handle [${handle}]), table [${tableIdx}], component [${componentIdx}])`);
      }
      
      return futureEnd;
    }
    
    class HostFuture {
      #componentIdx;
      #futureEndWaitableIdx;
      #futureTableIdx;
      
      #payloadLiftFn;
      #payloadLowerFn;
      
      #userFuture;
      
      #rep = null;
      
      constructor(args) {
        _debugLog('[HostFuture#constructor()] args', args);
        if (args.componentIdx === undefined) { throw new TypeError("missing component idx"); }
        this.#componentIdx = args.componentIdx;
        
        if (!args.payloadLiftFn) { throw new TypeError("missing payload lift fn"); }
        this.#payloadLiftFn = args.payloadLiftFn;
        
        if (!args.payloadLowerFn) { throw new TypeError("missing payload lower fn"); }
        this.#payloadLowerFn = args.payloadLowerFn;
        
        if (args.futureEndWaitableIdx === undefined) { throw new Error("missing future idx"); }
        if (args.futureTableIdx === undefined) { throw new Error("missing future table idx"); }
        this.#futureEndWaitableIdx = args.futureEndWaitableIdx;
        this.#futureTableIdx = args.futureTableIdx;
      }
      
      setRep(rep) { this.#rep = rep; }
      getFutureEndWaitableIdx() { return this.#futureEndWaitableIdx; }
      
      createUserFuture() {
        if (this.#userFuture) { return this.#userFuture; }
        if (this.#rep === null) { throw new Error("unexpectedly missing rep for host future"); }
        
        const cstate = getOrCreateAsyncState(this.#componentIdx);
        if (!cstate) { throw new Error(`missing async state for component [${this.#componentIdx}]`); }
        
        const futureEnd = getFutureEnd({
          tableIdx: this.#futureTableIdx,
          futureEndWaitableIdx: this.#futureEndWaitableIdx
        });
        if (!futureEnd) {
          throw new Error(`missing future [${this.#futureEndWaitableIdx}] (table [${this.#futureTableIdx}], component [${this.#componentIdx}]`);
        }
        if (futureEnd.isDoneState()) {
          throw new WebAssemblyRuntimeError('cannot lift future after previous read succeeded');
        }
        if (futureEnd.isInSet()) { throw new WebAssemblyRuntimeError("cannot lift future while it's in a waitable set"); }
        
        return futureEnd.promise();
      }
    }
    
    function futureNew(ctx) {
      _debugLog('[futureNew()] args', { ctx });
      const { componentIdx, futureTableIdx, elemMeta } = ctx;
      
      const taskMeta = getCurrentTask(componentIdx);
      if (!taskMeta) { throw new Error('invalid/missing async task meta'); }
      const task = taskMeta.task;
      if (!task) { throw new Error('invalid/missing async task'); }
      
      const cstate = getOrCreateAsyncState(componentIdx);
      if (!cstate.mayLeave) { throw new Error('component instance is not marked as may leave'); }
      
      const { readEnd, writeEnd } = createFuture(cstate, {
        tableIdx: futureTableIdx,
        elemMeta,
      });
      
      let writeEndWaitableIdx = writeEnd.waitableIdx();
      let readEndWaitableIdx = readEnd.waitableIdx();
      
      return BigInt(writeEndWaitableIdx) << 32n | BigInt(readEndWaitableIdx);
    }
    
    
    function futureNewFromLift(ctx) {
      _debugLog('[futureNewFromLift()] args', { ctx });
      const {
        componentIdx,
        futureEndWaitableIdx,
        futureTableIdx,
        payloadLiftFn,
        payloadTypeSize32,
        payloadLowerFn,
      } = ctx;
      
      const future = new HostFuture({
        componentIdx,
        futureEndWaitableIdx,
        futureTableIdx,
        payloadLiftFn: payloadLiftFn,
        payloadLowerFn: payloadLowerFn,
      });
      
      const rep = FUTURES.insert(future);
      future.setRep(rep);
      
      return future.createUserFuture();
    }
    
    function futureRead(
    ctx,
    futureEndWaitableIdx,
    ptr,
    ) {
      _debugLog('[futureRead()] args', {
        ctx,
        futureEndWaitableIdx,
        ptr,
      });
      const {
        componentIdx,
        futureTableIdx,
        memoryIdx,
        getMemoryFn,
        reallocIdx,
        getReallocFn,
        stringEncoding,
        isAsync,
      } = ctx;
      
      // pointers at or above 2GiB come in as negative values
      ptr >>>= 0;
      
      const taskMeta = getCurrentTask(componentIdx);
      if (!taskMeta) { throw new Error('missing task metadata during future operation'); }
      
      const task = taskMeta.task;
      if (!task) { throw new Error('missing task in metadata during future operation'); }
      
      const cstate = getOrCreateAsyncState(componentIdx);
      if (!cstate.mayLeave) { throw new Error('component instance is not marked as may leave'); }
      
      if (!task.mayBlock() && !isAsync) {
        throw new Error('only tasks that may block may call future.futureRead');
      }
      
      const futureEnd = getFutureEnd({ tableIdx: futureTableIdx, futureEndWaitableIdx });
      if (!futureEnd) {
        throw new Error(`missing future with waitable idx [${futureEndWaitableIdx}] (component [${componentIdx}])`);
      }
      if (!(futureEnd instanceof FutureReadableEnd)) {
        throw new WebAssemblyRuntimeError('invalid future end, expected [FutureReadableEnd]');
      }
      if (futureEnd.isDoneState()) {
        const message = futureEnd.isWritable()
        ? 'cannot write to future after previous write succeeded or readable end dropped'
        : 'cannot read from future after previous read succeeded';
        throw new WebAssemblyRuntimeError(message);
      }
      if (!futureEnd.isIdleState()) {
        throw new WebAssemblyRuntimeError("cannot have concurrent operations active on a future/stream");
      }
      
      if (futureEnd.hasPendingEvent()) {
        const { code, payload0: index, payload1: payload } = futureEnd.getPendingEvent();
        if (code !== ASYNC_EVENT_CODE.FUTURE_READ) {
          throw new Error(`mismatched event code [${code}] (expected ASYNC_EVENT_CODE.FUTURE_READ)`);
        }
        if (index !== futureEnd.waitableIdx()) { throw new Error('mismatched future end index'); }
        return payload;
      }
      
      futureEnd.guestRead({
        componentIdx,
        stringEncoding,
        memory: getMemoryFn?.(),
        realloc: getReallocFn?.(),
        getReallocFn,
        ptr,
      });
      
      if (!futureEnd.hasPendingEvent()) {
        if (isAsync) {
          futureEnd.setCopyState(FutureEnd.CopyState.ASYNC_COPYING);
          return ASYNC_BLOCKED_CODE;
        } else {
          futureEnd.setCopyState(FutureEnd.CopyState.SYNC_COPYING);
          return task.suspendUntil({
            readyFn: () => futureEnd.hasPendingEvent(),
          }).then((completed) => {
            // The wait is resumed without the copy's event when the
            // task is torn down (e.g. the store trapped meanwhile).
            if (!completed || !futureEnd.hasPendingEvent()) {
              throw task.isErrored() ?? new WebAssemblyRuntimeError('synchronous future operation interrupted before completion');
            }
            const { code, payload0: index, payload1: payload } = futureEnd.getPendingEvent();
            if (code !== ASYNC_EVENT_CODE.FUTURE_READ) {
              throw new Error(`mismatched event code [${code}] (expected ASYNC_EVENT_CODE.FUTURE_READ)`);
            }
            if (index !== futureEnd.waitableIdx()) { throw new Error('mismatched future end index'); }
            return payload;
          });
        }
      }
      
      const { code, payload0: index, payload1: payload } = futureEnd.getPendingEvent();
      if (code !== ASYNC_EVENT_CODE.FUTURE_READ) {
        throw new Error(`mismatched event code [${code}] (expected ASYNC_EVENT_CODE.FUTURE_READ)`);
      }
      if (index !== futureEnd.waitableIdx()) { throw new Error('mismatched future end index'); }
      
      return payload;
    }
    
    
    function futureWrite(
    ctx,
    futureEndWaitableIdx,
    ptr,
    ) {
      _debugLog('[futureWrite()] args', {
        ctx,
        futureEndWaitableIdx,
        ptr,
      });
      const {
        componentIdx,
        futureTableIdx,
        memoryIdx,
        getMemoryFn,
        reallocIdx,
        getReallocFn,
        stringEncoding,
        isAsync,
      } = ctx;
      
      // pointers at or above 2GiB come in as negative values
      ptr >>>= 0;
      
      const taskMeta = getCurrentTask(componentIdx);
      if (!taskMeta) { throw new Error('missing task metadata during future operation'); }
      
      const task = taskMeta.task;
      if (!task) { throw new Error('missing task in metadata during future operation'); }
      
      const cstate = getOrCreateAsyncState(componentIdx);
      if (!cstate.mayLeave) { throw new Error('component instance is not marked as may leave'); }
      
      if (!task.mayBlock() && !isAsync) {
        throw new Error('only tasks that may block may call future.futureWrite');
      }
      
      const futureEnd = getFutureEnd({ tableIdx: futureTableIdx, futureEndWaitableIdx });
      if (!futureEnd) {
        throw new Error(`missing future with waitable idx [${futureEndWaitableIdx}] (component [${componentIdx}])`);
      }
      if (!(futureEnd instanceof FutureWritableEnd)) {
        throw new WebAssemblyRuntimeError('invalid future end, expected [FutureWritableEnd]');
      }
      if (futureEnd.isDoneState()) {
        const message = futureEnd.isWritable()
        ? 'cannot write to future after previous write succeeded or readable end dropped'
        : 'cannot read from future after previous read succeeded';
        throw new WebAssemblyRuntimeError(message);
      }
      if (!futureEnd.isIdleState()) {
        throw new WebAssemblyRuntimeError("cannot have concurrent operations active on a future/stream");
      }
      
      if (futureEnd.hasPendingEvent()) {
        const { code, payload0: index, payload1: payload } = futureEnd.getPendingEvent();
        if (code !== ASYNC_EVENT_CODE.FUTURE_WRITE) {
          throw new Error(`mismatched event code [${code}] (expected ASYNC_EVENT_CODE.FUTURE_WRITE)`);
        }
        if (index !== futureEnd.waitableIdx()) { throw new Error('mismatched future end index'); }
        return payload;
      }
      
      futureEnd.guestWrite({
        componentIdx,
        stringEncoding,
        memory: getMemoryFn?.(),
        realloc: getReallocFn?.(),
        getReallocFn,
        ptr,
      });
      
      if (!futureEnd.hasPendingEvent()) {
        if (isAsync) {
          futureEnd.setCopyState(FutureEnd.CopyState.ASYNC_COPYING);
          return ASYNC_BLOCKED_CODE;
        } else {
          futureEnd.setCopyState(FutureEnd.CopyState.SYNC_COPYING);
          return task.suspendUntil({
            readyFn: () => futureEnd.hasPendingEvent(),
          }).then((completed) => {
            // The wait is resumed without the copy's event when the
            // task is torn down (e.g. the store trapped meanwhile).
            if (!completed || !futureEnd.hasPendingEvent()) {
              throw task.isErrored() ?? new WebAssemblyRuntimeError('synchronous future operation interrupted before completion');
            }
            const { code, payload0: index, payload1: payload } = futureEnd.getPendingEvent();
            if (code !== ASYNC_EVENT_CODE.FUTURE_WRITE) {
              throw new Error(`mismatched event code [${code}] (expected ASYNC_EVENT_CODE.FUTURE_WRITE)`);
            }
            if (index !== futureEnd.waitableIdx()) { throw new Error('mismatched future end index'); }
            return payload;
          });
        }
      }
      
      const { code, payload0: index, payload1: payload } = futureEnd.getPendingEvent();
      if (code !== ASYNC_EVENT_CODE.FUTURE_WRITE) {
        throw new Error(`mismatched event code [${code}] (expected ASYNC_EVENT_CODE.FUTURE_WRITE)`);
      }
      if (index !== futureEnd.waitableIdx()) { throw new Error('mismatched future end index'); }
      
      return payload;
    }
    
    
    function futureCancelWrite(
    ctx,
    futureEndWaitableIdx,
    ) {
      _debugLog('[futureCancelWrite()] args', {
        ctx,
        futureEndWaitableIdx,
      });
      const { componentIdx, futureTableIdx, isAsync } = ctx;
      
      const cstate = getOrCreateAsyncState(componentIdx);
      if (!cstate.mayLeave) { throw new Error('component instance is not marked as may leave'); }
      
      const futureEnd = getFutureEnd({ tableIdx: futureTableIdx, futureEndWaitableIdx });
      if (!futureEnd) { throw new WebAssemblyRuntimeError(`missing future end with idx [${futureEndWaitableIdx}]`); }
      if (!(futureEnd instanceof FutureWritableEnd)) {
        throw new WebAssemblyRuntimeError('invalid future end, expected value of type [FutureWritableEnd]');
      }
      
      if (!futureEnd.isCopying()) { throw new Error('future end is not copying, cannot cancel'); }
      
      futureEnd.setCopyState(FutureWritableEnd.CopyState.CANCELLING_COPY);
      
      const finishCancel = () => {
        const { code, payload0: index, payload1: payload } = futureEnd.getPendingEvent();
        if (futureEnd.isCopying()) { throw new Error('future end is still in copying state'); }
        if (code !== ASYNC_EVENT_CODE.FUTURE_WRITE) { throw new Error('unexpected event code [' + code + '], expected [' + ASYNC_EVENT_CODE.FUTURE_WRITE + ']'); }
        if (index !== futureEndWaitableIdx) { throw new Error('index does not match future end'); }
        
        return payload;
      };
      
      if (!futureEnd.hasPendingEvent()) {
        futureEnd.cancel();
        
        if (!futureEnd.hasPendingEvent()) {
          if (isAsync) { return ASYNC_BLOCKED_CODE; }
          
          const taskMeta = getCurrentTask(componentIdx);
          if (!taskMeta?.task) { throw new Error('missing current task while cancelling future'); }
          return taskMeta.task
          .suspendUntil({ readyFn: () => futureEnd.hasPendingEvent() })
          .then(finishCancel);
        }
      }
      
      return finishCancel();
    }
    
    function futureDropReadable(ctx, futureEndWaitableIdx) {
      _debugLog('[futureDropReadable()] args', { ctx });
      const { componentIdx, futureTableIdx } = ctx;
      
      const cstate = getOrCreateAsyncState(componentIdx);
      if (!cstate.mayLeave) { throw new Error('component instance is not marked as may leave'); }
      
      const futureEnd = removeFutureEndFromTable({
        tableIdx: futureTableIdx,
        futureWaitableIdx: futureEndWaitableIdx
      });
      if (!(futureEnd instanceof FutureReadableEnd)) {
        throw new WebAssemblyRuntimeError('invalid future end, expected [FutureReadableEnd]');
      }
      
      futureEnd.drop();
    }
    
    function futureDropWritable(ctx, futureEndWaitableIdx) {
      _debugLog('[futureDropWritable()] args', { ctx });
      const { componentIdx, futureTableIdx } = ctx;
      
      const cstate = getOrCreateAsyncState(componentIdx);
      if (!cstate.mayLeave) { throw new Error('component instance is not marked as may leave'); }
      
      const futureEnd = removeFutureEndFromTable({
        tableIdx: futureTableIdx,
        futureWaitableIdx: futureEndWaitableIdx
      });
      if (!(futureEnd instanceof FutureWritableEnd)) {
        throw new WebAssemblyRuntimeError('invalid future end, expected [FutureWritableEnd]');
      }
      
      futureEnd.drop();
    }
    
    function _guardMayLeave(componentIdx, fn) {
      return function (...args) {
        _checkMayLeave(componentIdx);
        return fn.apply(this, args);
      };
    }
    
    function _recordTrap(componentIdx, err, convertsRangeErrors = false) {
      // A built-in reading or writing guest memory past its end fails with a
      // DataView RangeError: that is the Canonical ABI's out-of-bounds trap.
      if (convertsRangeErrors && err instanceof RangeError) {
        err = new WebAssemblyRuntimeError('out of bounds memory access');
      }
      if (err instanceof WebAssemblyRuntimeError) {
        // (a trampoline without a static instance records against the
        // component whose guest code is running)
        const idx = componentIdx ?? CURRENT_TASK_META.current?.componentIdx;
        if (idx !== undefined && idx !== null) {
          getOrCreateAsyncState(idx).markTrapped(err);
        }
      }
      return err;
    }
    
    function _guardTrap(componentIdx, fn, convertsRangeErrors = false) {
      return function (...args) {
        try {
          return fn.apply(this, args);
        } catch (err) {
          throw _recordTrap(componentIdx, err, convertsRangeErrors);
        }
      };
    }
    
    const fetchCompile = url => fetch(url).then(WebAssembly.compileStreaming);
    
    const symbolCabiDispose = Symbol.for('cabiDispose');
    
    const symbolRscHandle = Symbol('handle');
    
    class ComponentError extends Error {
      constructor (value) {
        const enumerable = typeof value !== 'string';
        super(enumerable ? `${String(value)} (see error.payload)` : value);
        Object.defineProperty(this, 'payload', { value, enumerable });
      }
    }
    
    function registerGlobalMemoryForComponent(args) {
      const { componentIdx, memory, memoryIdx } = args ?? {};
      if (componentIdx === undefined) { throw new TypeError('missing component idx'); }
      if (memory === undefined && memoryIdx === undefined) { throw new TypeError('missing both memory & memory idx'); }
      let inner = GLOBAL_COMPONENT_MEMORY_MAP.get(componentIdx);
      if (!inner) {
        inner = {};
        GLOBAL_COMPONENT_MEMORY_MAP.set(componentIdx, inner);
      }
      
      inner[memoryIdx] = { memory, memoryIdx, componentIdx };
    }
    
    function _suspendingImport(componentIdx, fn, syncOnly = false, switchesTask = false, convertsRangeErrors = true) {
      return function (...args) {
        _checkMayLeave(componentIdx);
        const saved = CURRENT_TASK_META[componentIdx] ?? null;
        
        const savedTask = saved
        ? getCurrentTask(saved.componentIdx, saved.taskID)?.task
        : null;
        const mayBlock = savedTask
        ? (savedTask?.mayBlock() ?? (CURRENT_TASK_MAY_BLOCK.value !== 0))
        : false;
        if (!saved && !mayBlock) {
          throw new WebAssemblyRuntimeError('cannot block a synchronous task before returning');
        }
        
        if (syncOnly || !mayBlock) {
          let result;
          try {
            result = fn.apply(null, args);
          } catch (err) {
            CURRENT_TASK_META[componentIdx] = saved;
            if (!switchesTask) { CURRENT_TASK_META.current = saved; }
            // A trap is recorded before it propagates: nothing else in
            // the store may run after it, not even a queued call.
            throw _recordTrap(componentIdx, err, convertsRangeErrors);
          }
          
          CURRENT_TASK_META[componentIdx] = saved;
          if (!switchesTask) { CURRENT_TASK_META.current = saved; }
          
          if (result !== null &&
          (typeof result === 'object' || typeof result === 'function') &&
          typeof result.then === 'function') {
            // The helper may already have returned a rejected promise.
            // Mark it handled before replacing it with the canonical
            // synchronous-task trap.
            Promise.resolve(result).catch(() => {});
            throw new WebAssemblyRuntimeError('cannot block a synchronous task before returning');
          }
          return result;
        }
        
        return (async () => {
          try {
            const result = await fn.apply(null, args);
            // The instance trapped while this stack was suspended: it
            // must not resume into guest code (Canonical ABI).
            getOrCreateAsyncState(componentIdx).throwIfInterrupted();
            return result;
          } catch (err) {
            throw _recordTrap(componentIdx, err, convertsRangeErrors);
          } finally {
            CURRENT_TASK_META[componentIdx] = saved;
            if (!switchesTask) { CURRENT_TASK_META.current = saved; }
          }
        })();
      };
    }
    const CONDITIONAL_SUSPENDING_WASM = {};
    
    CONDITIONAL_SUSPENDING_WASM._conditionalSuspending1I32ToI32 = new WebAssembly.Module(new Uint8Array([0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00, 0x01, 0x06, 0x01, 0x60, 0x01, 0x7f, 0x01, 0x7f, 0x02, 0x11, 0x02, 0x00, 0x04, 0x66, 0x61, 0x73, 0x74, 0x00, 0x00, 0x00, 0x04, 0x73, 0x6c, 0x6f, 0x77, 0x00, 0x00, 0x03, 0x02, 0x01, 0x00, 0x07, 0x07, 0x01, 0x03, 0x72, 0x75, 0x6e, 0x00, 0x02, 0x0a, 0x19, 0x01, 0x17, 0x01, 0x01, 0x7f, 0x20, 0x00, 0x10, 0x00, 0x22, 0x01, 0x41, 0x7e, 0x47, 0x04, 0x7f, 0x20, 0x01, 0x05, 0x20, 0x00, 0x10, 0x01, 0x0b, 0x0b]));
    
    function _conditionalSuspending1I32ToI32(fast, slow) {
      return new WebAssembly.Instance(
      CONDITIONAL_SUSPENDING_WASM._conditionalSuspending1I32ToI32,
      { '': { fast, slow: new WebAssembly.Suspending(slow) } },
      ).exports.run;
    }
    
    CONDITIONAL_SUSPENDING_WASM._conditionalSuspending2I32ToI32 = new WebAssembly.Module(new Uint8Array([0x00, 0x61, 0x73, 0x6d, 0x01, 0x00, 0x00, 0x00, 0x01, 0x07, 0x01, 0x60, 0x02, 0x7f, 0x7f, 0x01, 0x7f, 0x02, 0x11, 0x02, 0x00, 0x04, 0x66, 0x61, 0x73, 0x74, 0x00, 0x00, 0x00, 0x04, 0x73, 0x6c, 0x6f, 0x77, 0x00, 0x00, 0x03, 0x02, 0x01, 0x00, 0x07, 0x07, 0x01, 0x03, 0x72, 0x75, 0x6e, 0x00, 0x02, 0x0a, 0x1d, 0x01, 0x1b, 0x01, 0x01, 0x7f, 0x20, 0x00, 0x20, 0x01, 0x10, 0x00, 0x22, 0x02, 0x41, 0x7f, 0x47, 0x04, 0x7f, 0x20, 0x02, 0x05, 0x20, 0x00, 0x20, 0x01, 0x10, 0x01, 0x0b, 0x0b]));
    
    function _conditionalSuspending2I32ToI32(fast, slow) {
      return new WebAssembly.Instance(
      CONDITIONAL_SUSPENDING_WASM._conditionalSuspending2I32ToI32,
      { '': { fast, slow: new WebAssembly.Suspending(slow) } },
      ).exports.run;
    }
    
    
    if (!getCoreModule) getCoreModule = (name) => fetchCompile(new URL(`./${name}`, import.meta.url));
    const module0 = getCoreModule('aihc-play-component.core.wasm');
    const module1 = getCoreModule('aihc-play-component.core2.wasm');
    const module2 = getCoreModule('aihc-play-component.core3.wasm');
    
    const { getArguments, getEnvironment, getInitialCwd } = imports['wasi:cli/environment'];
    
    if (getArguments=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'getArguments', was 'getArguments' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    
    if (getEnvironment=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'getEnvironment', was 'getEnvironment' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    
    if (getInitialCwd=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'getInitialCwd', was 'getInitialCwd' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    const { exit } = imports['wasi:cli/exit'];
    
    if (exit=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'exit', was 'exit' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    const { writeViaStream: writeViaStream$1 } = imports['wasi:cli/stderr'];
    
    if (writeViaStream$1=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'writeViaStream$1', was 'writeViaStream' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    const { readViaStream } = imports['wasi:cli/stdin'];
    
    if (readViaStream=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'readViaStream', was 'readViaStream' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    const { writeViaStream } = imports['wasi:cli/stdout'];
    
    if (writeViaStream=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'writeViaStream', was 'writeViaStream' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    const { TerminalInput } = imports['wasi:cli/terminal-input'];
    
    if (TerminalInput=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'TerminalInput', was 'TerminalInput' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    const { TerminalOutput } = imports['wasi:cli/terminal-output'];
    
    if (TerminalOutput=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'TerminalOutput', was 'TerminalOutput' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    const { getTerminalStderr } = imports['wasi:cli/terminal-stderr'];
    
    if (getTerminalStderr=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'getTerminalStderr', was 'getTerminalStderr' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    const { getTerminalStdin } = imports['wasi:cli/terminal-stdin'];
    
    if (getTerminalStdin=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'getTerminalStdin', was 'getTerminalStdin' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    const { getTerminalStdout } = imports['wasi:cli/terminal-stdout'];
    
    if (getTerminalStdout=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'getTerminalStdout', was 'getTerminalStdout' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    const { now, waitFor, waitUntil } = imports['wasi:clocks/monotonic-clock'];
    
    if (now=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'now', was 'now' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    
    if (waitFor=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'waitFor', was 'waitFor' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    
    if (waitUntil=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'waitUntil', was 'waitUntil' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    const { getDirectories } = imports['wasi:filesystem/preopens'];
    
    if (getDirectories=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'getDirectories', was 'getDirectories' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    const { Descriptor } = imports['wasi:filesystem/types'];
    
    if (Descriptor=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'Descriptor', was 'Descriptor' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    const { send } = imports['wasi:http/client'];
    
    if (send=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'send', was 'send' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    const { Fields, Request, RequestOptions, Response } = imports['wasi:http/types'];
    
    if (Fields=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'Fields', was 'Fields' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    
    if (Request=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'Request', was 'Request' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    
    if (RequestOptions=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'RequestOptions', was 'RequestOptions' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    
    if (Response=== undefined) {
      const err = new Error("unexpectedly undefined instance import 'Response', was 'Response' available at instantiation?");
      console.error("ERROR:", err.toString());
      throw err;
    }
    
    let gen= (function* _initGenerator () {
      const instanceFlags0 = new WebAssembly.Global({ value: "i32", mutable: true }, 1);
      INSTANCE_FLAGS.set(0, instanceFlags0);
      STREAM_TABLES[0] = { componentIdx: 0, table: new RepTable() };
      FUTURE_TABLES[0] = { componentIdx: 0, table: new RepTable() };
      FUTURE_TABLES[1] = { componentIdx: 0, table: new RepTable() };
      FUTURE_TABLES[2] = { componentIdx: 0, table: new RepTable() };
      FUTURE_TABLES[3] = { componentIdx: 0, table: new RepTable() };
      let exports0;
      
      const _trampoline22 = function() {
        _debugLog('[iface="wasi:clocks/monotonic-clock@0.3.0", function="now"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'now',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          ret = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => now()),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        _debugLog('[iface="wasi:clocks/monotonic-clock@0.3.0", function="now"][Instruction::Return]', {
          funcName: 'now',
          paramCount: 1,
          async: false,
          postReturn: false
        });
        task.resolve([toUint64(ret)]);
        task.exit();
        return toUint64(ret);
      }
      _trampoline22.fnName = 'wasi:clocks/monotonic-clock@0.3.0#now';
      
      const _trampoline23 = async function(arg0) {
        _debugLog('[iface="wasi:clocks/monotonic-clock@0.3.0", function="wait-until"] [Instruction::CallInterface] (async, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: true,
            entryFnName: 'waitUntil',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        
        const started = await task.enter({ isHost: hostProvided });
        if (!started) {
          _debugLog('[Instruction::CallInterface] failed to enter task', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
          });
          // (the deadlock detector records why entry was given up on)
          throw task.isErrored() ?? new Error("failed to enter task");
        }
        
        let ret;
        
        
        try {
          ret = await  _withGlobalCurrentTaskMetaAsync({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => {
              const hostRet = waitUntil(BigInt.asUintN(64, BigInt(arg0)));
              subtask?.setHostPendingResult(hostRet);
              return hostRet;
            }),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during async call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          return task.completionPromise();
          
        }
        
        _debugLog('[iface="wasi:clocks/monotonic-clock@0.3.0", function="wait-until"][Instruction::AsyncTaskReturn]', {
          funcName: '[task-return]wait-until',
          paramCount: 0,
          componentIdx: 0,
          postReturn: false,
          hostProvided,
        });
        
        if (hostProvided) {
          _debugLog('[Instruction::AsyncTaskReturn] signaling host-provided async return completion', {
            task: task.id(),
            subtask: subtask?.id(),
            result: ret,
          })
          task.resolve([ret]);
          task.exit();
          return ret;
        }
        
        // An async lift without a callback (stackful) is done when its core
        // function returns, but that function returns no values: the result
        // comes only from `task.return`, and returning without having called
        // it traps (`task.exit()` throws in that case).
        if (!task.hasCallback()) {
          if (!task.isResolvedState() && ret !== undefined) {
            // (legacy: a core function that returns its result directly)
            
            task.resolve([ret]);
            task.exit();
            return ret;
          }
          task.exit();
          let taskRes = await task.completionPromise();
          if (task.getErrHandling() === 'throw-result-err') {
            if (typeof taskRes !== 'object') {
              return taskRes;
            }
            if (taskRes.tag === 'err') { throw new ComponentError(taskRes.val);}
            if (taskRes.tag === 'ok') { taskRes = taskRes.val; }
          }
          return taskRes;
        }
        
        const componentState = getOrCreateAsyncState(0);
        if (!componentState) { throw new Error('failed to lookup current component state'); }
        
        queueMicrotask(async (resolve, reject) => {
          try {
            _debugLog("[Instruction::AsyncTaskReturn] starting driver loop", {
              fnName: '[task-return]wait-until',
              componentInstanceIdx: 0,
              taskID: task.id(),
            });
            await _driverLoop({
              componentInstanceIdx: 0,
              componentState,
              task,
              fnName: '[task-return]wait-until',
              isAsync: true,
              callbackResult: ret,
            });
          } catch (err) {
            _debugLog("[Instruction::AsyncTaskReturn] driver loop call failure", { err });
          }
        });
        
        let taskRes = await task.completionPromise();
        if (task.getErrHandling() === 'throw-result-err') {
          if (typeof taskRes !== 'object') {
            return taskRes;
          }
          if (taskRes.tag === 'err') { throw new ComponentError(taskRes.val);}
          if (taskRes.tag === 'ok') { taskRes = taskRes.val; }
        }
        
        return taskRes;
        
      }
      _trampoline23.fnName = 'wasi:clocks/monotonic-clock@0.3.0#waitUntil';
      
      const _trampoline24 = function(arg0) {
        
        const streamResult0 = streamNewFromLift({
          componentIdx: 0,
          streamTableIdx: 0,
          streamEndWaitableIdx: arg0,
          payloadLiftFn: _liftFlatU8,
          payloadLowerFn: _lowerFlatU8,
          payloadTypeSize32: 1,
          payloadTypeAlign32: 1,
        });
        
        _debugLog('[iface="wasi:cli/stdout@0.3.0", function="write-via-stream"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'writeViaStream',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          ret = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => writeViaStream(streamResult0)),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        
        if (!_isFutureLowerableObject(ret)) {
          _debugLog('[Instruction::FutureLower] object is not a Promise/Thenable', { ret});
          throw new Error('unrecognized future object (not Promise/Thenable)');
        }
        
        const cstate1 = getOrCreateAsyncState(0);
        if (!cstate1) {
          throw new Error(`missing component state for component [0]`);
        }
        
        // TODO(feat): facilitate non utf8 string encoding for lowered futures
        const stringEncoding1= 'utf8';
        
        let outermostReadEnd1;
        let futuresList1= [];
        let future1 = ret;
        let nextFuture1;
        let openedCount1= -1;
        // Lower exactly this future layer. If its payload is another
        // future, elemMeta.lowerFn recursively creates that endpoint.
        let futureNestingLevel1= 0;
        
        while (futureNestingLevel1>= 0) {
          const {
            writeEnd,
            writeEndWaitableIdx,
            readEnd,
            readEndWaitableIdx
          } = createFuture(cstate1, {
            tableIdx: 0,
            elemMeta: {
              liftFn: 
              _liftFlatResult({
                caseMetas: [['ok', null, 0, 0, 0, []],['err', 
                _liftFlatEnum({
                  caseMetas: [['io', null, 1, 1, 1],['illegal-byte-sequence', null, 1, 1, 1],['pipe', null, 1, 1, 1],],
                  variantSize32: 1,
                  variantAlign32: 1,
                  variantPayloadOffset32: 1,
                  variantFlatCount: 1,
                })
                , 1, 1, 1, ['i32']],],
                variantSize32: 2,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
              })
              ,
              lowerFn: 
              _lowerFlatResult({
                caseMetas: [
                [ 'ok', null, 2, 1, 1 ],
                [ 'err', 
                _lowerFlatEnum({
                  caseMetas: [['io', null, 1, 1, 1],['illegal-byte-sequence', null, 1, 1, 1],['pipe', null, 1, 1, 1],],
                  variantSize32: 1,
                  variantAlign32: 1,
                  variantPayloadOffset32: 1,
                  variantFlatCount: 1,
                })
                , 2, 1, 1 ],
                ],
                variantSize32: 2,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 2,
              })
              ,
              payloadTypeName: 'Result(TypeResultIndex(1))',
              isNone: false,
              isNumeric: false,
              isBorrowed: false,
              isAsyncValue: false,
              flatCount: 2,
              align32: 1,
              size32: 2,
              stringEncoding: stringEncoding1,
              getReallocFn: undefined,
            }
          });
          
          const hostInjectFn1 = _genFutureHostInjectFn({
            promise: future1,
            stringEncoding: stringEncoding1,
            hostWriteEnd: writeEnd,
          });
          readEnd.setHostInjectFn(hostInjectFn1);
          
          const meta1= {
            isInnermost: futureNestingLevel1 === 0,
            level: futureNestingLevel1,
          };
          
          const innerFuture = future1;
          future1= { };
          future1[NESTED_FUTURE_SYMBOL] = meta1;
          future1.readEndWaitableIdx = readEndWaitableIdx;
          future1.writeEndWaitableIdx = writeEndWaitableIdx;
          future1.futureTableIdx = 0;
          future1.componentIdx = 0;
          future1.then = async (resolve, reject) => {
            let p;
            if (openedCount1 === 0) {
              p = innerFuture;
            } else {
              openedCount1++;
              p = futuresList1[futuresList1.length - (openedCount1+ 1)];
            }
            
            try {
              resolve(await p);
            } catch (err) {
              reject(err);
            }
          };
          
          outermostReadEnd1= readEnd;
          
          futuresList1.push(future1);
          futureNestingLevel1--;
        }
        
        const readEnd1 = outermostReadEnd1;
        
        // TODO: need to *lower* the internal future???
        
        const futureWaitableIdx1 = readEnd1.waitableIdx();
        
        _debugLog('[iface="wasi:cli/stdout@0.3.0", function="write-via-stream"][Instruction::Return]', {
          funcName: 'write-via-stream',
          paramCount: 1,
          async: false,
          postReturn: false
        });
        task.resolve([futureWaitableIdx1]);
        task.exit();
        return futureWaitableIdx1;
      }
      _trampoline24.fnName = 'wasi:cli/stdout@0.3.0#writeViaStream';
      
      const _trampoline25 = function(arg0) {
        
        const streamResult0 = streamNewFromLift({
          componentIdx: 0,
          streamTableIdx: 0,
          streamEndWaitableIdx: arg0,
          payloadLiftFn: _liftFlatU8,
          payloadLowerFn: _lowerFlatU8,
          payloadTypeSize32: 1,
          payloadTypeAlign32: 1,
        });
        
        _debugLog('[iface="wasi:cli/stderr@0.3.0", function="write-via-stream"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'writeViaStream$1',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          ret = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => writeViaStream$1(streamResult0)),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        
        if (!_isFutureLowerableObject(ret)) {
          _debugLog('[Instruction::FutureLower] object is not a Promise/Thenable', { ret});
          throw new Error('unrecognized future object (not Promise/Thenable)');
        }
        
        const cstate1 = getOrCreateAsyncState(0);
        if (!cstate1) {
          throw new Error(`missing component state for component [0]`);
        }
        
        // TODO(feat): facilitate non utf8 string encoding for lowered futures
        const stringEncoding1= 'utf8';
        
        let outermostReadEnd1;
        let futuresList1= [];
        let future1 = ret;
        let nextFuture1;
        let openedCount1= -1;
        // Lower exactly this future layer. If its payload is another
        // future, elemMeta.lowerFn recursively creates that endpoint.
        let futureNestingLevel1= 0;
        
        while (futureNestingLevel1>= 0) {
          const {
            writeEnd,
            writeEndWaitableIdx,
            readEnd,
            readEndWaitableIdx
          } = createFuture(cstate1, {
            tableIdx: 0,
            elemMeta: {
              liftFn: 
              _liftFlatResult({
                caseMetas: [['ok', null, 0, 0, 0, []],['err', 
                _liftFlatEnum({
                  caseMetas: [['io', null, 1, 1, 1],['illegal-byte-sequence', null, 1, 1, 1],['pipe', null, 1, 1, 1],],
                  variantSize32: 1,
                  variantAlign32: 1,
                  variantPayloadOffset32: 1,
                  variantFlatCount: 1,
                })
                , 1, 1, 1, ['i32']],],
                variantSize32: 2,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
              })
              ,
              lowerFn: 
              _lowerFlatResult({
                caseMetas: [
                [ 'ok', null, 2, 1, 1 ],
                [ 'err', 
                _lowerFlatEnum({
                  caseMetas: [['io', null, 1, 1, 1],['illegal-byte-sequence', null, 1, 1, 1],['pipe', null, 1, 1, 1],],
                  variantSize32: 1,
                  variantAlign32: 1,
                  variantPayloadOffset32: 1,
                  variantFlatCount: 1,
                })
                , 2, 1, 1 ],
                ],
                variantSize32: 2,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 2,
              })
              ,
              payloadTypeName: 'Result(TypeResultIndex(1))',
              isNone: false,
              isNumeric: false,
              isBorrowed: false,
              isAsyncValue: false,
              flatCount: 2,
              align32: 1,
              size32: 2,
              stringEncoding: stringEncoding1,
              getReallocFn: undefined,
            }
          });
          
          const hostInjectFn1 = _genFutureHostInjectFn({
            promise: future1,
            stringEncoding: stringEncoding1,
            hostWriteEnd: writeEnd,
          });
          readEnd.setHostInjectFn(hostInjectFn1);
          
          const meta1= {
            isInnermost: futureNestingLevel1 === 0,
            level: futureNestingLevel1,
          };
          
          const innerFuture = future1;
          future1= { };
          future1[NESTED_FUTURE_SYMBOL] = meta1;
          future1.readEndWaitableIdx = readEndWaitableIdx;
          future1.writeEndWaitableIdx = writeEndWaitableIdx;
          future1.futureTableIdx = 0;
          future1.componentIdx = 0;
          future1.then = async (resolve, reject) => {
            let p;
            if (openedCount1 === 0) {
              p = innerFuture;
            } else {
              openedCount1++;
              p = futuresList1[futuresList1.length - (openedCount1+ 1)];
            }
            
            try {
              resolve(await p);
            } catch (err) {
              reject(err);
            }
          };
          
          outermostReadEnd1= readEnd;
          
          futuresList1.push(future1);
          futureNestingLevel1--;
        }
        
        const readEnd1 = outermostReadEnd1;
        
        // TODO: need to *lower* the internal future???
        
        const futureWaitableIdx1 = readEnd1.waitableIdx();
        
        _debugLog('[iface="wasi:cli/stderr@0.3.0", function="write-via-stream"][Instruction::Return]', {
          funcName: 'write-via-stream',
          paramCount: 1,
          async: false,
          postReturn: false
        });
        task.resolve([futureWaitableIdx1]);
        task.exit();
        return futureWaitableIdx1;
      }
      _trampoline25.fnName = 'wasi:cli/stderr@0.3.0#writeViaStream$1';
      
      const _trampoline26 = function(arg0) {
        let variant0;
        switch (arg0) {
          case 0: {
            variant0= {
              tag: 'ok',
              val: undefined
            };
            break;
          }
          case 1: {
            variant0= {
              tag: 'err',
              val: undefined
            };
            break;
          }
          default: {
            throw new TypeError('invalid variant discriminant for expected');
          }
        }
        _debugLog('[iface="wasi:cli/exit@0.3.0", function="exit"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'exit',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => exit(variant0)),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        _debugLog('[iface="wasi:cli/exit@0.3.0", function="exit"][Instruction::Return]', {
          funcName: 'exit',
          paramCount: 0,
          async: false,
          postReturn: false
        });
        task.resolve([ret]);
        task.exit();
      }
      _trampoline26.fnName = 'wasi:cli/exit@0.3.0#exit';
      
      const handleTable2 = [T_FLAG, 0];
      handleTable2._createdReps = new Set();
      handleTable2._componentIdx = 0;
      
      
      const captureTable2= new Map();
      let captureCnt2= 0;
      
      HANDLE_TABLES[2] = handleTable2;
      
      const _trampoline27 = function(arg0, arg1, arg2) {
        var handle1 = arg0;
        
        var rep2 = handleTable2[(handle1 << 1) + 1] & ~T_FLAG;
        var rsc0 = captureTable2.get(rep2);
        if (!rsc0) {
          rsc0 = Object.create(Descriptor.prototype);
          Object.defineProperty(rsc0, symbolRscHandle, { writable: true, value: handle1});
          Object.defineProperty(rsc0, symbolRscRep, { writable: true, value: rep2});
        }
        
        curResourceBorrows.push(rsc0);
        
        const streamResult3 = streamNewFromLift({
          componentIdx: 0,
          streamTableIdx: 0,
          streamEndWaitableIdx: arg1,
          payloadLiftFn: _liftFlatU8,
          payloadLowerFn: _lowerFlatU8,
          payloadTypeSize32: 1,
          payloadTypeAlign32: 1,
        });
        
        _debugLog('[iface="wasi:filesystem/types@0.3.0", function="[method]descriptor.write-via-stream"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'writeViaStream',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          ret = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => rsc0.writeViaStream(streamResult3, BigInt.asUintN(64, BigInt(arg2)))),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        for (const entry of curResourceBorrows) {
          const rsc = entry.rsc ?? entry;
          if (entry.drop) {
            if (rsc[symbolRscHandle]) {
              entry.drop(rsc[symbolRscHandle]);
            }
          }
          rsc[symbolRscHandle] = undefined;
        }
        curResourceBorrows = [];
        
        if (!_isFutureLowerableObject(ret)) {
          _debugLog('[Instruction::FutureLower] object is not a Promise/Thenable', { ret});
          throw new Error('unrecognized future object (not Promise/Thenable)');
        }
        
        const cstate4 = getOrCreateAsyncState(0);
        if (!cstate4) {
          throw new Error(`missing component state for component [0]`);
        }
        
        // TODO(feat): facilitate non utf8 string encoding for lowered futures
        const stringEncoding4= 'utf8';
        
        let outermostReadEnd4;
        let futuresList4= [];
        let future4 = ret;
        let nextFuture4;
        let openedCount4= -1;
        // Lower exactly this future layer. If its payload is another
        // future, elemMeta.lowerFn recursively creates that endpoint.
        let futureNestingLevel4= 0;
        
        while (futureNestingLevel4>= 0) {
          const {
            writeEnd,
            writeEndWaitableIdx,
            readEnd,
            readEndWaitableIdx
          } = createFuture(cstate4, {
            tableIdx: 1,
            elemMeta: {
              liftFn: 
              _liftFlatResult({
                caseMetas: [['ok', null, 0, 0, 0, []],['err', _liftFlatVariant({
                  caseMetas: [['access', null, 0, 0, 0, []],['already', null, 0, 0, 0, []],['bad-descriptor', null, 0, 0, 0, []],['busy', null, 0, 0, 0, []],['deadlock', null, 0, 0, 0, []],['quota', null, 0, 0, 0, []],['exist', null, 0, 0, 0, []],['file-too-large', null, 0, 0, 0, []],['illegal-byte-sequence', null, 0, 0, 0, []],['in-progress', null, 0, 0, 0, []],['interrupted', null, 0, 0, 0, []],['invalid', null, 0, 0, 0, []],['io', null, 0, 0, 0, []],['is-directory', null, 0, 0, 0, []],['loop', null, 0, 0, 0, []],['too-many-links', null, 0, 0, 0, []],['message-size', null, 0, 0, 0, []],['name-too-long', null, 0, 0, 0, []],['no-device', null, 0, 0, 0, []],['no-entry', null, 0, 0, 0, []],['no-lock', null, 0, 0, 0, []],['insufficient-memory', null, 0, 0, 0, []],['insufficient-space', null, 0, 0, 0, []],['not-directory', null, 0, 0, 0, []],['not-empty', null, 0, 0, 0, []],['not-recoverable', null, 0, 0, 0, []],['unsupported', null, 0, 0, 0, []],['no-tty', null, 0, 0, 0, []],['no-such-device', null, 0, 0, 0, []],['overflow', null, 0, 0, 0, []],['not-permitted', null, 0, 0, 0, []],['pipe', null, 0, 0, 0, []],['read-only', null, 0, 0, 0, []],['invalid-seek', null, 0, 0, 0, []],['text-file-busy', null, 0, 0, 0, []],['cross-device', null, 0, 0, 0, []],['other', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4, 3, ['i32','i32','i32']],],
                  variantSize32: 16,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 4,
                  variantPayloadFlatTypes: ['i32','i32','i32'],
                } ), 16, 4, 4, ['i32','i32','i32','i32']],],
                variantSize32: 20,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 5,
                variantPayloadFlatTypes: ['i32','i32','i32','i32'],
              })
              ,
              lowerFn: 
              _lowerFlatResult({
                caseMetas: [
                [ 'ok', null, 20, 4, 4 ],
                [ 'err', _lowerFlatVariant({
                  caseMetas: [[ 'access', null, 0, 0, 0 ],[ 'already', null, 0, 0, 0 ],[ 'bad-descriptor', null, 0, 0, 0 ],[ 'busy', null, 0, 0, 0 ],[ 'deadlock', null, 0, 0, 0 ],[ 'quota', null, 0, 0, 0 ],[ 'exist', null, 0, 0, 0 ],[ 'file-too-large', null, 0, 0, 0 ],[ 'illegal-byte-sequence', null, 0, 0, 0 ],[ 'in-progress', null, 0, 0, 0 ],[ 'interrupted', null, 0, 0, 0 ],[ 'invalid', null, 0, 0, 0 ],[ 'io', null, 0, 0, 0 ],[ 'is-directory', null, 0, 0, 0 ],[ 'loop', null, 0, 0, 0 ],[ 'too-many-links', null, 0, 0, 0 ],[ 'message-size', null, 0, 0, 0 ],[ 'name-too-long', null, 0, 0, 0 ],[ 'no-device', null, 0, 0, 0 ],[ 'no-entry', null, 0, 0, 0 ],[ 'no-lock', null, 0, 0, 0 ],[ 'insufficient-memory', null, 0, 0, 0 ],[ 'insufficient-space', null, 0, 0, 0 ],[ 'not-directory', null, 0, 0, 0 ],[ 'not-empty', null, 0, 0, 0 ],[ 'not-recoverable', null, 0, 0, 0 ],[ 'unsupported', null, 0, 0, 0 ],[ 'no-tty', null, 0, 0, 0 ],[ 'no-such-device', null, 0, 0, 0 ],[ 'overflow', null, 0, 0, 0 ],[ 'not-permitted', null, 0, 0, 0 ],[ 'pipe', null, 0, 0, 0 ],[ 'read-only', null, 0, 0, 0 ],[ 'invalid-seek', null, 0, 0, 0 ],[ 'text-file-busy', null, 0, 0, 0 ],[ 'cross-device', null, 0, 0, 0 ],[ 'other', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4, 3 ],],
                  variantSize32: 16,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 4,
                } ), 20, 4, 4 ],
                ],
                variantSize32: 20,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 5,
              })
              ,
              payloadTypeName: 'Result(TypeResultIndex(2))',
              isNone: false,
              isNumeric: false,
              isBorrowed: false,
              isAsyncValue: false,
              flatCount: 5,
              align32: 4,
              size32: 20,
              stringEncoding: stringEncoding4,
              getReallocFn: undefined,
            }
          });
          
          const hostInjectFn4 = _genFutureHostInjectFn({
            promise: future4,
            stringEncoding: stringEncoding4,
            hostWriteEnd: writeEnd,
          });
          readEnd.setHostInjectFn(hostInjectFn4);
          
          const meta4= {
            isInnermost: futureNestingLevel4 === 0,
            level: futureNestingLevel4,
          };
          
          const innerFuture = future4;
          future4= { };
          future4[NESTED_FUTURE_SYMBOL] = meta4;
          future4.readEndWaitableIdx = readEndWaitableIdx;
          future4.writeEndWaitableIdx = writeEndWaitableIdx;
          future4.futureTableIdx = 1;
          future4.componentIdx = 0;
          future4.then = async (resolve, reject) => {
            let p;
            if (openedCount4 === 0) {
              p = innerFuture;
            } else {
              openedCount4++;
              p = futuresList4[futuresList4.length - (openedCount4+ 1)];
            }
            
            try {
              resolve(await p);
            } catch (err) {
              reject(err);
            }
          };
          
          outermostReadEnd4= readEnd;
          
          futuresList4.push(future4);
          futureNestingLevel4--;
        }
        
        const readEnd4 = outermostReadEnd4;
        
        // TODO: need to *lower* the internal future???
        
        const futureWaitableIdx4 = readEnd4.waitableIdx();
        
        _debugLog('[iface="wasi:filesystem/types@0.3.0", function="[method]descriptor.write-via-stream"][Instruction::Return]', {
          funcName: '[method]descriptor.write-via-stream',
          paramCount: 1,
          async: false,
          postReturn: false
        });
        task.resolve([futureWaitableIdx4]);
        task.exit();
        return futureWaitableIdx4;
      }
      _trampoline27.fnName = 'wasi:filesystem/types@0.3.0#writeViaStream';
      
      const _trampoline28 = function(arg0, arg1) {
        var handle1 = arg0;
        
        var rep2 = handleTable2[(handle1 << 1) + 1] & ~T_FLAG;
        var rsc0 = captureTable2.get(rep2);
        if (!rsc0) {
          rsc0 = Object.create(Descriptor.prototype);
          Object.defineProperty(rsc0, symbolRscHandle, { writable: true, value: handle1});
          Object.defineProperty(rsc0, symbolRscRep, { writable: true, value: rep2});
        }
        
        curResourceBorrows.push(rsc0);
        
        const streamResult3 = streamNewFromLift({
          componentIdx: 0,
          streamTableIdx: 0,
          streamEndWaitableIdx: arg1,
          payloadLiftFn: _liftFlatU8,
          payloadLowerFn: _lowerFlatU8,
          payloadTypeSize32: 1,
          payloadTypeAlign32: 1,
        });
        
        _debugLog('[iface="wasi:filesystem/types@0.3.0", function="[method]descriptor.append-via-stream"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'appendViaStream',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          ret = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => rsc0.appendViaStream(streamResult3)),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        for (const entry of curResourceBorrows) {
          const rsc = entry.rsc ?? entry;
          if (entry.drop) {
            if (rsc[symbolRscHandle]) {
              entry.drop(rsc[symbolRscHandle]);
            }
          }
          rsc[symbolRscHandle] = undefined;
        }
        curResourceBorrows = [];
        
        if (!_isFutureLowerableObject(ret)) {
          _debugLog('[Instruction::FutureLower] object is not a Promise/Thenable', { ret});
          throw new Error('unrecognized future object (not Promise/Thenable)');
        }
        
        const cstate4 = getOrCreateAsyncState(0);
        if (!cstate4) {
          throw new Error(`missing component state for component [0]`);
        }
        
        // TODO(feat): facilitate non utf8 string encoding for lowered futures
        const stringEncoding4= 'utf8';
        
        let outermostReadEnd4;
        let futuresList4= [];
        let future4 = ret;
        let nextFuture4;
        let openedCount4= -1;
        // Lower exactly this future layer. If its payload is another
        // future, elemMeta.lowerFn recursively creates that endpoint.
        let futureNestingLevel4= 0;
        
        while (futureNestingLevel4>= 0) {
          const {
            writeEnd,
            writeEndWaitableIdx,
            readEnd,
            readEndWaitableIdx
          } = createFuture(cstate4, {
            tableIdx: 1,
            elemMeta: {
              liftFn: 
              _liftFlatResult({
                caseMetas: [['ok', null, 0, 0, 0, []],['err', _liftFlatVariant({
                  caseMetas: [['access', null, 0, 0, 0, []],['already', null, 0, 0, 0, []],['bad-descriptor', null, 0, 0, 0, []],['busy', null, 0, 0, 0, []],['deadlock', null, 0, 0, 0, []],['quota', null, 0, 0, 0, []],['exist', null, 0, 0, 0, []],['file-too-large', null, 0, 0, 0, []],['illegal-byte-sequence', null, 0, 0, 0, []],['in-progress', null, 0, 0, 0, []],['interrupted', null, 0, 0, 0, []],['invalid', null, 0, 0, 0, []],['io', null, 0, 0, 0, []],['is-directory', null, 0, 0, 0, []],['loop', null, 0, 0, 0, []],['too-many-links', null, 0, 0, 0, []],['message-size', null, 0, 0, 0, []],['name-too-long', null, 0, 0, 0, []],['no-device', null, 0, 0, 0, []],['no-entry', null, 0, 0, 0, []],['no-lock', null, 0, 0, 0, []],['insufficient-memory', null, 0, 0, 0, []],['insufficient-space', null, 0, 0, 0, []],['not-directory', null, 0, 0, 0, []],['not-empty', null, 0, 0, 0, []],['not-recoverable', null, 0, 0, 0, []],['unsupported', null, 0, 0, 0, []],['no-tty', null, 0, 0, 0, []],['no-such-device', null, 0, 0, 0, []],['overflow', null, 0, 0, 0, []],['not-permitted', null, 0, 0, 0, []],['pipe', null, 0, 0, 0, []],['read-only', null, 0, 0, 0, []],['invalid-seek', null, 0, 0, 0, []],['text-file-busy', null, 0, 0, 0, []],['cross-device', null, 0, 0, 0, []],['other', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4, 3, ['i32','i32','i32']],],
                  variantSize32: 16,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 4,
                  variantPayloadFlatTypes: ['i32','i32','i32'],
                } ), 16, 4, 4, ['i32','i32','i32','i32']],],
                variantSize32: 20,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 5,
                variantPayloadFlatTypes: ['i32','i32','i32','i32'],
              })
              ,
              lowerFn: 
              _lowerFlatResult({
                caseMetas: [
                [ 'ok', null, 20, 4, 4 ],
                [ 'err', _lowerFlatVariant({
                  caseMetas: [[ 'access', null, 0, 0, 0 ],[ 'already', null, 0, 0, 0 ],[ 'bad-descriptor', null, 0, 0, 0 ],[ 'busy', null, 0, 0, 0 ],[ 'deadlock', null, 0, 0, 0 ],[ 'quota', null, 0, 0, 0 ],[ 'exist', null, 0, 0, 0 ],[ 'file-too-large', null, 0, 0, 0 ],[ 'illegal-byte-sequence', null, 0, 0, 0 ],[ 'in-progress', null, 0, 0, 0 ],[ 'interrupted', null, 0, 0, 0 ],[ 'invalid', null, 0, 0, 0 ],[ 'io', null, 0, 0, 0 ],[ 'is-directory', null, 0, 0, 0 ],[ 'loop', null, 0, 0, 0 ],[ 'too-many-links', null, 0, 0, 0 ],[ 'message-size', null, 0, 0, 0 ],[ 'name-too-long', null, 0, 0, 0 ],[ 'no-device', null, 0, 0, 0 ],[ 'no-entry', null, 0, 0, 0 ],[ 'no-lock', null, 0, 0, 0 ],[ 'insufficient-memory', null, 0, 0, 0 ],[ 'insufficient-space', null, 0, 0, 0 ],[ 'not-directory', null, 0, 0, 0 ],[ 'not-empty', null, 0, 0, 0 ],[ 'not-recoverable', null, 0, 0, 0 ],[ 'unsupported', null, 0, 0, 0 ],[ 'no-tty', null, 0, 0, 0 ],[ 'no-such-device', null, 0, 0, 0 ],[ 'overflow', null, 0, 0, 0 ],[ 'not-permitted', null, 0, 0, 0 ],[ 'pipe', null, 0, 0, 0 ],[ 'read-only', null, 0, 0, 0 ],[ 'invalid-seek', null, 0, 0, 0 ],[ 'text-file-busy', null, 0, 0, 0 ],[ 'cross-device', null, 0, 0, 0 ],[ 'other', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4, 3 ],],
                  variantSize32: 16,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 4,
                } ), 20, 4, 4 ],
                ],
                variantSize32: 20,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 5,
              })
              ,
              payloadTypeName: 'Result(TypeResultIndex(2))',
              isNone: false,
              isNumeric: false,
              isBorrowed: false,
              isAsyncValue: false,
              flatCount: 5,
              align32: 4,
              size32: 20,
              stringEncoding: stringEncoding4,
              getReallocFn: undefined,
            }
          });
          
          const hostInjectFn4 = _genFutureHostInjectFn({
            promise: future4,
            stringEncoding: stringEncoding4,
            hostWriteEnd: writeEnd,
          });
          readEnd.setHostInjectFn(hostInjectFn4);
          
          const meta4= {
            isInnermost: futureNestingLevel4 === 0,
            level: futureNestingLevel4,
          };
          
          const innerFuture = future4;
          future4= { };
          future4[NESTED_FUTURE_SYMBOL] = meta4;
          future4.readEndWaitableIdx = readEndWaitableIdx;
          future4.writeEndWaitableIdx = writeEndWaitableIdx;
          future4.futureTableIdx = 1;
          future4.componentIdx = 0;
          future4.then = async (resolve, reject) => {
            let p;
            if (openedCount4 === 0) {
              p = innerFuture;
            } else {
              openedCount4++;
              p = futuresList4[futuresList4.length - (openedCount4+ 1)];
            }
            
            try {
              resolve(await p);
            } catch (err) {
              reject(err);
            }
          };
          
          outermostReadEnd4= readEnd;
          
          futuresList4.push(future4);
          futureNestingLevel4--;
        }
        
        const readEnd4 = outermostReadEnd4;
        
        // TODO: need to *lower* the internal future???
        
        const futureWaitableIdx4 = readEnd4.waitableIdx();
        
        _debugLog('[iface="wasi:filesystem/types@0.3.0", function="[method]descriptor.append-via-stream"][Instruction::Return]', {
          funcName: '[method]descriptor.append-via-stream',
          paramCount: 1,
          async: false,
          postReturn: false
        });
        task.resolve([futureWaitableIdx4]);
        task.exit();
        return futureWaitableIdx4;
      }
      _trampoline28.fnName = 'wasi:filesystem/types@0.3.0#appendViaStream';
      
      const handleTable3 = [T_FLAG, 0];
      handleTable3._createdReps = new Set();
      handleTable3._componentIdx = 0;
      
      
      const captureTable3= new Map();
      let captureCnt3= 0;
      
      HANDLE_TABLES[3] = handleTable3;
      
      const _trampoline29 = function() {
        _debugLog('[iface="wasi:http/types@0.3.0", function="[constructor]fields"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'new Fields',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          ret = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => new Fields()),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        
        if (!(ret instanceof Fields)) {
          throw new TypeError('Resource error: Not a valid \"Fields\" resource.');
        }
        var handle0 = ret[symbolRscHandle];
        if (!handle0) {
          const rep = ret[symbolRscRep] || ++captureCnt3;
          captureTable3.set(rep, ret);
          handle0 = rscTableCreateOwn(handleTable3, rep);
        }
        
        _debugLog('[iface="wasi:http/types@0.3.0", function="[constructor]fields"][Instruction::Return]', {
          funcName: '[constructor]fields',
          paramCount: 1,
          async: false,
          postReturn: false
        });
        task.resolve([handle0]);
        task.exit();
        return handle0;
      }
      _trampoline29.fnName = 'wasi:http/types@0.3.0#new Fields';
      
      const handleTable5 = [T_FLAG, 0];
      handleTable5._createdReps = new Set();
      handleTable5._componentIdx = 0;
      
      
      const captureTable5= new Map();
      let captureCnt5= 0;
      
      HANDLE_TABLES[5] = handleTable5;
      
      const _trampoline30 = function(arg0) {
        var handle1 = arg0;
        
        var rep2 = handleTable5[(handle1 << 1) + 1] & ~T_FLAG;
        var rsc0 = captureTable5.get(rep2);
        if (!rsc0) {
          rsc0 = Object.create(Response.prototype);
          Object.defineProperty(rsc0, symbolRscHandle, { writable: true, value: handle1});
          Object.defineProperty(rsc0, symbolRscRep, { writable: true, value: rep2});
        }
        
        curResourceBorrows.push(rsc0);
        _debugLog('[iface="wasi:http/types@0.3.0", function="[method]response.get-status-code"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'getStatusCode',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          ret = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => rsc0.getStatusCode()),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        for (const entry of curResourceBorrows) {
          const rsc = entry.rsc ?? entry;
          if (entry.drop) {
            if (rsc[symbolRscHandle]) {
              entry.drop(rsc[symbolRscHandle]);
            }
          }
          rsc[symbolRscHandle] = undefined;
        }
        curResourceBorrows = [];
        _debugLog('[iface="wasi:http/types@0.3.0", function="[method]response.get-status-code"][Instruction::Return]', {
          funcName: '[method]response.get-status-code',
          paramCount: 1,
          async: false,
          postReturn: false
        });
        task.resolve([toUint16(ret)]);
        task.exit();
        return toUint16(ret);
      }
      _trampoline30.fnName = 'wasi:http/types@0.3.0#getStatusCode';
      
      const _trampoline35 = async function(arg0) {
        _debugLog('[iface="wasi:clocks/monotonic-clock@0.3.0", function="wait-for"] [Instruction::CallInterface] (async, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: true,
            entryFnName: 'waitFor',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        
        const started = await task.enter({ isHost: hostProvided });
        if (!started) {
          _debugLog('[Instruction::CallInterface] failed to enter task', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
          });
          // (the deadlock detector records why entry was given up on)
          throw task.isErrored() ?? new Error("failed to enter task");
        }
        
        let ret;
        
        
        try {
          ret = await  _withGlobalCurrentTaskMetaAsync({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => {
              const hostRet = waitFor(BigInt.asUintN(64, BigInt(arg0)));
              subtask?.setHostPendingResult(hostRet);
              return hostRet;
            }),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during async call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          return task.completionPromise();
          
        }
        
        _debugLog('[iface="wasi:clocks/monotonic-clock@0.3.0", function="wait-for"][Instruction::AsyncTaskReturn]', {
          funcName: '[task-return]wait-for',
          paramCount: 0,
          componentIdx: 0,
          postReturn: false,
          hostProvided,
        });
        
        if (hostProvided) {
          _debugLog('[Instruction::AsyncTaskReturn] signaling host-provided async return completion', {
            task: task.id(),
            subtask: subtask?.id(),
            result: ret,
          })
          task.resolve([ret]);
          task.exit();
          return ret;
        }
        
        // An async lift without a callback (stackful) is done when its core
        // function returns, but that function returns no values: the result
        // comes only from `task.return`, and returning without having called
        // it traps (`task.exit()` throws in that case).
        if (!task.hasCallback()) {
          if (!task.isResolvedState() && ret !== undefined) {
            // (legacy: a core function that returns its result directly)
            
            task.resolve([ret]);
            task.exit();
            return ret;
          }
          task.exit();
          let taskRes = await task.completionPromise();
          if (task.getErrHandling() === 'throw-result-err') {
            if (typeof taskRes !== 'object') {
              return taskRes;
            }
            if (taskRes.tag === 'err') { throw new ComponentError(taskRes.val);}
            if (taskRes.tag === 'ok') { taskRes = taskRes.val; }
          }
          return taskRes;
        }
        
        const componentState = getOrCreateAsyncState(0);
        if (!componentState) { throw new Error('failed to lookup current component state'); }
        
        queueMicrotask(async (resolve, reject) => {
          try {
            _debugLog("[Instruction::AsyncTaskReturn] starting driver loop", {
              fnName: '[task-return]wait-for',
              componentInstanceIdx: 0,
              taskID: task.id(),
            });
            await _driverLoop({
              componentInstanceIdx: 0,
              componentState,
              task,
              fnName: '[task-return]wait-for',
              isAsync: true,
              callbackResult: ret,
            });
          } catch (err) {
            _debugLog("[Instruction::AsyncTaskReturn] driver loop call failure", { err });
          }
        });
        
        let taskRes = await task.completionPromise();
        if (task.getErrHandling() === 'throw-result-err') {
          if (typeof taskRes !== 'object') {
            return taskRes;
          }
          if (taskRes.tag === 'err') { throw new ComponentError(taskRes.val);}
          if (taskRes.tag === 'ok') { taskRes = taskRes.val; }
        }
        
        return taskRes;
        
      }
      _trampoline35.fnName = 'wasi:clocks/monotonic-clock@0.3.0#waitFor';
      let exports1;
      let memory0;
      let realloc0;
      let realloc0Async;
      
      const _trampoline39 = function(arg0) {
        _debugLog('[iface="wasi:cli/stdin@0.3.0", function="read-via-stream"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'readViaStream',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          ret = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => readViaStream()),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        var [tuple0_0, tuple0_1] = ret;
        
        if (!(symbolAsyncIterator in tuple0_0)
        && !(symbolIterator in tuple0_0)
        && !(tuple0_0 instanceof _PlatformReadableStream)) {
          _debugLog('[Instruction::StreamLower] object with no supported stream protocol', { tuple0_0});
          throw new Error('unrecognized stream object (no supported stream protocol)');
        }
        
        const cstate1 = getOrCreateAsyncState(0);
        if (!cstate1) { throw new Error(`missing component state for component [0]`); }
        
        const { writeEnd: hostWriteEnd1, readEnd: readEnd1 } = createStream(cstate1, {
          tableIdx: 0,
          elemMeta: {
            liftFn: _liftFlatU8,
            lowerFn: _lowerFlatU8,
            payloadTypeName: 'U8',
            isNone: false,
            isNumeric: true,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 1,
            align32: 1,
            size32: 1,
            // TODO(feat): facilitate non utf8 string encoding for lowered streams
            stringEncoding: 'utf8',
            getReallocFn: undefined,
          },
        });
        
        const readFn1 = _genReadFnFromLowerableStream(tuple0_0);
        
        const hostInjectFn1 = _genStreamHostInjectFn({
          readFn: readFn1,
          hostWriteEnd: hostWriteEnd1,
          readEnd: readEnd1,
        });
        readEnd1.setHostInjectFn(hostInjectFn1);
        readEnd1.setHostDropFn(readFn1.drop);
        
        const streamWaitableIdx1 = readEnd1.waitableIdx();
        
        dataView(memory0).setInt32(((arg0 >>> 0)) + 0, streamWaitableIdx1, true);
        
        if (!_isFutureLowerableObject(tuple0_1)) {
          _debugLog('[Instruction::FutureLower] object is not a Promise/Thenable', { tuple0_1});
          throw new Error('unrecognized future object (not Promise/Thenable)');
        }
        
        const cstate2 = getOrCreateAsyncState(0);
        if (!cstate2) {
          throw new Error(`missing component state for component [0]`);
        }
        
        // TODO(feat): facilitate non utf8 string encoding for lowered futures
        const stringEncoding2= 'utf8';
        
        let outermostReadEnd2;
        let futuresList2= [];
        let future2 = tuple0_1;
        let nextFuture2;
        let openedCount2= -1;
        // Lower exactly this future layer. If its payload is another
        // future, elemMeta.lowerFn recursively creates that endpoint.
        let futureNestingLevel2= 0;
        
        while (futureNestingLevel2>= 0) {
          const {
            writeEnd,
            writeEndWaitableIdx,
            readEnd,
            readEndWaitableIdx
          } = createFuture(cstate2, {
            tableIdx: 0,
            elemMeta: {
              liftFn: 
              _liftFlatResult({
                caseMetas: [['ok', null, 0, 0, 0, []],['err', 
                _liftFlatEnum({
                  caseMetas: [['io', null, 1, 1, 1],['illegal-byte-sequence', null, 1, 1, 1],['pipe', null, 1, 1, 1],],
                  variantSize32: 1,
                  variantAlign32: 1,
                  variantPayloadOffset32: 1,
                  variantFlatCount: 1,
                })
                , 1, 1, 1, ['i32']],],
                variantSize32: 2,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
              })
              ,
              lowerFn: 
              _lowerFlatResult({
                caseMetas: [
                [ 'ok', null, 2, 1, 1 ],
                [ 'err', 
                _lowerFlatEnum({
                  caseMetas: [['io', null, 1, 1, 1],['illegal-byte-sequence', null, 1, 1, 1],['pipe', null, 1, 1, 1],],
                  variantSize32: 1,
                  variantAlign32: 1,
                  variantPayloadOffset32: 1,
                  variantFlatCount: 1,
                })
                , 2, 1, 1 ],
                ],
                variantSize32: 2,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 2,
              })
              ,
              payloadTypeName: 'Result(TypeResultIndex(1))',
              isNone: false,
              isNumeric: false,
              isBorrowed: false,
              isAsyncValue: false,
              flatCount: 2,
              align32: 1,
              size32: 2,
              stringEncoding: stringEncoding2,
              getReallocFn: undefined,
            }
          });
          
          const hostInjectFn2 = _genFutureHostInjectFn({
            promise: future2,
            stringEncoding: stringEncoding2,
            hostWriteEnd: writeEnd,
          });
          readEnd.setHostInjectFn(hostInjectFn2);
          
          const meta2= {
            isInnermost: futureNestingLevel2 === 0,
            level: futureNestingLevel2,
          };
          
          const innerFuture = future2;
          future2= { };
          future2[NESTED_FUTURE_SYMBOL] = meta2;
          future2.readEndWaitableIdx = readEndWaitableIdx;
          future2.writeEndWaitableIdx = writeEndWaitableIdx;
          future2.futureTableIdx = 0;
          future2.componentIdx = 0;
          future2.then = async (resolve, reject) => {
            let p;
            if (openedCount2 === 0) {
              p = innerFuture;
            } else {
              openedCount2++;
              p = futuresList2[futuresList2.length - (openedCount2+ 1)];
            }
            
            try {
              resolve(await p);
            } catch (err) {
              reject(err);
            }
          };
          
          outermostReadEnd2= readEnd;
          
          futuresList2.push(future2);
          futureNestingLevel2--;
        }
        
        const readEnd2 = outermostReadEnd2;
        
        // TODO: need to *lower* the internal future???
        
        const futureWaitableIdx2 = readEnd2.waitableIdx();
        
        dataView(memory0).setInt32(((arg0 >>> 0)) + 4, futureWaitableIdx2, true);
        _debugLog('[iface="wasi:cli/stdin@0.3.0", function="read-via-stream"][Instruction::Return]', {
          funcName: 'read-via-stream',
          paramCount: 0,
          async: false,
          postReturn: false
        });
        task.resolve([ret]);
        task.exit();
      }
      _trampoline39.fnName = 'wasi:cli/stdin@0.3.0#readViaStream';
      
      const _trampoline41 = function(arg0, arg1, arg2) {
        var handle1 = arg0;
        
        var rep2 = handleTable2[(handle1 << 1) + 1] & ~T_FLAG;
        var rsc0 = captureTable2.get(rep2);
        if (!rsc0) {
          rsc0 = Object.create(Descriptor.prototype);
          Object.defineProperty(rsc0, symbolRscHandle, { writable: true, value: handle1});
          Object.defineProperty(rsc0, symbolRscRep, { writable: true, value: rep2});
        }
        
        curResourceBorrows.push(rsc0);
        _debugLog('[iface="wasi:filesystem/types@0.3.0", function="[method]descriptor.read-via-stream"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'readViaStream',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          ret = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => rsc0.readViaStream(BigInt.asUintN(64, BigInt(arg1)))),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        for (const entry of curResourceBorrows) {
          const rsc = entry.rsc ?? entry;
          if (entry.drop) {
            if (rsc[symbolRscHandle]) {
              entry.drop(rsc[symbolRscHandle]);
            }
          }
          rsc[symbolRscHandle] = undefined;
        }
        curResourceBorrows = [];
        var [tuple3_0, tuple3_1] = ret;
        
        if (!(symbolAsyncIterator in tuple3_0)
        && !(symbolIterator in tuple3_0)
        && !(tuple3_0 instanceof _PlatformReadableStream)) {
          _debugLog('[Instruction::StreamLower] object with no supported stream protocol', { tuple3_0});
          throw new Error('unrecognized stream object (no supported stream protocol)');
        }
        
        const cstate4 = getOrCreateAsyncState(0);
        if (!cstate4) { throw new Error(`missing component state for component [0]`); }
        
        const { writeEnd: hostWriteEnd4, readEnd: readEnd4 } = createStream(cstate4, {
          tableIdx: 0,
          elemMeta: {
            liftFn: _liftFlatU8,
            lowerFn: _lowerFlatU8,
            payloadTypeName: 'U8',
            isNone: false,
            isNumeric: true,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 1,
            align32: 1,
            size32: 1,
            // TODO(feat): facilitate non utf8 string encoding for lowered streams
            stringEncoding: 'utf8',
            getReallocFn: undefined,
          },
        });
        
        const readFn4 = _genReadFnFromLowerableStream(tuple3_0);
        
        const hostInjectFn4 = _genStreamHostInjectFn({
          readFn: readFn4,
          hostWriteEnd: hostWriteEnd4,
          readEnd: readEnd4,
        });
        readEnd4.setHostInjectFn(hostInjectFn4);
        readEnd4.setHostDropFn(readFn4.drop);
        
        const streamWaitableIdx4 = readEnd4.waitableIdx();
        
        dataView(memory0).setInt32(((arg2 >>> 0)) + 0, streamWaitableIdx4, true);
        
        if (!_isFutureLowerableObject(tuple3_1)) {
          _debugLog('[Instruction::FutureLower] object is not a Promise/Thenable', { tuple3_1});
          throw new Error('unrecognized future object (not Promise/Thenable)');
        }
        
        const cstate5 = getOrCreateAsyncState(0);
        if (!cstate5) {
          throw new Error(`missing component state for component [0]`);
        }
        
        // TODO(feat): facilitate non utf8 string encoding for lowered futures
        const stringEncoding5= 'utf8';
        
        let outermostReadEnd5;
        let futuresList5= [];
        let future5 = tuple3_1;
        let nextFuture5;
        let openedCount5= -1;
        // Lower exactly this future layer. If its payload is another
        // future, elemMeta.lowerFn recursively creates that endpoint.
        let futureNestingLevel5= 0;
        
        while (futureNestingLevel5>= 0) {
          const {
            writeEnd,
            writeEndWaitableIdx,
            readEnd,
            readEndWaitableIdx
          } = createFuture(cstate5, {
            tableIdx: 1,
            elemMeta: {
              liftFn: 
              _liftFlatResult({
                caseMetas: [['ok', null, 0, 0, 0, []],['err', _liftFlatVariant({
                  caseMetas: [['access', null, 0, 0, 0, []],['already', null, 0, 0, 0, []],['bad-descriptor', null, 0, 0, 0, []],['busy', null, 0, 0, 0, []],['deadlock', null, 0, 0, 0, []],['quota', null, 0, 0, 0, []],['exist', null, 0, 0, 0, []],['file-too-large', null, 0, 0, 0, []],['illegal-byte-sequence', null, 0, 0, 0, []],['in-progress', null, 0, 0, 0, []],['interrupted', null, 0, 0, 0, []],['invalid', null, 0, 0, 0, []],['io', null, 0, 0, 0, []],['is-directory', null, 0, 0, 0, []],['loop', null, 0, 0, 0, []],['too-many-links', null, 0, 0, 0, []],['message-size', null, 0, 0, 0, []],['name-too-long', null, 0, 0, 0, []],['no-device', null, 0, 0, 0, []],['no-entry', null, 0, 0, 0, []],['no-lock', null, 0, 0, 0, []],['insufficient-memory', null, 0, 0, 0, []],['insufficient-space', null, 0, 0, 0, []],['not-directory', null, 0, 0, 0, []],['not-empty', null, 0, 0, 0, []],['not-recoverable', null, 0, 0, 0, []],['unsupported', null, 0, 0, 0, []],['no-tty', null, 0, 0, 0, []],['no-such-device', null, 0, 0, 0, []],['overflow', null, 0, 0, 0, []],['not-permitted', null, 0, 0, 0, []],['pipe', null, 0, 0, 0, []],['read-only', null, 0, 0, 0, []],['invalid-seek', null, 0, 0, 0, []],['text-file-busy', null, 0, 0, 0, []],['cross-device', null, 0, 0, 0, []],['other', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4, 3, ['i32','i32','i32']],],
                  variantSize32: 16,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 4,
                  variantPayloadFlatTypes: ['i32','i32','i32'],
                } ), 16, 4, 4, ['i32','i32','i32','i32']],],
                variantSize32: 20,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 5,
                variantPayloadFlatTypes: ['i32','i32','i32','i32'],
              })
              ,
              lowerFn: 
              _lowerFlatResult({
                caseMetas: [
                [ 'ok', null, 20, 4, 4 ],
                [ 'err', _lowerFlatVariant({
                  caseMetas: [[ 'access', null, 0, 0, 0 ],[ 'already', null, 0, 0, 0 ],[ 'bad-descriptor', null, 0, 0, 0 ],[ 'busy', null, 0, 0, 0 ],[ 'deadlock', null, 0, 0, 0 ],[ 'quota', null, 0, 0, 0 ],[ 'exist', null, 0, 0, 0 ],[ 'file-too-large', null, 0, 0, 0 ],[ 'illegal-byte-sequence', null, 0, 0, 0 ],[ 'in-progress', null, 0, 0, 0 ],[ 'interrupted', null, 0, 0, 0 ],[ 'invalid', null, 0, 0, 0 ],[ 'io', null, 0, 0, 0 ],[ 'is-directory', null, 0, 0, 0 ],[ 'loop', null, 0, 0, 0 ],[ 'too-many-links', null, 0, 0, 0 ],[ 'message-size', null, 0, 0, 0 ],[ 'name-too-long', null, 0, 0, 0 ],[ 'no-device', null, 0, 0, 0 ],[ 'no-entry', null, 0, 0, 0 ],[ 'no-lock', null, 0, 0, 0 ],[ 'insufficient-memory', null, 0, 0, 0 ],[ 'insufficient-space', null, 0, 0, 0 ],[ 'not-directory', null, 0, 0, 0 ],[ 'not-empty', null, 0, 0, 0 ],[ 'not-recoverable', null, 0, 0, 0 ],[ 'unsupported', null, 0, 0, 0 ],[ 'no-tty', null, 0, 0, 0 ],[ 'no-such-device', null, 0, 0, 0 ],[ 'overflow', null, 0, 0, 0 ],[ 'not-permitted', null, 0, 0, 0 ],[ 'pipe', null, 0, 0, 0 ],[ 'read-only', null, 0, 0, 0 ],[ 'invalid-seek', null, 0, 0, 0 ],[ 'text-file-busy', null, 0, 0, 0 ],[ 'cross-device', null, 0, 0, 0 ],[ 'other', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4, 3 ],],
                  variantSize32: 16,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 4,
                } ), 20, 4, 4 ],
                ],
                variantSize32: 20,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 5,
              })
              ,
              payloadTypeName: 'Result(TypeResultIndex(2))',
              isNone: false,
              isNumeric: false,
              isBorrowed: false,
              isAsyncValue: false,
              flatCount: 5,
              align32: 4,
              size32: 20,
              stringEncoding: stringEncoding5,
              getReallocFn: undefined,
            }
          });
          
          const hostInjectFn5 = _genFutureHostInjectFn({
            promise: future5,
            stringEncoding: stringEncoding5,
            hostWriteEnd: writeEnd,
          });
          readEnd.setHostInjectFn(hostInjectFn5);
          
          const meta5= {
            isInnermost: futureNestingLevel5 === 0,
            level: futureNestingLevel5,
          };
          
          const innerFuture = future5;
          future5= { };
          future5[NESTED_FUTURE_SYMBOL] = meta5;
          future5.readEndWaitableIdx = readEndWaitableIdx;
          future5.writeEndWaitableIdx = writeEndWaitableIdx;
          future5.futureTableIdx = 1;
          future5.componentIdx = 0;
          future5.then = async (resolve, reject) => {
            let p;
            if (openedCount5 === 0) {
              p = innerFuture;
            } else {
              openedCount5++;
              p = futuresList5[futuresList5.length - (openedCount5+ 1)];
            }
            
            try {
              resolve(await p);
            } catch (err) {
              reject(err);
            }
          };
          
          outermostReadEnd5= readEnd;
          
          futuresList5.push(future5);
          futureNestingLevel5--;
        }
        
        const readEnd5 = outermostReadEnd5;
        
        // TODO: need to *lower* the internal future???
        
        const futureWaitableIdx5 = readEnd5.waitableIdx();
        
        dataView(memory0).setInt32(((arg2 >>> 0)) + 4, futureWaitableIdx5, true);
        _debugLog('[iface="wasi:filesystem/types@0.3.0", function="[method]descriptor.read-via-stream"][Instruction::Return]', {
          funcName: '[method]descriptor.read-via-stream',
          paramCount: 0,
          async: false,
          postReturn: false
        });
        task.resolve([ret]);
        task.exit();
      }
      _trampoline41.fnName = 'wasi:filesystem/types@0.3.0#readViaStream';
      
      const _trampoline42 = async function(arg0, arg1) {
        var handle1 = arg0;
        
        var rep2 = handleTable2[(handle1 << 1) + 1] & ~T_FLAG;
        var rsc0 = captureTable2.get(rep2);
        if (!rsc0) {
          rsc0 = Object.create(Descriptor.prototype);
          Object.defineProperty(rsc0, symbolRscHandle, { writable: true, value: handle1});
          Object.defineProperty(rsc0, symbolRscRep, { writable: true, value: rep2});
        }
        
        curResourceBorrows.push(rsc0);
        _debugLog('[iface="wasi:filesystem/types@0.3.0", function="[method]descriptor.stat"] [Instruction::CallInterface] (async, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: true,
            entryFnName: 'stat',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'result-catch-handler',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        
        const started = await task.enter({ isHost: hostProvided });
        if (!started) {
          _debugLog('[Instruction::CallInterface] failed to enter task', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
          });
          // (the deadlock detector records why entry was given up on)
          throw task.isErrored() ?? new Error("failed to enter task");
        }
        
        let ret;
        
        try {
          const hostRet3 = await  _withGlobalCurrentTaskMetaAsync({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => {
              const hostRet = rsc0.stat();
              subtask?.setHostPendingResult(hostRet);
              return hostRet;
            }),
          })
          ;
          ret = hostRet3 !== null && typeof hostRet3 === 'object' && (hostRet3.tag === 'ok' || hostRet3.tag === 'err')
          ? hostRet3
          : { tag: 'ok', val: hostRet3};
        } catch (e) {
          if (getOrCreateAsyncState(0).markTrapped(e)) { throw e; }
          ret = { tag: 'err', val: getErrorPayload(e) };
        }
        
        for (const entry of curResourceBorrows) {
          const rsc = entry.rsc ?? entry;
          if (entry.drop) {
            if (rsc[symbolRscHandle]) {
              entry.drop(rsc[symbolRscHandle]);
            }
          }
          rsc[symbolRscHandle] = undefined;
        }
        curResourceBorrows = [];
        var variant17 = ret;
        switch (variant17.tag) {
          case 'ok': {
            const e = variant17.val;
            dataView(memory0).setInt8(((arg1 >>> 0)) + 0, 0, true);
            var {type: v4_0, linkCount: v4_1, size: v4_2, dataAccessTimestamp: v4_3, dataModificationTimestamp: v4_4, statusChangeTimestamp: v4_5 } = e;
            var variant7 = v4_0;
            switch (variant7.tag) {
              case 'block-device': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 0, true);
                break;
              }
              case 'character-device': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 1, true);
                break;
              }
              case 'directory': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 2, true);
                break;
              }
              case 'fifo': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 3, true);
                break;
              }
              case 'symbolic-link': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 4, true);
                break;
              }
              case 'regular-file': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 5, true);
                break;
              }
              case 'socket': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 6, true);
                break;
              }
              case 'other': {
                const e = variant7.val;
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 7, true);
                var variant6 = e;
                if (variant6 === null || variant6=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 12, 0, true);
                } else {
                  const e = variant6;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 12, 1, true);
                  
                  var encodeRes = await _utf8AllocateAndEncodeAsync(e, realloc0Async, memory0);
                  var ptr5= encodeRes.ptr;
                  var len5 = encodeRes.len;
                  
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 20, len5, true);
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 16, ptr5, true);
                }
                break;
              }
              default: {
                throw new TypeError(`invalid variant tag value \`${JSON.stringify(variant7.tag)}\` (received \`${variant7}\`) specified for \`DescriptorType\``);
              }
            }
            dataView(memory0).setBigInt64(((arg1 >>> 0)) + 24, toUint64(v4_1), true);
            dataView(memory0).setBigInt64(((arg1 >>> 0)) + 32, toUint64(v4_2), true);
            var variant9 = v4_3;
            if (variant9 === null || variant9=== undefined) {
              dataView(memory0).setInt8(((arg1 >>> 0)) + 40, 0, true);
            } else {
              const e = variant9;
              dataView(memory0).setInt8(((arg1 >>> 0)) + 40, 1, true);
              var {seconds: v8_0, nanoseconds: v8_1 } = e;
              dataView(memory0).setBigInt64(((arg1 >>> 0)) + 48, toInt64(v8_0), true);
              dataView(memory0).setInt32(((arg1 >>> 0)) + 56, toUint32(v8_1), true);
            }
            var variant11 = v4_4;
            if (variant11 === null || variant11=== undefined) {
              dataView(memory0).setInt8(((arg1 >>> 0)) + 64, 0, true);
            } else {
              const e = variant11;
              dataView(memory0).setInt8(((arg1 >>> 0)) + 64, 1, true);
              var {seconds: v10_0, nanoseconds: v10_1 } = e;
              dataView(memory0).setBigInt64(((arg1 >>> 0)) + 72, toInt64(v10_0), true);
              dataView(memory0).setInt32(((arg1 >>> 0)) + 80, toUint32(v10_1), true);
            }
            var variant13 = v4_5;
            if (variant13 === null || variant13=== undefined) {
              dataView(memory0).setInt8(((arg1 >>> 0)) + 88, 0, true);
            } else {
              const e = variant13;
              dataView(memory0).setInt8(((arg1 >>> 0)) + 88, 1, true);
              var {seconds: v12_0, nanoseconds: v12_1 } = e;
              dataView(memory0).setBigInt64(((arg1 >>> 0)) + 96, toInt64(v12_0), true);
              dataView(memory0).setInt32(((arg1 >>> 0)) + 104, toUint32(v12_1), true);
            }
            
            break;
          }
          case 'err': {
            const e = variant17.val;
            dataView(memory0).setInt8(((arg1 >>> 0)) + 0, 1, true);
            var variant16 = e;
            switch (variant16.tag) {
              case 'access': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 0, true);
                break;
              }
              case 'already': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 1, true);
                break;
              }
              case 'bad-descriptor': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 2, true);
                break;
              }
              case 'busy': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 3, true);
                break;
              }
              case 'deadlock': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 4, true);
                break;
              }
              case 'quota': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 5, true);
                break;
              }
              case 'exist': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 6, true);
                break;
              }
              case 'file-too-large': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 7, true);
                break;
              }
              case 'illegal-byte-sequence': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 8, true);
                break;
              }
              case 'in-progress': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 9, true);
                break;
              }
              case 'interrupted': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 10, true);
                break;
              }
              case 'invalid': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 11, true);
                break;
              }
              case 'io': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 12, true);
                break;
              }
              case 'is-directory': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 13, true);
                break;
              }
              case 'loop': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 14, true);
                break;
              }
              case 'too-many-links': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 15, true);
                break;
              }
              case 'message-size': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 16, true);
                break;
              }
              case 'name-too-long': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 17, true);
                break;
              }
              case 'no-device': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 18, true);
                break;
              }
              case 'no-entry': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 19, true);
                break;
              }
              case 'no-lock': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 20, true);
                break;
              }
              case 'insufficient-memory': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 21, true);
                break;
              }
              case 'insufficient-space': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 22, true);
                break;
              }
              case 'not-directory': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 23, true);
                break;
              }
              case 'not-empty': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 24, true);
                break;
              }
              case 'not-recoverable': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 25, true);
                break;
              }
              case 'unsupported': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 26, true);
                break;
              }
              case 'no-tty': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 27, true);
                break;
              }
              case 'no-such-device': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 28, true);
                break;
              }
              case 'overflow': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 29, true);
                break;
              }
              case 'not-permitted': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 30, true);
                break;
              }
              case 'pipe': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 31, true);
                break;
              }
              case 'read-only': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 32, true);
                break;
              }
              case 'invalid-seek': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 33, true);
                break;
              }
              case 'text-file-busy': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 34, true);
                break;
              }
              case 'cross-device': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 35, true);
                break;
              }
              case 'other': {
                const e = variant16.val;
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 36, true);
                var variant15 = e;
                if (variant15 === null || variant15=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 12, 0, true);
                } else {
                  const e = variant15;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 12, 1, true);
                  
                  var encodeRes = await _utf8AllocateAndEncodeAsync(e, realloc0Async, memory0);
                  var ptr14= encodeRes.ptr;
                  var len14 = encodeRes.len;
                  
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 20, len14, true);
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 16, ptr14, true);
                }
                break;
              }
              default: {
                throw new TypeError(`invalid variant tag value \`${JSON.stringify(variant16.tag)}\` (received \`${variant16}\`) specified for \`ErrorCode\``);
              }
            }
            
            break;
          }
          default: {
            _debugLog("ERROR: invalid value (expected result as object with 'tag' member)", { value: variant17, valueType: typeof variant17});
            throw new TypeError('invalid variant specified for result');
          }
        }
        _debugLog('[iface="wasi:filesystem/types@0.3.0", function="[method]descriptor.stat"][Instruction::AsyncTaskReturn]', {
          funcName: '[task-return][method]descriptor.stat',
          paramCount: 0,
          componentIdx: 0,
          postReturn: false,
          hostProvided,
        });
        
        if (hostProvided) {
          _debugLog('[Instruction::AsyncTaskReturn] signaling host-provided async return completion', {
            task: task.id(),
            subtask: subtask?.id(),
            result: ret,
          })
          task.resolve([ret]);
          task.exit();
          return ret;
        }
        
        // An async lift without a callback (stackful) is done when its core
        // function returns, but that function returns no values: the result
        // comes only from `task.return`, and returning without having called
        // it traps (`task.exit()` throws in that case).
        if (!task.hasCallback()) {
          if (!task.isResolvedState() && ret !== undefined) {
            // (legacy: a core function that returns its result directly)
            
            task.resolve([ret]);
            task.exit();
            return ret;
          }
          task.exit();
          let taskRes = await task.completionPromise();
          if (task.getErrHandling() === 'throw-result-err') {
            if (typeof taskRes !== 'object') {
              return taskRes;
            }
            if (taskRes.tag === 'err') { throw new ComponentError(taskRes.val);}
            if (taskRes.tag === 'ok') { taskRes = taskRes.val; }
          }
          return taskRes;
        }
        
        const componentState = getOrCreateAsyncState(0);
        if (!componentState) { throw new Error('failed to lookup current component state'); }
        
        queueMicrotask(async (resolve, reject) => {
          try {
            _debugLog("[Instruction::AsyncTaskReturn] starting driver loop", {
              fnName: '[task-return][method]descriptor.stat',
              componentInstanceIdx: 0,
              taskID: task.id(),
            });
            await _driverLoop({
              componentInstanceIdx: 0,
              componentState,
              task,
              fnName: '[task-return][method]descriptor.stat',
              isAsync: true,
              callbackResult: ret,
            });
          } catch (err) {
            _debugLog("[Instruction::AsyncTaskReturn] driver loop call failure", { err });
          }
        });
        
        let taskRes = await task.completionPromise();
        if (task.getErrHandling() === 'throw-result-err') {
          if (typeof taskRes !== 'object') {
            return taskRes;
          }
          if (taskRes.tag === 'err') { throw new ComponentError(taskRes.val);}
          if (taskRes.tag === 'ok') { taskRes = taskRes.val; }
        }
        
        return taskRes;
        
      }
      _trampoline42.fnName = 'wasi:filesystem/types@0.3.0#stat';
      
      const _trampoline43 = async function(arg0, arg1) {
        var handle1 = dataView(memory0).getInt32(((arg0 >>> 0)) + 0, true);
        
        var rep2 = handleTable2[(handle1 << 1) + 1] & ~T_FLAG;
        var rsc0 = captureTable2.get(rep2);
        if (!rsc0) {
          rsc0 = Object.create(Descriptor.prototype);
          Object.defineProperty(rsc0, symbolRscHandle, { writable: true, value: handle1});
          Object.defineProperty(rsc0, symbolRscRep, { writable: true, value: rep2});
        }
        
        curResourceBorrows.push(rsc0);
        if ((dataView(memory0).getUint8(((arg0 >>> 0)) + 4, true) & 4294967294) !== 0) {
          throw new TypeError('flags have extraneous bits set');
        }
        var flags3 = {
          symlinkFollow: Boolean(dataView(memory0).getUint8(((arg0 >>> 0)) + 4, true) & 1),
        };
        var ptr4 = dataView(memory0).getUint32(((arg0 >>> 0)) + 8, true) >>> 0;
        var len4 = dataView(memory0).getUint32(((arg0 >>> 0)) + 12, true);
        var result4 = TEXT_DECODER_UTF8.decode(new Uint8Array(memory0.buffer, ptr4, len4));
        if ((dataView(memory0).getUint8(((arg0 >>> 0)) + 16, true) & 4294967280) !== 0) {
          throw new TypeError('flags have extraneous bits set');
        }
        var flags5 = {
          create: Boolean(dataView(memory0).getUint8(((arg0 >>> 0)) + 16, true) & 1),
          directory: Boolean(dataView(memory0).getUint8(((arg0 >>> 0)) + 16, true) & 2),
          exclusive: Boolean(dataView(memory0).getUint8(((arg0 >>> 0)) + 16, true) & 4),
          truncate: Boolean(dataView(memory0).getUint8(((arg0 >>> 0)) + 16, true) & 8),
        };
        if ((dataView(memory0).getUint8(((arg0 >>> 0)) + 17, true) & 4294967232) !== 0) {
          throw new TypeError('flags have extraneous bits set');
        }
        var flags6 = {
          read: Boolean(dataView(memory0).getUint8(((arg0 >>> 0)) + 17, true) & 1),
          write: Boolean(dataView(memory0).getUint8(((arg0 >>> 0)) + 17, true) & 2),
          fileIntegritySync: Boolean(dataView(memory0).getUint8(((arg0 >>> 0)) + 17, true) & 4),
          dataIntegritySync: Boolean(dataView(memory0).getUint8(((arg0 >>> 0)) + 17, true) & 8),
          requestedWriteSync: Boolean(dataView(memory0).getUint8(((arg0 >>> 0)) + 17, true) & 16),
          mutateDirectory: Boolean(dataView(memory0).getUint8(((arg0 >>> 0)) + 17, true) & 32),
        };
        _debugLog('[iface="wasi:filesystem/types@0.3.0", function="[method]descriptor.open-at"] [Instruction::CallInterface] (async, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: true,
            entryFnName: 'openAt',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'result-catch-handler',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        
        const started = await task.enter({ isHost: hostProvided });
        if (!started) {
          _debugLog('[Instruction::CallInterface] failed to enter task', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
          });
          // (the deadlock detector records why entry was given up on)
          throw task.isErrored() ?? new Error("failed to enter task");
        }
        
        let ret;
        
        try {
          const hostRet7 = await  _withGlobalCurrentTaskMetaAsync({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => {
              const hostRet = rsc0.openAt(flags3, result4, flags5, flags6);
              subtask?.setHostPendingResult(hostRet);
              return hostRet;
            }),
          })
          ;
          ret = hostRet7 !== null && typeof hostRet7 === 'object' && (hostRet7.tag === 'ok' || hostRet7.tag === 'err')
          ? hostRet7
          : { tag: 'ok', val: hostRet7};
        } catch (e) {
          if (getOrCreateAsyncState(0).markTrapped(e)) { throw e; }
          ret = { tag: 'err', val: getErrorPayload(e) };
        }
        
        for (const entry of curResourceBorrows) {
          const rsc = entry.rsc ?? entry;
          if (entry.drop) {
            if (rsc[symbolRscHandle]) {
              entry.drop(rsc[symbolRscHandle]);
            }
          }
          rsc[symbolRscHandle] = undefined;
        }
        curResourceBorrows = [];
        var variant12 = ret;
        switch (variant12.tag) {
          case 'ok': {
            const e = variant12.val;
            dataView(memory0).setInt8(((arg1 >>> 0)) + 0, 0, true);
            
            if (!(e instanceof Descriptor)) {
              throw new TypeError('Resource error: Not a valid \"Descriptor\" resource.');
            }
            var handle8 = e[symbolRscHandle];
            if (!handle8) {
              const rep = e[symbolRscRep] || ++captureCnt2;
              captureTable2.set(rep, e);
              handle8 = rscTableCreateOwn(handleTable2, rep);
            }
            
            dataView(memory0).setInt32(((arg1 >>> 0)) + 4, handle8, true);
            
            break;
          }
          case 'err': {
            const e = variant12.val;
            dataView(memory0).setInt8(((arg1 >>> 0)) + 0, 1, true);
            var variant11 = e;
            switch (variant11.tag) {
              case 'access': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 0, true);
                break;
              }
              case 'already': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 1, true);
                break;
              }
              case 'bad-descriptor': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 2, true);
                break;
              }
              case 'busy': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 3, true);
                break;
              }
              case 'deadlock': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 4, true);
                break;
              }
              case 'quota': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 5, true);
                break;
              }
              case 'exist': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 6, true);
                break;
              }
              case 'file-too-large': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 7, true);
                break;
              }
              case 'illegal-byte-sequence': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 8, true);
                break;
              }
              case 'in-progress': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 9, true);
                break;
              }
              case 'interrupted': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 10, true);
                break;
              }
              case 'invalid': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 11, true);
                break;
              }
              case 'io': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 12, true);
                break;
              }
              case 'is-directory': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 13, true);
                break;
              }
              case 'loop': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 14, true);
                break;
              }
              case 'too-many-links': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 15, true);
                break;
              }
              case 'message-size': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 16, true);
                break;
              }
              case 'name-too-long': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 17, true);
                break;
              }
              case 'no-device': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 18, true);
                break;
              }
              case 'no-entry': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 19, true);
                break;
              }
              case 'no-lock': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 20, true);
                break;
              }
              case 'insufficient-memory': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 21, true);
                break;
              }
              case 'insufficient-space': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 22, true);
                break;
              }
              case 'not-directory': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 23, true);
                break;
              }
              case 'not-empty': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 24, true);
                break;
              }
              case 'not-recoverable': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 25, true);
                break;
              }
              case 'unsupported': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 26, true);
                break;
              }
              case 'no-tty': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 27, true);
                break;
              }
              case 'no-such-device': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 28, true);
                break;
              }
              case 'overflow': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 29, true);
                break;
              }
              case 'not-permitted': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 30, true);
                break;
              }
              case 'pipe': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 31, true);
                break;
              }
              case 'read-only': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 32, true);
                break;
              }
              case 'invalid-seek': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 33, true);
                break;
              }
              case 'text-file-busy': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 34, true);
                break;
              }
              case 'cross-device': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 35, true);
                break;
              }
              case 'other': {
                const e = variant11.val;
                dataView(memory0).setInt8(((arg1 >>> 0)) + 4, 36, true);
                var variant10 = e;
                if (variant10 === null || variant10=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 0, true);
                } else {
                  const e = variant10;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 1, true);
                  
                  var encodeRes = await _utf8AllocateAndEncodeAsync(e, realloc0Async, memory0);
                  var ptr9= encodeRes.ptr;
                  var len9 = encodeRes.len;
                  
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 16, len9, true);
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 12, ptr9, true);
                }
                break;
              }
              default: {
                throw new TypeError(`invalid variant tag value \`${JSON.stringify(variant11.tag)}\` (received \`${variant11}\`) specified for \`ErrorCode\``);
              }
            }
            
            break;
          }
          default: {
            _debugLog("ERROR: invalid value (expected result as object with 'tag' member)", { value: variant12, valueType: typeof variant12});
            throw new TypeError('invalid variant specified for result');
          }
        }
        _debugLog('[iface="wasi:filesystem/types@0.3.0", function="[method]descriptor.open-at"][Instruction::AsyncTaskReturn]', {
          funcName: '[task-return][method]descriptor.open-at',
          paramCount: 0,
          componentIdx: 0,
          postReturn: false,
          hostProvided,
        });
        
        if (hostProvided) {
          _debugLog('[Instruction::AsyncTaskReturn] signaling host-provided async return completion', {
            task: task.id(),
            subtask: subtask?.id(),
            result: ret,
          })
          task.resolve([ret]);
          task.exit();
          return ret;
        }
        
        // An async lift without a callback (stackful) is done when its core
        // function returns, but that function returns no values: the result
        // comes only from `task.return`, and returning without having called
        // it traps (`task.exit()` throws in that case).
        if (!task.hasCallback()) {
          if (!task.isResolvedState() && ret !== undefined) {
            // (legacy: a core function that returns its result directly)
            
            task.resolve([ret]);
            task.exit();
            return ret;
          }
          task.exit();
          let taskRes = await task.completionPromise();
          if (task.getErrHandling() === 'throw-result-err') {
            if (typeof taskRes !== 'object') {
              return taskRes;
            }
            if (taskRes.tag === 'err') { throw new ComponentError(taskRes.val);}
            if (taskRes.tag === 'ok') { taskRes = taskRes.val; }
          }
          return taskRes;
        }
        
        const componentState = getOrCreateAsyncState(0);
        if (!componentState) { throw new Error('failed to lookup current component state'); }
        
        queueMicrotask(async (resolve, reject) => {
          try {
            _debugLog("[Instruction::AsyncTaskReturn] starting driver loop", {
              fnName: '[task-return][method]descriptor.open-at',
              componentInstanceIdx: 0,
              taskID: task.id(),
            });
            await _driverLoop({
              componentInstanceIdx: 0,
              componentState,
              task,
              fnName: '[task-return][method]descriptor.open-at',
              isAsync: true,
              callbackResult: ret,
            });
          } catch (err) {
            _debugLog("[Instruction::AsyncTaskReturn] driver loop call failure", { err });
          }
        });
        
        let taskRes = await task.completionPromise();
        if (task.getErrHandling() === 'throw-result-err') {
          if (typeof taskRes !== 'object') {
            return taskRes;
          }
          if (taskRes.tag === 'err') { throw new ComponentError(taskRes.val);}
          if (taskRes.tag === 'ok') { taskRes = taskRes.val; }
        }
        
        return taskRes;
        
      }
      _trampoline43.fnName = 'wasi:filesystem/types@0.3.0#openAt';
      
      const handleTable6 = [T_FLAG, 0];
      handleTable6._createdReps = new Set();
      handleTable6._componentIdx = 0;
      
      
      const captureTable6= new Map();
      let captureCnt6= 0;
      
      HANDLE_TABLES[6] = handleTable6;
      
      const handleTable4 = [T_FLAG, 0];
      handleTable4._createdReps = new Set();
      handleTable4._componentIdx = 0;
      
      
      const captureTable4= new Map();
      let captureCnt4= 0;
      
      HANDLE_TABLES[4] = handleTable4;
      
      const _trampoline47 = function(arg0, arg1, arg2, arg3, arg4, arg5, arg6) {
        var handle1 = arg0;
        
        var rep2 = handleTable3[(handle1 << 1) + 1] & ~T_FLAG;
        var rsc0 = captureTable3.get(rep2);
        if (!rsc0) {
          rsc0 = Object.create(Fields.prototype);
          Object.defineProperty(rsc0, symbolRscHandle, { writable: true, value: handle1});
          Object.defineProperty(rsc0, symbolRscRep, { writable: true, value: rep2});
        }
        
        else {
          captureTable3.delete(rep2);
        }
        rscTableRemove(handleTable3, handle1);
        let variant4;
        switch (arg1) {
          case 0: {
            variant4 = undefined;
            break;
          }
          case 1: {
            
            const streamResult3 = streamNewFromLift({
              componentIdx: 0,
              streamTableIdx: 0,
              streamEndWaitableIdx: arg2,
              payloadLiftFn: _liftFlatU8,
              payloadLowerFn: _lowerFlatU8,
              payloadTypeSize32: 1,
              payloadTypeAlign32: 1,
            });
            
            variant4 = streamResult3;
            break;
          }
          default: {
            throw new TypeError('invalid variant discriminant for option');
          }
        }
        
        const futureResult5 = futureNewFromLift({
          componentIdx: 0,
          futureTableIdx: 2,
          futureEndWaitableIdx: arg3,
          payloadLiftFn: 
          _liftFlatResult({
            caseMetas: [['ok', 
            _liftFlatOption({
              caseMetas: [
              ['none', null, 0, 0, 0, [] ],
              ['some', _liftFlatOwn({
                componentIdx: 0,
                tableIdx: 3,
                classNameFn: () => Fields,
                createResourceFn: 
                (handle) => {
                  const rep = handleTable3[(handle << 1) + 1] & ~T_FLAG;
                  let resourceObj = captureTable3.get(rep);
                  if (!resourceObj) {
                    resourceObj = Object.create(Fields.prototype);
                    Object.defineProperty(resourceObj, symbolRscHandle, { writable: true, value: handle });
                    Object.defineProperty(resourceObj, symbolRscRep, { writable: true, value: rep });
                  } else {
                    captureTable3.delete(rep);
                  }
                  rscTableRemove(handleTable3, handle);
                  return resourceObj;
                }
                ,
              })
              , 4, 4, 1, ['i32'] ],
              ],
              variantSize32: 8,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 2,
              variantPayloadFlatTypes: ['i32'],
              payloadMaybeNull: false,
            })
            , 8, 4, 2, ['i32','i32']],['err', _liftFlatVariant({
              caseMetas: [['DNS-timeout', null, 0, 0, 0, []],['DNS-error', _liftFlatRecord({ fieldMetas: [['rcode', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],['infoCode', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU16, 2, 2, 1, ['i32'] ],
                ],
                variantSize32: 4,
                variantAlign32: 2,
                variantPayloadOffset32: 2,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 4, 2],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['destination-not-found', null, 0, 0, 0, []],['destination-unavailable', null, 0, 0, 0, []],['destination-IP-prohibited', null, 0, 0, 0, []],['destination-IP-unroutable', null, 0, 0, 0, []],['connection-refused', null, 0, 0, 0, []],['connection-terminated', null, 0, 0, 0, []],['connection-timeout', null, 0, 0, 0, []],['connection-read-timeout', null, 0, 0, 0, []],['connection-write-timeout', null, 0, 0, 0, []],['connection-limit-reached', null, 0, 0, 0, []],['TLS-protocol-error', null, 0, 0, 0, []],['TLS-certificate-error', null, 0, 0, 0, []],['TLS-alert-received', _liftFlatRecord({ fieldMetas: [['alertId', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU8, 1, 1, 1, ['i32'] ],
                ],
                variantSize32: 2,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 2, 1],['alertMessage', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-request-denied', null, 0, 0, 0, []],['HTTP-request-length-required', null, 0, 0, 0, []],['HTTP-request-body-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                ],
                variantSize32: 16,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i64'],
                payloadMaybeNull: false,
              })
              , 16, 8, 2, ['i32','i64']],['HTTP-request-method-invalid', null, 0, 0, 0, []],['HTTP-request-URI-invalid', null, 0, 0, 0, []],['HTTP-request-URI-too-long', null, 0, 0, 0, []],['HTTP-request-header-section-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4, 2, ['i32','i32']],['HTTP-request-header-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatRecord({ fieldMetas: [['fieldName', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['fieldSize', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32'] ],
                ],
                variantSize32: 24,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 6,
                variantPayloadFlatTypes: ['i32','i32','i32','i32','i32'],
                payloadMaybeNull: false,
              })
              , 24, 4, 6, ['i32','i32','i32','i32','i32','i32']],['HTTP-request-trailer-section-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4, 2, ['i32','i32']],['HTTP-request-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],['fieldSize', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-incomplete', null, 0, 0, 0, []],['HTTP-response-header-section-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4, 2, ['i32','i32']],['HTTP-response-header-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],['fieldSize', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-body-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                ],
                variantSize32: 16,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i64'],
                payloadMaybeNull: false,
              })
              , 16, 8, 2, ['i32','i64']],['HTTP-response-trailer-section-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4, 2, ['i32','i32']],['HTTP-response-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],['fieldSize', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-transfer-coding', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-content-coding', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-timeout', null, 0, 0, 0, []],['HTTP-upgrade-failed', null, 0, 0, 0, []],['HTTP-protocol-error', null, 0, 0, 0, []],['loop-detected', null, 0, 0, 0, []],['configuration-error', null, 0, 0, 0, []],['internal-error', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4, 3, ['i32','i32','i32']],],
              variantSize32: 32,
              variantAlign32: 8,
              variantPayloadOffset32: 8,
              variantFlatCount: 7,
              variantPayloadFlatTypes: ['i32','i64','i32','i32','i32','i32'],
            } ), 32, 8, 7, ['i32','i32','i64','i32','i32','i32','i32']],],
            variantSize32: 40,
            variantAlign32: 8,
            variantPayloadOffset32: 8,
            variantFlatCount: 8,
            variantPayloadFlatTypes: ['i32','i32','i64','i32','i32','i32','i32'],
          })
          ,
          payloadLowerFn: 
          _lowerFlatResult({
            caseMetas: [
            [ 'ok', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatOwn({
                componentIdx: 0,
                tableIdx: 3,
                lowerFn: 
                function lowerImportedOwnedHost_Fields(obj) {
                  if (!(obj instanceof Fields)) {
                    throw new TypeError('Resource error: Not a valid \"Fields\" resource.');
                  }
                  let handle = obj[symbolRscHandle];
                  if (!handle) {
                    const rep = obj[symbolRscRep] || ++captureCnt3;
                    captureTable3.set(rep, obj);
                    handle = rscTableCreateOwn(handleTable3, rep);
                  }
                  return handle;
                }
                ,
              }), 4, 4, 1],
              ],
              variantSize32: 8,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 2,
              payloadMaybeNull: false,
            })
            , 40, 8, 8 ],
            [ 'err', _lowerFlatVariant({
              caseMetas: [[ 'DNS-timeout', null, 0, 0, 0 ],[ 'DNS-error', _lowerFlatRecord({ fieldMetas: [['rcode', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],['infoCode', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU16, 2, 2, 1],
                ],
                variantSize32: 4,
                variantAlign32: 2,
                variantPayloadOffset32: 2,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 4, 2 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'destination-not-found', null, 0, 0, 0 ],[ 'destination-unavailable', null, 0, 0, 0 ],[ 'destination-IP-prohibited', null, 0, 0, 0 ],[ 'destination-IP-unroutable', null, 0, 0, 0 ],[ 'connection-refused', null, 0, 0, 0 ],[ 'connection-terminated', null, 0, 0, 0 ],[ 'connection-timeout', null, 0, 0, 0 ],[ 'connection-read-timeout', null, 0, 0, 0 ],[ 'connection-write-timeout', null, 0, 0, 0 ],[ 'connection-limit-reached', null, 0, 0, 0 ],[ 'TLS-protocol-error', null, 0, 0, 0 ],[ 'TLS-certificate-error', null, 0, 0, 0 ],[ 'TLS-alert-received', _lowerFlatRecord({ fieldMetas: [['alertId', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU8, 1, 1, 1],
                ],
                variantSize32: 2,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 2, 1 ],['alertMessage', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'HTTP-request-denied', null, 0, 0, 0 ],[ 'HTTP-request-length-required', null, 0, 0, 0 ],[ 'HTTP-request-body-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU64, 8, 8, 1],
                ],
                variantSize32: 16,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 16, 8, 2 ],[ 'HTTP-request-method-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-too-long', null, 0, 0, 0 ],[ 'HTTP-request-header-section-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4, 2 ],[ 'HTTP-request-header-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['fieldSize', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5],
                ],
                variantSize32: 24,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 6,
                payloadMaybeNull: false,
              })
              , 24, 4, 6 ],[ 'HTTP-request-trailer-section-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4, 2 ],[ 'HTTP-request-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],['fieldSize', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-incomplete', null, 0, 0, 0 ],[ 'HTTP-response-header-section-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4, 2 ],[ 'HTTP-response-header-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],['fieldSize', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-body-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU64, 8, 8, 1],
                ],
                variantSize32: 16,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 16, 8, 2 ],[ 'HTTP-response-trailer-section-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4, 2 ],[ 'HTTP-response-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],['fieldSize', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-transfer-coding', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4, 3 ],[ 'HTTP-response-content-coding', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4, 3 ],[ 'HTTP-response-timeout', null, 0, 0, 0 ],[ 'HTTP-upgrade-failed', null, 0, 0, 0 ],[ 'HTTP-protocol-error', null, 0, 0, 0 ],[ 'loop-detected', null, 0, 0, 0 ],[ 'configuration-error', null, 0, 0, 0 ],[ 'internal-error', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4, 3 ],],
              variantSize32: 32,
              variantAlign32: 8,
              variantPayloadOffset32: 8,
              variantFlatCount: 7,
            } ), 40, 8, 8 ],
            ],
            variantSize32: 40,
            variantAlign32: 8,
            variantPayloadOffset32: 8,
            variantFlatCount: 8,
          })
          ,
          payloadTypeSize32: 40,
          payloadTypeAlign32: 8,
        });
        
        let variant9;
        switch (arg4) {
          case 0: {
            variant9 = undefined;
            break;
          }
          case 1: {
            var handle7 = arg5;
            
            var rep8 = handleTable6[(handle7 << 1) + 1] & ~T_FLAG;
            var rsc6 = captureTable6.get(rep8);
            if (!rsc6) {
              rsc6 = Object.create(RequestOptions.prototype);
              Object.defineProperty(rsc6, symbolRscHandle, { writable: true, value: handle7});
              Object.defineProperty(rsc6, symbolRscRep, { writable: true, value: rep8});
            }
            
            else {
              captureTable6.delete(rep8);
            }
            rscTableRemove(handleTable6, handle7);
            variant9 = rsc6;
            break;
          }
          default: {
            throw new TypeError('invalid variant discriminant for option');
          }
        }
        _debugLog('[iface="wasi:http/types@0.3.0", function="[static]request.new"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'Request.new',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          ret = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => Request.new(rsc0, variant4, futureResult5, variant9)),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        var [tuple10_0, tuple10_1] = ret;
        
        if (!(tuple10_0 instanceof Request)) {
          throw new TypeError('Resource error: Not a valid \"Request\" resource.');
        }
        var handle11 = tuple10_0[symbolRscHandle];
        if (!handle11) {
          const rep = tuple10_0[symbolRscRep] || ++captureCnt4;
          captureTable4.set(rep, tuple10_0);
          handle11 = rscTableCreateOwn(handleTable4, rep);
        }
        
        dataView(memory0).setInt32(((arg6 >>> 0)) + 0, handle11, true);
        
        if (!_isFutureLowerableObject(tuple10_1)) {
          _debugLog('[Instruction::FutureLower] object is not a Promise/Thenable', { tuple10_1});
          throw new Error('unrecognized future object (not Promise/Thenable)');
        }
        
        const cstate12 = getOrCreateAsyncState(0);
        if (!cstate12) {
          throw new Error(`missing component state for component [0]`);
        }
        
        // TODO(feat): facilitate non utf8 string encoding for lowered futures
        const stringEncoding12= 'utf8';
        
        let outermostReadEnd12;
        let futuresList12= [];
        let future12 = tuple10_1;
        let nextFuture12;
        let openedCount12= -1;
        // Lower exactly this future layer. If its payload is another
        // future, elemMeta.lowerFn recursively creates that endpoint.
        let futureNestingLevel12= 0;
        
        while (futureNestingLevel12>= 0) {
          const {
            writeEnd,
            writeEndWaitableIdx,
            readEnd,
            readEndWaitableIdx
          } = createFuture(cstate12, {
            tableIdx: 3,
            elemMeta: {
              liftFn: 
              _liftFlatResult({
                caseMetas: [['ok', null, 0, 0, 0, []],['err', _liftFlatVariant({
                  caseMetas: [['DNS-timeout', null, 0, 0, 0, []],['DNS-error', _liftFlatRecord({ fieldMetas: [['rcode', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4],['infoCode', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU16, 2, 2, 1, ['i32'] ],
                    ],
                    variantSize32: 4,
                    variantAlign32: 2,
                    variantPayloadOffset32: 2,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 4, 2],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['destination-not-found', null, 0, 0, 0, []],['destination-unavailable', null, 0, 0, 0, []],['destination-IP-prohibited', null, 0, 0, 0, []],['destination-IP-unroutable', null, 0, 0, 0, []],['connection-refused', null, 0, 0, 0, []],['connection-terminated', null, 0, 0, 0, []],['connection-timeout', null, 0, 0, 0, []],['connection-read-timeout', null, 0, 0, 0, []],['connection-write-timeout', null, 0, 0, 0, []],['connection-limit-reached', null, 0, 0, 0, []],['TLS-protocol-error', null, 0, 0, 0, []],['TLS-certificate-error', null, 0, 0, 0, []],['TLS-alert-received', _liftFlatRecord({ fieldMetas: [['alertId', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU8, 1, 1, 1, ['i32'] ],
                    ],
                    variantSize32: 2,
                    variantAlign32: 1,
                    variantPayloadOffset32: 1,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 2, 1],['alertMessage', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-request-denied', null, 0, 0, 0, []],['HTTP-request-length-required', null, 0, 0, 0, []],['HTTP-request-body-size', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                    ],
                    variantSize32: 16,
                    variantAlign32: 8,
                    variantPayloadOffset32: 8,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i64'],
                    payloadMaybeNull: false,
                  })
                  , 16, 8, 2, ['i32','i64']],['HTTP-request-method-invalid', null, 0, 0, 0, []],['HTTP-request-URI-invalid', null, 0, 0, 0, []],['HTTP-request-URI-too-long', null, 0, 0, 0, []],['HTTP-request-header-section-size', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 8, 4, 2, ['i32','i32']],['HTTP-request-header-size', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatRecord({ fieldMetas: [['fieldName', 
                    _liftFlatOption({
                      caseMetas: [
                      ['none', null, 0, 0, 0, [] ],
                      ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                      ],
                      variantSize32: 12,
                      variantAlign32: 4,
                      variantPayloadOffset32: 4,
                      variantFlatCount: 3,
                      variantPayloadFlatTypes: ['i32','i32'],
                      payloadMaybeNull: false,
                    })
                    , 12, 4],['fieldSize', 
                    _liftFlatOption({
                      caseMetas: [
                      ['none', null, 0, 0, 0, [] ],
                      ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                      ],
                      variantSize32: 8,
                      variantAlign32: 4,
                      variantPayloadOffset32: 4,
                      variantFlatCount: 2,
                      variantPayloadFlatTypes: ['i32'],
                      payloadMaybeNull: false,
                    })
                    , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32'] ],
                    ],
                    variantSize32: 24,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 6,
                    variantPayloadFlatTypes: ['i32','i32','i32','i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 24, 4, 6, ['i32','i32','i32','i32','i32','i32']],['HTTP-request-trailer-section-size', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 8, 4, 2, ['i32','i32']],['HTTP-request-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4],['fieldSize', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-incomplete', null, 0, 0, 0, []],['HTTP-response-header-section-size', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 8, 4, 2, ['i32','i32']],['HTTP-response-header-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4],['fieldSize', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-body-size', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                    ],
                    variantSize32: 16,
                    variantAlign32: 8,
                    variantPayloadOffset32: 8,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i64'],
                    payloadMaybeNull: false,
                  })
                  , 16, 8, 2, ['i32','i64']],['HTTP-response-trailer-section-size', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 8, 4, 2, ['i32','i32']],['HTTP-response-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4],['fieldSize', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-transfer-coding', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-content-coding', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-timeout', null, 0, 0, 0, []],['HTTP-upgrade-failed', null, 0, 0, 0, []],['HTTP-protocol-error', null, 0, 0, 0, []],['loop-detected', null, 0, 0, 0, []],['configuration-error', null, 0, 0, 0, []],['internal-error', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4, 3, ['i32','i32','i32']],],
                  variantSize32: 32,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 7,
                  variantPayloadFlatTypes: ['i32','i64','i32','i32','i32','i32'],
                } ), 32, 8, 7, ['i32','i32','i64','i32','i32','i32','i32']],],
                variantSize32: 40,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 8,
                variantPayloadFlatTypes: ['i32','i32','i64','i32','i32','i32','i32'],
              })
              ,
              lowerFn: 
              _lowerFlatResult({
                caseMetas: [
                [ 'ok', null, 40, 8, 8 ],
                [ 'err', _lowerFlatVariant({
                  caseMetas: [[ 'DNS-timeout', null, 0, 0, 0 ],[ 'DNS-error', _lowerFlatRecord({ fieldMetas: [['rcode', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4 ],['infoCode', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU16, 2, 2, 1],
                    ],
                    variantSize32: 4,
                    variantAlign32: 2,
                    variantPayloadOffset32: 2,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 4, 2 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'destination-not-found', null, 0, 0, 0 ],[ 'destination-unavailable', null, 0, 0, 0 ],[ 'destination-IP-prohibited', null, 0, 0, 0 ],[ 'destination-IP-unroutable', null, 0, 0, 0 ],[ 'connection-refused', null, 0, 0, 0 ],[ 'connection-terminated', null, 0, 0, 0 ],[ 'connection-timeout', null, 0, 0, 0 ],[ 'connection-read-timeout', null, 0, 0, 0 ],[ 'connection-write-timeout', null, 0, 0, 0 ],[ 'connection-limit-reached', null, 0, 0, 0 ],[ 'TLS-protocol-error', null, 0, 0, 0 ],[ 'TLS-certificate-error', null, 0, 0, 0 ],[ 'TLS-alert-received', _lowerFlatRecord({ fieldMetas: [['alertId', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU8, 1, 1, 1],
                    ],
                    variantSize32: 2,
                    variantAlign32: 1,
                    variantPayloadOffset32: 1,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 2, 1 ],['alertMessage', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'HTTP-request-denied', null, 0, 0, 0 ],[ 'HTTP-request-length-required', null, 0, 0, 0 ],[ 'HTTP-request-body-size', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU64, 8, 8, 1],
                    ],
                    variantSize32: 16,
                    variantAlign32: 8,
                    variantPayloadOffset32: 8,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 16, 8, 2 ],[ 'HTTP-request-method-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-too-long', null, 0, 0, 0 ],[ 'HTTP-request-header-section-size', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU32, 4, 4, 1],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 8, 4, 2 ],[ 'HTTP-request-header-size', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                    _lowerFlatOption({
                      caseMetas: [
                      [ 'none', null, 0, 0, 0 ],
                      [ 'some', _lowerFlatStringAny, 8, 4, 2],
                      ],
                      variantSize32: 12,
                      variantAlign32: 4,
                      variantPayloadOffset32: 4,
                      variantFlatCount: 3,
                      payloadMaybeNull: false,
                    })
                    , 12, 4 ],['fieldSize', 
                    _lowerFlatOption({
                      caseMetas: [
                      [ 'none', null, 0, 0, 0 ],
                      [ 'some', _lowerFlatU32, 4, 4, 1],
                      ],
                      variantSize32: 8,
                      variantAlign32: 4,
                      variantPayloadOffset32: 4,
                      variantFlatCount: 2,
                      payloadMaybeNull: false,
                    })
                    , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5],
                    ],
                    variantSize32: 24,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 6,
                    payloadMaybeNull: false,
                  })
                  , 24, 4, 6 ],[ 'HTTP-request-trailer-section-size', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU32, 4, 4, 1],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 8, 4, 2 ],[ 'HTTP-request-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4 ],['fieldSize', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU32, 4, 4, 1],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-incomplete', null, 0, 0, 0 ],[ 'HTTP-response-header-section-size', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU32, 4, 4, 1],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 8, 4, 2 ],[ 'HTTP-response-header-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4 ],['fieldSize', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU32, 4, 4, 1],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-body-size', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU64, 8, 8, 1],
                    ],
                    variantSize32: 16,
                    variantAlign32: 8,
                    variantPayloadOffset32: 8,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 16, 8, 2 ],[ 'HTTP-response-trailer-section-size', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU32, 4, 4, 1],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 8, 4, 2 ],[ 'HTTP-response-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4 ],['fieldSize', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU32, 4, 4, 1],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-transfer-coding', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4, 3 ],[ 'HTTP-response-content-coding', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4, 3 ],[ 'HTTP-response-timeout', null, 0, 0, 0 ],[ 'HTTP-upgrade-failed', null, 0, 0, 0 ],[ 'HTTP-protocol-error', null, 0, 0, 0 ],[ 'loop-detected', null, 0, 0, 0 ],[ 'configuration-error', null, 0, 0, 0 ],[ 'internal-error', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4, 3 ],],
                  variantSize32: 32,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 7,
                } ), 40, 8, 8 ],
                ],
                variantSize32: 40,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 8,
              })
              ,
              payloadTypeName: 'Result(TypeResultIndex(6))',
              isNone: false,
              isNumeric: false,
              isBorrowed: false,
              isAsyncValue: false,
              flatCount: 8,
              align32: 8,
              size32: 40,
              stringEncoding: stringEncoding12,
              getReallocFn: undefined,
            }
          });
          
          const hostInjectFn12 = _genFutureHostInjectFn({
            promise: future12,
            stringEncoding: stringEncoding12,
            hostWriteEnd: writeEnd,
          });
          readEnd.setHostInjectFn(hostInjectFn12);
          
          const meta12= {
            isInnermost: futureNestingLevel12 === 0,
            level: futureNestingLevel12,
          };
          
          const innerFuture = future12;
          future12= { };
          future12[NESTED_FUTURE_SYMBOL] = meta12;
          future12.readEndWaitableIdx = readEndWaitableIdx;
          future12.writeEndWaitableIdx = writeEndWaitableIdx;
          future12.futureTableIdx = 3;
          future12.componentIdx = 0;
          future12.then = async (resolve, reject) => {
            let p;
            if (openedCount12 === 0) {
              p = innerFuture;
            } else {
              openedCount12++;
              p = futuresList12[futuresList12.length - (openedCount12+ 1)];
            }
            
            try {
              resolve(await p);
            } catch (err) {
              reject(err);
            }
          };
          
          outermostReadEnd12= readEnd;
          
          futuresList12.push(future12);
          futureNestingLevel12--;
        }
        
        const readEnd12 = outermostReadEnd12;
        
        // TODO: need to *lower* the internal future???
        
        const futureWaitableIdx12 = readEnd12.waitableIdx();
        
        dataView(memory0).setInt32(((arg6 >>> 0)) + 4, futureWaitableIdx12, true);
        _debugLog('[iface="wasi:http/types@0.3.0", function="[static]request.new"][Instruction::Return]', {
          funcName: '[static]request.new',
          paramCount: 0,
          async: false,
          postReturn: false
        });
        task.resolve([ret]);
        task.exit();
      }
      _trampoline47.fnName = 'wasi:http/types@0.3.0#Request.new';
      
      const _trampoline48 = function(arg0, arg1, arg2, arg3) {
        var handle1 = arg0;
        
        var rep2 = handleTable4[(handle1 << 1) + 1] & ~T_FLAG;
        var rsc0 = captureTable4.get(rep2);
        if (!rsc0) {
          rsc0 = Object.create(Request.prototype);
          Object.defineProperty(rsc0, symbolRscHandle, { writable: true, value: handle1});
          Object.defineProperty(rsc0, symbolRscRep, { writable: true, value: rep2});
        }
        
        curResourceBorrows.push(rsc0);
        let variant4;
        switch (arg1) {
          case 0: {
            variant4 = undefined;
            break;
          }
          case 1: {
            var ptr3 = (arg2 >>> 0) >>> 0;
            var len3 = arg3;
            var result3 = TEXT_DECODER_UTF8.decode(new Uint8Array(memory0.buffer, ptr3, len3));
            variant4 = result3;
            break;
          }
          default: {
            throw new TypeError('invalid variant discriminant for option');
          }
        }
        _debugLog('[iface="wasi:http/types@0.3.0", function="[method]request.set-path-with-query"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'setPathWithQuery',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'result-catch-handler',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        try {
          const hostRet5 = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => rsc0.setPathWithQuery(variant4)),
          })
          ;
          ret = hostRet5 !== null && typeof hostRet5 === 'object' && (hostRet5.tag === 'ok' || hostRet5.tag === 'err')
          ? hostRet5
          : { tag: 'ok', val: hostRet5};
        } catch (e) {
          if (getOrCreateAsyncState(0).markTrapped(e)) { throw e; }
          ret = { tag: 'err', val: getErrorPayload(e) };
        }
        
        for (const entry of curResourceBorrows) {
          const rsc = entry.rsc ?? entry;
          if (entry.drop) {
            if (rsc[symbolRscHandle]) {
              entry.drop(rsc[symbolRscHandle]);
            }
          }
          rsc[symbolRscHandle] = undefined;
        }
        curResourceBorrows = [];
        var variant6 = ret;
        let variant6_0;
        switch (variant6.tag) {
          case 'ok': {
            const e = variant6.val;
            variant6_0 = 0;
            
            break;
          }
          case 'err': {
            const e = variant6.val;
            variant6_0 = 1;
            
            break;
          }
          default: {
            _debugLog("ERROR: invalid value (expected result as object with 'tag' member)", { value: variant6, valueType: typeof variant6});
            throw new TypeError('invalid variant specified for result');
          }
        }
        _debugLog('[iface="wasi:http/types@0.3.0", function="[method]request.set-path-with-query"][Instruction::Return]', {
          funcName: '[method]request.set-path-with-query',
          paramCount: 1,
          async: false,
          postReturn: false
        });
        task.resolve([variant6_0]);
        task.exit();
        return variant6_0;
      }
      _trampoline48.fnName = 'wasi:http/types@0.3.0#setPathWithQuery';
      
      const _trampoline49 = function(arg0, arg1, arg2, arg3, arg4) {
        var handle1 = arg0;
        
        var rep2 = handleTable4[(handle1 << 1) + 1] & ~T_FLAG;
        var rsc0 = captureTable4.get(rep2);
        if (!rsc0) {
          rsc0 = Object.create(Request.prototype);
          Object.defineProperty(rsc0, symbolRscHandle, { writable: true, value: handle1});
          Object.defineProperty(rsc0, symbolRscRep, { writable: true, value: rep2});
        }
        
        curResourceBorrows.push(rsc0);
        let variant5;
        switch (arg1) {
          case 0: {
            variant5 = undefined;
            break;
          }
          case 1: {
            let variant4;
            switch (arg2) {
              case 0: {
                variant4= {
                  tag: 'HTTP',
                };
                break;
              }
              case 1: {
                variant4= {
                  tag: 'HTTPS',
                };
                break;
              }
              case 2: {
                var ptr3 = (arg3 >>> 0) >>> 0;
                var len3 = arg4;
                var result3 = TEXT_DECODER_UTF8.decode(new Uint8Array(memory0.buffer, ptr3, len3));
                variant4= {
                  tag: 'other',
                  val: result3
                };
                break;
              }
              default: {
                throw new TypeError('invalid variant discriminant for Scheme');
              }
            }
            variant5 = variant4;
            break;
          }
          default: {
            throw new TypeError('invalid variant discriminant for option');
          }
        }
        _debugLog('[iface="wasi:http/types@0.3.0", function="[method]request.set-scheme"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'setScheme',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'result-catch-handler',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        try {
          const hostRet6 = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => rsc0.setScheme(variant5)),
          })
          ;
          ret = hostRet6 !== null && typeof hostRet6 === 'object' && (hostRet6.tag === 'ok' || hostRet6.tag === 'err')
          ? hostRet6
          : { tag: 'ok', val: hostRet6};
        } catch (e) {
          if (getOrCreateAsyncState(0).markTrapped(e)) { throw e; }
          ret = { tag: 'err', val: getErrorPayload(e) };
        }
        
        for (const entry of curResourceBorrows) {
          const rsc = entry.rsc ?? entry;
          if (entry.drop) {
            if (rsc[symbolRscHandle]) {
              entry.drop(rsc[symbolRscHandle]);
            }
          }
          rsc[symbolRscHandle] = undefined;
        }
        curResourceBorrows = [];
        var variant7 = ret;
        let variant7_0;
        switch (variant7.tag) {
          case 'ok': {
            const e = variant7.val;
            variant7_0 = 0;
            
            break;
          }
          case 'err': {
            const e = variant7.val;
            variant7_0 = 1;
            
            break;
          }
          default: {
            _debugLog("ERROR: invalid value (expected result as object with 'tag' member)", { value: variant7, valueType: typeof variant7});
            throw new TypeError('invalid variant specified for result');
          }
        }
        _debugLog('[iface="wasi:http/types@0.3.0", function="[method]request.set-scheme"][Instruction::Return]', {
          funcName: '[method]request.set-scheme',
          paramCount: 1,
          async: false,
          postReturn: false
        });
        task.resolve([variant7_0]);
        task.exit();
        return variant7_0;
      }
      _trampoline49.fnName = 'wasi:http/types@0.3.0#setScheme';
      
      const _trampoline50 = function(arg0, arg1, arg2, arg3) {
        var handle1 = arg0;
        
        var rep2 = handleTable4[(handle1 << 1) + 1] & ~T_FLAG;
        var rsc0 = captureTable4.get(rep2);
        if (!rsc0) {
          rsc0 = Object.create(Request.prototype);
          Object.defineProperty(rsc0, symbolRscHandle, { writable: true, value: handle1});
          Object.defineProperty(rsc0, symbolRscRep, { writable: true, value: rep2});
        }
        
        curResourceBorrows.push(rsc0);
        let variant4;
        switch (arg1) {
          case 0: {
            variant4 = undefined;
            break;
          }
          case 1: {
            var ptr3 = (arg2 >>> 0) >>> 0;
            var len3 = arg3;
            var result3 = TEXT_DECODER_UTF8.decode(new Uint8Array(memory0.buffer, ptr3, len3));
            variant4 = result3;
            break;
          }
          default: {
            throw new TypeError('invalid variant discriminant for option');
          }
        }
        _debugLog('[iface="wasi:http/types@0.3.0", function="[method]request.set-authority"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'setAuthority',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'result-catch-handler',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        try {
          const hostRet5 = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => rsc0.setAuthority(variant4)),
          })
          ;
          ret = hostRet5 !== null && typeof hostRet5 === 'object' && (hostRet5.tag === 'ok' || hostRet5.tag === 'err')
          ? hostRet5
          : { tag: 'ok', val: hostRet5};
        } catch (e) {
          if (getOrCreateAsyncState(0).markTrapped(e)) { throw e; }
          ret = { tag: 'err', val: getErrorPayload(e) };
        }
        
        for (const entry of curResourceBorrows) {
          const rsc = entry.rsc ?? entry;
          if (entry.drop) {
            if (rsc[symbolRscHandle]) {
              entry.drop(rsc[symbolRscHandle]);
            }
          }
          rsc[symbolRscHandle] = undefined;
        }
        curResourceBorrows = [];
        var variant6 = ret;
        let variant6_0;
        switch (variant6.tag) {
          case 'ok': {
            const e = variant6.val;
            variant6_0 = 0;
            
            break;
          }
          case 'err': {
            const e = variant6.val;
            variant6_0 = 1;
            
            break;
          }
          default: {
            _debugLog("ERROR: invalid value (expected result as object with 'tag' member)", { value: variant6, valueType: typeof variant6});
            throw new TypeError('invalid variant specified for result');
          }
        }
        _debugLog('[iface="wasi:http/types@0.3.0", function="[method]request.set-authority"][Instruction::Return]', {
          funcName: '[method]request.set-authority',
          paramCount: 1,
          async: false,
          postReturn: false
        });
        task.resolve([variant6_0]);
        task.exit();
        return variant6_0;
      }
      _trampoline50.fnName = 'wasi:http/types@0.3.0#setAuthority';
      
      const _trampoline51 = function(arg0, arg1, arg2) {
        var handle1 = arg0;
        
        var rep2 = handleTable5[(handle1 << 1) + 1] & ~T_FLAG;
        var rsc0 = captureTable5.get(rep2);
        if (!rsc0) {
          rsc0 = Object.create(Response.prototype);
          Object.defineProperty(rsc0, symbolRscHandle, { writable: true, value: handle1});
          Object.defineProperty(rsc0, symbolRscRep, { writable: true, value: rep2});
        }
        
        else {
          captureTable5.delete(rep2);
        }
        rscTableRemove(handleTable5, handle1);
        
        const futureResult3 = futureNewFromLift({
          componentIdx: 0,
          futureTableIdx: 3,
          futureEndWaitableIdx: arg1,
          payloadLiftFn: 
          _liftFlatResult({
            caseMetas: [['ok', null, 0, 0, 0, []],['err', _liftFlatVariant({
              caseMetas: [['DNS-timeout', null, 0, 0, 0, []],['DNS-error', _liftFlatRecord({ fieldMetas: [['rcode', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],['infoCode', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU16, 2, 2, 1, ['i32'] ],
                ],
                variantSize32: 4,
                variantAlign32: 2,
                variantPayloadOffset32: 2,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 4, 2],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['destination-not-found', null, 0, 0, 0, []],['destination-unavailable', null, 0, 0, 0, []],['destination-IP-prohibited', null, 0, 0, 0, []],['destination-IP-unroutable', null, 0, 0, 0, []],['connection-refused', null, 0, 0, 0, []],['connection-terminated', null, 0, 0, 0, []],['connection-timeout', null, 0, 0, 0, []],['connection-read-timeout', null, 0, 0, 0, []],['connection-write-timeout', null, 0, 0, 0, []],['connection-limit-reached', null, 0, 0, 0, []],['TLS-protocol-error', null, 0, 0, 0, []],['TLS-certificate-error', null, 0, 0, 0, []],['TLS-alert-received', _liftFlatRecord({ fieldMetas: [['alertId', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU8, 1, 1, 1, ['i32'] ],
                ],
                variantSize32: 2,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 2, 1],['alertMessage', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-request-denied', null, 0, 0, 0, []],['HTTP-request-length-required', null, 0, 0, 0, []],['HTTP-request-body-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                ],
                variantSize32: 16,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i64'],
                payloadMaybeNull: false,
              })
              , 16, 8, 2, ['i32','i64']],['HTTP-request-method-invalid', null, 0, 0, 0, []],['HTTP-request-URI-invalid', null, 0, 0, 0, []],['HTTP-request-URI-too-long', null, 0, 0, 0, []],['HTTP-request-header-section-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4, 2, ['i32','i32']],['HTTP-request-header-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatRecord({ fieldMetas: [['fieldName', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['fieldSize', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32'] ],
                ],
                variantSize32: 24,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 6,
                variantPayloadFlatTypes: ['i32','i32','i32','i32','i32'],
                payloadMaybeNull: false,
              })
              , 24, 4, 6, ['i32','i32','i32','i32','i32','i32']],['HTTP-request-trailer-section-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4, 2, ['i32','i32']],['HTTP-request-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],['fieldSize', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-incomplete', null, 0, 0, 0, []],['HTTP-response-header-section-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4, 2, ['i32','i32']],['HTTP-response-header-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],['fieldSize', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-body-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                ],
                variantSize32: 16,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i64'],
                payloadMaybeNull: false,
              })
              , 16, 8, 2, ['i32','i64']],['HTTP-response-trailer-section-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4, 2, ['i32','i32']],['HTTP-response-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],['fieldSize', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-transfer-coding', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-content-coding', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-timeout', null, 0, 0, 0, []],['HTTP-upgrade-failed', null, 0, 0, 0, []],['HTTP-protocol-error', null, 0, 0, 0, []],['loop-detected', null, 0, 0, 0, []],['configuration-error', null, 0, 0, 0, []],['internal-error', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4, 3, ['i32','i32','i32']],],
              variantSize32: 32,
              variantAlign32: 8,
              variantPayloadOffset32: 8,
              variantFlatCount: 7,
              variantPayloadFlatTypes: ['i32','i64','i32','i32','i32','i32'],
            } ), 32, 8, 7, ['i32','i32','i64','i32','i32','i32','i32']],],
            variantSize32: 40,
            variantAlign32: 8,
            variantPayloadOffset32: 8,
            variantFlatCount: 8,
            variantPayloadFlatTypes: ['i32','i32','i64','i32','i32','i32','i32'],
          })
          ,
          payloadLowerFn: 
          _lowerFlatResult({
            caseMetas: [
            [ 'ok', null, 40, 8, 8 ],
            [ 'err', _lowerFlatVariant({
              caseMetas: [[ 'DNS-timeout', null, 0, 0, 0 ],[ 'DNS-error', _lowerFlatRecord({ fieldMetas: [['rcode', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],['infoCode', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU16, 2, 2, 1],
                ],
                variantSize32: 4,
                variantAlign32: 2,
                variantPayloadOffset32: 2,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 4, 2 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'destination-not-found', null, 0, 0, 0 ],[ 'destination-unavailable', null, 0, 0, 0 ],[ 'destination-IP-prohibited', null, 0, 0, 0 ],[ 'destination-IP-unroutable', null, 0, 0, 0 ],[ 'connection-refused', null, 0, 0, 0 ],[ 'connection-terminated', null, 0, 0, 0 ],[ 'connection-timeout', null, 0, 0, 0 ],[ 'connection-read-timeout', null, 0, 0, 0 ],[ 'connection-write-timeout', null, 0, 0, 0 ],[ 'connection-limit-reached', null, 0, 0, 0 ],[ 'TLS-protocol-error', null, 0, 0, 0 ],[ 'TLS-certificate-error', null, 0, 0, 0 ],[ 'TLS-alert-received', _lowerFlatRecord({ fieldMetas: [['alertId', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU8, 1, 1, 1],
                ],
                variantSize32: 2,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 2, 1 ],['alertMessage', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'HTTP-request-denied', null, 0, 0, 0 ],[ 'HTTP-request-length-required', null, 0, 0, 0 ],[ 'HTTP-request-body-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU64, 8, 8, 1],
                ],
                variantSize32: 16,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 16, 8, 2 ],[ 'HTTP-request-method-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-too-long', null, 0, 0, 0 ],[ 'HTTP-request-header-section-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4, 2 ],[ 'HTTP-request-header-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['fieldSize', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5],
                ],
                variantSize32: 24,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 6,
                payloadMaybeNull: false,
              })
              , 24, 4, 6 ],[ 'HTTP-request-trailer-section-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4, 2 ],[ 'HTTP-request-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],['fieldSize', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-incomplete', null, 0, 0, 0 ],[ 'HTTP-response-header-section-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4, 2 ],[ 'HTTP-response-header-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],['fieldSize', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-body-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU64, 8, 8, 1],
                ],
                variantSize32: 16,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 16, 8, 2 ],[ 'HTTP-response-trailer-section-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4, 2 ],[ 'HTTP-response-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],['fieldSize', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-transfer-coding', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4, 3 ],[ 'HTTP-response-content-coding', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4, 3 ],[ 'HTTP-response-timeout', null, 0, 0, 0 ],[ 'HTTP-upgrade-failed', null, 0, 0, 0 ],[ 'HTTP-protocol-error', null, 0, 0, 0 ],[ 'loop-detected', null, 0, 0, 0 ],[ 'configuration-error', null, 0, 0, 0 ],[ 'internal-error', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4, 3 ],],
              variantSize32: 32,
              variantAlign32: 8,
              variantPayloadOffset32: 8,
              variantFlatCount: 7,
            } ), 40, 8, 8 ],
            ],
            variantSize32: 40,
            variantAlign32: 8,
            variantPayloadOffset32: 8,
            variantFlatCount: 8,
          })
          ,
          payloadTypeSize32: 40,
          payloadTypeAlign32: 8,
        });
        
        _debugLog('[iface="wasi:http/types@0.3.0", function="[static]response.consume-body"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'Response.consumeBody',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          ret = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => Response.consumeBody(rsc0, futureResult3)),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        var [tuple4_0, tuple4_1] = ret;
        
        if (!(symbolAsyncIterator in tuple4_0)
        && !(symbolIterator in tuple4_0)
        && !(tuple4_0 instanceof _PlatformReadableStream)) {
          _debugLog('[Instruction::StreamLower] object with no supported stream protocol', { tuple4_0});
          throw new Error('unrecognized stream object (no supported stream protocol)');
        }
        
        const cstate5 = getOrCreateAsyncState(0);
        if (!cstate5) { throw new Error(`missing component state for component [0]`); }
        
        const { writeEnd: hostWriteEnd5, readEnd: readEnd5 } = createStream(cstate5, {
          tableIdx: 0,
          elemMeta: {
            liftFn: _liftFlatU8,
            lowerFn: _lowerFlatU8,
            payloadTypeName: 'U8',
            isNone: false,
            isNumeric: true,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 1,
            align32: 1,
            size32: 1,
            // TODO(feat): facilitate non utf8 string encoding for lowered streams
            stringEncoding: 'utf8',
            getReallocFn: undefined,
          },
        });
        
        const readFn5 = _genReadFnFromLowerableStream(tuple4_0);
        
        const hostInjectFn5 = _genStreamHostInjectFn({
          readFn: readFn5,
          hostWriteEnd: hostWriteEnd5,
          readEnd: readEnd5,
        });
        readEnd5.setHostInjectFn(hostInjectFn5);
        readEnd5.setHostDropFn(readFn5.drop);
        
        const streamWaitableIdx5 = readEnd5.waitableIdx();
        
        dataView(memory0).setInt32(((arg2 >>> 0)) + 0, streamWaitableIdx5, true);
        
        if (!_isFutureLowerableObject(tuple4_1)) {
          _debugLog('[Instruction::FutureLower] object is not a Promise/Thenable', { tuple4_1});
          throw new Error('unrecognized future object (not Promise/Thenable)');
        }
        
        const cstate6 = getOrCreateAsyncState(0);
        if (!cstate6) {
          throw new Error(`missing component state for component [0]`);
        }
        
        // TODO(feat): facilitate non utf8 string encoding for lowered futures
        const stringEncoding6= 'utf8';
        
        let outermostReadEnd6;
        let futuresList6= [];
        let future6 = tuple4_1;
        let nextFuture6;
        let openedCount6= -1;
        // Lower exactly this future layer. If its payload is another
        // future, elemMeta.lowerFn recursively creates that endpoint.
        let futureNestingLevel6= 0;
        
        while (futureNestingLevel6>= 0) {
          const {
            writeEnd,
            writeEndWaitableIdx,
            readEnd,
            readEndWaitableIdx
          } = createFuture(cstate6, {
            tableIdx: 2,
            elemMeta: {
              liftFn: 
              _liftFlatResult({
                caseMetas: [['ok', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatOwn({
                    componentIdx: 0,
                    tableIdx: 3,
                    classNameFn: () => Fields,
                    createResourceFn: 
                    (handle) => {
                      const rep = handleTable3[(handle << 1) + 1] & ~T_FLAG;
                      let resourceObj = captureTable3.get(rep);
                      if (!resourceObj) {
                        resourceObj = Object.create(Fields.prototype);
                        Object.defineProperty(resourceObj, symbolRscHandle, { writable: true, value: handle });
                        Object.defineProperty(resourceObj, symbolRscRep, { writable: true, value: rep });
                      } else {
                        captureTable3.delete(rep);
                      }
                      rscTableRemove(handleTable3, handle);
                      return resourceObj;
                    }
                    ,
                  })
                  , 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4, 2, ['i32','i32']],['err', _liftFlatVariant({
                  caseMetas: [['DNS-timeout', null, 0, 0, 0, []],['DNS-error', _liftFlatRecord({ fieldMetas: [['rcode', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4],['infoCode', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU16, 2, 2, 1, ['i32'] ],
                    ],
                    variantSize32: 4,
                    variantAlign32: 2,
                    variantPayloadOffset32: 2,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 4, 2],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['destination-not-found', null, 0, 0, 0, []],['destination-unavailable', null, 0, 0, 0, []],['destination-IP-prohibited', null, 0, 0, 0, []],['destination-IP-unroutable', null, 0, 0, 0, []],['connection-refused', null, 0, 0, 0, []],['connection-terminated', null, 0, 0, 0, []],['connection-timeout', null, 0, 0, 0, []],['connection-read-timeout', null, 0, 0, 0, []],['connection-write-timeout', null, 0, 0, 0, []],['connection-limit-reached', null, 0, 0, 0, []],['TLS-protocol-error', null, 0, 0, 0, []],['TLS-certificate-error', null, 0, 0, 0, []],['TLS-alert-received', _liftFlatRecord({ fieldMetas: [['alertId', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU8, 1, 1, 1, ['i32'] ],
                    ],
                    variantSize32: 2,
                    variantAlign32: 1,
                    variantPayloadOffset32: 1,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 2, 1],['alertMessage', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-request-denied', null, 0, 0, 0, []],['HTTP-request-length-required', null, 0, 0, 0, []],['HTTP-request-body-size', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                    ],
                    variantSize32: 16,
                    variantAlign32: 8,
                    variantPayloadOffset32: 8,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i64'],
                    payloadMaybeNull: false,
                  })
                  , 16, 8, 2, ['i32','i64']],['HTTP-request-method-invalid', null, 0, 0, 0, []],['HTTP-request-URI-invalid', null, 0, 0, 0, []],['HTTP-request-URI-too-long', null, 0, 0, 0, []],['HTTP-request-header-section-size', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 8, 4, 2, ['i32','i32']],['HTTP-request-header-size', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatRecord({ fieldMetas: [['fieldName', 
                    _liftFlatOption({
                      caseMetas: [
                      ['none', null, 0, 0, 0, [] ],
                      ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                      ],
                      variantSize32: 12,
                      variantAlign32: 4,
                      variantPayloadOffset32: 4,
                      variantFlatCount: 3,
                      variantPayloadFlatTypes: ['i32','i32'],
                      payloadMaybeNull: false,
                    })
                    , 12, 4],['fieldSize', 
                    _liftFlatOption({
                      caseMetas: [
                      ['none', null, 0, 0, 0, [] ],
                      ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                      ],
                      variantSize32: 8,
                      variantAlign32: 4,
                      variantPayloadOffset32: 4,
                      variantFlatCount: 2,
                      variantPayloadFlatTypes: ['i32'],
                      payloadMaybeNull: false,
                    })
                    , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32'] ],
                    ],
                    variantSize32: 24,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 6,
                    variantPayloadFlatTypes: ['i32','i32','i32','i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 24, 4, 6, ['i32','i32','i32','i32','i32','i32']],['HTTP-request-trailer-section-size', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 8, 4, 2, ['i32','i32']],['HTTP-request-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4],['fieldSize', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-incomplete', null, 0, 0, 0, []],['HTTP-response-header-section-size', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 8, 4, 2, ['i32','i32']],['HTTP-response-header-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4],['fieldSize', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-body-size', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                    ],
                    variantSize32: 16,
                    variantAlign32: 8,
                    variantPayloadOffset32: 8,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i64'],
                    payloadMaybeNull: false,
                  })
                  , 16, 8, 2, ['i32','i64']],['HTTP-response-trailer-section-size', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 8, 4, 2, ['i32','i32']],['HTTP-response-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4],['fieldSize', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-transfer-coding', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-content-coding', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-timeout', null, 0, 0, 0, []],['HTTP-upgrade-failed', null, 0, 0, 0, []],['HTTP-protocol-error', null, 0, 0, 0, []],['loop-detected', null, 0, 0, 0, []],['configuration-error', null, 0, 0, 0, []],['internal-error', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4, 3, ['i32','i32','i32']],],
                  variantSize32: 32,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 7,
                  variantPayloadFlatTypes: ['i32','i64','i32','i32','i32','i32'],
                } ), 32, 8, 7, ['i32','i32','i64','i32','i32','i32','i32']],],
                variantSize32: 40,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 8,
                variantPayloadFlatTypes: ['i32','i32','i64','i32','i32','i32','i32'],
              })
              ,
              lowerFn: 
              _lowerFlatResult({
                caseMetas: [
                [ 'ok', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatOwn({
                    componentIdx: 0,
                    tableIdx: 3,
                    lowerFn: 
                    function lowerImportedOwnedHost_Fields(obj) {
                      if (!(obj instanceof Fields)) {
                        throw new TypeError('Resource error: Not a valid \"Fields\" resource.');
                      }
                      let handle = obj[symbolRscHandle];
                      if (!handle) {
                        const rep = obj[symbolRscRep] || ++captureCnt3;
                        captureTable3.set(rep, obj);
                        handle = rscTableCreateOwn(handleTable3, rep);
                      }
                      return handle;
                    }
                    ,
                  }), 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 40, 8, 8 ],
                [ 'err', _lowerFlatVariant({
                  caseMetas: [[ 'DNS-timeout', null, 0, 0, 0 ],[ 'DNS-error', _lowerFlatRecord({ fieldMetas: [['rcode', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4 ],['infoCode', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU16, 2, 2, 1],
                    ],
                    variantSize32: 4,
                    variantAlign32: 2,
                    variantPayloadOffset32: 2,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 4, 2 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'destination-not-found', null, 0, 0, 0 ],[ 'destination-unavailable', null, 0, 0, 0 ],[ 'destination-IP-prohibited', null, 0, 0, 0 ],[ 'destination-IP-unroutable', null, 0, 0, 0 ],[ 'connection-refused', null, 0, 0, 0 ],[ 'connection-terminated', null, 0, 0, 0 ],[ 'connection-timeout', null, 0, 0, 0 ],[ 'connection-read-timeout', null, 0, 0, 0 ],[ 'connection-write-timeout', null, 0, 0, 0 ],[ 'connection-limit-reached', null, 0, 0, 0 ],[ 'TLS-protocol-error', null, 0, 0, 0 ],[ 'TLS-certificate-error', null, 0, 0, 0 ],[ 'TLS-alert-received', _lowerFlatRecord({ fieldMetas: [['alertId', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU8, 1, 1, 1],
                    ],
                    variantSize32: 2,
                    variantAlign32: 1,
                    variantPayloadOffset32: 1,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 2, 1 ],['alertMessage', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'HTTP-request-denied', null, 0, 0, 0 ],[ 'HTTP-request-length-required', null, 0, 0, 0 ],[ 'HTTP-request-body-size', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU64, 8, 8, 1],
                    ],
                    variantSize32: 16,
                    variantAlign32: 8,
                    variantPayloadOffset32: 8,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 16, 8, 2 ],[ 'HTTP-request-method-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-too-long', null, 0, 0, 0 ],[ 'HTTP-request-header-section-size', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU32, 4, 4, 1],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 8, 4, 2 ],[ 'HTTP-request-header-size', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                    _lowerFlatOption({
                      caseMetas: [
                      [ 'none', null, 0, 0, 0 ],
                      [ 'some', _lowerFlatStringAny, 8, 4, 2],
                      ],
                      variantSize32: 12,
                      variantAlign32: 4,
                      variantPayloadOffset32: 4,
                      variantFlatCount: 3,
                      payloadMaybeNull: false,
                    })
                    , 12, 4 ],['fieldSize', 
                    _lowerFlatOption({
                      caseMetas: [
                      [ 'none', null, 0, 0, 0 ],
                      [ 'some', _lowerFlatU32, 4, 4, 1],
                      ],
                      variantSize32: 8,
                      variantAlign32: 4,
                      variantPayloadOffset32: 4,
                      variantFlatCount: 2,
                      payloadMaybeNull: false,
                    })
                    , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5],
                    ],
                    variantSize32: 24,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 6,
                    payloadMaybeNull: false,
                  })
                  , 24, 4, 6 ],[ 'HTTP-request-trailer-section-size', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU32, 4, 4, 1],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 8, 4, 2 ],[ 'HTTP-request-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4 ],['fieldSize', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU32, 4, 4, 1],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-incomplete', null, 0, 0, 0 ],[ 'HTTP-response-header-section-size', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU32, 4, 4, 1],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 8, 4, 2 ],[ 'HTTP-response-header-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4 ],['fieldSize', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU32, 4, 4, 1],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-body-size', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU64, 8, 8, 1],
                    ],
                    variantSize32: 16,
                    variantAlign32: 8,
                    variantPayloadOffset32: 8,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 16, 8, 2 ],[ 'HTTP-response-trailer-section-size', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU32, 4, 4, 1],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 8, 4, 2 ],[ 'HTTP-response-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4 ],['fieldSize', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU32, 4, 4, 1],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-transfer-coding', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4, 3 ],[ 'HTTP-response-content-coding', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4, 3 ],[ 'HTTP-response-timeout', null, 0, 0, 0 ],[ 'HTTP-upgrade-failed', null, 0, 0, 0 ],[ 'HTTP-protocol-error', null, 0, 0, 0 ],[ 'loop-detected', null, 0, 0, 0 ],[ 'configuration-error', null, 0, 0, 0 ],[ 'internal-error', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4, 3 ],],
                  variantSize32: 32,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 7,
                } ), 40, 8, 8 ],
                ],
                variantSize32: 40,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 8,
              })
              ,
              payloadTypeName: 'Result(TypeResultIndex(5))',
              isNone: false,
              isNumeric: false,
              isBorrowed: false,
              isAsyncValue: false,
              flatCount: 8,
              align32: 8,
              size32: 40,
              stringEncoding: stringEncoding6,
              getReallocFn: undefined,
            }
          });
          
          const hostInjectFn6 = _genFutureHostInjectFn({
            promise: future6,
            stringEncoding: stringEncoding6,
            hostWriteEnd: writeEnd,
          });
          readEnd.setHostInjectFn(hostInjectFn6);
          
          const meta6= {
            isInnermost: futureNestingLevel6 === 0,
            level: futureNestingLevel6,
          };
          
          const innerFuture = future6;
          future6= { };
          future6[NESTED_FUTURE_SYMBOL] = meta6;
          future6.readEndWaitableIdx = readEndWaitableIdx;
          future6.writeEndWaitableIdx = writeEndWaitableIdx;
          future6.futureTableIdx = 2;
          future6.componentIdx = 0;
          future6.then = async (resolve, reject) => {
            let p;
            if (openedCount6 === 0) {
              p = innerFuture;
            } else {
              openedCount6++;
              p = futuresList6[futuresList6.length - (openedCount6+ 1)];
            }
            
            try {
              resolve(await p);
            } catch (err) {
              reject(err);
            }
          };
          
          outermostReadEnd6= readEnd;
          
          futuresList6.push(future6);
          futureNestingLevel6--;
        }
        
        const readEnd6 = outermostReadEnd6;
        
        // TODO: need to *lower* the internal future???
        
        const futureWaitableIdx6 = readEnd6.waitableIdx();
        
        dataView(memory0).setInt32(((arg2 >>> 0)) + 4, futureWaitableIdx6, true);
        _debugLog('[iface="wasi:http/types@0.3.0", function="[static]response.consume-body"][Instruction::Return]', {
          funcName: '[static]response.consume-body',
          paramCount: 0,
          async: false,
          postReturn: false
        });
        task.resolve([ret]);
        task.exit();
      }
      _trampoline51.fnName = 'wasi:http/types@0.3.0#Response.consumeBody';
      
      const _trampoline54 = function(arg0) {
        _debugLog('[iface="wasi:cli/environment@0.3.0", function="get-environment"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'getEnvironment',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          ret = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => getEnvironment()),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        var vec3 = ret;
        var len3 = vec3.length;
        var result3 = realloc0(0, 0, 4, len3 * 16);
        if (result3 < 0 || len3 < 0 || len3 > 16777215 || result3 > memory0.buffer.byteLength || len3 > Math.floor((memory0.buffer.byteLength - result3) / 16)) throw new WebAssemblyRuntimeError('wasm trap: out of bounds memory access');
        for (let i = 0; i < vec3.length; i++) {
          const e = vec3[i];
          const base = result3 + i * 16;var [tuple0_0, tuple0_1] = e;
          
          var encodeRes = _utf8AllocateAndEncode(tuple0_0, realloc0, memory0);
          var ptr1= encodeRes.ptr;
          var len1 = encodeRes.len;
          
          dataView(memory0).setUint32((base) + 4, len1, true);
          dataView(memory0).setUint32((base) + 0, ptr1, true);
          
          var encodeRes = _utf8AllocateAndEncode(tuple0_1, realloc0, memory0);
          var ptr2= encodeRes.ptr;
          var len2 = encodeRes.len;
          
          dataView(memory0).setUint32((base) + 12, len2, true);
          dataView(memory0).setUint32((base) + 8, ptr2, true);
        }
        dataView(memory0).setUint32(((arg0 >>> 0)) + 4, len3, true);
        dataView(memory0).setUint32(((arg0 >>> 0)) + 0, result3, true);
        _debugLog('[iface="wasi:cli/environment@0.3.0", function="get-environment"][Instruction::Return]', {
          funcName: 'get-environment',
          paramCount: 0,
          async: false,
          postReturn: false
        });
        task.resolve([ret]);
        task.exit();
      }
      _trampoline54.fnName = 'wasi:cli/environment@0.3.0#getEnvironment';
      
      const _trampoline55 = function(arg0) {
        _debugLog('[iface="wasi:cli/environment@0.3.0", function="get-arguments"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'getArguments',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          ret = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => getArguments()),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        var vec1 = ret;
        var len1 = vec1.length;
        var result1 = realloc0(0, 0, 4, len1 * 8);
        if (result1 < 0 || len1 < 0 || len1 > 33554431 || result1 > memory0.buffer.byteLength || len1 > Math.floor((memory0.buffer.byteLength - result1) / 8)) throw new WebAssemblyRuntimeError('wasm trap: out of bounds memory access');
        for (let i = 0; i < vec1.length; i++) {
          const e = vec1[i];
          const base = result1 + i * 8;
          var encodeRes = _utf8AllocateAndEncode(e, realloc0, memory0);
          var ptr0= encodeRes.ptr;
          var len0 = encodeRes.len;
          
          dataView(memory0).setUint32((base) + 4, len0, true);
          dataView(memory0).setUint32((base) + 0, ptr0, true);
        }
        dataView(memory0).setUint32(((arg0 >>> 0)) + 4, len1, true);
        dataView(memory0).setUint32(((arg0 >>> 0)) + 0, result1, true);
        _debugLog('[iface="wasi:cli/environment@0.3.0", function="get-arguments"][Instruction::Return]', {
          funcName: 'get-arguments',
          paramCount: 0,
          async: false,
          postReturn: false
        });
        task.resolve([ret]);
        task.exit();
      }
      _trampoline55.fnName = 'wasi:cli/environment@0.3.0#getArguments';
      
      const _trampoline56 = function(arg0) {
        _debugLog('[iface="wasi:cli/environment@0.3.0", function="get-initial-cwd"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'getInitialCwd',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          ret = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => getInitialCwd()),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        var variant1 = ret;
        if (variant1 === null || variant1=== undefined) {
          dataView(memory0).setInt8(((arg0 >>> 0)) + 0, 0, true);
        } else {
          const e = variant1;
          dataView(memory0).setInt8(((arg0 >>> 0)) + 0, 1, true);
          
          var encodeRes = _utf8AllocateAndEncode(e, realloc0, memory0);
          var ptr0= encodeRes.ptr;
          var len0 = encodeRes.len;
          
          dataView(memory0).setUint32(((arg0 >>> 0)) + 8, len0, true);
          dataView(memory0).setUint32(((arg0 >>> 0)) + 4, ptr0, true);
        }
        _debugLog('[iface="wasi:cli/environment@0.3.0", function="get-initial-cwd"][Instruction::Return]', {
          funcName: 'get-initial-cwd',
          paramCount: 0,
          async: false,
          postReturn: false
        });
        task.resolve([ret]);
        task.exit();
      }
      _trampoline56.fnName = 'wasi:cli/environment@0.3.0#getInitialCwd';
      
      const _trampoline57 = function(arg0) {
        _debugLog('[iface="wasi:filesystem/preopens@0.3.0", function="get-directories"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'getDirectories',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          ret = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => getDirectories()),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        var vec3 = ret;
        var len3 = vec3.length;
        var result3 = realloc0(0, 0, 4, len3 * 12);
        if (result3 < 0 || len3 < 0 || len3 > 22369621 || result3 > memory0.buffer.byteLength || len3 > Math.floor((memory0.buffer.byteLength - result3) / 12)) throw new WebAssemblyRuntimeError('wasm trap: out of bounds memory access');
        for (let i = 0; i < vec3.length; i++) {
          const e = vec3[i];
          const base = result3 + i * 12;var [tuple0_0, tuple0_1] = e;
          
          if (!(tuple0_0 instanceof Descriptor)) {
            throw new TypeError('Resource error: Not a valid \"Descriptor\" resource.');
          }
          var handle1 = tuple0_0[symbolRscHandle];
          if (!handle1) {
            const rep = tuple0_0[symbolRscRep] || ++captureCnt2;
            captureTable2.set(rep, tuple0_0);
            handle1 = rscTableCreateOwn(handleTable2, rep);
          }
          
          dataView(memory0).setInt32((base) + 0, handle1, true);
          
          var encodeRes = _utf8AllocateAndEncode(tuple0_1, realloc0, memory0);
          var ptr2= encodeRes.ptr;
          var len2 = encodeRes.len;
          
          dataView(memory0).setUint32((base) + 8, len2, true);
          dataView(memory0).setUint32((base) + 4, ptr2, true);
        }
        dataView(memory0).setUint32(((arg0 >>> 0)) + 4, len3, true);
        dataView(memory0).setUint32(((arg0 >>> 0)) + 0, result3, true);
        _debugLog('[iface="wasi:filesystem/preopens@0.3.0", function="get-directories"][Instruction::Return]', {
          funcName: 'get-directories',
          paramCount: 0,
          async: false,
          postReturn: false
        });
        task.resolve([ret]);
        task.exit();
      }
      _trampoline57.fnName = 'wasi:filesystem/preopens@0.3.0#getDirectories';
      
      const _trampoline58 = async function(arg0, arg1) {
        var handle1 = arg0;
        
        var rep2 = handleTable4[(handle1 << 1) + 1] & ~T_FLAG;
        var rsc0 = captureTable4.get(rep2);
        if (!rsc0) {
          rsc0 = Object.create(Request.prototype);
          Object.defineProperty(rsc0, symbolRscHandle, { writable: true, value: handle1});
          Object.defineProperty(rsc0, symbolRscRep, { writable: true, value: rep2});
        }
        
        else {
          captureTable4.delete(rep2);
        }
        rscTableRemove(handleTable4, handle1);
        _debugLog('[iface="wasi:http/client@0.3.0", function="send"] [Instruction::CallInterface] (async, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: true,
            entryFnName: 'send',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'result-catch-handler',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        
        const started = await task.enter({ isHost: hostProvided });
        if (!started) {
          _debugLog('[Instruction::CallInterface] failed to enter task', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
          });
          // (the deadlock detector records why entry was given up on)
          throw task.isErrored() ?? new Error("failed to enter task");
        }
        
        let ret;
        
        try {
          const hostRet3 = await  _withGlobalCurrentTaskMetaAsync({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => {
              const hostRet = send(rsc0);
              subtask?.setHostPendingResult(hostRet);
              return hostRet;
            }),
          })
          ;
          ret = hostRet3 !== null && typeof hostRet3 === 'object' && (hostRet3.tag === 'ok' || hostRet3.tag === 'err')
          ? hostRet3
          : { tag: 'ok', val: hostRet3};
        } catch (e) {
          if (getOrCreateAsyncState(0).markTrapped(e)) { throw e; }
          ret = { tag: 'err', val: getErrorPayload(e) };
        }
        
        var variant43 = ret;
        switch (variant43.tag) {
          case 'ok': {
            const e = variant43.val;
            dataView(memory0).setInt8(((arg1 >>> 0)) + 0, 0, true);
            
            if (!(e instanceof Response)) {
              throw new TypeError('Resource error: Not a valid \"Response\" resource.');
            }
            var handle4 = e[symbolRscHandle];
            if (!handle4) {
              const rep = e[symbolRscRep] || ++captureCnt5;
              captureTable5.set(rep, e);
              handle4 = rscTableCreateOwn(handleTable5, rep);
            }
            
            dataView(memory0).setInt32(((arg1 >>> 0)) + 8, handle4, true);
            
            break;
          }
          case 'err': {
            const e = variant43.val;
            dataView(memory0).setInt8(((arg1 >>> 0)) + 0, 1, true);
            var variant42 = e;
            switch (variant42.tag) {
              case 'DNS-timeout': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 0, true);
                break;
              }
              case 'DNS-error': {
                const e = variant42.val;
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 1, true);
                var {rcode: v5_0, infoCode: v5_1 } = e;
                var variant7 = v5_0;
                if (variant7 === null || variant7=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 0, true);
                } else {
                  const e = variant7;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 1, true);
                  
                  var encodeRes = await _utf8AllocateAndEncodeAsync(e, realloc0Async, memory0);
                  var ptr6= encodeRes.ptr;
                  var len6 = encodeRes.len;
                  
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 24, len6, true);
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 20, ptr6, true);
                }
                var variant8 = v5_1;
                if (variant8 === null || variant8=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 28, 0, true);
                } else {
                  const e = variant8;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 28, 1, true);
                  dataView(memory0).setInt16(((arg1 >>> 0)) + 30, toUint16(e), true);
                }
                break;
              }
              case 'destination-not-found': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 2, true);
                break;
              }
              case 'destination-unavailable': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 3, true);
                break;
              }
              case 'destination-IP-prohibited': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 4, true);
                break;
              }
              case 'destination-IP-unroutable': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 5, true);
                break;
              }
              case 'connection-refused': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 6, true);
                break;
              }
              case 'connection-terminated': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 7, true);
                break;
              }
              case 'connection-timeout': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 8, true);
                break;
              }
              case 'connection-read-timeout': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 9, true);
                break;
              }
              case 'connection-write-timeout': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 10, true);
                break;
              }
              case 'connection-limit-reached': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 11, true);
                break;
              }
              case 'TLS-protocol-error': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 12, true);
                break;
              }
              case 'TLS-certificate-error': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 13, true);
                break;
              }
              case 'TLS-alert-received': {
                const e = variant42.val;
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 14, true);
                var {alertId: v9_0, alertMessage: v9_1 } = e;
                var variant10 = v9_0;
                if (variant10 === null || variant10=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 0, true);
                } else {
                  const e = variant10;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 1, true);
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 17, toUint8(e), true);
                }
                var variant12 = v9_1;
                if (variant12 === null || variant12=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 20, 0, true);
                } else {
                  const e = variant12;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 20, 1, true);
                  
                  var encodeRes = await _utf8AllocateAndEncodeAsync(e, realloc0Async, memory0);
                  var ptr11= encodeRes.ptr;
                  var len11 = encodeRes.len;
                  
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 28, len11, true);
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 24, ptr11, true);
                }
                break;
              }
              case 'HTTP-request-denied': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 15, true);
                break;
              }
              case 'HTTP-request-length-required': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 16, true);
                break;
              }
              case 'HTTP-request-body-size': {
                const e = variant42.val;
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 17, true);
                var variant13 = e;
                if (variant13 === null || variant13=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 0, true);
                } else {
                  const e = variant13;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 1, true);
                  dataView(memory0).setBigInt64(((arg1 >>> 0)) + 24, toUint64(e), true);
                }
                break;
              }
              case 'HTTP-request-method-invalid': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 18, true);
                break;
              }
              case 'HTTP-request-URI-invalid': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 19, true);
                break;
              }
              case 'HTTP-request-URI-too-long': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 20, true);
                break;
              }
              case 'HTTP-request-header-section-size': {
                const e = variant42.val;
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 21, true);
                var variant14 = e;
                if (variant14 === null || variant14=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 0, true);
                } else {
                  const e = variant14;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 1, true);
                  dataView(memory0).setInt32(((arg1 >>> 0)) + 20, toUint32(e), true);
                }
                break;
              }
              case 'HTTP-request-header-size': {
                const e = variant42.val;
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 22, true);
                var variant19 = e;
                if (variant19 === null || variant19=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 0, true);
                } else {
                  const e = variant19;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 1, true);
                  var {fieldName: v15_0, fieldSize: v15_1 } = e;
                  var variant17 = v15_0;
                  if (variant17 === null || variant17=== undefined) {
                    dataView(memory0).setInt8(((arg1 >>> 0)) + 20, 0, true);
                  } else {
                    const e = variant17;
                    dataView(memory0).setInt8(((arg1 >>> 0)) + 20, 1, true);
                    
                    var encodeRes = await _utf8AllocateAndEncodeAsync(e, realloc0Async, memory0);
                    var ptr16= encodeRes.ptr;
                    var len16 = encodeRes.len;
                    
                    dataView(memory0).setUint32(((arg1 >>> 0)) + 28, len16, true);
                    dataView(memory0).setUint32(((arg1 >>> 0)) + 24, ptr16, true);
                  }
                  var variant18 = v15_1;
                  if (variant18 === null || variant18=== undefined) {
                    dataView(memory0).setInt8(((arg1 >>> 0)) + 32, 0, true);
                  } else {
                    const e = variant18;
                    dataView(memory0).setInt8(((arg1 >>> 0)) + 32, 1, true);
                    dataView(memory0).setInt32(((arg1 >>> 0)) + 36, toUint32(e), true);
                  }
                }
                break;
              }
              case 'HTTP-request-trailer-section-size': {
                const e = variant42.val;
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 23, true);
                var variant20 = e;
                if (variant20 === null || variant20=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 0, true);
                } else {
                  const e = variant20;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 1, true);
                  dataView(memory0).setInt32(((arg1 >>> 0)) + 20, toUint32(e), true);
                }
                break;
              }
              case 'HTTP-request-trailer-size': {
                const e = variant42.val;
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 24, true);
                var {fieldName: v21_0, fieldSize: v21_1 } = e;
                var variant23 = v21_0;
                if (variant23 === null || variant23=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 0, true);
                } else {
                  const e = variant23;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 1, true);
                  
                  var encodeRes = await _utf8AllocateAndEncodeAsync(e, realloc0Async, memory0);
                  var ptr22= encodeRes.ptr;
                  var len22 = encodeRes.len;
                  
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 24, len22, true);
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 20, ptr22, true);
                }
                var variant24 = v21_1;
                if (variant24 === null || variant24=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 28, 0, true);
                } else {
                  const e = variant24;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 28, 1, true);
                  dataView(memory0).setInt32(((arg1 >>> 0)) + 32, toUint32(e), true);
                }
                break;
              }
              case 'HTTP-response-incomplete': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 25, true);
                break;
              }
              case 'HTTP-response-header-section-size': {
                const e = variant42.val;
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 26, true);
                var variant25 = e;
                if (variant25 === null || variant25=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 0, true);
                } else {
                  const e = variant25;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 1, true);
                  dataView(memory0).setInt32(((arg1 >>> 0)) + 20, toUint32(e), true);
                }
                break;
              }
              case 'HTTP-response-header-size': {
                const e = variant42.val;
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 27, true);
                var {fieldName: v26_0, fieldSize: v26_1 } = e;
                var variant28 = v26_0;
                if (variant28 === null || variant28=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 0, true);
                } else {
                  const e = variant28;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 1, true);
                  
                  var encodeRes = await _utf8AllocateAndEncodeAsync(e, realloc0Async, memory0);
                  var ptr27= encodeRes.ptr;
                  var len27 = encodeRes.len;
                  
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 24, len27, true);
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 20, ptr27, true);
                }
                var variant29 = v26_1;
                if (variant29 === null || variant29=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 28, 0, true);
                } else {
                  const e = variant29;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 28, 1, true);
                  dataView(memory0).setInt32(((arg1 >>> 0)) + 32, toUint32(e), true);
                }
                break;
              }
              case 'HTTP-response-body-size': {
                const e = variant42.val;
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 28, true);
                var variant30 = e;
                if (variant30 === null || variant30=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 0, true);
                } else {
                  const e = variant30;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 1, true);
                  dataView(memory0).setBigInt64(((arg1 >>> 0)) + 24, toUint64(e), true);
                }
                break;
              }
              case 'HTTP-response-trailer-section-size': {
                const e = variant42.val;
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 29, true);
                var variant31 = e;
                if (variant31 === null || variant31=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 0, true);
                } else {
                  const e = variant31;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 1, true);
                  dataView(memory0).setInt32(((arg1 >>> 0)) + 20, toUint32(e), true);
                }
                break;
              }
              case 'HTTP-response-trailer-size': {
                const e = variant42.val;
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 30, true);
                var {fieldName: v32_0, fieldSize: v32_1 } = e;
                var variant34 = v32_0;
                if (variant34 === null || variant34=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 0, true);
                } else {
                  const e = variant34;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 1, true);
                  
                  var encodeRes = await _utf8AllocateAndEncodeAsync(e, realloc0Async, memory0);
                  var ptr33= encodeRes.ptr;
                  var len33 = encodeRes.len;
                  
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 24, len33, true);
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 20, ptr33, true);
                }
                var variant35 = v32_1;
                if (variant35 === null || variant35=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 28, 0, true);
                } else {
                  const e = variant35;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 28, 1, true);
                  dataView(memory0).setInt32(((arg1 >>> 0)) + 32, toUint32(e), true);
                }
                break;
              }
              case 'HTTP-response-transfer-coding': {
                const e = variant42.val;
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 31, true);
                var variant37 = e;
                if (variant37 === null || variant37=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 0, true);
                } else {
                  const e = variant37;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 1, true);
                  
                  var encodeRes = await _utf8AllocateAndEncodeAsync(e, realloc0Async, memory0);
                  var ptr36= encodeRes.ptr;
                  var len36 = encodeRes.len;
                  
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 24, len36, true);
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 20, ptr36, true);
                }
                break;
              }
              case 'HTTP-response-content-coding': {
                const e = variant42.val;
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 32, true);
                var variant39 = e;
                if (variant39 === null || variant39=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 0, true);
                } else {
                  const e = variant39;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 1, true);
                  
                  var encodeRes = await _utf8AllocateAndEncodeAsync(e, realloc0Async, memory0);
                  var ptr38= encodeRes.ptr;
                  var len38 = encodeRes.len;
                  
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 24, len38, true);
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 20, ptr38, true);
                }
                break;
              }
              case 'HTTP-response-timeout': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 33, true);
                break;
              }
              case 'HTTP-upgrade-failed': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 34, true);
                break;
              }
              case 'HTTP-protocol-error': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 35, true);
                break;
              }
              case 'loop-detected': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 36, true);
                break;
              }
              case 'configuration-error': {
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 37, true);
                break;
              }
              case 'internal-error': {
                const e = variant42.val;
                dataView(memory0).setInt8(((arg1 >>> 0)) + 8, 38, true);
                var variant41 = e;
                if (variant41 === null || variant41=== undefined) {
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 0, true);
                } else {
                  const e = variant41;
                  dataView(memory0).setInt8(((arg1 >>> 0)) + 16, 1, true);
                  
                  var encodeRes = await _utf8AllocateAndEncodeAsync(e, realloc0Async, memory0);
                  var ptr40= encodeRes.ptr;
                  var len40 = encodeRes.len;
                  
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 24, len40, true);
                  dataView(memory0).setUint32(((arg1 >>> 0)) + 20, ptr40, true);
                }
                break;
              }
              default: {
                throw new TypeError(`invalid variant tag value \`${JSON.stringify(variant42.tag)}\` (received \`${variant42}\`) specified for \`ErrorCode\``);
              }
            }
            
            break;
          }
          default: {
            _debugLog("ERROR: invalid value (expected result as object with 'tag' member)", { value: variant43, valueType: typeof variant43});
            throw new TypeError('invalid variant specified for result');
          }
        }
        _debugLog('[iface="wasi:http/client@0.3.0", function="send"][Instruction::AsyncTaskReturn]', {
          funcName: '[task-return]send',
          paramCount: 0,
          componentIdx: 0,
          postReturn: false,
          hostProvided,
        });
        
        if (hostProvided) {
          _debugLog('[Instruction::AsyncTaskReturn] signaling host-provided async return completion', {
            task: task.id(),
            subtask: subtask?.id(),
            result: ret,
          })
          task.resolve([ret]);
          task.exit();
          return ret;
        }
        
        // An async lift without a callback (stackful) is done when its core
        // function returns, but that function returns no values: the result
        // comes only from `task.return`, and returning without having called
        // it traps (`task.exit()` throws in that case).
        if (!task.hasCallback()) {
          if (!task.isResolvedState() && ret !== undefined) {
            // (legacy: a core function that returns its result directly)
            
            task.resolve([ret]);
            task.exit();
            return ret;
          }
          task.exit();
          let taskRes = await task.completionPromise();
          if (task.getErrHandling() === 'throw-result-err') {
            if (typeof taskRes !== 'object') {
              return taskRes;
            }
            if (taskRes.tag === 'err') { throw new ComponentError(taskRes.val);}
            if (taskRes.tag === 'ok') { taskRes = taskRes.val; }
          }
          return taskRes;
        }
        
        const componentState = getOrCreateAsyncState(0);
        if (!componentState) { throw new Error('failed to lookup current component state'); }
        
        queueMicrotask(async (resolve, reject) => {
          try {
            _debugLog("[Instruction::AsyncTaskReturn] starting driver loop", {
              fnName: '[task-return]send',
              componentInstanceIdx: 0,
              taskID: task.id(),
            });
            await _driverLoop({
              componentInstanceIdx: 0,
              componentState,
              task,
              fnName: '[task-return]send',
              isAsync: true,
              callbackResult: ret,
            });
          } catch (err) {
            _debugLog("[Instruction::AsyncTaskReturn] driver loop call failure", { err });
          }
        });
        
        let taskRes = await task.completionPromise();
        if (task.getErrHandling() === 'throw-result-err') {
          if (typeof taskRes !== 'object') {
            return taskRes;
          }
          if (taskRes.tag === 'err') { throw new ComponentError(taskRes.val);}
          if (taskRes.tag === 'ok') { taskRes = taskRes.val; }
        }
        
        return taskRes;
        
      }
      _trampoline58.fnName = 'wasi:http/client@0.3.0#send';
      
      const handleTable0 = [T_FLAG, 0];
      handleTable0._createdReps = new Set();
      handleTable0._componentIdx = 0;
      
      
      const captureTable0= new Map();
      let captureCnt0= 0;
      
      HANDLE_TABLES[0] = handleTable0;
      
      const _trampoline59 = function(arg0) {
        _debugLog('[iface="wasi:cli/terminal-stdin@0.3.0", function="get-terminal-stdin"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'getTerminalStdin',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          ret = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => getTerminalStdin()),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        var variant1 = ret;
        if (variant1 === null || variant1=== undefined) {
          dataView(memory0).setInt8(((arg0 >>> 0)) + 0, 0, true);
        } else {
          const e = variant1;
          dataView(memory0).setInt8(((arg0 >>> 0)) + 0, 1, true);
          
          if (!(e instanceof TerminalInput)) {
            throw new TypeError('Resource error: Not a valid \"TerminalInput\" resource.');
          }
          var handle0 = e[symbolRscHandle];
          if (!handle0) {
            const rep = e[symbolRscRep] || ++captureCnt0;
            captureTable0.set(rep, e);
            handle0 = rscTableCreateOwn(handleTable0, rep);
          }
          
          dataView(memory0).setInt32(((arg0 >>> 0)) + 4, handle0, true);
        }
        _debugLog('[iface="wasi:cli/terminal-stdin@0.3.0", function="get-terminal-stdin"][Instruction::Return]', {
          funcName: 'get-terminal-stdin',
          paramCount: 0,
          async: false,
          postReturn: false
        });
        task.resolve([ret]);
        task.exit();
      }
      _trampoline59.fnName = 'wasi:cli/terminal-stdin@0.3.0#getTerminalStdin';
      
      const handleTable1 = [T_FLAG, 0];
      handleTable1._createdReps = new Set();
      handleTable1._componentIdx = 0;
      
      
      const captureTable1= new Map();
      let captureCnt1= 0;
      
      HANDLE_TABLES[1] = handleTable1;
      
      const _trampoline60 = function(arg0) {
        _debugLog('[iface="wasi:cli/terminal-stdout@0.3.0", function="get-terminal-stdout"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'getTerminalStdout',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          ret = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => getTerminalStdout()),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        var variant1 = ret;
        if (variant1 === null || variant1=== undefined) {
          dataView(memory0).setInt8(((arg0 >>> 0)) + 0, 0, true);
        } else {
          const e = variant1;
          dataView(memory0).setInt8(((arg0 >>> 0)) + 0, 1, true);
          
          if (!(e instanceof TerminalOutput)) {
            throw new TypeError('Resource error: Not a valid \"TerminalOutput\" resource.');
          }
          var handle0 = e[symbolRscHandle];
          if (!handle0) {
            const rep = e[symbolRscRep] || ++captureCnt1;
            captureTable1.set(rep, e);
            handle0 = rscTableCreateOwn(handleTable1, rep);
          }
          
          dataView(memory0).setInt32(((arg0 >>> 0)) + 4, handle0, true);
        }
        _debugLog('[iface="wasi:cli/terminal-stdout@0.3.0", function="get-terminal-stdout"][Instruction::Return]', {
          funcName: 'get-terminal-stdout',
          paramCount: 0,
          async: false,
          postReturn: false
        });
        task.resolve([ret]);
        task.exit();
      }
      _trampoline60.fnName = 'wasi:cli/terminal-stdout@0.3.0#getTerminalStdout';
      
      const _trampoline61 = function(arg0) {
        _debugLog('[iface="wasi:cli/terminal-stderr@0.3.0", function="get-terminal-stderr"] [Instruction::CallInterface] (sync, @ enter)');
        const hostProvided = true;
        
        let parentTask;
        let task;
        let subtask;
        
        const createTask = () => {
          const results = createNewCurrentTask({
            componentIdx: -1,
            isAsync: false,
            entryFnName: 'getTerminalStderr',
            getCallbackFn: () => null,
            callbackFnName: null,
            errHandling: 'none',
            callingWasmExport: false,
          });
          task = results[0];
        };
        
        taskCreation: {
          parentTask = getCurrentTask(
          0,
          _getGlobalCurrentTaskMeta(0)?.taskID,
          )?.task;
          
          if (!parentTask) {
            createTask();
            break taskCreation;
          }
          
          createTask();
          
          if (hostProvided) {
            subtask = parentTask.getLatestSubtask();
            if (!subtask) {
              throw new Error(`Missing subtask (in parent task [${parentTask.id()}]) for host import, has the import been lowered? (ensure asyncImports are set properly)`);
            }
            task.setParentSubtask(subtask);
          }
        }
        
        const started = task.enterSync();
        let ret;
        
        
        try {
          ret = _withGlobalCurrentTaskMeta({
            componentIdx: task.componentIdx(),
            taskID: task.id(),
            fn: () => _trackHostOperation(() => getTerminalStderr()),
          })
          ;
        } catch (err) {
          
          _debugLog('[Instruction::CallInterface] error during sync call', {
            taskID: task.id(),
            subtaskID: task.getParentSubtask()?.id(),
            err,
          });
          getOrCreateAsyncState(0).markTrapped(err);
          task.setErrored(err);
          task.reject(err);
          task.exit();
          throw err;
          
        }
        
        var variant1 = ret;
        if (variant1 === null || variant1=== undefined) {
          dataView(memory0).setInt8(((arg0 >>> 0)) + 0, 0, true);
        } else {
          const e = variant1;
          dataView(memory0).setInt8(((arg0 >>> 0)) + 0, 1, true);
          
          if (!(e instanceof TerminalOutput)) {
            throw new TypeError('Resource error: Not a valid \"TerminalOutput\" resource.');
          }
          var handle0 = e[symbolRscHandle];
          if (!handle0) {
            const rep = e[symbolRscRep] || ++captureCnt1;
            captureTable1.set(rep, e);
            handle0 = rscTableCreateOwn(handleTable1, rep);
          }
          
          dataView(memory0).setInt32(((arg0 >>> 0)) + 4, handle0, true);
        }
        _debugLog('[iface="wasi:cli/terminal-stderr@0.3.0", function="get-terminal-stderr"][Instruction::Return]', {
          funcName: 'get-terminal-stderr',
          paramCount: 0,
          async: false,
          postReturn: false
        });
        task.resolve([ret]);
        task.exit();
      }
      _trampoline61.fnName = 'wasi:cli/terminal-stderr@0.3.0#getTerminalStderr';
      let exports2;
      let run030Run;
      
      async function run() {
        
        const hostProvided = false;
        getOrCreateAsyncState(0).throwIfTrapped();
        
        const [task, _wasm_call_currentTaskID] = createNewCurrentTask({
          componentIdx: 0,
          isAsync: true,
          isManualAsync: true,
          preserveFutureResult: false,
          entryFnName: 'run030Run',
          getCallbackFn: () => null,
          callbackFnName: null,
          errHandling: 'throw-result-err',
          callingWasmExport: true,
        });
        task.setCalleeIsAsync(false);
        task.setFuncTypeIsAsync(true);
        task.setReturnResultTypeIdx(5);
        
        
        const started = await task.enter();
        if (!started) {
          _debugLog('[Instruction::AsyncTaskReturn] failed to enter task', {
            taskID: task.id(),
            subtaskID: task.currentSubtask()?.id(),
          });
          // (the deadlock detector records why entry was given up on)
          throw task.isErrored() ?? new Error("failed to enter task");
        }
        // The store may have trapped while this task waited to enter: nothing
        // runs after a trap (Canonical ABI), so this call fails too.
        try {
          getOrCreateAsyncState(0).throwIfInterrupted();
        } catch (err) {
          task.setErrored(err);
          task.reject(err);
          task.exit({ skipExclusiveLockCheck: true });
          throw err;
        }
        
        CURRENT_TASK_MAY_BLOCK.value = task.mayBlock() ? 1 : 0;
        
        if (null!== null) {
          task.setReturnMemoryIdx(null);
          task.setReturnMemory((() => null)());
        }
        
        
        const finishCompletion = async () => {
          let taskRes = await task.completionPromise();
          if (task.getErrHandling() === 'throw-result-err') {
            if (typeof taskRes !== 'object') {
              return taskRes;
            }
            if (taskRes.tag === 'err') { throw new ComponentError(taskRes.val);}
            if (taskRes.tag === 'ok') { taskRes = taskRes.val; }
          }
          return taskRes;
        };
        const body = _withGlobalCurrentTaskMetaAsync({
          taskID: task.id(),
          componentIdx: task.componentIdx(),
          fn: async () => {
            try {
              
              _debugLog('[iface="wasi:cli/run@0.3.0", function="run"][Instruction::CallWasm] enter', {
                funcName: 'run',
                paramCount: 0,
                async: true,
                postReturn: false,
              });
              
              let ret;
              
              try {
                ret =  await _withGlobalCurrentTaskMeta({
                  taskID: task.id(),
                  componentIdx: task.componentIdx(),
                  fn: () => run030Run(),
                });
              } catch (err) {
                
                _debugLog('[Instruction::CallWasm] error during async call', {
                  taskID: task.id(),
                  err,
                });
                getOrCreateAsyncState(0).markTrapped(err);
                task.setErrored(err);
                task.reject(err);
                task.exit();
                return task.completionPromise();
                
              }
              task.endFirstSlice();
              
              let variant0;
              switch (ret) {
                case 0: {
                  variant0= {
                    tag: 'ok',
                    val: undefined
                  };
                  break;
                }
                case 1: {
                  variant0= {
                    tag: 'err',
                    val: undefined
                  };
                  break;
                }
                default: {
                  throw new TypeError('invalid variant discriminant for expected');
                }
              }
              _debugLog('[iface="wasi:cli/run@0.3.0", function="run"][Instruction::Return]', {
                funcName: 'run',
                paramCount: 1,
                async: true,
                postReturn: false
              });
              const retCopy = variant0;
              task.resolve([retCopy.val]);
              task.exit();
              
              if (typeof retCopy === 'object' && retCopy.tag === 'err') {
                throw new ComponentError(retCopy.val);
              }
              return retCopy.val;
              
              
            } catch (err) {
              if (!task.isResolvedState()) {
                task.setErrored(err);
                task.reject(err);
              }
              if (!task.isExited()) { task.exit({ skipExclusiveLockCheck: true }); }
              throw err;
            }
          },
        });
        
        
        // (a failure after the task resolved is recorded on the store; the
        // caller already has, or is about to get, the task's result)
        body.catch(() => {});
        return await Promise.race([body, finishCompletion()]);
        
      }
      const trampoline0 = streamNew.bind(null, {
        streamTableIdx: 0,
        callerComponentIdx: 0,
        elemMeta: {
          liftFn: _liftFlatU8,
          lowerFn: _lowerFlatU8,
          payloadTypeName: 'U8',
          isNone: false,
          isNumeric: true,
          isBorrowed: false,
          isAsyncValue: false,
          typedArray: Uint8Array,
          flatCount: 1,
          align32: 1,
          size32: 1,
        },
      });
      
      const trampoline1 = streamDropReadable.bind(null, {
        streamTableIdx: 0,
        componentIdx: 0,
      });
      
      const trampoline2 = streamDropWritable.bind(null, {
        streamTableIdx: 0,
        componentIdx: 0,
      });
      
      
      const trampoline3 = futureDropReadable.bind(
      null,
      {
        futureTableIdx: 0,
        componentIdx: 0,
      },
      );
      
      function trampoline4(handle) {
        const handleEntry = rscTableRemove(handleTable2, handle);
        if (handleEntry.own) {
          
          const rsc = captureTable2.get(handleEntry.rep);
          if (rsc) {
            if (rsc[symbolDispose]) rsc[symbolDispose]();
            captureTable2.delete(handleEntry.rep);
          } else if (Descriptor[symbolCabiDispose]) {
            Descriptor[symbolCabiDispose](handleEntry.rep);
          }
        }
      }
      
      const trampoline5 = futureDropReadable.bind(
      null,
      {
        futureTableIdx: 1,
        componentIdx: 0,
      },
      );
      
      function trampoline6(handle) {
        const handleEntry = rscTableRemove(handleTable3, handle);
        if (handleEntry.own) {
          
          const rsc = captureTable3.get(handleEntry.rep);
          if (rsc) {
            if (rsc[symbolDispose]) rsc[symbolDispose]();
            captureTable3.delete(handleEntry.rep);
          } else if (Fields[symbolCabiDispose]) {
            Fields[symbolCabiDispose](handleEntry.rep);
          }
        }
      }
      function trampoline7(handle) {
        const handleEntry = rscTableRemove(handleTable4, handle);
        if (handleEntry.own) {
          
          const rsc = captureTable4.get(handleEntry.rep);
          if (rsc) {
            if (rsc[symbolDispose]) rsc[symbolDispose]();
            captureTable4.delete(handleEntry.rep);
          } else if (Request[symbolCabiDispose]) {
            Request[symbolCabiDispose](handleEntry.rep);
          }
        }
      }
      function trampoline8(handle) {
        const handleEntry = rscTableRemove(handleTable5, handle);
        if (handleEntry.own) {
          
          const rsc = captureTable5.get(handleEntry.rep);
          if (rsc) {
            if (rsc[symbolDispose]) rsc[symbolDispose]();
            captureTable5.delete(handleEntry.rep);
          } else if (Response[symbolCabiDispose]) {
            Response[symbolCabiDispose](handleEntry.rep);
          }
        }
      }
      
      const trampoline9 = futureNew.bind(null, {
        componentIdx: 0,
        futureTableIdx: 2,
        elemMeta: {
          liftFn: 
          _liftFlatResult({
            caseMetas: [['ok', 
            _liftFlatOption({
              caseMetas: [
              ['none', null, 0, 0, 0, [] ],
              ['some', _liftFlatOwn({
                componentIdx: 0,
                tableIdx: 3,
                classNameFn: () => Fields,
                createResourceFn: 
                (handle) => {
                  const rep = handleTable3[(handle << 1) + 1] & ~T_FLAG;
                  let resourceObj = captureTable3.get(rep);
                  if (!resourceObj) {
                    resourceObj = Object.create(Fields.prototype);
                    Object.defineProperty(resourceObj, symbolRscHandle, { writable: true, value: handle });
                    Object.defineProperty(resourceObj, symbolRscRep, { writable: true, value: rep });
                  } else {
                    captureTable3.delete(rep);
                  }
                  rscTableRemove(handleTable3, handle);
                  return resourceObj;
                }
                ,
              })
              , 4, 4, 1, ['i32'] ],
              ],
              variantSize32: 8,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 2,
              variantPayloadFlatTypes: ['i32'],
              payloadMaybeNull: false,
            })
            , 8, 4, 2, ['i32','i32']],['err', _liftFlatVariant({
              caseMetas: [['DNS-timeout', null, 0, 0, 0, []],['DNS-error', _liftFlatRecord({ fieldMetas: [['rcode', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],['infoCode', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU16, 2, 2, 1, ['i32'] ],
                ],
                variantSize32: 4,
                variantAlign32: 2,
                variantPayloadOffset32: 2,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 4, 2],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['destination-not-found', null, 0, 0, 0, []],['destination-unavailable', null, 0, 0, 0, []],['destination-IP-prohibited', null, 0, 0, 0, []],['destination-IP-unroutable', null, 0, 0, 0, []],['connection-refused', null, 0, 0, 0, []],['connection-terminated', null, 0, 0, 0, []],['connection-timeout', null, 0, 0, 0, []],['connection-read-timeout', null, 0, 0, 0, []],['connection-write-timeout', null, 0, 0, 0, []],['connection-limit-reached', null, 0, 0, 0, []],['TLS-protocol-error', null, 0, 0, 0, []],['TLS-certificate-error', null, 0, 0, 0, []],['TLS-alert-received', _liftFlatRecord({ fieldMetas: [['alertId', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU8, 1, 1, 1, ['i32'] ],
                ],
                variantSize32: 2,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 2, 1],['alertMessage', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-request-denied', null, 0, 0, 0, []],['HTTP-request-length-required', null, 0, 0, 0, []],['HTTP-request-body-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                ],
                variantSize32: 16,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i64'],
                payloadMaybeNull: false,
              })
              , 16, 8, 2, ['i32','i64']],['HTTP-request-method-invalid', null, 0, 0, 0, []],['HTTP-request-URI-invalid', null, 0, 0, 0, []],['HTTP-request-URI-too-long', null, 0, 0, 0, []],['HTTP-request-header-section-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4, 2, ['i32','i32']],['HTTP-request-header-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatRecord({ fieldMetas: [['fieldName', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['fieldSize', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32'] ],
                ],
                variantSize32: 24,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 6,
                variantPayloadFlatTypes: ['i32','i32','i32','i32','i32'],
                payloadMaybeNull: false,
              })
              , 24, 4, 6, ['i32','i32','i32','i32','i32','i32']],['HTTP-request-trailer-section-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4, 2, ['i32','i32']],['HTTP-request-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],['fieldSize', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-incomplete', null, 0, 0, 0, []],['HTTP-response-header-section-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4, 2, ['i32','i32']],['HTTP-response-header-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],['fieldSize', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-body-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                ],
                variantSize32: 16,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i64'],
                payloadMaybeNull: false,
              })
              , 16, 8, 2, ['i32','i64']],['HTTP-response-trailer-section-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4, 2, ['i32','i32']],['HTTP-response-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],['fieldSize', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-transfer-coding', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-content-coding', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-timeout', null, 0, 0, 0, []],['HTTP-upgrade-failed', null, 0, 0, 0, []],['HTTP-protocol-error', null, 0, 0, 0, []],['loop-detected', null, 0, 0, 0, []],['configuration-error', null, 0, 0, 0, []],['internal-error', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4, 3, ['i32','i32','i32']],],
              variantSize32: 32,
              variantAlign32: 8,
              variantPayloadOffset32: 8,
              variantFlatCount: 7,
              variantPayloadFlatTypes: ['i32','i64','i32','i32','i32','i32'],
            } ), 32, 8, 7, ['i32','i32','i64','i32','i32','i32','i32']],],
            variantSize32: 40,
            variantAlign32: 8,
            variantPayloadOffset32: 8,
            variantFlatCount: 8,
            variantPayloadFlatTypes: ['i32','i32','i64','i32','i32','i32','i32'],
          })
          ,
          lowerFn: 
          _lowerFlatResult({
            caseMetas: [
            [ 'ok', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatOwn({
                componentIdx: 0,
                tableIdx: 3,
                lowerFn: 
                function lowerImportedOwnedHost_Fields(obj) {
                  if (!(obj instanceof Fields)) {
                    throw new TypeError('Resource error: Not a valid \"Fields\" resource.');
                  }
                  let handle = obj[symbolRscHandle];
                  if (!handle) {
                    const rep = obj[symbolRscRep] || ++captureCnt3;
                    captureTable3.set(rep, obj);
                    handle = rscTableCreateOwn(handleTable3, rep);
                  }
                  return handle;
                }
                ,
              }), 4, 4, 1],
              ],
              variantSize32: 8,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 2,
              payloadMaybeNull: false,
            })
            , 40, 8, 8 ],
            [ 'err', _lowerFlatVariant({
              caseMetas: [[ 'DNS-timeout', null, 0, 0, 0 ],[ 'DNS-error', _lowerFlatRecord({ fieldMetas: [['rcode', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],['infoCode', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU16, 2, 2, 1],
                ],
                variantSize32: 4,
                variantAlign32: 2,
                variantPayloadOffset32: 2,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 4, 2 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'destination-not-found', null, 0, 0, 0 ],[ 'destination-unavailable', null, 0, 0, 0 ],[ 'destination-IP-prohibited', null, 0, 0, 0 ],[ 'destination-IP-unroutable', null, 0, 0, 0 ],[ 'connection-refused', null, 0, 0, 0 ],[ 'connection-terminated', null, 0, 0, 0 ],[ 'connection-timeout', null, 0, 0, 0 ],[ 'connection-read-timeout', null, 0, 0, 0 ],[ 'connection-write-timeout', null, 0, 0, 0 ],[ 'connection-limit-reached', null, 0, 0, 0 ],[ 'TLS-protocol-error', null, 0, 0, 0 ],[ 'TLS-certificate-error', null, 0, 0, 0 ],[ 'TLS-alert-received', _lowerFlatRecord({ fieldMetas: [['alertId', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU8, 1, 1, 1],
                ],
                variantSize32: 2,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 2, 1 ],['alertMessage', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'HTTP-request-denied', null, 0, 0, 0 ],[ 'HTTP-request-length-required', null, 0, 0, 0 ],[ 'HTTP-request-body-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU64, 8, 8, 1],
                ],
                variantSize32: 16,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 16, 8, 2 ],[ 'HTTP-request-method-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-too-long', null, 0, 0, 0 ],[ 'HTTP-request-header-section-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4, 2 ],[ 'HTTP-request-header-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['fieldSize', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5],
                ],
                variantSize32: 24,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 6,
                payloadMaybeNull: false,
              })
              , 24, 4, 6 ],[ 'HTTP-request-trailer-section-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4, 2 ],[ 'HTTP-request-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],['fieldSize', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-incomplete', null, 0, 0, 0 ],[ 'HTTP-response-header-section-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4, 2 ],[ 'HTTP-response-header-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],['fieldSize', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-body-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU64, 8, 8, 1],
                ],
                variantSize32: 16,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 16, 8, 2 ],[ 'HTTP-response-trailer-section-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4, 2 ],[ 'HTTP-response-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],['fieldSize', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-transfer-coding', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4, 3 ],[ 'HTTP-response-content-coding', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4, 3 ],[ 'HTTP-response-timeout', null, 0, 0, 0 ],[ 'HTTP-upgrade-failed', null, 0, 0, 0 ],[ 'HTTP-protocol-error', null, 0, 0, 0 ],[ 'loop-detected', null, 0, 0, 0 ],[ 'configuration-error', null, 0, 0, 0 ],[ 'internal-error', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4, 3 ],],
              variantSize32: 32,
              variantAlign32: 8,
              variantPayloadOffset32: 8,
              variantFlatCount: 7,
            } ), 40, 8, 8 ],
            ],
            variantSize32: 40,
            variantAlign32: 8,
            variantPayloadOffset32: 8,
            variantFlatCount: 8,
          })
          ,
          payloadTypeName: 'Result(TypeResultIndex(5))',
          isNone: false,
          isNumeric: false,
          isBorrowed: false,
          isAsyncValue: false,
          flatCount: 8,
          align32: 8,
          size32: 40,
        },
      });
      
      const trampoline10 = new WebAssembly.Suspending(_suspendingImport(0, futureCancelWrite.bind(null, {
        futureTableIdx: 2,
        componentIdx: 0,
        isAsync: false,
      })));
      
      const trampoline11 = futureDropReadable.bind(
      null,
      {
        futureTableIdx: 2,
        componentIdx: 0,
      },
      );
      
      
      const trampoline12 = futureDropWritable.bind(
      null,
      {
        futureTableIdx: 2,
        componentIdx: 0,
      },
      );
      
      
      const trampoline13 = futureNew.bind(null, {
        componentIdx: 0,
        futureTableIdx: 3,
        elemMeta: {
          liftFn: 
          _liftFlatResult({
            caseMetas: [['ok', null, 0, 0, 0, []],['err', _liftFlatVariant({
              caseMetas: [['DNS-timeout', null, 0, 0, 0, []],['DNS-error', _liftFlatRecord({ fieldMetas: [['rcode', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],['infoCode', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU16, 2, 2, 1, ['i32'] ],
                ],
                variantSize32: 4,
                variantAlign32: 2,
                variantPayloadOffset32: 2,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 4, 2],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['destination-not-found', null, 0, 0, 0, []],['destination-unavailable', null, 0, 0, 0, []],['destination-IP-prohibited', null, 0, 0, 0, []],['destination-IP-unroutable', null, 0, 0, 0, []],['connection-refused', null, 0, 0, 0, []],['connection-terminated', null, 0, 0, 0, []],['connection-timeout', null, 0, 0, 0, []],['connection-read-timeout', null, 0, 0, 0, []],['connection-write-timeout', null, 0, 0, 0, []],['connection-limit-reached', null, 0, 0, 0, []],['TLS-protocol-error', null, 0, 0, 0, []],['TLS-certificate-error', null, 0, 0, 0, []],['TLS-alert-received', _liftFlatRecord({ fieldMetas: [['alertId', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU8, 1, 1, 1, ['i32'] ],
                ],
                variantSize32: 2,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 2, 1],['alertMessage', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-request-denied', null, 0, 0, 0, []],['HTTP-request-length-required', null, 0, 0, 0, []],['HTTP-request-body-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                ],
                variantSize32: 16,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i64'],
                payloadMaybeNull: false,
              })
              , 16, 8, 2, ['i32','i64']],['HTTP-request-method-invalid', null, 0, 0, 0, []],['HTTP-request-URI-invalid', null, 0, 0, 0, []],['HTTP-request-URI-too-long', null, 0, 0, 0, []],['HTTP-request-header-section-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4, 2, ['i32','i32']],['HTTP-request-header-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatRecord({ fieldMetas: [['fieldName', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['fieldSize', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32'] ],
                ],
                variantSize32: 24,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 6,
                variantPayloadFlatTypes: ['i32','i32','i32','i32','i32'],
                payloadMaybeNull: false,
              })
              , 24, 4, 6, ['i32','i32','i32','i32','i32','i32']],['HTTP-request-trailer-section-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4, 2, ['i32','i32']],['HTTP-request-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],['fieldSize', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-incomplete', null, 0, 0, 0, []],['HTTP-response-header-section-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4, 2, ['i32','i32']],['HTTP-response-header-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],['fieldSize', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-body-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                ],
                variantSize32: 16,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i64'],
                payloadMaybeNull: false,
              })
              , 16, 8, 2, ['i32','i64']],['HTTP-response-trailer-section-size', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4, 2, ['i32','i32']],['HTTP-response-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4],['fieldSize', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-transfer-coding', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-content-coding', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-timeout', null, 0, 0, 0, []],['HTTP-upgrade-failed', null, 0, 0, 0, []],['HTTP-protocol-error', null, 0, 0, 0, []],['loop-detected', null, 0, 0, 0, []],['configuration-error', null, 0, 0, 0, []],['internal-error', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                variantPayloadFlatTypes: ['i32','i32'],
                payloadMaybeNull: false,
              })
              , 12, 4, 3, ['i32','i32','i32']],],
              variantSize32: 32,
              variantAlign32: 8,
              variantPayloadOffset32: 8,
              variantFlatCount: 7,
              variantPayloadFlatTypes: ['i32','i64','i32','i32','i32','i32'],
            } ), 32, 8, 7, ['i32','i32','i64','i32','i32','i32','i32']],],
            variantSize32: 40,
            variantAlign32: 8,
            variantPayloadOffset32: 8,
            variantFlatCount: 8,
            variantPayloadFlatTypes: ['i32','i32','i64','i32','i32','i32','i32'],
          })
          ,
          lowerFn: 
          _lowerFlatResult({
            caseMetas: [
            [ 'ok', null, 40, 8, 8 ],
            [ 'err', _lowerFlatVariant({
              caseMetas: [[ 'DNS-timeout', null, 0, 0, 0 ],[ 'DNS-error', _lowerFlatRecord({ fieldMetas: [['rcode', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],['infoCode', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU16, 2, 2, 1],
                ],
                variantSize32: 4,
                variantAlign32: 2,
                variantPayloadOffset32: 2,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 4, 2 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'destination-not-found', null, 0, 0, 0 ],[ 'destination-unavailable', null, 0, 0, 0 ],[ 'destination-IP-prohibited', null, 0, 0, 0 ],[ 'destination-IP-unroutable', null, 0, 0, 0 ],[ 'connection-refused', null, 0, 0, 0 ],[ 'connection-terminated', null, 0, 0, 0 ],[ 'connection-timeout', null, 0, 0, 0 ],[ 'connection-read-timeout', null, 0, 0, 0 ],[ 'connection-write-timeout', null, 0, 0, 0 ],[ 'connection-limit-reached', null, 0, 0, 0 ],[ 'TLS-protocol-error', null, 0, 0, 0 ],[ 'TLS-certificate-error', null, 0, 0, 0 ],[ 'TLS-alert-received', _lowerFlatRecord({ fieldMetas: [['alertId', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU8, 1, 1, 1],
                ],
                variantSize32: 2,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 2, 1 ],['alertMessage', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'HTTP-request-denied', null, 0, 0, 0 ],[ 'HTTP-request-length-required', null, 0, 0, 0 ],[ 'HTTP-request-body-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU64, 8, 8, 1],
                ],
                variantSize32: 16,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 16, 8, 2 ],[ 'HTTP-request-method-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-too-long', null, 0, 0, 0 ],[ 'HTTP-request-header-section-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4, 2 ],[ 'HTTP-request-header-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['fieldSize', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5],
                ],
                variantSize32: 24,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 6,
                payloadMaybeNull: false,
              })
              , 24, 4, 6 ],[ 'HTTP-request-trailer-section-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4, 2 ],[ 'HTTP-request-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],['fieldSize', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-incomplete', null, 0, 0, 0 ],[ 'HTTP-response-header-section-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4, 2 ],[ 'HTTP-response-header-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],['fieldSize', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-body-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU64, 8, 8, 1],
                ],
                variantSize32: 16,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 16, 8, 2 ],[ 'HTTP-response-trailer-section-size', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4, 2 ],[ 'HTTP-response-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],['fieldSize', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-transfer-coding', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4, 3 ],[ 'HTTP-response-content-coding', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4, 3 ],[ 'HTTP-response-timeout', null, 0, 0, 0 ],[ 'HTTP-upgrade-failed', null, 0, 0, 0 ],[ 'HTTP-protocol-error', null, 0, 0, 0 ],[ 'loop-detected', null, 0, 0, 0 ],[ 'configuration-error', null, 0, 0, 0 ],[ 'internal-error', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4, 3 ],],
              variantSize32: 32,
              variantAlign32: 8,
              variantPayloadOffset32: 8,
              variantFlatCount: 7,
            } ), 40, 8, 8 ],
            ],
            variantSize32: 40,
            variantAlign32: 8,
            variantPayloadOffset32: 8,
            variantFlatCount: 8,
          })
          ,
          payloadTypeName: 'Result(TypeResultIndex(6))',
          isNone: false,
          isNumeric: false,
          isBorrowed: false,
          isAsyncValue: false,
          flatCount: 8,
          align32: 8,
          size32: 40,
        },
      });
      
      const trampoline14 = new WebAssembly.Suspending(_suspendingImport(0, futureCancelWrite.bind(null, {
        futureTableIdx: 3,
        componentIdx: 0,
        isAsync: false,
      })));
      
      const trampoline15 = futureDropReadable.bind(
      null,
      {
        futureTableIdx: 3,
        componentIdx: 0,
      },
      );
      
      
      const trampoline16 = futureDropWritable.bind(
      null,
      {
        futureTableIdx: 3,
        componentIdx: 0,
      },
      );
      
      
      const trampoline17Cancel = subtaskCancel.bind(null, 0, false);
      const trampoline17 = _conditionalSuspending1I32ToI32(
      _guardTrap(0, trampoline17Cancel, true),
      _suspendingImport(0, (subtaskRep) => trampoline17Cancel(subtaskRep, true)),
      );
      
      const trampoline18 = subtaskDrop.bind(
      null,
      0,
      );
      const trampoline19 = waitableSetNew.bind(null, 0);
      
      const trampoline20 = waitableJoin.bind(null, 0);
      
      const trampoline21 = waitableSetDrop.bind(null, 0);
      
      let trampoline22 = _trampoline22.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 22,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline22.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [_lowerFlatU64],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: null,
        stringEncoding: 'utf8',
        getMemoryFn: () => null,
        getReallocFn: undefined,
        importFn: _trampoline22,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 22,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline22.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [_lowerFlatU64],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: null,
        stringEncoding: 'utf8',
        getMemoryFn: () => null,
        getReallocFn: undefined,
        importFn: _trampoline22,
      },
      );
      let trampoline23 = new WebAssembly.Suspending(_suspendingImport(0, _lowerImport.bind(
      null,
      {
        trampolineIdx: 23,
        componentIdx: 0,
        isAsync: true,
        isManualAsync: _trampoline23.manuallyAsync,
        paramLiftFns: [_liftFlatU64],
        resultLowerFns: [],
        hasResultPointer: false,
        funcTypeIsAsync: true,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: null,
        stringEncoding: 'utf8',
        getMemoryFn: () => null,
        getReallocFn: undefined,
        importFn: _trampoline23,
      },
      ), false, false, false));
      let trampoline24 = _trampoline24.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 24,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline24.manuallyAsync,
        paramLiftFns: [_liftFlatStream({ streamTableIdx: 0, componentIdx: 0 })],
        resultLowerFns: [_lowerFlatFuture({
          futureTableIdx: 0,
          futureNestingLevel: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: 
            _liftFlatResult({
              caseMetas: [['ok', null, 0, 0, 0, []],['err', 
              _liftFlatEnum({
                caseMetas: [['io', null, 1, 1, 1],['illegal-byte-sequence', null, 1, 1, 1],['pipe', null, 1, 1, 1],],
                variantSize32: 1,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 1,
              })
              , 1, 1, 1, ['i32']],],
              variantSize32: 2,
              variantAlign32: 1,
              variantPayloadOffset32: 1,
              variantFlatCount: 2,
              variantPayloadFlatTypes: ['i32'],
            })
            ,
            lowerFn: 
            _lowerFlatResult({
              caseMetas: [
              [ 'ok', null, 2, 1, 1 ],
              [ 'err', 
              _lowerFlatEnum({
                caseMetas: [['io', null, 1, 1, 1],['illegal-byte-sequence', null, 1, 1, 1],['pipe', null, 1, 1, 1],],
                variantSize32: 1,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 1,
              })
              , 2, 1, 1 ],
              ],
              variantSize32: 2,
              variantAlign32: 1,
              variantPayloadOffset32: 1,
              variantFlatCount: 2,
            })
            ,
            payloadTypeName: 'Result(TypeResultIndex(1))',
            isNone: false,
            isNumeric: false,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 2,
            align32: 1,
            size32: 2,
          },
        })
        ],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: null,
        stringEncoding: 'utf8',
        getMemoryFn: () => null,
        getReallocFn: undefined,
        importFn: _trampoline24,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 24,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline24.manuallyAsync,
        paramLiftFns: [_liftFlatStream({ streamTableIdx: 0, componentIdx: 0 })],
        resultLowerFns: [_lowerFlatFuture({
          futureTableIdx: 0,
          futureNestingLevel: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: 
            _liftFlatResult({
              caseMetas: [['ok', null, 0, 0, 0, []],['err', 
              _liftFlatEnum({
                caseMetas: [['io', null, 1, 1, 1],['illegal-byte-sequence', null, 1, 1, 1],['pipe', null, 1, 1, 1],],
                variantSize32: 1,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 1,
              })
              , 1, 1, 1, ['i32']],],
              variantSize32: 2,
              variantAlign32: 1,
              variantPayloadOffset32: 1,
              variantFlatCount: 2,
              variantPayloadFlatTypes: ['i32'],
            })
            ,
            lowerFn: 
            _lowerFlatResult({
              caseMetas: [
              [ 'ok', null, 2, 1, 1 ],
              [ 'err', 
              _lowerFlatEnum({
                caseMetas: [['io', null, 1, 1, 1],['illegal-byte-sequence', null, 1, 1, 1],['pipe', null, 1, 1, 1],],
                variantSize32: 1,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 1,
              })
              , 2, 1, 1 ],
              ],
              variantSize32: 2,
              variantAlign32: 1,
              variantPayloadOffset32: 1,
              variantFlatCount: 2,
            })
            ,
            payloadTypeName: 'Result(TypeResultIndex(1))',
            isNone: false,
            isNumeric: false,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 2,
            align32: 1,
            size32: 2,
          },
        })
        ],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: null,
        stringEncoding: 'utf8',
        getMemoryFn: () => null,
        getReallocFn: undefined,
        importFn: _trampoline24,
      },
      );
      let trampoline25 = _trampoline25.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 25,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline25.manuallyAsync,
        paramLiftFns: [_liftFlatStream({ streamTableIdx: 0, componentIdx: 0 })],
        resultLowerFns: [_lowerFlatFuture({
          futureTableIdx: 0,
          futureNestingLevel: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: 
            _liftFlatResult({
              caseMetas: [['ok', null, 0, 0, 0, []],['err', 
              _liftFlatEnum({
                caseMetas: [['io', null, 1, 1, 1],['illegal-byte-sequence', null, 1, 1, 1],['pipe', null, 1, 1, 1],],
                variantSize32: 1,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 1,
              })
              , 1, 1, 1, ['i32']],],
              variantSize32: 2,
              variantAlign32: 1,
              variantPayloadOffset32: 1,
              variantFlatCount: 2,
              variantPayloadFlatTypes: ['i32'],
            })
            ,
            lowerFn: 
            _lowerFlatResult({
              caseMetas: [
              [ 'ok', null, 2, 1, 1 ],
              [ 'err', 
              _lowerFlatEnum({
                caseMetas: [['io', null, 1, 1, 1],['illegal-byte-sequence', null, 1, 1, 1],['pipe', null, 1, 1, 1],],
                variantSize32: 1,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 1,
              })
              , 2, 1, 1 ],
              ],
              variantSize32: 2,
              variantAlign32: 1,
              variantPayloadOffset32: 1,
              variantFlatCount: 2,
            })
            ,
            payloadTypeName: 'Result(TypeResultIndex(1))',
            isNone: false,
            isNumeric: false,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 2,
            align32: 1,
            size32: 2,
          },
        })
        ],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: null,
        stringEncoding: 'utf8',
        getMemoryFn: () => null,
        getReallocFn: undefined,
        importFn: _trampoline25,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 25,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline25.manuallyAsync,
        paramLiftFns: [_liftFlatStream({ streamTableIdx: 0, componentIdx: 0 })],
        resultLowerFns: [_lowerFlatFuture({
          futureTableIdx: 0,
          futureNestingLevel: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: 
            _liftFlatResult({
              caseMetas: [['ok', null, 0, 0, 0, []],['err', 
              _liftFlatEnum({
                caseMetas: [['io', null, 1, 1, 1],['illegal-byte-sequence', null, 1, 1, 1],['pipe', null, 1, 1, 1],],
                variantSize32: 1,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 1,
              })
              , 1, 1, 1, ['i32']],],
              variantSize32: 2,
              variantAlign32: 1,
              variantPayloadOffset32: 1,
              variantFlatCount: 2,
              variantPayloadFlatTypes: ['i32'],
            })
            ,
            lowerFn: 
            _lowerFlatResult({
              caseMetas: [
              [ 'ok', null, 2, 1, 1 ],
              [ 'err', 
              _lowerFlatEnum({
                caseMetas: [['io', null, 1, 1, 1],['illegal-byte-sequence', null, 1, 1, 1],['pipe', null, 1, 1, 1],],
                variantSize32: 1,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 1,
              })
              , 2, 1, 1 ],
              ],
              variantSize32: 2,
              variantAlign32: 1,
              variantPayloadOffset32: 1,
              variantFlatCount: 2,
            })
            ,
            payloadTypeName: 'Result(TypeResultIndex(1))',
            isNone: false,
            isNumeric: false,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 2,
            align32: 1,
            size32: 2,
          },
        })
        ],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: null,
        stringEncoding: 'utf8',
        getMemoryFn: () => null,
        getReallocFn: undefined,
        importFn: _trampoline25,
      },
      );
      let trampoline26 = _trampoline26.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 26,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline26.manuallyAsync,
        paramLiftFns: [
        _liftFlatResult({
          caseMetas: [['ok', null, 0, 0, 0, []],['err', null, 0, 0, 0, []],],
          variantSize32: 1,
          variantAlign32: 1,
          variantPayloadOffset32: 1,
          variantFlatCount: 1,
          variantPayloadFlatTypes: [],
        })
        ],
        resultLowerFns: [],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: null,
        stringEncoding: 'utf8',
        getMemoryFn: () => null,
        getReallocFn: undefined,
        importFn: _trampoline26,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 26,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline26.manuallyAsync,
        paramLiftFns: [
        _liftFlatResult({
          caseMetas: [['ok', null, 0, 0, 0, []],['err', null, 0, 0, 0, []],],
          variantSize32: 1,
          variantAlign32: 1,
          variantPayloadOffset32: 1,
          variantFlatCount: 1,
          variantPayloadFlatTypes: [],
        })
        ],
        resultLowerFns: [],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: null,
        stringEncoding: 'utf8',
        getMemoryFn: () => null,
        getReallocFn: undefined,
        importFn: _trampoline26,
      },
      );
      let trampoline27 = _trampoline27.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 27,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline27.manuallyAsync,
        paramLiftFns: [_liftFlatBorrow.bind(null, 2),_liftFlatStream({ streamTableIdx: 0, componentIdx: 0 }),_liftFlatU64],
        resultLowerFns: [_lowerFlatFuture({
          futureTableIdx: 1,
          futureNestingLevel: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: 
            _liftFlatResult({
              caseMetas: [['ok', null, 0, 0, 0, []],['err', _liftFlatVariant({
                caseMetas: [['access', null, 0, 0, 0, []],['already', null, 0, 0, 0, []],['bad-descriptor', null, 0, 0, 0, []],['busy', null, 0, 0, 0, []],['deadlock', null, 0, 0, 0, []],['quota', null, 0, 0, 0, []],['exist', null, 0, 0, 0, []],['file-too-large', null, 0, 0, 0, []],['illegal-byte-sequence', null, 0, 0, 0, []],['in-progress', null, 0, 0, 0, []],['interrupted', null, 0, 0, 0, []],['invalid', null, 0, 0, 0, []],['io', null, 0, 0, 0, []],['is-directory', null, 0, 0, 0, []],['loop', null, 0, 0, 0, []],['too-many-links', null, 0, 0, 0, []],['message-size', null, 0, 0, 0, []],['name-too-long', null, 0, 0, 0, []],['no-device', null, 0, 0, 0, []],['no-entry', null, 0, 0, 0, []],['no-lock', null, 0, 0, 0, []],['insufficient-memory', null, 0, 0, 0, []],['insufficient-space', null, 0, 0, 0, []],['not-directory', null, 0, 0, 0, []],['not-empty', null, 0, 0, 0, []],['not-recoverable', null, 0, 0, 0, []],['unsupported', null, 0, 0, 0, []],['no-tty', null, 0, 0, 0, []],['no-such-device', null, 0, 0, 0, []],['overflow', null, 0, 0, 0, []],['not-permitted', null, 0, 0, 0, []],['pipe', null, 0, 0, 0, []],['read-only', null, 0, 0, 0, []],['invalid-seek', null, 0, 0, 0, []],['text-file-busy', null, 0, 0, 0, []],['cross-device', null, 0, 0, 0, []],['other', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4, 3, ['i32','i32','i32']],],
                variantSize32: 16,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 4,
                variantPayloadFlatTypes: ['i32','i32','i32'],
              } ), 16, 4, 4, ['i32','i32','i32','i32']],],
              variantSize32: 20,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 5,
              variantPayloadFlatTypes: ['i32','i32','i32','i32'],
            })
            ,
            lowerFn: 
            _lowerFlatResult({
              caseMetas: [
              [ 'ok', null, 20, 4, 4 ],
              [ 'err', _lowerFlatVariant({
                caseMetas: [[ 'access', null, 0, 0, 0 ],[ 'already', null, 0, 0, 0 ],[ 'bad-descriptor', null, 0, 0, 0 ],[ 'busy', null, 0, 0, 0 ],[ 'deadlock', null, 0, 0, 0 ],[ 'quota', null, 0, 0, 0 ],[ 'exist', null, 0, 0, 0 ],[ 'file-too-large', null, 0, 0, 0 ],[ 'illegal-byte-sequence', null, 0, 0, 0 ],[ 'in-progress', null, 0, 0, 0 ],[ 'interrupted', null, 0, 0, 0 ],[ 'invalid', null, 0, 0, 0 ],[ 'io', null, 0, 0, 0 ],[ 'is-directory', null, 0, 0, 0 ],[ 'loop', null, 0, 0, 0 ],[ 'too-many-links', null, 0, 0, 0 ],[ 'message-size', null, 0, 0, 0 ],[ 'name-too-long', null, 0, 0, 0 ],[ 'no-device', null, 0, 0, 0 ],[ 'no-entry', null, 0, 0, 0 ],[ 'no-lock', null, 0, 0, 0 ],[ 'insufficient-memory', null, 0, 0, 0 ],[ 'insufficient-space', null, 0, 0, 0 ],[ 'not-directory', null, 0, 0, 0 ],[ 'not-empty', null, 0, 0, 0 ],[ 'not-recoverable', null, 0, 0, 0 ],[ 'unsupported', null, 0, 0, 0 ],[ 'no-tty', null, 0, 0, 0 ],[ 'no-such-device', null, 0, 0, 0 ],[ 'overflow', null, 0, 0, 0 ],[ 'not-permitted', null, 0, 0, 0 ],[ 'pipe', null, 0, 0, 0 ],[ 'read-only', null, 0, 0, 0 ],[ 'invalid-seek', null, 0, 0, 0 ],[ 'text-file-busy', null, 0, 0, 0 ],[ 'cross-device', null, 0, 0, 0 ],[ 'other', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4, 3 ],],
                variantSize32: 16,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 4,
              } ), 20, 4, 4 ],
              ],
              variantSize32: 20,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 5,
            })
            ,
            payloadTypeName: 'Result(TypeResultIndex(2))',
            isNone: false,
            isNumeric: false,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 5,
            align32: 4,
            size32: 20,
          },
        })
        ],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: null,
        stringEncoding: 'utf8',
        getMemoryFn: () => null,
        getReallocFn: undefined,
        importFn: _trampoline27,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 27,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline27.manuallyAsync,
        paramLiftFns: [_liftFlatBorrow.bind(null, 2),_liftFlatStream({ streamTableIdx: 0, componentIdx: 0 }),_liftFlatU64],
        resultLowerFns: [_lowerFlatFuture({
          futureTableIdx: 1,
          futureNestingLevel: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: 
            _liftFlatResult({
              caseMetas: [['ok', null, 0, 0, 0, []],['err', _liftFlatVariant({
                caseMetas: [['access', null, 0, 0, 0, []],['already', null, 0, 0, 0, []],['bad-descriptor', null, 0, 0, 0, []],['busy', null, 0, 0, 0, []],['deadlock', null, 0, 0, 0, []],['quota', null, 0, 0, 0, []],['exist', null, 0, 0, 0, []],['file-too-large', null, 0, 0, 0, []],['illegal-byte-sequence', null, 0, 0, 0, []],['in-progress', null, 0, 0, 0, []],['interrupted', null, 0, 0, 0, []],['invalid', null, 0, 0, 0, []],['io', null, 0, 0, 0, []],['is-directory', null, 0, 0, 0, []],['loop', null, 0, 0, 0, []],['too-many-links', null, 0, 0, 0, []],['message-size', null, 0, 0, 0, []],['name-too-long', null, 0, 0, 0, []],['no-device', null, 0, 0, 0, []],['no-entry', null, 0, 0, 0, []],['no-lock', null, 0, 0, 0, []],['insufficient-memory', null, 0, 0, 0, []],['insufficient-space', null, 0, 0, 0, []],['not-directory', null, 0, 0, 0, []],['not-empty', null, 0, 0, 0, []],['not-recoverable', null, 0, 0, 0, []],['unsupported', null, 0, 0, 0, []],['no-tty', null, 0, 0, 0, []],['no-such-device', null, 0, 0, 0, []],['overflow', null, 0, 0, 0, []],['not-permitted', null, 0, 0, 0, []],['pipe', null, 0, 0, 0, []],['read-only', null, 0, 0, 0, []],['invalid-seek', null, 0, 0, 0, []],['text-file-busy', null, 0, 0, 0, []],['cross-device', null, 0, 0, 0, []],['other', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4, 3, ['i32','i32','i32']],],
                variantSize32: 16,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 4,
                variantPayloadFlatTypes: ['i32','i32','i32'],
              } ), 16, 4, 4, ['i32','i32','i32','i32']],],
              variantSize32: 20,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 5,
              variantPayloadFlatTypes: ['i32','i32','i32','i32'],
            })
            ,
            lowerFn: 
            _lowerFlatResult({
              caseMetas: [
              [ 'ok', null, 20, 4, 4 ],
              [ 'err', _lowerFlatVariant({
                caseMetas: [[ 'access', null, 0, 0, 0 ],[ 'already', null, 0, 0, 0 ],[ 'bad-descriptor', null, 0, 0, 0 ],[ 'busy', null, 0, 0, 0 ],[ 'deadlock', null, 0, 0, 0 ],[ 'quota', null, 0, 0, 0 ],[ 'exist', null, 0, 0, 0 ],[ 'file-too-large', null, 0, 0, 0 ],[ 'illegal-byte-sequence', null, 0, 0, 0 ],[ 'in-progress', null, 0, 0, 0 ],[ 'interrupted', null, 0, 0, 0 ],[ 'invalid', null, 0, 0, 0 ],[ 'io', null, 0, 0, 0 ],[ 'is-directory', null, 0, 0, 0 ],[ 'loop', null, 0, 0, 0 ],[ 'too-many-links', null, 0, 0, 0 ],[ 'message-size', null, 0, 0, 0 ],[ 'name-too-long', null, 0, 0, 0 ],[ 'no-device', null, 0, 0, 0 ],[ 'no-entry', null, 0, 0, 0 ],[ 'no-lock', null, 0, 0, 0 ],[ 'insufficient-memory', null, 0, 0, 0 ],[ 'insufficient-space', null, 0, 0, 0 ],[ 'not-directory', null, 0, 0, 0 ],[ 'not-empty', null, 0, 0, 0 ],[ 'not-recoverable', null, 0, 0, 0 ],[ 'unsupported', null, 0, 0, 0 ],[ 'no-tty', null, 0, 0, 0 ],[ 'no-such-device', null, 0, 0, 0 ],[ 'overflow', null, 0, 0, 0 ],[ 'not-permitted', null, 0, 0, 0 ],[ 'pipe', null, 0, 0, 0 ],[ 'read-only', null, 0, 0, 0 ],[ 'invalid-seek', null, 0, 0, 0 ],[ 'text-file-busy', null, 0, 0, 0 ],[ 'cross-device', null, 0, 0, 0 ],[ 'other', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4, 3 ],],
                variantSize32: 16,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 4,
              } ), 20, 4, 4 ],
              ],
              variantSize32: 20,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 5,
            })
            ,
            payloadTypeName: 'Result(TypeResultIndex(2))',
            isNone: false,
            isNumeric: false,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 5,
            align32: 4,
            size32: 20,
          },
        })
        ],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: null,
        stringEncoding: 'utf8',
        getMemoryFn: () => null,
        getReallocFn: undefined,
        importFn: _trampoline27,
      },
      );
      let trampoline28 = _trampoline28.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 28,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline28.manuallyAsync,
        paramLiftFns: [_liftFlatBorrow.bind(null, 2),_liftFlatStream({ streamTableIdx: 0, componentIdx: 0 })],
        resultLowerFns: [_lowerFlatFuture({
          futureTableIdx: 1,
          futureNestingLevel: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: 
            _liftFlatResult({
              caseMetas: [['ok', null, 0, 0, 0, []],['err', _liftFlatVariant({
                caseMetas: [['access', null, 0, 0, 0, []],['already', null, 0, 0, 0, []],['bad-descriptor', null, 0, 0, 0, []],['busy', null, 0, 0, 0, []],['deadlock', null, 0, 0, 0, []],['quota', null, 0, 0, 0, []],['exist', null, 0, 0, 0, []],['file-too-large', null, 0, 0, 0, []],['illegal-byte-sequence', null, 0, 0, 0, []],['in-progress', null, 0, 0, 0, []],['interrupted', null, 0, 0, 0, []],['invalid', null, 0, 0, 0, []],['io', null, 0, 0, 0, []],['is-directory', null, 0, 0, 0, []],['loop', null, 0, 0, 0, []],['too-many-links', null, 0, 0, 0, []],['message-size', null, 0, 0, 0, []],['name-too-long', null, 0, 0, 0, []],['no-device', null, 0, 0, 0, []],['no-entry', null, 0, 0, 0, []],['no-lock', null, 0, 0, 0, []],['insufficient-memory', null, 0, 0, 0, []],['insufficient-space', null, 0, 0, 0, []],['not-directory', null, 0, 0, 0, []],['not-empty', null, 0, 0, 0, []],['not-recoverable', null, 0, 0, 0, []],['unsupported', null, 0, 0, 0, []],['no-tty', null, 0, 0, 0, []],['no-such-device', null, 0, 0, 0, []],['overflow', null, 0, 0, 0, []],['not-permitted', null, 0, 0, 0, []],['pipe', null, 0, 0, 0, []],['read-only', null, 0, 0, 0, []],['invalid-seek', null, 0, 0, 0, []],['text-file-busy', null, 0, 0, 0, []],['cross-device', null, 0, 0, 0, []],['other', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4, 3, ['i32','i32','i32']],],
                variantSize32: 16,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 4,
                variantPayloadFlatTypes: ['i32','i32','i32'],
              } ), 16, 4, 4, ['i32','i32','i32','i32']],],
              variantSize32: 20,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 5,
              variantPayloadFlatTypes: ['i32','i32','i32','i32'],
            })
            ,
            lowerFn: 
            _lowerFlatResult({
              caseMetas: [
              [ 'ok', null, 20, 4, 4 ],
              [ 'err', _lowerFlatVariant({
                caseMetas: [[ 'access', null, 0, 0, 0 ],[ 'already', null, 0, 0, 0 ],[ 'bad-descriptor', null, 0, 0, 0 ],[ 'busy', null, 0, 0, 0 ],[ 'deadlock', null, 0, 0, 0 ],[ 'quota', null, 0, 0, 0 ],[ 'exist', null, 0, 0, 0 ],[ 'file-too-large', null, 0, 0, 0 ],[ 'illegal-byte-sequence', null, 0, 0, 0 ],[ 'in-progress', null, 0, 0, 0 ],[ 'interrupted', null, 0, 0, 0 ],[ 'invalid', null, 0, 0, 0 ],[ 'io', null, 0, 0, 0 ],[ 'is-directory', null, 0, 0, 0 ],[ 'loop', null, 0, 0, 0 ],[ 'too-many-links', null, 0, 0, 0 ],[ 'message-size', null, 0, 0, 0 ],[ 'name-too-long', null, 0, 0, 0 ],[ 'no-device', null, 0, 0, 0 ],[ 'no-entry', null, 0, 0, 0 ],[ 'no-lock', null, 0, 0, 0 ],[ 'insufficient-memory', null, 0, 0, 0 ],[ 'insufficient-space', null, 0, 0, 0 ],[ 'not-directory', null, 0, 0, 0 ],[ 'not-empty', null, 0, 0, 0 ],[ 'not-recoverable', null, 0, 0, 0 ],[ 'unsupported', null, 0, 0, 0 ],[ 'no-tty', null, 0, 0, 0 ],[ 'no-such-device', null, 0, 0, 0 ],[ 'overflow', null, 0, 0, 0 ],[ 'not-permitted', null, 0, 0, 0 ],[ 'pipe', null, 0, 0, 0 ],[ 'read-only', null, 0, 0, 0 ],[ 'invalid-seek', null, 0, 0, 0 ],[ 'text-file-busy', null, 0, 0, 0 ],[ 'cross-device', null, 0, 0, 0 ],[ 'other', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4, 3 ],],
                variantSize32: 16,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 4,
              } ), 20, 4, 4 ],
              ],
              variantSize32: 20,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 5,
            })
            ,
            payloadTypeName: 'Result(TypeResultIndex(2))',
            isNone: false,
            isNumeric: false,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 5,
            align32: 4,
            size32: 20,
          },
        })
        ],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: null,
        stringEncoding: 'utf8',
        getMemoryFn: () => null,
        getReallocFn: undefined,
        importFn: _trampoline28,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 28,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline28.manuallyAsync,
        paramLiftFns: [_liftFlatBorrow.bind(null, 2),_liftFlatStream({ streamTableIdx: 0, componentIdx: 0 })],
        resultLowerFns: [_lowerFlatFuture({
          futureTableIdx: 1,
          futureNestingLevel: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: 
            _liftFlatResult({
              caseMetas: [['ok', null, 0, 0, 0, []],['err', _liftFlatVariant({
                caseMetas: [['access', null, 0, 0, 0, []],['already', null, 0, 0, 0, []],['bad-descriptor', null, 0, 0, 0, []],['busy', null, 0, 0, 0, []],['deadlock', null, 0, 0, 0, []],['quota', null, 0, 0, 0, []],['exist', null, 0, 0, 0, []],['file-too-large', null, 0, 0, 0, []],['illegal-byte-sequence', null, 0, 0, 0, []],['in-progress', null, 0, 0, 0, []],['interrupted', null, 0, 0, 0, []],['invalid', null, 0, 0, 0, []],['io', null, 0, 0, 0, []],['is-directory', null, 0, 0, 0, []],['loop', null, 0, 0, 0, []],['too-many-links', null, 0, 0, 0, []],['message-size', null, 0, 0, 0, []],['name-too-long', null, 0, 0, 0, []],['no-device', null, 0, 0, 0, []],['no-entry', null, 0, 0, 0, []],['no-lock', null, 0, 0, 0, []],['insufficient-memory', null, 0, 0, 0, []],['insufficient-space', null, 0, 0, 0, []],['not-directory', null, 0, 0, 0, []],['not-empty', null, 0, 0, 0, []],['not-recoverable', null, 0, 0, 0, []],['unsupported', null, 0, 0, 0, []],['no-tty', null, 0, 0, 0, []],['no-such-device', null, 0, 0, 0, []],['overflow', null, 0, 0, 0, []],['not-permitted', null, 0, 0, 0, []],['pipe', null, 0, 0, 0, []],['read-only', null, 0, 0, 0, []],['invalid-seek', null, 0, 0, 0, []],['text-file-busy', null, 0, 0, 0, []],['cross-device', null, 0, 0, 0, []],['other', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4, 3, ['i32','i32','i32']],],
                variantSize32: 16,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 4,
                variantPayloadFlatTypes: ['i32','i32','i32'],
              } ), 16, 4, 4, ['i32','i32','i32','i32']],],
              variantSize32: 20,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 5,
              variantPayloadFlatTypes: ['i32','i32','i32','i32'],
            })
            ,
            lowerFn: 
            _lowerFlatResult({
              caseMetas: [
              [ 'ok', null, 20, 4, 4 ],
              [ 'err', _lowerFlatVariant({
                caseMetas: [[ 'access', null, 0, 0, 0 ],[ 'already', null, 0, 0, 0 ],[ 'bad-descriptor', null, 0, 0, 0 ],[ 'busy', null, 0, 0, 0 ],[ 'deadlock', null, 0, 0, 0 ],[ 'quota', null, 0, 0, 0 ],[ 'exist', null, 0, 0, 0 ],[ 'file-too-large', null, 0, 0, 0 ],[ 'illegal-byte-sequence', null, 0, 0, 0 ],[ 'in-progress', null, 0, 0, 0 ],[ 'interrupted', null, 0, 0, 0 ],[ 'invalid', null, 0, 0, 0 ],[ 'io', null, 0, 0, 0 ],[ 'is-directory', null, 0, 0, 0 ],[ 'loop', null, 0, 0, 0 ],[ 'too-many-links', null, 0, 0, 0 ],[ 'message-size', null, 0, 0, 0 ],[ 'name-too-long', null, 0, 0, 0 ],[ 'no-device', null, 0, 0, 0 ],[ 'no-entry', null, 0, 0, 0 ],[ 'no-lock', null, 0, 0, 0 ],[ 'insufficient-memory', null, 0, 0, 0 ],[ 'insufficient-space', null, 0, 0, 0 ],[ 'not-directory', null, 0, 0, 0 ],[ 'not-empty', null, 0, 0, 0 ],[ 'not-recoverable', null, 0, 0, 0 ],[ 'unsupported', null, 0, 0, 0 ],[ 'no-tty', null, 0, 0, 0 ],[ 'no-such-device', null, 0, 0, 0 ],[ 'overflow', null, 0, 0, 0 ],[ 'not-permitted', null, 0, 0, 0 ],[ 'pipe', null, 0, 0, 0 ],[ 'read-only', null, 0, 0, 0 ],[ 'invalid-seek', null, 0, 0, 0 ],[ 'text-file-busy', null, 0, 0, 0 ],[ 'cross-device', null, 0, 0, 0 ],[ 'other', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4, 3 ],],
                variantSize32: 16,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 4,
              } ), 20, 4, 4 ],
              ],
              variantSize32: 20,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 5,
            })
            ,
            payloadTypeName: 'Result(TypeResultIndex(2))',
            isNone: false,
            isNumeric: false,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 5,
            align32: 4,
            size32: 20,
          },
        })
        ],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: null,
        stringEncoding: 'utf8',
        getMemoryFn: () => null,
        getReallocFn: undefined,
        importFn: _trampoline28,
      },
      );
      let trampoline29 = _trampoline29.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 29,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline29.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [_lowerFlatOwn({
          componentIdx: 0,
          tableIdx: 3,
          lowerFn: 
          function lowerImportedOwnedHost_Fields(obj) {
            if (!(obj instanceof Fields)) {
              throw new TypeError('Resource error: Not a valid \"Fields\" resource.');
            }
            let handle = obj[symbolRscHandle];
            if (!handle) {
              const rep = obj[symbolRscRep] || ++captureCnt3;
              captureTable3.set(rep, obj);
              handle = rscTableCreateOwn(handleTable3, rep);
            }
            return handle;
          }
          ,
        })],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: null,
        stringEncoding: 'utf8',
        getMemoryFn: () => null,
        getReallocFn: undefined,
        importFn: _trampoline29,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 29,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline29.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [_lowerFlatOwn({
          componentIdx: 0,
          tableIdx: 3,
          lowerFn: 
          function lowerImportedOwnedHost_Fields(obj) {
            if (!(obj instanceof Fields)) {
              throw new TypeError('Resource error: Not a valid \"Fields\" resource.');
            }
            let handle = obj[symbolRscHandle];
            if (!handle) {
              const rep = obj[symbolRscRep] || ++captureCnt3;
              captureTable3.set(rep, obj);
              handle = rscTableCreateOwn(handleTable3, rep);
            }
            return handle;
          }
          ,
        })],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: null,
        stringEncoding: 'utf8',
        getMemoryFn: () => null,
        getReallocFn: undefined,
        importFn: _trampoline29,
      },
      );
      let trampoline30 = _trampoline30.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 30,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline30.manuallyAsync,
        paramLiftFns: [_liftFlatBorrow.bind(null, 5)],
        resultLowerFns: [_lowerFlatU16],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: null,
        stringEncoding: 'utf8',
        getMemoryFn: () => null,
        getReallocFn: undefined,
        importFn: _trampoline30,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 30,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline30.manuallyAsync,
        paramLiftFns: [_liftFlatBorrow.bind(null, 5)],
        resultLowerFns: [_lowerFlatU16],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: null,
        stringEncoding: 'utf8',
        getMemoryFn: () => null,
        getReallocFn: undefined,
        importFn: _trampoline30,
      },
      );
      function trampoline31(handle) {
        const handleEntry = rscTableRemove(handleTable0, handle);
        if (handleEntry.own) {
          
          const rsc = captureTable0.get(handleEntry.rep);
          if (rsc) {
            if (rsc[symbolDispose]) rsc[symbolDispose]();
            captureTable0.delete(handleEntry.rep);
          } else if (TerminalInput[symbolCabiDispose]) {
            TerminalInput[symbolCabiDispose](handleEntry.rep);
          }
        }
      }
      function trampoline32(handle) {
        const handleEntry = rscTableRemove(handleTable1, handle);
        if (handleEntry.own) {
          
          const rsc = captureTable1.get(handleEntry.rep);
          if (rsc) {
            if (rsc[symbolDispose]) rsc[symbolDispose]();
            captureTable1.delete(handleEntry.rep);
          } else if (TerminalOutput[symbolCabiDispose]) {
            TerminalOutput[symbolCabiDispose](handleEntry.rep);
          }
        }
      }
      const trampoline33 = new WebAssembly.Suspending(_suspendingImport(0, streamCancelRead.bind(null, {
        streamTableIdx: 0,
        isAsync: false,
        componentIdx: 0,
      })));
      const trampoline34 = new WebAssembly.Suspending(_suspendingImport(0, streamCancelWrite.bind(null, {
        streamTableIdx: 0,
        isAsync: false,
        componentIdx: 0,
      })));
      let trampoline35 = new WebAssembly.Suspending(_suspendingImport(0, _lowerImport.bind(
      null,
      {
        trampolineIdx: 35,
        componentIdx: 0,
        isAsync: true,
        isManualAsync: _trampoline35.manuallyAsync,
        paramLiftFns: [_liftFlatU64],
        resultLowerFns: [],
        hasResultPointer: false,
        funcTypeIsAsync: true,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: null,
        stringEncoding: 'utf8',
        getMemoryFn: () => null,
        getReallocFn: undefined,
        importFn: _trampoline35,
      },
      ), false, false, false));
      const trampoline36 = streamRead.bind(null, {
        componentIdx: 0,
        memoryIdx: 0,
        getMemoryFn: () => memory0,
        reallocIdx: undefined,
        getReallocFn: undefined,
        stringEncoding: 'utf8',
        isAsync: true,
        streamTableIdx: 0,
        elemMeta: {
          liftFn: _liftFlatU8,
          lowerFn: _lowerFlatU8,
          payloadTypeName: 'U8',
          isNone: false,
          isNumeric: true,
          isBorrowed: false,
          isAsyncValue: false,
          typedArray: Uint8Array,
          flatCount: 1,
          align32: 1,
          size32: 1,
        },
      });
      const trampoline37 = streamWrite.bind(null, {
        componentIdx: 0,
        memoryIdx: 0,
        getMemoryFn: () => memory0,
        reallocIdx: undefined,
        getReallocFn: undefined,
        stringEncoding: 'utf8',
        isAsync: true,
        streamTableIdx: 0,
        elemMeta: {
          liftFn: _liftFlatU8,
          lowerFn: _lowerFlatU8,
          payloadTypeName: 'U8',
          isNone: false,
          isNumeric: true,
          isBorrowed: false,
          isAsyncValue: false,
          typedArray: Uint8Array,
          flatCount: 1,
          align32: 1,
          size32: 1,
        },
      });
      const trampoline38 = futureRead.bind(null, {
        componentIdx: 0,
        memoryIdx: 0,
        getMemoryFn: () => memory0,
        reallocIdx: undefined,
        getReallocFn: undefined,
        stringEncoding: 'utf8',
        futureTableIdx: 0,
        isAsync: true,
      });
      let trampoline39 = _trampoline39.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 39,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline39.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [_lowerFlatTuple({ elemLowerMetas: [[_lowerFlatStream({
          streamTableIdx: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: _liftFlatU8,
            lowerFn: _lowerFlatU8,
            payloadTypeName: 'U8',
            isNone: false,
            isNumeric: true,
            isBorrowed: false,
            isAsyncValue: false,
            typedArray: Uint8Array,
            flatCount: 1,
            align32: 1,
            size32: 1,
          },
        })
        , 4, 4],[_lowerFlatFuture({
          futureTableIdx: 0,
          futureNestingLevel: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: 
            _liftFlatResult({
              caseMetas: [['ok', null, 0, 0, 0, []],['err', 
              _liftFlatEnum({
                caseMetas: [['io', null, 1, 1, 1],['illegal-byte-sequence', null, 1, 1, 1],['pipe', null, 1, 1, 1],],
                variantSize32: 1,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 1,
              })
              , 1, 1, 1, ['i32']],],
              variantSize32: 2,
              variantAlign32: 1,
              variantPayloadOffset32: 1,
              variantFlatCount: 2,
              variantPayloadFlatTypes: ['i32'],
            })
            ,
            lowerFn: 
            _lowerFlatResult({
              caseMetas: [
              [ 'ok', null, 2, 1, 1 ],
              [ 'err', 
              _lowerFlatEnum({
                caseMetas: [['io', null, 1, 1, 1],['illegal-byte-sequence', null, 1, 1, 1],['pipe', null, 1, 1, 1],],
                variantSize32: 1,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 1,
              })
              , 2, 1, 1 ],
              ],
              variantSize32: 2,
              variantAlign32: 1,
              variantPayloadOffset32: 1,
              variantFlatCount: 2,
            })
            ,
            payloadTypeName: 'Result(TypeResultIndex(1))',
            isNone: false,
            isNumeric: false,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 2,
            align32: 1,
            size32: 2,
          },
        })
        , 4, 4],], size32: 8, align32: 4 })],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline39,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 39,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline39.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [_lowerFlatTuple({ elemLowerMetas: [[_lowerFlatStream({
          streamTableIdx: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: _liftFlatU8,
            lowerFn: _lowerFlatU8,
            payloadTypeName: 'U8',
            isNone: false,
            isNumeric: true,
            isBorrowed: false,
            isAsyncValue: false,
            typedArray: Uint8Array,
            flatCount: 1,
            align32: 1,
            size32: 1,
          },
        })
        , 4, 4],[_lowerFlatFuture({
          futureTableIdx: 0,
          futureNestingLevel: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: 
            _liftFlatResult({
              caseMetas: [['ok', null, 0, 0, 0, []],['err', 
              _liftFlatEnum({
                caseMetas: [['io', null, 1, 1, 1],['illegal-byte-sequence', null, 1, 1, 1],['pipe', null, 1, 1, 1],],
                variantSize32: 1,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 1,
              })
              , 1, 1, 1, ['i32']],],
              variantSize32: 2,
              variantAlign32: 1,
              variantPayloadOffset32: 1,
              variantFlatCount: 2,
              variantPayloadFlatTypes: ['i32'],
            })
            ,
            lowerFn: 
            _lowerFlatResult({
              caseMetas: [
              [ 'ok', null, 2, 1, 1 ],
              [ 'err', 
              _lowerFlatEnum({
                caseMetas: [['io', null, 1, 1, 1],['illegal-byte-sequence', null, 1, 1, 1],['pipe', null, 1, 1, 1],],
                variantSize32: 1,
                variantAlign32: 1,
                variantPayloadOffset32: 1,
                variantFlatCount: 1,
              })
              , 2, 1, 1 ],
              ],
              variantSize32: 2,
              variantAlign32: 1,
              variantPayloadOffset32: 1,
              variantFlatCount: 2,
            })
            ,
            payloadTypeName: 'Result(TypeResultIndex(1))',
            isNone: false,
            isNumeric: false,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 2,
            align32: 1,
            size32: 2,
          },
        })
        , 4, 4],], size32: 8, align32: 4 })],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline39,
      },
      );
      const trampoline40 = futureRead.bind(null, {
        componentIdx: 0,
        memoryIdx: 0,
        getMemoryFn: () => memory0,
        reallocIdx: 0,
        getReallocFn: () => realloc0,
        stringEncoding: 'utf8',
        futureTableIdx: 1,
        isAsync: true,
      });
      let trampoline41 = _trampoline41.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 41,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline41.manuallyAsync,
        paramLiftFns: [_liftFlatBorrow.bind(null, 2),_liftFlatU64],
        resultLowerFns: [_lowerFlatTuple({ elemLowerMetas: [[_lowerFlatStream({
          streamTableIdx: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: _liftFlatU8,
            lowerFn: _lowerFlatU8,
            payloadTypeName: 'U8',
            isNone: false,
            isNumeric: true,
            isBorrowed: false,
            isAsyncValue: false,
            typedArray: Uint8Array,
            flatCount: 1,
            align32: 1,
            size32: 1,
          },
        })
        , 4, 4],[_lowerFlatFuture({
          futureTableIdx: 1,
          futureNestingLevel: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: 
            _liftFlatResult({
              caseMetas: [['ok', null, 0, 0, 0, []],['err', _liftFlatVariant({
                caseMetas: [['access', null, 0, 0, 0, []],['already', null, 0, 0, 0, []],['bad-descriptor', null, 0, 0, 0, []],['busy', null, 0, 0, 0, []],['deadlock', null, 0, 0, 0, []],['quota', null, 0, 0, 0, []],['exist', null, 0, 0, 0, []],['file-too-large', null, 0, 0, 0, []],['illegal-byte-sequence', null, 0, 0, 0, []],['in-progress', null, 0, 0, 0, []],['interrupted', null, 0, 0, 0, []],['invalid', null, 0, 0, 0, []],['io', null, 0, 0, 0, []],['is-directory', null, 0, 0, 0, []],['loop', null, 0, 0, 0, []],['too-many-links', null, 0, 0, 0, []],['message-size', null, 0, 0, 0, []],['name-too-long', null, 0, 0, 0, []],['no-device', null, 0, 0, 0, []],['no-entry', null, 0, 0, 0, []],['no-lock', null, 0, 0, 0, []],['insufficient-memory', null, 0, 0, 0, []],['insufficient-space', null, 0, 0, 0, []],['not-directory', null, 0, 0, 0, []],['not-empty', null, 0, 0, 0, []],['not-recoverable', null, 0, 0, 0, []],['unsupported', null, 0, 0, 0, []],['no-tty', null, 0, 0, 0, []],['no-such-device', null, 0, 0, 0, []],['overflow', null, 0, 0, 0, []],['not-permitted', null, 0, 0, 0, []],['pipe', null, 0, 0, 0, []],['read-only', null, 0, 0, 0, []],['invalid-seek', null, 0, 0, 0, []],['text-file-busy', null, 0, 0, 0, []],['cross-device', null, 0, 0, 0, []],['other', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4, 3, ['i32','i32','i32']],],
                variantSize32: 16,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 4,
                variantPayloadFlatTypes: ['i32','i32','i32'],
              } ), 16, 4, 4, ['i32','i32','i32','i32']],],
              variantSize32: 20,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 5,
              variantPayloadFlatTypes: ['i32','i32','i32','i32'],
            })
            ,
            lowerFn: 
            _lowerFlatResult({
              caseMetas: [
              [ 'ok', null, 20, 4, 4 ],
              [ 'err', _lowerFlatVariant({
                caseMetas: [[ 'access', null, 0, 0, 0 ],[ 'already', null, 0, 0, 0 ],[ 'bad-descriptor', null, 0, 0, 0 ],[ 'busy', null, 0, 0, 0 ],[ 'deadlock', null, 0, 0, 0 ],[ 'quota', null, 0, 0, 0 ],[ 'exist', null, 0, 0, 0 ],[ 'file-too-large', null, 0, 0, 0 ],[ 'illegal-byte-sequence', null, 0, 0, 0 ],[ 'in-progress', null, 0, 0, 0 ],[ 'interrupted', null, 0, 0, 0 ],[ 'invalid', null, 0, 0, 0 ],[ 'io', null, 0, 0, 0 ],[ 'is-directory', null, 0, 0, 0 ],[ 'loop', null, 0, 0, 0 ],[ 'too-many-links', null, 0, 0, 0 ],[ 'message-size', null, 0, 0, 0 ],[ 'name-too-long', null, 0, 0, 0 ],[ 'no-device', null, 0, 0, 0 ],[ 'no-entry', null, 0, 0, 0 ],[ 'no-lock', null, 0, 0, 0 ],[ 'insufficient-memory', null, 0, 0, 0 ],[ 'insufficient-space', null, 0, 0, 0 ],[ 'not-directory', null, 0, 0, 0 ],[ 'not-empty', null, 0, 0, 0 ],[ 'not-recoverable', null, 0, 0, 0 ],[ 'unsupported', null, 0, 0, 0 ],[ 'no-tty', null, 0, 0, 0 ],[ 'no-such-device', null, 0, 0, 0 ],[ 'overflow', null, 0, 0, 0 ],[ 'not-permitted', null, 0, 0, 0 ],[ 'pipe', null, 0, 0, 0 ],[ 'read-only', null, 0, 0, 0 ],[ 'invalid-seek', null, 0, 0, 0 ],[ 'text-file-busy', null, 0, 0, 0 ],[ 'cross-device', null, 0, 0, 0 ],[ 'other', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4, 3 ],],
                variantSize32: 16,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 4,
              } ), 20, 4, 4 ],
              ],
              variantSize32: 20,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 5,
            })
            ,
            payloadTypeName: 'Result(TypeResultIndex(2))',
            isNone: false,
            isNumeric: false,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 5,
            align32: 4,
            size32: 20,
          },
        })
        , 4, 4],], size32: 8, align32: 4 })],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline41,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 41,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline41.manuallyAsync,
        paramLiftFns: [_liftFlatBorrow.bind(null, 2),_liftFlatU64],
        resultLowerFns: [_lowerFlatTuple({ elemLowerMetas: [[_lowerFlatStream({
          streamTableIdx: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: _liftFlatU8,
            lowerFn: _lowerFlatU8,
            payloadTypeName: 'U8',
            isNone: false,
            isNumeric: true,
            isBorrowed: false,
            isAsyncValue: false,
            typedArray: Uint8Array,
            flatCount: 1,
            align32: 1,
            size32: 1,
          },
        })
        , 4, 4],[_lowerFlatFuture({
          futureTableIdx: 1,
          futureNestingLevel: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: 
            _liftFlatResult({
              caseMetas: [['ok', null, 0, 0, 0, []],['err', _liftFlatVariant({
                caseMetas: [['access', null, 0, 0, 0, []],['already', null, 0, 0, 0, []],['bad-descriptor', null, 0, 0, 0, []],['busy', null, 0, 0, 0, []],['deadlock', null, 0, 0, 0, []],['quota', null, 0, 0, 0, []],['exist', null, 0, 0, 0, []],['file-too-large', null, 0, 0, 0, []],['illegal-byte-sequence', null, 0, 0, 0, []],['in-progress', null, 0, 0, 0, []],['interrupted', null, 0, 0, 0, []],['invalid', null, 0, 0, 0, []],['io', null, 0, 0, 0, []],['is-directory', null, 0, 0, 0, []],['loop', null, 0, 0, 0, []],['too-many-links', null, 0, 0, 0, []],['message-size', null, 0, 0, 0, []],['name-too-long', null, 0, 0, 0, []],['no-device', null, 0, 0, 0, []],['no-entry', null, 0, 0, 0, []],['no-lock', null, 0, 0, 0, []],['insufficient-memory', null, 0, 0, 0, []],['insufficient-space', null, 0, 0, 0, []],['not-directory', null, 0, 0, 0, []],['not-empty', null, 0, 0, 0, []],['not-recoverable', null, 0, 0, 0, []],['unsupported', null, 0, 0, 0, []],['no-tty', null, 0, 0, 0, []],['no-such-device', null, 0, 0, 0, []],['overflow', null, 0, 0, 0, []],['not-permitted', null, 0, 0, 0, []],['pipe', null, 0, 0, 0, []],['read-only', null, 0, 0, 0, []],['invalid-seek', null, 0, 0, 0, []],['text-file-busy', null, 0, 0, 0, []],['cross-device', null, 0, 0, 0, []],['other', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4, 3, ['i32','i32','i32']],],
                variantSize32: 16,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 4,
                variantPayloadFlatTypes: ['i32','i32','i32'],
              } ), 16, 4, 4, ['i32','i32','i32','i32']],],
              variantSize32: 20,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 5,
              variantPayloadFlatTypes: ['i32','i32','i32','i32'],
            })
            ,
            lowerFn: 
            _lowerFlatResult({
              caseMetas: [
              [ 'ok', null, 20, 4, 4 ],
              [ 'err', _lowerFlatVariant({
                caseMetas: [[ 'access', null, 0, 0, 0 ],[ 'already', null, 0, 0, 0 ],[ 'bad-descriptor', null, 0, 0, 0 ],[ 'busy', null, 0, 0, 0 ],[ 'deadlock', null, 0, 0, 0 ],[ 'quota', null, 0, 0, 0 ],[ 'exist', null, 0, 0, 0 ],[ 'file-too-large', null, 0, 0, 0 ],[ 'illegal-byte-sequence', null, 0, 0, 0 ],[ 'in-progress', null, 0, 0, 0 ],[ 'interrupted', null, 0, 0, 0 ],[ 'invalid', null, 0, 0, 0 ],[ 'io', null, 0, 0, 0 ],[ 'is-directory', null, 0, 0, 0 ],[ 'loop', null, 0, 0, 0 ],[ 'too-many-links', null, 0, 0, 0 ],[ 'message-size', null, 0, 0, 0 ],[ 'name-too-long', null, 0, 0, 0 ],[ 'no-device', null, 0, 0, 0 ],[ 'no-entry', null, 0, 0, 0 ],[ 'no-lock', null, 0, 0, 0 ],[ 'insufficient-memory', null, 0, 0, 0 ],[ 'insufficient-space', null, 0, 0, 0 ],[ 'not-directory', null, 0, 0, 0 ],[ 'not-empty', null, 0, 0, 0 ],[ 'not-recoverable', null, 0, 0, 0 ],[ 'unsupported', null, 0, 0, 0 ],[ 'no-tty', null, 0, 0, 0 ],[ 'no-such-device', null, 0, 0, 0 ],[ 'overflow', null, 0, 0, 0 ],[ 'not-permitted', null, 0, 0, 0 ],[ 'pipe', null, 0, 0, 0 ],[ 'read-only', null, 0, 0, 0 ],[ 'invalid-seek', null, 0, 0, 0 ],[ 'text-file-busy', null, 0, 0, 0 ],[ 'cross-device', null, 0, 0, 0 ],[ 'other', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4, 3 ],],
                variantSize32: 16,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 4,
              } ), 20, 4, 4 ],
              ],
              variantSize32: 20,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 5,
            })
            ,
            payloadTypeName: 'Result(TypeResultIndex(2))',
            isNone: false,
            isNumeric: false,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 5,
            align32: 4,
            size32: 20,
          },
        })
        , 4, 4],], size32: 8, align32: 4 })],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline41,
      },
      );
      let trampoline42 = new WebAssembly.Suspending(_suspendingImport(0, _lowerImport.bind(
      null,
      {
        trampolineIdx: 42,
        componentIdx: 0,
        isAsync: true,
        isManualAsync: _trampoline42.manuallyAsync,
        paramLiftFns: [_liftFlatBorrow.bind(null, 2)],
        resultLowerFns: [
        _lowerFlatResult({
          caseMetas: [
          [ 'ok', _lowerFlatRecord({ fieldMetas: [['type', _lowerFlatVariant({
            caseMetas: [[ 'block-device', null, 0, 0, 0 ],[ 'character-device', null, 0, 0, 0 ],[ 'directory', null, 0, 0, 0 ],[ 'fifo', null, 0, 0, 0 ],[ 'symbolic-link', null, 0, 0, 0 ],[ 'regular-file', null, 0, 0, 0 ],[ 'socket', null, 0, 0, 0 ],[ 'other', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatStringAny, 8, 4, 2],
              ],
              variantSize32: 12,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 3,
              payloadMaybeNull: false,
            })
            , 12, 4, 3 ],],
            variantSize32: 16,
            variantAlign32: 4,
            variantPayloadOffset32: 4,
            variantFlatCount: 4,
          } ), 16, 4 ],['linkCount', _lowerFlatU64, 8, 8 ],['size', _lowerFlatU64, 8, 8 ],['dataAccessTimestamp', 
          _lowerFlatOption({
            caseMetas: [
            [ 'none', null, 0, 0, 0 ],
            [ 'some', _lowerFlatRecord({ fieldMetas: [['seconds', _lowerFlatS64, 8, 8 ],['nanoseconds', _lowerFlatU32, 4, 4 ],], size32: 16, align32: 8 }), 16, 8, 2],
            ],
            variantSize32: 24,
            variantAlign32: 8,
            variantPayloadOffset32: 8,
            variantFlatCount: 3,
            payloadMaybeNull: false,
          })
          , 24, 8 ],['dataModificationTimestamp', 
          _lowerFlatOption({
            caseMetas: [
            [ 'none', null, 0, 0, 0 ],
            [ 'some', _lowerFlatRecord({ fieldMetas: [['seconds', _lowerFlatS64, 8, 8 ],['nanoseconds', _lowerFlatU32, 4, 4 ],], size32: 16, align32: 8 }), 16, 8, 2],
            ],
            variantSize32: 24,
            variantAlign32: 8,
            variantPayloadOffset32: 8,
            variantFlatCount: 3,
            payloadMaybeNull: false,
          })
          , 24, 8 ],['statusChangeTimestamp', 
          _lowerFlatOption({
            caseMetas: [
            [ 'none', null, 0, 0, 0 ],
            [ 'some', _lowerFlatRecord({ fieldMetas: [['seconds', _lowerFlatS64, 8, 8 ],['nanoseconds', _lowerFlatU32, 4, 4 ],], size32: 16, align32: 8 }), 16, 8, 2],
            ],
            variantSize32: 24,
            variantAlign32: 8,
            variantPayloadOffset32: 8,
            variantFlatCount: 3,
            payloadMaybeNull: false,
          })
          , 24, 8 ],], size32: 104, align32: 8 }), 112, 8, 8 ],
          [ 'err', _lowerFlatVariant({
            caseMetas: [[ 'access', null, 0, 0, 0 ],[ 'already', null, 0, 0, 0 ],[ 'bad-descriptor', null, 0, 0, 0 ],[ 'busy', null, 0, 0, 0 ],[ 'deadlock', null, 0, 0, 0 ],[ 'quota', null, 0, 0, 0 ],[ 'exist', null, 0, 0, 0 ],[ 'file-too-large', null, 0, 0, 0 ],[ 'illegal-byte-sequence', null, 0, 0, 0 ],[ 'in-progress', null, 0, 0, 0 ],[ 'interrupted', null, 0, 0, 0 ],[ 'invalid', null, 0, 0, 0 ],[ 'io', null, 0, 0, 0 ],[ 'is-directory', null, 0, 0, 0 ],[ 'loop', null, 0, 0, 0 ],[ 'too-many-links', null, 0, 0, 0 ],[ 'message-size', null, 0, 0, 0 ],[ 'name-too-long', null, 0, 0, 0 ],[ 'no-device', null, 0, 0, 0 ],[ 'no-entry', null, 0, 0, 0 ],[ 'no-lock', null, 0, 0, 0 ],[ 'insufficient-memory', null, 0, 0, 0 ],[ 'insufficient-space', null, 0, 0, 0 ],[ 'not-directory', null, 0, 0, 0 ],[ 'not-empty', null, 0, 0, 0 ],[ 'not-recoverable', null, 0, 0, 0 ],[ 'unsupported', null, 0, 0, 0 ],[ 'no-tty', null, 0, 0, 0 ],[ 'no-such-device', null, 0, 0, 0 ],[ 'overflow', null, 0, 0, 0 ],[ 'not-permitted', null, 0, 0, 0 ],[ 'pipe', null, 0, 0, 0 ],[ 'read-only', null, 0, 0, 0 ],[ 'invalid-seek', null, 0, 0, 0 ],[ 'text-file-busy', null, 0, 0, 0 ],[ 'cross-device', null, 0, 0, 0 ],[ 'other', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatStringAny, 8, 4, 2],
              ],
              variantSize32: 12,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 3,
              payloadMaybeNull: false,
            })
            , 12, 4, 3 ],],
            variantSize32: 16,
            variantAlign32: 4,
            variantPayloadOffset32: 4,
            variantFlatCount: 4,
          } ), 112, 8, 8 ],
          ],
          variantSize32: 112,
          variantAlign32: 8,
          variantPayloadOffset32: 8,
          variantFlatCount: 16,
        })
        ],
        hasResultPointer: true,
        funcTypeIsAsync: true,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: () => realloc0,
        importFn: _trampoline42,
      },
      ), false, false, false));
      let trampoline43 = new WebAssembly.Suspending(_suspendingImport(0, _lowerImport.bind(
      null,
      {
        trampolineIdx: 43,
        componentIdx: 0,
        isAsync: true,
        isManualAsync: _trampoline43.manuallyAsync,
        paramLiftFns: [_liftFlatBorrow.bind(null, 2),_liftFlatFlags({ names: ['symlinkFollow'], size32: 1, align32: 1, intSizeBytes: 1 }),_liftFlatStringAny,_liftFlatFlags({ names: ['create','directory','exclusive','truncate'], size32: 1, align32: 1, intSizeBytes: 1 }),_liftFlatFlags({ names: ['read','write','fileIntegritySync','dataIntegritySync','requestedWriteSync','mutateDirectory'], size32: 1, align32: 1, intSizeBytes: 1 })],
        resultLowerFns: [
        _lowerFlatResult({
          caseMetas: [
          [ 'ok', _lowerFlatOwn({
            componentIdx: 0,
            tableIdx: 2,
            lowerFn: 
            function lowerImportedOwnedHost_Descriptor(obj) {
              if (!(obj instanceof Descriptor)) {
                throw new TypeError('Resource error: Not a valid \"Descriptor\" resource.');
              }
              let handle = obj[symbolRscHandle];
              if (!handle) {
                const rep = obj[symbolRscRep] || ++captureCnt2;
                captureTable2.set(rep, obj);
                handle = rscTableCreateOwn(handleTable2, rep);
              }
              return handle;
            }
            ,
          }), 20, 4, 4 ],
          [ 'err', _lowerFlatVariant({
            caseMetas: [[ 'access', null, 0, 0, 0 ],[ 'already', null, 0, 0, 0 ],[ 'bad-descriptor', null, 0, 0, 0 ],[ 'busy', null, 0, 0, 0 ],[ 'deadlock', null, 0, 0, 0 ],[ 'quota', null, 0, 0, 0 ],[ 'exist', null, 0, 0, 0 ],[ 'file-too-large', null, 0, 0, 0 ],[ 'illegal-byte-sequence', null, 0, 0, 0 ],[ 'in-progress', null, 0, 0, 0 ],[ 'interrupted', null, 0, 0, 0 ],[ 'invalid', null, 0, 0, 0 ],[ 'io', null, 0, 0, 0 ],[ 'is-directory', null, 0, 0, 0 ],[ 'loop', null, 0, 0, 0 ],[ 'too-many-links', null, 0, 0, 0 ],[ 'message-size', null, 0, 0, 0 ],[ 'name-too-long', null, 0, 0, 0 ],[ 'no-device', null, 0, 0, 0 ],[ 'no-entry', null, 0, 0, 0 ],[ 'no-lock', null, 0, 0, 0 ],[ 'insufficient-memory', null, 0, 0, 0 ],[ 'insufficient-space', null, 0, 0, 0 ],[ 'not-directory', null, 0, 0, 0 ],[ 'not-empty', null, 0, 0, 0 ],[ 'not-recoverable', null, 0, 0, 0 ],[ 'unsupported', null, 0, 0, 0 ],[ 'no-tty', null, 0, 0, 0 ],[ 'no-such-device', null, 0, 0, 0 ],[ 'overflow', null, 0, 0, 0 ],[ 'not-permitted', null, 0, 0, 0 ],[ 'pipe', null, 0, 0, 0 ],[ 'read-only', null, 0, 0, 0 ],[ 'invalid-seek', null, 0, 0, 0 ],[ 'text-file-busy', null, 0, 0, 0 ],[ 'cross-device', null, 0, 0, 0 ],[ 'other', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatStringAny, 8, 4, 2],
              ],
              variantSize32: 12,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 3,
              payloadMaybeNull: false,
            })
            , 12, 4, 3 ],],
            variantSize32: 16,
            variantAlign32: 4,
            variantPayloadOffset32: 4,
            variantFlatCount: 4,
          } ), 20, 4, 4 ],
          ],
          variantSize32: 20,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 5,
        })
        ],
        hasResultPointer: true,
        funcTypeIsAsync: true,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: () => realloc0,
        importFn: _trampoline43,
      },
      ), false, false, false));
      const trampoline44 = futureRead.bind(null, {
        componentIdx: 0,
        memoryIdx: 0,
        getMemoryFn: () => memory0,
        reallocIdx: 0,
        getReallocFn: () => realloc0,
        stringEncoding: 'utf8',
        futureTableIdx: 2,
        isAsync: true,
      });
      const trampoline45 = futureWrite.bind(null, {
        componentIdx: 0,
        memoryIdx: 0,
        getMemoryFn: () => memory0,
        reallocIdx: undefined,
        getReallocFn: undefined,
        stringEncoding: 'utf8',
        futureTableIdx: 2,
        isAsync: true,
      });
      const trampoline46 = futureWrite.bind(null, {
        componentIdx: 0,
        memoryIdx: 0,
        getMemoryFn: () => memory0,
        reallocIdx: undefined,
        getReallocFn: undefined,
        stringEncoding: 'utf8',
        futureTableIdx: 3,
        isAsync: true,
      });
      let trampoline47 = _trampoline47.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 47,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline47.manuallyAsync,
        paramLiftFns: [_liftFlatOwn({
          componentIdx: 0,
          tableIdx: 3,
          classNameFn: () => Fields,
          createResourceFn: 
          (handle) => {
            const rep = handleTable3[(handle << 1) + 1] & ~T_FLAG;
            let resourceObj = captureTable3.get(rep);
            if (!resourceObj) {
              resourceObj = Object.create(Fields.prototype);
              Object.defineProperty(resourceObj, symbolRscHandle, { writable: true, value: handle });
              Object.defineProperty(resourceObj, symbolRscRep, { writable: true, value: rep });
            } else {
              captureTable3.delete(rep);
            }
            rscTableRemove(handleTable3, handle);
            return resourceObj;
          }
          ,
        })
        ,
        _liftFlatOption({
          caseMetas: [
          ['none', null, 0, 0, 0, [] ],
          ['some', _liftFlatStream({ streamTableIdx: 0, componentIdx: 0 }), 4, 4, 1, ['i32'] ],
          ],
          variantSize32: 8,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 2,
          variantPayloadFlatTypes: ['i32'],
          payloadMaybeNull: false,
        })
        ,_liftFlatFuture({ futureTableIdx: 2, componentIdx: 0 }),
        _liftFlatOption({
          caseMetas: [
          ['none', null, 0, 0, 0, [] ],
          ['some', _liftFlatOwn({
            componentIdx: 0,
            tableIdx: 6,
            classNameFn: () => RequestOptions,
            createResourceFn: 
            (handle) => {
              const rep = handleTable6[(handle << 1) + 1] & ~T_FLAG;
              let resourceObj = captureTable6.get(rep);
              if (!resourceObj) {
                resourceObj = Object.create(RequestOptions.prototype);
                Object.defineProperty(resourceObj, symbolRscHandle, { writable: true, value: handle });
                Object.defineProperty(resourceObj, symbolRscRep, { writable: true, value: rep });
              } else {
                captureTable6.delete(rep);
              }
              rscTableRemove(handleTable6, handle);
              return resourceObj;
            }
            ,
          })
          , 4, 4, 1, ['i32'] ],
          ],
          variantSize32: 8,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 2,
          variantPayloadFlatTypes: ['i32'],
          payloadMaybeNull: false,
        })
        ],
        resultLowerFns: [_lowerFlatTuple({ elemLowerMetas: [[_lowerFlatOwn({
          componentIdx: 0,
          tableIdx: 4,
          lowerFn: 
          function lowerImportedOwnedHost_Request(obj) {
            if (!(obj instanceof Request)) {
              throw new TypeError('Resource error: Not a valid \"Request\" resource.');
            }
            let handle = obj[symbolRscHandle];
            if (!handle) {
              const rep = obj[symbolRscRep] || ++captureCnt4;
              captureTable4.set(rep, obj);
              handle = rscTableCreateOwn(handleTable4, rep);
            }
            return handle;
          }
          ,
        }), 4, 4],[_lowerFlatFuture({
          futureTableIdx: 3,
          futureNestingLevel: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: 
            _liftFlatResult({
              caseMetas: [['ok', null, 0, 0, 0, []],['err', _liftFlatVariant({
                caseMetas: [['DNS-timeout', null, 0, 0, 0, []],['DNS-error', _liftFlatRecord({ fieldMetas: [['rcode', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['infoCode', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU16, 2, 2, 1, ['i32'] ],
                  ],
                  variantSize32: 4,
                  variantAlign32: 2,
                  variantPayloadOffset32: 2,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 4, 2],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['destination-not-found', null, 0, 0, 0, []],['destination-unavailable', null, 0, 0, 0, []],['destination-IP-prohibited', null, 0, 0, 0, []],['destination-IP-unroutable', null, 0, 0, 0, []],['connection-refused', null, 0, 0, 0, []],['connection-terminated', null, 0, 0, 0, []],['connection-timeout', null, 0, 0, 0, []],['connection-read-timeout', null, 0, 0, 0, []],['connection-write-timeout', null, 0, 0, 0, []],['connection-limit-reached', null, 0, 0, 0, []],['TLS-protocol-error', null, 0, 0, 0, []],['TLS-certificate-error', null, 0, 0, 0, []],['TLS-alert-received', _liftFlatRecord({ fieldMetas: [['alertId', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU8, 1, 1, 1, ['i32'] ],
                  ],
                  variantSize32: 2,
                  variantAlign32: 1,
                  variantPayloadOffset32: 1,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 2, 1],['alertMessage', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-request-denied', null, 0, 0, 0, []],['HTTP-request-length-required', null, 0, 0, 0, []],['HTTP-request-body-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                  ],
                  variantSize32: 16,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i64'],
                  payloadMaybeNull: false,
                })
                , 16, 8, 2, ['i32','i64']],['HTTP-request-method-invalid', null, 0, 0, 0, []],['HTTP-request-URI-invalid', null, 0, 0, 0, []],['HTTP-request-URI-too-long', null, 0, 0, 0, []],['HTTP-request-header-section-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4, 2, ['i32','i32']],['HTTP-request-header-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatRecord({ fieldMetas: [['fieldName', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4],['fieldSize', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32'] ],
                  ],
                  variantSize32: 24,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 6,
                  variantPayloadFlatTypes: ['i32','i32','i32','i32','i32'],
                  payloadMaybeNull: false,
                })
                , 24, 4, 6, ['i32','i32','i32','i32','i32','i32']],['HTTP-request-trailer-section-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4, 2, ['i32','i32']],['HTTP-request-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['fieldSize', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-incomplete', null, 0, 0, 0, []],['HTTP-response-header-section-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4, 2, ['i32','i32']],['HTTP-response-header-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['fieldSize', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-body-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                  ],
                  variantSize32: 16,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i64'],
                  payloadMaybeNull: false,
                })
                , 16, 8, 2, ['i32','i64']],['HTTP-response-trailer-section-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4, 2, ['i32','i32']],['HTTP-response-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['fieldSize', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-transfer-coding', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-content-coding', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-timeout', null, 0, 0, 0, []],['HTTP-upgrade-failed', null, 0, 0, 0, []],['HTTP-protocol-error', null, 0, 0, 0, []],['loop-detected', null, 0, 0, 0, []],['configuration-error', null, 0, 0, 0, []],['internal-error', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4, 3, ['i32','i32','i32']],],
                variantSize32: 32,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 7,
                variantPayloadFlatTypes: ['i32','i64','i32','i32','i32','i32'],
              } ), 32, 8, 7, ['i32','i32','i64','i32','i32','i32','i32']],],
              variantSize32: 40,
              variantAlign32: 8,
              variantPayloadOffset32: 8,
              variantFlatCount: 8,
              variantPayloadFlatTypes: ['i32','i32','i64','i32','i32','i32','i32'],
            })
            ,
            lowerFn: 
            _lowerFlatResult({
              caseMetas: [
              [ 'ok', null, 40, 8, 8 ],
              [ 'err', _lowerFlatVariant({
                caseMetas: [[ 'DNS-timeout', null, 0, 0, 0 ],[ 'DNS-error', _lowerFlatRecord({ fieldMetas: [['rcode', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['infoCode', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU16, 2, 2, 1],
                  ],
                  variantSize32: 4,
                  variantAlign32: 2,
                  variantPayloadOffset32: 2,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 4, 2 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'destination-not-found', null, 0, 0, 0 ],[ 'destination-unavailable', null, 0, 0, 0 ],[ 'destination-IP-prohibited', null, 0, 0, 0 ],[ 'destination-IP-unroutable', null, 0, 0, 0 ],[ 'connection-refused', null, 0, 0, 0 ],[ 'connection-terminated', null, 0, 0, 0 ],[ 'connection-timeout', null, 0, 0, 0 ],[ 'connection-read-timeout', null, 0, 0, 0 ],[ 'connection-write-timeout', null, 0, 0, 0 ],[ 'connection-limit-reached', null, 0, 0, 0 ],[ 'TLS-protocol-error', null, 0, 0, 0 ],[ 'TLS-certificate-error', null, 0, 0, 0 ],[ 'TLS-alert-received', _lowerFlatRecord({ fieldMetas: [['alertId', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU8, 1, 1, 1],
                  ],
                  variantSize32: 2,
                  variantAlign32: 1,
                  variantPayloadOffset32: 1,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 2, 1 ],['alertMessage', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'HTTP-request-denied', null, 0, 0, 0 ],[ 'HTTP-request-length-required', null, 0, 0, 0 ],[ 'HTTP-request-body-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU64, 8, 8, 1],
                  ],
                  variantSize32: 16,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 16, 8, 2 ],[ 'HTTP-request-method-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-too-long', null, 0, 0, 0 ],[ 'HTTP-request-header-section-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4, 2 ],[ 'HTTP-request-header-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4 ],['fieldSize', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU32, 4, 4, 1],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5],
                  ],
                  variantSize32: 24,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 6,
                  payloadMaybeNull: false,
                })
                , 24, 4, 6 ],[ 'HTTP-request-trailer-section-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4, 2 ],[ 'HTTP-request-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['fieldSize', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-incomplete', null, 0, 0, 0 ],[ 'HTTP-response-header-section-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4, 2 ],[ 'HTTP-response-header-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['fieldSize', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-body-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU64, 8, 8, 1],
                  ],
                  variantSize32: 16,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 16, 8, 2 ],[ 'HTTP-response-trailer-section-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4, 2 ],[ 'HTTP-response-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['fieldSize', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-transfer-coding', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4, 3 ],[ 'HTTP-response-content-coding', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4, 3 ],[ 'HTTP-response-timeout', null, 0, 0, 0 ],[ 'HTTP-upgrade-failed', null, 0, 0, 0 ],[ 'HTTP-protocol-error', null, 0, 0, 0 ],[ 'loop-detected', null, 0, 0, 0 ],[ 'configuration-error', null, 0, 0, 0 ],[ 'internal-error', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4, 3 ],],
                variantSize32: 32,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 7,
              } ), 40, 8, 8 ],
              ],
              variantSize32: 40,
              variantAlign32: 8,
              variantPayloadOffset32: 8,
              variantFlatCount: 8,
            })
            ,
            payloadTypeName: 'Result(TypeResultIndex(6))',
            isNone: false,
            isNumeric: false,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 8,
            align32: 8,
            size32: 40,
          },
        })
        , 4, 4],], size32: 8, align32: 4 })],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline47,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 47,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline47.manuallyAsync,
        paramLiftFns: [_liftFlatOwn({
          componentIdx: 0,
          tableIdx: 3,
          classNameFn: () => Fields,
          createResourceFn: 
          (handle) => {
            const rep = handleTable3[(handle << 1) + 1] & ~T_FLAG;
            let resourceObj = captureTable3.get(rep);
            if (!resourceObj) {
              resourceObj = Object.create(Fields.prototype);
              Object.defineProperty(resourceObj, symbolRscHandle, { writable: true, value: handle });
              Object.defineProperty(resourceObj, symbolRscRep, { writable: true, value: rep });
            } else {
              captureTable3.delete(rep);
            }
            rscTableRemove(handleTable3, handle);
            return resourceObj;
          }
          ,
        })
        ,
        _liftFlatOption({
          caseMetas: [
          ['none', null, 0, 0, 0, [] ],
          ['some', _liftFlatStream({ streamTableIdx: 0, componentIdx: 0 }), 4, 4, 1, ['i32'] ],
          ],
          variantSize32: 8,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 2,
          variantPayloadFlatTypes: ['i32'],
          payloadMaybeNull: false,
        })
        ,_liftFlatFuture({ futureTableIdx: 2, componentIdx: 0 }),
        _liftFlatOption({
          caseMetas: [
          ['none', null, 0, 0, 0, [] ],
          ['some', _liftFlatOwn({
            componentIdx: 0,
            tableIdx: 6,
            classNameFn: () => RequestOptions,
            createResourceFn: 
            (handle) => {
              const rep = handleTable6[(handle << 1) + 1] & ~T_FLAG;
              let resourceObj = captureTable6.get(rep);
              if (!resourceObj) {
                resourceObj = Object.create(RequestOptions.prototype);
                Object.defineProperty(resourceObj, symbolRscHandle, { writable: true, value: handle });
                Object.defineProperty(resourceObj, symbolRscRep, { writable: true, value: rep });
              } else {
                captureTable6.delete(rep);
              }
              rscTableRemove(handleTable6, handle);
              return resourceObj;
            }
            ,
          })
          , 4, 4, 1, ['i32'] ],
          ],
          variantSize32: 8,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 2,
          variantPayloadFlatTypes: ['i32'],
          payloadMaybeNull: false,
        })
        ],
        resultLowerFns: [_lowerFlatTuple({ elemLowerMetas: [[_lowerFlatOwn({
          componentIdx: 0,
          tableIdx: 4,
          lowerFn: 
          function lowerImportedOwnedHost_Request(obj) {
            if (!(obj instanceof Request)) {
              throw new TypeError('Resource error: Not a valid \"Request\" resource.');
            }
            let handle = obj[symbolRscHandle];
            if (!handle) {
              const rep = obj[symbolRscRep] || ++captureCnt4;
              captureTable4.set(rep, obj);
              handle = rscTableCreateOwn(handleTable4, rep);
            }
            return handle;
          }
          ,
        }), 4, 4],[_lowerFlatFuture({
          futureTableIdx: 3,
          futureNestingLevel: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: 
            _liftFlatResult({
              caseMetas: [['ok', null, 0, 0, 0, []],['err', _liftFlatVariant({
                caseMetas: [['DNS-timeout', null, 0, 0, 0, []],['DNS-error', _liftFlatRecord({ fieldMetas: [['rcode', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['infoCode', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU16, 2, 2, 1, ['i32'] ],
                  ],
                  variantSize32: 4,
                  variantAlign32: 2,
                  variantPayloadOffset32: 2,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 4, 2],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['destination-not-found', null, 0, 0, 0, []],['destination-unavailable', null, 0, 0, 0, []],['destination-IP-prohibited', null, 0, 0, 0, []],['destination-IP-unroutable', null, 0, 0, 0, []],['connection-refused', null, 0, 0, 0, []],['connection-terminated', null, 0, 0, 0, []],['connection-timeout', null, 0, 0, 0, []],['connection-read-timeout', null, 0, 0, 0, []],['connection-write-timeout', null, 0, 0, 0, []],['connection-limit-reached', null, 0, 0, 0, []],['TLS-protocol-error', null, 0, 0, 0, []],['TLS-certificate-error', null, 0, 0, 0, []],['TLS-alert-received', _liftFlatRecord({ fieldMetas: [['alertId', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU8, 1, 1, 1, ['i32'] ],
                  ],
                  variantSize32: 2,
                  variantAlign32: 1,
                  variantPayloadOffset32: 1,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 2, 1],['alertMessage', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-request-denied', null, 0, 0, 0, []],['HTTP-request-length-required', null, 0, 0, 0, []],['HTTP-request-body-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                  ],
                  variantSize32: 16,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i64'],
                  payloadMaybeNull: false,
                })
                , 16, 8, 2, ['i32','i64']],['HTTP-request-method-invalid', null, 0, 0, 0, []],['HTTP-request-URI-invalid', null, 0, 0, 0, []],['HTTP-request-URI-too-long', null, 0, 0, 0, []],['HTTP-request-header-section-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4, 2, ['i32','i32']],['HTTP-request-header-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatRecord({ fieldMetas: [['fieldName', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4],['fieldSize', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32'] ],
                  ],
                  variantSize32: 24,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 6,
                  variantPayloadFlatTypes: ['i32','i32','i32','i32','i32'],
                  payloadMaybeNull: false,
                })
                , 24, 4, 6, ['i32','i32','i32','i32','i32','i32']],['HTTP-request-trailer-section-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4, 2, ['i32','i32']],['HTTP-request-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['fieldSize', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-incomplete', null, 0, 0, 0, []],['HTTP-response-header-section-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4, 2, ['i32','i32']],['HTTP-response-header-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['fieldSize', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-body-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                  ],
                  variantSize32: 16,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i64'],
                  payloadMaybeNull: false,
                })
                , 16, 8, 2, ['i32','i64']],['HTTP-response-trailer-section-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4, 2, ['i32','i32']],['HTTP-response-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['fieldSize', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-transfer-coding', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-content-coding', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-timeout', null, 0, 0, 0, []],['HTTP-upgrade-failed', null, 0, 0, 0, []],['HTTP-protocol-error', null, 0, 0, 0, []],['loop-detected', null, 0, 0, 0, []],['configuration-error', null, 0, 0, 0, []],['internal-error', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4, 3, ['i32','i32','i32']],],
                variantSize32: 32,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 7,
                variantPayloadFlatTypes: ['i32','i64','i32','i32','i32','i32'],
              } ), 32, 8, 7, ['i32','i32','i64','i32','i32','i32','i32']],],
              variantSize32: 40,
              variantAlign32: 8,
              variantPayloadOffset32: 8,
              variantFlatCount: 8,
              variantPayloadFlatTypes: ['i32','i32','i64','i32','i32','i32','i32'],
            })
            ,
            lowerFn: 
            _lowerFlatResult({
              caseMetas: [
              [ 'ok', null, 40, 8, 8 ],
              [ 'err', _lowerFlatVariant({
                caseMetas: [[ 'DNS-timeout', null, 0, 0, 0 ],[ 'DNS-error', _lowerFlatRecord({ fieldMetas: [['rcode', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['infoCode', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU16, 2, 2, 1],
                  ],
                  variantSize32: 4,
                  variantAlign32: 2,
                  variantPayloadOffset32: 2,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 4, 2 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'destination-not-found', null, 0, 0, 0 ],[ 'destination-unavailable', null, 0, 0, 0 ],[ 'destination-IP-prohibited', null, 0, 0, 0 ],[ 'destination-IP-unroutable', null, 0, 0, 0 ],[ 'connection-refused', null, 0, 0, 0 ],[ 'connection-terminated', null, 0, 0, 0 ],[ 'connection-timeout', null, 0, 0, 0 ],[ 'connection-read-timeout', null, 0, 0, 0 ],[ 'connection-write-timeout', null, 0, 0, 0 ],[ 'connection-limit-reached', null, 0, 0, 0 ],[ 'TLS-protocol-error', null, 0, 0, 0 ],[ 'TLS-certificate-error', null, 0, 0, 0 ],[ 'TLS-alert-received', _lowerFlatRecord({ fieldMetas: [['alertId', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU8, 1, 1, 1],
                  ],
                  variantSize32: 2,
                  variantAlign32: 1,
                  variantPayloadOffset32: 1,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 2, 1 ],['alertMessage', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'HTTP-request-denied', null, 0, 0, 0 ],[ 'HTTP-request-length-required', null, 0, 0, 0 ],[ 'HTTP-request-body-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU64, 8, 8, 1],
                  ],
                  variantSize32: 16,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 16, 8, 2 ],[ 'HTTP-request-method-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-too-long', null, 0, 0, 0 ],[ 'HTTP-request-header-section-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4, 2 ],[ 'HTTP-request-header-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4 ],['fieldSize', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU32, 4, 4, 1],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5],
                  ],
                  variantSize32: 24,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 6,
                  payloadMaybeNull: false,
                })
                , 24, 4, 6 ],[ 'HTTP-request-trailer-section-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4, 2 ],[ 'HTTP-request-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['fieldSize', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-incomplete', null, 0, 0, 0 ],[ 'HTTP-response-header-section-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4, 2 ],[ 'HTTP-response-header-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['fieldSize', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-body-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU64, 8, 8, 1],
                  ],
                  variantSize32: 16,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 16, 8, 2 ],[ 'HTTP-response-trailer-section-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4, 2 ],[ 'HTTP-response-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['fieldSize', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-transfer-coding', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4, 3 ],[ 'HTTP-response-content-coding', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4, 3 ],[ 'HTTP-response-timeout', null, 0, 0, 0 ],[ 'HTTP-upgrade-failed', null, 0, 0, 0 ],[ 'HTTP-protocol-error', null, 0, 0, 0 ],[ 'loop-detected', null, 0, 0, 0 ],[ 'configuration-error', null, 0, 0, 0 ],[ 'internal-error', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4, 3 ],],
                variantSize32: 32,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 7,
              } ), 40, 8, 8 ],
              ],
              variantSize32: 40,
              variantAlign32: 8,
              variantPayloadOffset32: 8,
              variantFlatCount: 8,
            })
            ,
            payloadTypeName: 'Result(TypeResultIndex(6))',
            isNone: false,
            isNumeric: false,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 8,
            align32: 8,
            size32: 40,
          },
        })
        , 4, 4],], size32: 8, align32: 4 })],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline47,
      },
      );
      let trampoline48 = _trampoline48.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 48,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline48.manuallyAsync,
        paramLiftFns: [_liftFlatBorrow.bind(null, 4),
        _liftFlatOption({
          caseMetas: [
          ['none', null, 0, 0, 0, [] ],
          ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
          ],
          variantSize32: 12,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 3,
          variantPayloadFlatTypes: ['i32','i32'],
          payloadMaybeNull: false,
        })
        ],
        resultLowerFns: [
        _lowerFlatResult({
          caseMetas: [
          [ 'ok', null, 1, 1, 1 ],
          [ 'err', null, 1, 1, 1 ],
          ],
          variantSize32: 1,
          variantAlign32: 1,
          variantPayloadOffset32: 1,
          variantFlatCount: 1,
        })
        ],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline48,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 48,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline48.manuallyAsync,
        paramLiftFns: [_liftFlatBorrow.bind(null, 4),
        _liftFlatOption({
          caseMetas: [
          ['none', null, 0, 0, 0, [] ],
          ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
          ],
          variantSize32: 12,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 3,
          variantPayloadFlatTypes: ['i32','i32'],
          payloadMaybeNull: false,
        })
        ],
        resultLowerFns: [
        _lowerFlatResult({
          caseMetas: [
          [ 'ok', null, 1, 1, 1 ],
          [ 'err', null, 1, 1, 1 ],
          ],
          variantSize32: 1,
          variantAlign32: 1,
          variantPayloadOffset32: 1,
          variantFlatCount: 1,
        })
        ],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline48,
      },
      );
      let trampoline49 = _trampoline49.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 49,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline49.manuallyAsync,
        paramLiftFns: [_liftFlatBorrow.bind(null, 4),
        _liftFlatOption({
          caseMetas: [
          ['none', null, 0, 0, 0, [] ],
          ['some', _liftFlatVariant({
            caseMetas: [['HTTP', null, 0, 0, 0, []],['HTTPS', null, 0, 0, 0, []],['other', _liftFlatStringAny, 8, 4, 2, ['i32','i32']],],
            variantSize32: 12,
            variantAlign32: 4,
            variantPayloadOffset32: 4,
            variantFlatCount: 3,
            variantPayloadFlatTypes: ['i32','i32'],
          } ), 12, 4, 3, ['i32','i32','i32'] ],
          ],
          variantSize32: 16,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 4,
          variantPayloadFlatTypes: ['i32','i32','i32'],
          payloadMaybeNull: false,
        })
        ],
        resultLowerFns: [
        _lowerFlatResult({
          caseMetas: [
          [ 'ok', null, 1, 1, 1 ],
          [ 'err', null, 1, 1, 1 ],
          ],
          variantSize32: 1,
          variantAlign32: 1,
          variantPayloadOffset32: 1,
          variantFlatCount: 1,
        })
        ],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline49,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 49,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline49.manuallyAsync,
        paramLiftFns: [_liftFlatBorrow.bind(null, 4),
        _liftFlatOption({
          caseMetas: [
          ['none', null, 0, 0, 0, [] ],
          ['some', _liftFlatVariant({
            caseMetas: [['HTTP', null, 0, 0, 0, []],['HTTPS', null, 0, 0, 0, []],['other', _liftFlatStringAny, 8, 4, 2, ['i32','i32']],],
            variantSize32: 12,
            variantAlign32: 4,
            variantPayloadOffset32: 4,
            variantFlatCount: 3,
            variantPayloadFlatTypes: ['i32','i32'],
          } ), 12, 4, 3, ['i32','i32','i32'] ],
          ],
          variantSize32: 16,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 4,
          variantPayloadFlatTypes: ['i32','i32','i32'],
          payloadMaybeNull: false,
        })
        ],
        resultLowerFns: [
        _lowerFlatResult({
          caseMetas: [
          [ 'ok', null, 1, 1, 1 ],
          [ 'err', null, 1, 1, 1 ],
          ],
          variantSize32: 1,
          variantAlign32: 1,
          variantPayloadOffset32: 1,
          variantFlatCount: 1,
        })
        ],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline49,
      },
      );
      let trampoline50 = _trampoline50.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 50,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline50.manuallyAsync,
        paramLiftFns: [_liftFlatBorrow.bind(null, 4),
        _liftFlatOption({
          caseMetas: [
          ['none', null, 0, 0, 0, [] ],
          ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
          ],
          variantSize32: 12,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 3,
          variantPayloadFlatTypes: ['i32','i32'],
          payloadMaybeNull: false,
        })
        ],
        resultLowerFns: [
        _lowerFlatResult({
          caseMetas: [
          [ 'ok', null, 1, 1, 1 ],
          [ 'err', null, 1, 1, 1 ],
          ],
          variantSize32: 1,
          variantAlign32: 1,
          variantPayloadOffset32: 1,
          variantFlatCount: 1,
        })
        ],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline50,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 50,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline50.manuallyAsync,
        paramLiftFns: [_liftFlatBorrow.bind(null, 4),
        _liftFlatOption({
          caseMetas: [
          ['none', null, 0, 0, 0, [] ],
          ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
          ],
          variantSize32: 12,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 3,
          variantPayloadFlatTypes: ['i32','i32'],
          payloadMaybeNull: false,
        })
        ],
        resultLowerFns: [
        _lowerFlatResult({
          caseMetas: [
          [ 'ok', null, 1, 1, 1 ],
          [ 'err', null, 1, 1, 1 ],
          ],
          variantSize32: 1,
          variantAlign32: 1,
          variantPayloadOffset32: 1,
          variantFlatCount: 1,
        })
        ],
        hasResultPointer: false,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline50,
      },
      );
      let trampoline51 = _trampoline51.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 51,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline51.manuallyAsync,
        paramLiftFns: [_liftFlatOwn({
          componentIdx: 0,
          tableIdx: 5,
          classNameFn: () => Response,
          createResourceFn: 
          (handle) => {
            const rep = handleTable5[(handle << 1) + 1] & ~T_FLAG;
            let resourceObj = captureTable5.get(rep);
            if (!resourceObj) {
              resourceObj = Object.create(Response.prototype);
              Object.defineProperty(resourceObj, symbolRscHandle, { writable: true, value: handle });
              Object.defineProperty(resourceObj, symbolRscRep, { writable: true, value: rep });
            } else {
              captureTable5.delete(rep);
            }
            rscTableRemove(handleTable5, handle);
            return resourceObj;
          }
          ,
        })
        ,_liftFlatFuture({ futureTableIdx: 3, componentIdx: 0 })],
        resultLowerFns: [_lowerFlatTuple({ elemLowerMetas: [[_lowerFlatStream({
          streamTableIdx: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: _liftFlatU8,
            lowerFn: _lowerFlatU8,
            payloadTypeName: 'U8',
            isNone: false,
            isNumeric: true,
            isBorrowed: false,
            isAsyncValue: false,
            typedArray: Uint8Array,
            flatCount: 1,
            align32: 1,
            size32: 1,
          },
        })
        , 4, 4],[_lowerFlatFuture({
          futureTableIdx: 2,
          futureNestingLevel: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: 
            _liftFlatResult({
              caseMetas: [['ok', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatOwn({
                  componentIdx: 0,
                  tableIdx: 3,
                  classNameFn: () => Fields,
                  createResourceFn: 
                  (handle) => {
                    const rep = handleTable3[(handle << 1) + 1] & ~T_FLAG;
                    let resourceObj = captureTable3.get(rep);
                    if (!resourceObj) {
                      resourceObj = Object.create(Fields.prototype);
                      Object.defineProperty(resourceObj, symbolRscHandle, { writable: true, value: handle });
                      Object.defineProperty(resourceObj, symbolRscRep, { writable: true, value: rep });
                    } else {
                      captureTable3.delete(rep);
                    }
                    rscTableRemove(handleTable3, handle);
                    return resourceObj;
                  }
                  ,
                })
                , 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4, 2, ['i32','i32']],['err', _liftFlatVariant({
                caseMetas: [['DNS-timeout', null, 0, 0, 0, []],['DNS-error', _liftFlatRecord({ fieldMetas: [['rcode', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['infoCode', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU16, 2, 2, 1, ['i32'] ],
                  ],
                  variantSize32: 4,
                  variantAlign32: 2,
                  variantPayloadOffset32: 2,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 4, 2],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['destination-not-found', null, 0, 0, 0, []],['destination-unavailable', null, 0, 0, 0, []],['destination-IP-prohibited', null, 0, 0, 0, []],['destination-IP-unroutable', null, 0, 0, 0, []],['connection-refused', null, 0, 0, 0, []],['connection-terminated', null, 0, 0, 0, []],['connection-timeout', null, 0, 0, 0, []],['connection-read-timeout', null, 0, 0, 0, []],['connection-write-timeout', null, 0, 0, 0, []],['connection-limit-reached', null, 0, 0, 0, []],['TLS-protocol-error', null, 0, 0, 0, []],['TLS-certificate-error', null, 0, 0, 0, []],['TLS-alert-received', _liftFlatRecord({ fieldMetas: [['alertId', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU8, 1, 1, 1, ['i32'] ],
                  ],
                  variantSize32: 2,
                  variantAlign32: 1,
                  variantPayloadOffset32: 1,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 2, 1],['alertMessage', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-request-denied', null, 0, 0, 0, []],['HTTP-request-length-required', null, 0, 0, 0, []],['HTTP-request-body-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                  ],
                  variantSize32: 16,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i64'],
                  payloadMaybeNull: false,
                })
                , 16, 8, 2, ['i32','i64']],['HTTP-request-method-invalid', null, 0, 0, 0, []],['HTTP-request-URI-invalid', null, 0, 0, 0, []],['HTTP-request-URI-too-long', null, 0, 0, 0, []],['HTTP-request-header-section-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4, 2, ['i32','i32']],['HTTP-request-header-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatRecord({ fieldMetas: [['fieldName', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4],['fieldSize', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32'] ],
                  ],
                  variantSize32: 24,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 6,
                  variantPayloadFlatTypes: ['i32','i32','i32','i32','i32'],
                  payloadMaybeNull: false,
                })
                , 24, 4, 6, ['i32','i32','i32','i32','i32','i32']],['HTTP-request-trailer-section-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4, 2, ['i32','i32']],['HTTP-request-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['fieldSize', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-incomplete', null, 0, 0, 0, []],['HTTP-response-header-section-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4, 2, ['i32','i32']],['HTTP-response-header-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['fieldSize', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-body-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                  ],
                  variantSize32: 16,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i64'],
                  payloadMaybeNull: false,
                })
                , 16, 8, 2, ['i32','i64']],['HTTP-response-trailer-section-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4, 2, ['i32','i32']],['HTTP-response-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['fieldSize', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-transfer-coding', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-content-coding', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-timeout', null, 0, 0, 0, []],['HTTP-upgrade-failed', null, 0, 0, 0, []],['HTTP-protocol-error', null, 0, 0, 0, []],['loop-detected', null, 0, 0, 0, []],['configuration-error', null, 0, 0, 0, []],['internal-error', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4, 3, ['i32','i32','i32']],],
                variantSize32: 32,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 7,
                variantPayloadFlatTypes: ['i32','i64','i32','i32','i32','i32'],
              } ), 32, 8, 7, ['i32','i32','i64','i32','i32','i32','i32']],],
              variantSize32: 40,
              variantAlign32: 8,
              variantPayloadOffset32: 8,
              variantFlatCount: 8,
              variantPayloadFlatTypes: ['i32','i32','i64','i32','i32','i32','i32'],
            })
            ,
            lowerFn: 
            _lowerFlatResult({
              caseMetas: [
              [ 'ok', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatOwn({
                  componentIdx: 0,
                  tableIdx: 3,
                  lowerFn: 
                  function lowerImportedOwnedHost_Fields(obj) {
                    if (!(obj instanceof Fields)) {
                      throw new TypeError('Resource error: Not a valid \"Fields\" resource.');
                    }
                    let handle = obj[symbolRscHandle];
                    if (!handle) {
                      const rep = obj[symbolRscRep] || ++captureCnt3;
                      captureTable3.set(rep, obj);
                      handle = rscTableCreateOwn(handleTable3, rep);
                    }
                    return handle;
                  }
                  ,
                }), 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 40, 8, 8 ],
              [ 'err', _lowerFlatVariant({
                caseMetas: [[ 'DNS-timeout', null, 0, 0, 0 ],[ 'DNS-error', _lowerFlatRecord({ fieldMetas: [['rcode', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['infoCode', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU16, 2, 2, 1],
                  ],
                  variantSize32: 4,
                  variantAlign32: 2,
                  variantPayloadOffset32: 2,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 4, 2 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'destination-not-found', null, 0, 0, 0 ],[ 'destination-unavailable', null, 0, 0, 0 ],[ 'destination-IP-prohibited', null, 0, 0, 0 ],[ 'destination-IP-unroutable', null, 0, 0, 0 ],[ 'connection-refused', null, 0, 0, 0 ],[ 'connection-terminated', null, 0, 0, 0 ],[ 'connection-timeout', null, 0, 0, 0 ],[ 'connection-read-timeout', null, 0, 0, 0 ],[ 'connection-write-timeout', null, 0, 0, 0 ],[ 'connection-limit-reached', null, 0, 0, 0 ],[ 'TLS-protocol-error', null, 0, 0, 0 ],[ 'TLS-certificate-error', null, 0, 0, 0 ],[ 'TLS-alert-received', _lowerFlatRecord({ fieldMetas: [['alertId', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU8, 1, 1, 1],
                  ],
                  variantSize32: 2,
                  variantAlign32: 1,
                  variantPayloadOffset32: 1,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 2, 1 ],['alertMessage', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'HTTP-request-denied', null, 0, 0, 0 ],[ 'HTTP-request-length-required', null, 0, 0, 0 ],[ 'HTTP-request-body-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU64, 8, 8, 1],
                  ],
                  variantSize32: 16,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 16, 8, 2 ],[ 'HTTP-request-method-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-too-long', null, 0, 0, 0 ],[ 'HTTP-request-header-section-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4, 2 ],[ 'HTTP-request-header-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4 ],['fieldSize', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU32, 4, 4, 1],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5],
                  ],
                  variantSize32: 24,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 6,
                  payloadMaybeNull: false,
                })
                , 24, 4, 6 ],[ 'HTTP-request-trailer-section-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4, 2 ],[ 'HTTP-request-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['fieldSize', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-incomplete', null, 0, 0, 0 ],[ 'HTTP-response-header-section-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4, 2 ],[ 'HTTP-response-header-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['fieldSize', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-body-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU64, 8, 8, 1],
                  ],
                  variantSize32: 16,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 16, 8, 2 ],[ 'HTTP-response-trailer-section-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4, 2 ],[ 'HTTP-response-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['fieldSize', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-transfer-coding', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4, 3 ],[ 'HTTP-response-content-coding', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4, 3 ],[ 'HTTP-response-timeout', null, 0, 0, 0 ],[ 'HTTP-upgrade-failed', null, 0, 0, 0 ],[ 'HTTP-protocol-error', null, 0, 0, 0 ],[ 'loop-detected', null, 0, 0, 0 ],[ 'configuration-error', null, 0, 0, 0 ],[ 'internal-error', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4, 3 ],],
                variantSize32: 32,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 7,
              } ), 40, 8, 8 ],
              ],
              variantSize32: 40,
              variantAlign32: 8,
              variantPayloadOffset32: 8,
              variantFlatCount: 8,
            })
            ,
            payloadTypeName: 'Result(TypeResultIndex(5))',
            isNone: false,
            isNumeric: false,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 8,
            align32: 8,
            size32: 40,
          },
        })
        , 4, 4],], size32: 8, align32: 4 })],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline51,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 51,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline51.manuallyAsync,
        paramLiftFns: [_liftFlatOwn({
          componentIdx: 0,
          tableIdx: 5,
          classNameFn: () => Response,
          createResourceFn: 
          (handle) => {
            const rep = handleTable5[(handle << 1) + 1] & ~T_FLAG;
            let resourceObj = captureTable5.get(rep);
            if (!resourceObj) {
              resourceObj = Object.create(Response.prototype);
              Object.defineProperty(resourceObj, symbolRscHandle, { writable: true, value: handle });
              Object.defineProperty(resourceObj, symbolRscRep, { writable: true, value: rep });
            } else {
              captureTable5.delete(rep);
            }
            rscTableRemove(handleTable5, handle);
            return resourceObj;
          }
          ,
        })
        ,_liftFlatFuture({ futureTableIdx: 3, componentIdx: 0 })],
        resultLowerFns: [_lowerFlatTuple({ elemLowerMetas: [[_lowerFlatStream({
          streamTableIdx: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: _liftFlatU8,
            lowerFn: _lowerFlatU8,
            payloadTypeName: 'U8',
            isNone: false,
            isNumeric: true,
            isBorrowed: false,
            isAsyncValue: false,
            typedArray: Uint8Array,
            flatCount: 1,
            align32: 1,
            size32: 1,
          },
        })
        , 4, 4],[_lowerFlatFuture({
          futureTableIdx: 2,
          futureNestingLevel: 0,
          componentIdx: 0,
          elemMeta: {
            liftFn: 
            _liftFlatResult({
              caseMetas: [['ok', 
              _liftFlatOption({
                caseMetas: [
                ['none', null, 0, 0, 0, [] ],
                ['some', _liftFlatOwn({
                  componentIdx: 0,
                  tableIdx: 3,
                  classNameFn: () => Fields,
                  createResourceFn: 
                  (handle) => {
                    const rep = handleTable3[(handle << 1) + 1] & ~T_FLAG;
                    let resourceObj = captureTable3.get(rep);
                    if (!resourceObj) {
                      resourceObj = Object.create(Fields.prototype);
                      Object.defineProperty(resourceObj, symbolRscHandle, { writable: true, value: handle });
                      Object.defineProperty(resourceObj, symbolRscRep, { writable: true, value: rep });
                    } else {
                      captureTable3.delete(rep);
                    }
                    rscTableRemove(handleTable3, handle);
                    return resourceObj;
                  }
                  ,
                })
                , 4, 4, 1, ['i32'] ],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                variantPayloadFlatTypes: ['i32'],
                payloadMaybeNull: false,
              })
              , 8, 4, 2, ['i32','i32']],['err', _liftFlatVariant({
                caseMetas: [['DNS-timeout', null, 0, 0, 0, []],['DNS-error', _liftFlatRecord({ fieldMetas: [['rcode', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['infoCode', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU16, 2, 2, 1, ['i32'] ],
                  ],
                  variantSize32: 4,
                  variantAlign32: 2,
                  variantPayloadOffset32: 2,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 4, 2],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['destination-not-found', null, 0, 0, 0, []],['destination-unavailable', null, 0, 0, 0, []],['destination-IP-prohibited', null, 0, 0, 0, []],['destination-IP-unroutable', null, 0, 0, 0, []],['connection-refused', null, 0, 0, 0, []],['connection-terminated', null, 0, 0, 0, []],['connection-timeout', null, 0, 0, 0, []],['connection-read-timeout', null, 0, 0, 0, []],['connection-write-timeout', null, 0, 0, 0, []],['connection-limit-reached', null, 0, 0, 0, []],['TLS-protocol-error', null, 0, 0, 0, []],['TLS-certificate-error', null, 0, 0, 0, []],['TLS-alert-received', _liftFlatRecord({ fieldMetas: [['alertId', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU8, 1, 1, 1, ['i32'] ],
                  ],
                  variantSize32: 2,
                  variantAlign32: 1,
                  variantPayloadOffset32: 1,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 2, 1],['alertMessage', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],], size32: 16, align32: 4 }), 16, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-request-denied', null, 0, 0, 0, []],['HTTP-request-length-required', null, 0, 0, 0, []],['HTTP-request-body-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                  ],
                  variantSize32: 16,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i64'],
                  payloadMaybeNull: false,
                })
                , 16, 8, 2, ['i32','i64']],['HTTP-request-method-invalid', null, 0, 0, 0, []],['HTTP-request-URI-invalid', null, 0, 0, 0, []],['HTTP-request-URI-too-long', null, 0, 0, 0, []],['HTTP-request-header-section-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4, 2, ['i32','i32']],['HTTP-request-header-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatRecord({ fieldMetas: [['fieldName', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    variantPayloadFlatTypes: ['i32','i32'],
                    payloadMaybeNull: false,
                  })
                  , 12, 4],['fieldSize', 
                  _liftFlatOption({
                    caseMetas: [
                    ['none', null, 0, 0, 0, [] ],
                    ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    variantPayloadFlatTypes: ['i32'],
                    payloadMaybeNull: false,
                  })
                  , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32'] ],
                  ],
                  variantSize32: 24,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 6,
                  variantPayloadFlatTypes: ['i32','i32','i32','i32','i32'],
                  payloadMaybeNull: false,
                })
                , 24, 4, 6, ['i32','i32','i32','i32','i32','i32']],['HTTP-request-trailer-section-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4, 2, ['i32','i32']],['HTTP-request-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['fieldSize', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-incomplete', null, 0, 0, 0, []],['HTTP-response-header-section-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4, 2, ['i32','i32']],['HTTP-response-header-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['fieldSize', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-body-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU64, 8, 8, 1, ['i64'] ],
                  ],
                  variantSize32: 16,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i64'],
                  payloadMaybeNull: false,
                })
                , 16, 8, 2, ['i32','i64']],['HTTP-response-trailer-section-size', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4, 2, ['i32','i32']],['HTTP-response-trailer-size', _liftFlatRecord({ fieldMetas: [['fieldName', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4],['fieldSize', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatU32, 4, 4, 1, ['i32'] ],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  variantPayloadFlatTypes: ['i32'],
                  payloadMaybeNull: false,
                })
                , 8, 4],], size32: 20, align32: 4 }), 20, 4, 5, ['i32','i32','i32','i32','i32']],['HTTP-response-transfer-coding', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-content-coding', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4, 3, ['i32','i32','i32']],['HTTP-response-timeout', null, 0, 0, 0, []],['HTTP-upgrade-failed', null, 0, 0, 0, []],['HTTP-protocol-error', null, 0, 0, 0, []],['loop-detected', null, 0, 0, 0, []],['configuration-error', null, 0, 0, 0, []],['internal-error', 
                _liftFlatOption({
                  caseMetas: [
                  ['none', null, 0, 0, 0, [] ],
                  ['some', _liftFlatStringAny, 8, 4, 2, ['i32','i32'] ],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  variantPayloadFlatTypes: ['i32','i32'],
                  payloadMaybeNull: false,
                })
                , 12, 4, 3, ['i32','i32','i32']],],
                variantSize32: 32,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 7,
                variantPayloadFlatTypes: ['i32','i64','i32','i32','i32','i32'],
              } ), 32, 8, 7, ['i32','i32','i64','i32','i32','i32','i32']],],
              variantSize32: 40,
              variantAlign32: 8,
              variantPayloadOffset32: 8,
              variantFlatCount: 8,
              variantPayloadFlatTypes: ['i32','i32','i64','i32','i32','i32','i32'],
            })
            ,
            lowerFn: 
            _lowerFlatResult({
              caseMetas: [
              [ 'ok', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatOwn({
                  componentIdx: 0,
                  tableIdx: 3,
                  lowerFn: 
                  function lowerImportedOwnedHost_Fields(obj) {
                    if (!(obj instanceof Fields)) {
                      throw new TypeError('Resource error: Not a valid \"Fields\" resource.');
                    }
                    let handle = obj[symbolRscHandle];
                    if (!handle) {
                      const rep = obj[symbolRscRep] || ++captureCnt3;
                      captureTable3.set(rep, obj);
                      handle = rscTableCreateOwn(handleTable3, rep);
                    }
                    return handle;
                  }
                  ,
                }), 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 40, 8, 8 ],
              [ 'err', _lowerFlatVariant({
                caseMetas: [[ 'DNS-timeout', null, 0, 0, 0 ],[ 'DNS-error', _lowerFlatRecord({ fieldMetas: [['rcode', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['infoCode', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU16, 2, 2, 1],
                  ],
                  variantSize32: 4,
                  variantAlign32: 2,
                  variantPayloadOffset32: 2,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 4, 2 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'destination-not-found', null, 0, 0, 0 ],[ 'destination-unavailable', null, 0, 0, 0 ],[ 'destination-IP-prohibited', null, 0, 0, 0 ],[ 'destination-IP-unroutable', null, 0, 0, 0 ],[ 'connection-refused', null, 0, 0, 0 ],[ 'connection-terminated', null, 0, 0, 0 ],[ 'connection-timeout', null, 0, 0, 0 ],[ 'connection-read-timeout', null, 0, 0, 0 ],[ 'connection-write-timeout', null, 0, 0, 0 ],[ 'connection-limit-reached', null, 0, 0, 0 ],[ 'TLS-protocol-error', null, 0, 0, 0 ],[ 'TLS-certificate-error', null, 0, 0, 0 ],[ 'TLS-alert-received', _lowerFlatRecord({ fieldMetas: [['alertId', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU8, 1, 1, 1],
                  ],
                  variantSize32: 2,
                  variantAlign32: 1,
                  variantPayloadOffset32: 1,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 2, 1 ],['alertMessage', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'HTTP-request-denied', null, 0, 0, 0 ],[ 'HTTP-request-length-required', null, 0, 0, 0 ],[ 'HTTP-request-body-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU64, 8, 8, 1],
                  ],
                  variantSize32: 16,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 16, 8, 2 ],[ 'HTTP-request-method-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-too-long', null, 0, 0, 0 ],[ 'HTTP-request-header-section-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4, 2 ],[ 'HTTP-request-header-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatStringAny, 8, 4, 2],
                    ],
                    variantSize32: 12,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 3,
                    payloadMaybeNull: false,
                  })
                  , 12, 4 ],['fieldSize', 
                  _lowerFlatOption({
                    caseMetas: [
                    [ 'none', null, 0, 0, 0 ],
                    [ 'some', _lowerFlatU32, 4, 4, 1],
                    ],
                    variantSize32: 8,
                    variantAlign32: 4,
                    variantPayloadOffset32: 4,
                    variantFlatCount: 2,
                    payloadMaybeNull: false,
                  })
                  , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5],
                  ],
                  variantSize32: 24,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 6,
                  payloadMaybeNull: false,
                })
                , 24, 4, 6 ],[ 'HTTP-request-trailer-section-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4, 2 ],[ 'HTTP-request-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['fieldSize', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-incomplete', null, 0, 0, 0 ],[ 'HTTP-response-header-section-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4, 2 ],[ 'HTTP-response-header-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['fieldSize', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-body-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU64, 8, 8, 1],
                  ],
                  variantSize32: 16,
                  variantAlign32: 8,
                  variantPayloadOffset32: 8,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 16, 8, 2 ],[ 'HTTP-response-trailer-section-size', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4, 2 ],[ 'HTTP-response-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4 ],['fieldSize', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatU32, 4, 4, 1],
                  ],
                  variantSize32: 8,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 2,
                  payloadMaybeNull: false,
                })
                , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-transfer-coding', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4, 3 ],[ 'HTTP-response-content-coding', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4, 3 ],[ 'HTTP-response-timeout', null, 0, 0, 0 ],[ 'HTTP-upgrade-failed', null, 0, 0, 0 ],[ 'HTTP-protocol-error', null, 0, 0, 0 ],[ 'loop-detected', null, 0, 0, 0 ],[ 'configuration-error', null, 0, 0, 0 ],[ 'internal-error', 
                _lowerFlatOption({
                  caseMetas: [
                  [ 'none', null, 0, 0, 0 ],
                  [ 'some', _lowerFlatStringAny, 8, 4, 2],
                  ],
                  variantSize32: 12,
                  variantAlign32: 4,
                  variantPayloadOffset32: 4,
                  variantFlatCount: 3,
                  payloadMaybeNull: false,
                })
                , 12, 4, 3 ],],
                variantSize32: 32,
                variantAlign32: 8,
                variantPayloadOffset32: 8,
                variantFlatCount: 7,
              } ), 40, 8, 8 ],
              ],
              variantSize32: 40,
              variantAlign32: 8,
              variantPayloadOffset32: 8,
              variantFlatCount: 8,
            })
            ,
            payloadTypeName: 'Result(TypeResultIndex(5))',
            isNone: false,
            isNumeric: false,
            isBorrowed: false,
            isAsyncValue: false,
            flatCount: 8,
            align32: 8,
            size32: 40,
          },
        })
        , 4, 4],], size32: 8, align32: 4 })],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline51,
      },
      );
      
      const trampoline52Wait = waitableSetWait.bind(null, {
        componentIdx: 0,
        isAsync: false,
        isCancellable: false,
        memoryIdx: 0,
        getMemoryFn: () => memory0,
      });
      const trampoline52 = _conditionalSuspending2I32ToI32(
      _suspendingImport(0, (waitableSetRep, resultPtr) => trampoline52Wait(waitableSetRep, resultPtr, true), true),
      _suspendingImport(0, trampoline52Wait),
      );
      
      
      const trampoline53 = waitableSetPoll.bind(
      null,
      {
        componentIdx: 0,
        isAsync: false,
        isCancellable: false,
        memoryIdx: 0,
        getMemoryFn: () => memory0,
      }
      );
      
      let trampoline54 = _trampoline54.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 54,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline54.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [_lowerFlatList({
          elemLowerFn: _lowerFlatTuple({ elemLowerMetas: [[_lowerFlatStringAny, 8, 4],[_lowerFlatStringAny, 8, 4],], size32: 16, align32: 4 }),
          elemSize32: 16,
          elemAlign32: 4,
        })],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: () => realloc0,
        importFn: _trampoline54,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 54,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline54.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [_lowerFlatList({
          elemLowerFn: _lowerFlatTuple({ elemLowerMetas: [[_lowerFlatStringAny, 8, 4],[_lowerFlatStringAny, 8, 4],], size32: 16, align32: 4 }),
          elemSize32: 16,
          elemAlign32: 4,
        })],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: () => realloc0,
        importFn: _trampoline54,
      },
      );
      let trampoline55 = _trampoline55.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 55,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline55.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [_lowerFlatList({
          elemLowerFn: _lowerFlatStringAny,
          elemSize32: 8,
          elemAlign32: 4,
        })],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: () => realloc0,
        importFn: _trampoline55,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 55,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline55.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [_lowerFlatList({
          elemLowerFn: _lowerFlatStringAny,
          elemSize32: 8,
          elemAlign32: 4,
        })],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: () => realloc0,
        importFn: _trampoline55,
      },
      );
      let trampoline56 = _trampoline56.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 56,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline56.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [
        _lowerFlatOption({
          caseMetas: [
          [ 'none', null, 0, 0, 0 ],
          [ 'some', _lowerFlatStringAny, 8, 4, 2],
          ],
          variantSize32: 12,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 3,
          payloadMaybeNull: false,
        })
        ],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: () => realloc0,
        importFn: _trampoline56,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 56,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline56.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [
        _lowerFlatOption({
          caseMetas: [
          [ 'none', null, 0, 0, 0 ],
          [ 'some', _lowerFlatStringAny, 8, 4, 2],
          ],
          variantSize32: 12,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 3,
          payloadMaybeNull: false,
        })
        ],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: () => realloc0,
        importFn: _trampoline56,
      },
      );
      let trampoline57 = _trampoline57.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 57,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline57.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [_lowerFlatList({
          elemLowerFn: _lowerFlatTuple({ elemLowerMetas: [[_lowerFlatOwn({
            componentIdx: 0,
            tableIdx: 2,
            lowerFn: 
            function lowerImportedOwnedHost_Descriptor(obj) {
              if (!(obj instanceof Descriptor)) {
                throw new TypeError('Resource error: Not a valid \"Descriptor\" resource.');
              }
              let handle = obj[symbolRscHandle];
              if (!handle) {
                const rep = obj[symbolRscRep] || ++captureCnt2;
                captureTable2.set(rep, obj);
                handle = rscTableCreateOwn(handleTable2, rep);
              }
              return handle;
            }
            ,
          }), 4, 4],[_lowerFlatStringAny, 8, 4],], size32: 12, align32: 4 }),
          elemSize32: 12,
          elemAlign32: 4,
        })],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: () => realloc0,
        importFn: _trampoline57,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 57,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline57.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [_lowerFlatList({
          elemLowerFn: _lowerFlatTuple({ elemLowerMetas: [[_lowerFlatOwn({
            componentIdx: 0,
            tableIdx: 2,
            lowerFn: 
            function lowerImportedOwnedHost_Descriptor(obj) {
              if (!(obj instanceof Descriptor)) {
                throw new TypeError('Resource error: Not a valid \"Descriptor\" resource.');
              }
              let handle = obj[symbolRscHandle];
              if (!handle) {
                const rep = obj[symbolRscRep] || ++captureCnt2;
                captureTable2.set(rep, obj);
                handle = rscTableCreateOwn(handleTable2, rep);
              }
              return handle;
            }
            ,
          }), 4, 4],[_lowerFlatStringAny, 8, 4],], size32: 12, align32: 4 }),
          elemSize32: 12,
          elemAlign32: 4,
        })],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: () => realloc0,
        importFn: _trampoline57,
      },
      );
      let trampoline58 = new WebAssembly.Suspending(_suspendingImport(0, _lowerImport.bind(
      null,
      {
        trampolineIdx: 58,
        componentIdx: 0,
        isAsync: true,
        isManualAsync: _trampoline58.manuallyAsync,
        paramLiftFns: [_liftFlatOwn({
          componentIdx: 0,
          tableIdx: 4,
          classNameFn: () => Request,
          createResourceFn: 
          (handle) => {
            const rep = handleTable4[(handle << 1) + 1] & ~T_FLAG;
            let resourceObj = captureTable4.get(rep);
            if (!resourceObj) {
              resourceObj = Object.create(Request.prototype);
              Object.defineProperty(resourceObj, symbolRscHandle, { writable: true, value: handle });
              Object.defineProperty(resourceObj, symbolRscRep, { writable: true, value: rep });
            } else {
              captureTable4.delete(rep);
            }
            rscTableRemove(handleTable4, handle);
            return resourceObj;
          }
          ,
        })
        ],
        resultLowerFns: [
        _lowerFlatResult({
          caseMetas: [
          [ 'ok', _lowerFlatOwn({
            componentIdx: 0,
            tableIdx: 5,
            lowerFn: 
            function lowerImportedOwnedHost_Response(obj) {
              if (!(obj instanceof Response)) {
                throw new TypeError('Resource error: Not a valid \"Response\" resource.');
              }
              let handle = obj[symbolRscHandle];
              if (!handle) {
                const rep = obj[symbolRscRep] || ++captureCnt5;
                captureTable5.set(rep, obj);
                handle = rscTableCreateOwn(handleTable5, rep);
              }
              return handle;
            }
            ,
          }), 40, 8, 8 ],
          [ 'err', _lowerFlatVariant({
            caseMetas: [[ 'DNS-timeout', null, 0, 0, 0 ],[ 'DNS-error', _lowerFlatRecord({ fieldMetas: [['rcode', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatStringAny, 8, 4, 2],
              ],
              variantSize32: 12,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 3,
              payloadMaybeNull: false,
            })
            , 12, 4 ],['infoCode', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatU16, 2, 2, 1],
              ],
              variantSize32: 4,
              variantAlign32: 2,
              variantPayloadOffset32: 2,
              variantFlatCount: 2,
              payloadMaybeNull: false,
            })
            , 4, 2 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'destination-not-found', null, 0, 0, 0 ],[ 'destination-unavailable', null, 0, 0, 0 ],[ 'destination-IP-prohibited', null, 0, 0, 0 ],[ 'destination-IP-unroutable', null, 0, 0, 0 ],[ 'connection-refused', null, 0, 0, 0 ],[ 'connection-terminated', null, 0, 0, 0 ],[ 'connection-timeout', null, 0, 0, 0 ],[ 'connection-read-timeout', null, 0, 0, 0 ],[ 'connection-write-timeout', null, 0, 0, 0 ],[ 'connection-limit-reached', null, 0, 0, 0 ],[ 'TLS-protocol-error', null, 0, 0, 0 ],[ 'TLS-certificate-error', null, 0, 0, 0 ],[ 'TLS-alert-received', _lowerFlatRecord({ fieldMetas: [['alertId', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatU8, 1, 1, 1],
              ],
              variantSize32: 2,
              variantAlign32: 1,
              variantPayloadOffset32: 1,
              variantFlatCount: 2,
              payloadMaybeNull: false,
            })
            , 2, 1 ],['alertMessage', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatStringAny, 8, 4, 2],
              ],
              variantSize32: 12,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 3,
              payloadMaybeNull: false,
            })
            , 12, 4 ],], size32: 16, align32: 4 }), 16, 4, 5 ],[ 'HTTP-request-denied', null, 0, 0, 0 ],[ 'HTTP-request-length-required', null, 0, 0, 0 ],[ 'HTTP-request-body-size', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatU64, 8, 8, 1],
              ],
              variantSize32: 16,
              variantAlign32: 8,
              variantPayloadOffset32: 8,
              variantFlatCount: 2,
              payloadMaybeNull: false,
            })
            , 16, 8, 2 ],[ 'HTTP-request-method-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-invalid', null, 0, 0, 0 ],[ 'HTTP-request-URI-too-long', null, 0, 0, 0 ],[ 'HTTP-request-header-section-size', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatU32, 4, 4, 1],
              ],
              variantSize32: 8,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 2,
              payloadMaybeNull: false,
            })
            , 8, 4, 2 ],[ 'HTTP-request-header-size', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatRecord({ fieldMetas: [['fieldName', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatStringAny, 8, 4, 2],
                ],
                variantSize32: 12,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 3,
                payloadMaybeNull: false,
              })
              , 12, 4 ],['fieldSize', 
              _lowerFlatOption({
                caseMetas: [
                [ 'none', null, 0, 0, 0 ],
                [ 'some', _lowerFlatU32, 4, 4, 1],
                ],
                variantSize32: 8,
                variantAlign32: 4,
                variantPayloadOffset32: 4,
                variantFlatCount: 2,
                payloadMaybeNull: false,
              })
              , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5],
              ],
              variantSize32: 24,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 6,
              payloadMaybeNull: false,
            })
            , 24, 4, 6 ],[ 'HTTP-request-trailer-section-size', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatU32, 4, 4, 1],
              ],
              variantSize32: 8,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 2,
              payloadMaybeNull: false,
            })
            , 8, 4, 2 ],[ 'HTTP-request-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatStringAny, 8, 4, 2],
              ],
              variantSize32: 12,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 3,
              payloadMaybeNull: false,
            })
            , 12, 4 ],['fieldSize', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatU32, 4, 4, 1],
              ],
              variantSize32: 8,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 2,
              payloadMaybeNull: false,
            })
            , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-incomplete', null, 0, 0, 0 ],[ 'HTTP-response-header-section-size', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatU32, 4, 4, 1],
              ],
              variantSize32: 8,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 2,
              payloadMaybeNull: false,
            })
            , 8, 4, 2 ],[ 'HTTP-response-header-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatStringAny, 8, 4, 2],
              ],
              variantSize32: 12,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 3,
              payloadMaybeNull: false,
            })
            , 12, 4 ],['fieldSize', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatU32, 4, 4, 1],
              ],
              variantSize32: 8,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 2,
              payloadMaybeNull: false,
            })
            , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-body-size', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatU64, 8, 8, 1],
              ],
              variantSize32: 16,
              variantAlign32: 8,
              variantPayloadOffset32: 8,
              variantFlatCount: 2,
              payloadMaybeNull: false,
            })
            , 16, 8, 2 ],[ 'HTTP-response-trailer-section-size', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatU32, 4, 4, 1],
              ],
              variantSize32: 8,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 2,
              payloadMaybeNull: false,
            })
            , 8, 4, 2 ],[ 'HTTP-response-trailer-size', _lowerFlatRecord({ fieldMetas: [['fieldName', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatStringAny, 8, 4, 2],
              ],
              variantSize32: 12,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 3,
              payloadMaybeNull: false,
            })
            , 12, 4 ],['fieldSize', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatU32, 4, 4, 1],
              ],
              variantSize32: 8,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 2,
              payloadMaybeNull: false,
            })
            , 8, 4 ],], size32: 20, align32: 4 }), 20, 4, 5 ],[ 'HTTP-response-transfer-coding', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatStringAny, 8, 4, 2],
              ],
              variantSize32: 12,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 3,
              payloadMaybeNull: false,
            })
            , 12, 4, 3 ],[ 'HTTP-response-content-coding', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatStringAny, 8, 4, 2],
              ],
              variantSize32: 12,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 3,
              payloadMaybeNull: false,
            })
            , 12, 4, 3 ],[ 'HTTP-response-timeout', null, 0, 0, 0 ],[ 'HTTP-upgrade-failed', null, 0, 0, 0 ],[ 'HTTP-protocol-error', null, 0, 0, 0 ],[ 'loop-detected', null, 0, 0, 0 ],[ 'configuration-error', null, 0, 0, 0 ],[ 'internal-error', 
            _lowerFlatOption({
              caseMetas: [
              [ 'none', null, 0, 0, 0 ],
              [ 'some', _lowerFlatStringAny, 8, 4, 2],
              ],
              variantSize32: 12,
              variantAlign32: 4,
              variantPayloadOffset32: 4,
              variantFlatCount: 3,
              payloadMaybeNull: false,
            })
            , 12, 4, 3 ],],
            variantSize32: 32,
            variantAlign32: 8,
            variantPayloadOffset32: 8,
            variantFlatCount: 7,
          } ), 40, 8, 8 ],
          ],
          variantSize32: 40,
          variantAlign32: 8,
          variantPayloadOffset32: 8,
          variantFlatCount: 8,
        })
        ],
        hasResultPointer: true,
        funcTypeIsAsync: true,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: () => realloc0,
        importFn: _trampoline58,
      },
      ), false, false, false));
      let trampoline59 = _trampoline59.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 59,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline59.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [
        _lowerFlatOption({
          caseMetas: [
          [ 'none', null, 0, 0, 0 ],
          [ 'some', _lowerFlatOwn({
            componentIdx: 0,
            tableIdx: 0,
            lowerFn: 
            function lowerImportedOwnedHost_TerminalInput(obj) {
              if (!(obj instanceof TerminalInput)) {
                throw new TypeError('Resource error: Not a valid \"TerminalInput\" resource.');
              }
              let handle = obj[symbolRscHandle];
              if (!handle) {
                const rep = obj[symbolRscRep] || ++captureCnt0;
                captureTable0.set(rep, obj);
                handle = rscTableCreateOwn(handleTable0, rep);
              }
              return handle;
            }
            ,
          }), 4, 4, 1],
          ],
          variantSize32: 8,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 2,
          payloadMaybeNull: false,
        })
        ],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline59,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 59,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline59.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [
        _lowerFlatOption({
          caseMetas: [
          [ 'none', null, 0, 0, 0 ],
          [ 'some', _lowerFlatOwn({
            componentIdx: 0,
            tableIdx: 0,
            lowerFn: 
            function lowerImportedOwnedHost_TerminalInput(obj) {
              if (!(obj instanceof TerminalInput)) {
                throw new TypeError('Resource error: Not a valid \"TerminalInput\" resource.');
              }
              let handle = obj[symbolRscHandle];
              if (!handle) {
                const rep = obj[symbolRscRep] || ++captureCnt0;
                captureTable0.set(rep, obj);
                handle = rscTableCreateOwn(handleTable0, rep);
              }
              return handle;
            }
            ,
          }), 4, 4, 1],
          ],
          variantSize32: 8,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 2,
          payloadMaybeNull: false,
        })
        ],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline59,
      },
      );
      let trampoline60 = _trampoline60.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 60,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline60.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [
        _lowerFlatOption({
          caseMetas: [
          [ 'none', null, 0, 0, 0 ],
          [ 'some', _lowerFlatOwn({
            componentIdx: 0,
            tableIdx: 1,
            lowerFn: 
            function lowerImportedOwnedHost_TerminalOutput(obj) {
              if (!(obj instanceof TerminalOutput)) {
                throw new TypeError('Resource error: Not a valid \"TerminalOutput\" resource.');
              }
              let handle = obj[symbolRscHandle];
              if (!handle) {
                const rep = obj[symbolRscRep] || ++captureCnt1;
                captureTable1.set(rep, obj);
                handle = rscTableCreateOwn(handleTable1, rep);
              }
              return handle;
            }
            ,
          }), 4, 4, 1],
          ],
          variantSize32: 8,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 2,
          payloadMaybeNull: false,
        })
        ],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline60,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 60,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline60.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [
        _lowerFlatOption({
          caseMetas: [
          [ 'none', null, 0, 0, 0 ],
          [ 'some', _lowerFlatOwn({
            componentIdx: 0,
            tableIdx: 1,
            lowerFn: 
            function lowerImportedOwnedHost_TerminalOutput(obj) {
              if (!(obj instanceof TerminalOutput)) {
                throw new TypeError('Resource error: Not a valid \"TerminalOutput\" resource.');
              }
              let handle = obj[symbolRscHandle];
              if (!handle) {
                const rep = obj[symbolRscRep] || ++captureCnt1;
                captureTable1.set(rep, obj);
                handle = rscTableCreateOwn(handleTable1, rep);
              }
              return handle;
            }
            ,
          }), 4, 4, 1],
          ],
          variantSize32: 8,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 2,
          payloadMaybeNull: false,
        })
        ],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline60,
      },
      );
      let trampoline61 = _trampoline61.manuallyAsync ? new WebAssembly.Suspending(_suspendingImport(0, _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 61,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline61.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [
        _lowerFlatOption({
          caseMetas: [
          [ 'none', null, 0, 0, 0 ],
          [ 'some', _lowerFlatOwn({
            componentIdx: 0,
            tableIdx: 1,
            lowerFn: 
            function lowerImportedOwnedHost_TerminalOutput(obj) {
              if (!(obj instanceof TerminalOutput)) {
                throw new TypeError('Resource error: Not a valid \"TerminalOutput\" resource.');
              }
              let handle = obj[symbolRscHandle];
              if (!handle) {
                const rep = obj[symbolRscRep] || ++captureCnt1;
                captureTable1.set(rep, obj);
                handle = rscTableCreateOwn(handleTable1, rep);
              }
              return handle;
            }
            ,
          }), 4, 4, 1],
          ],
          variantSize32: 8,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 2,
          payloadMaybeNull: false,
        })
        ],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline61,
      },
      ), false, false, false)) : _lowerImportBackwardsCompat.bind(
      null,
      {
        trampolineIdx: 61,
        componentIdx: 0,
        isAsync: false,
        isManualAsync: _trampoline61.manuallyAsync,
        paramLiftFns: [],
        resultLowerFns: [
        _lowerFlatOption({
          caseMetas: [
          [ 'none', null, 0, 0, 0 ],
          [ 'some', _lowerFlatOwn({
            componentIdx: 0,
            tableIdx: 1,
            lowerFn: 
            function lowerImportedOwnedHost_TerminalOutput(obj) {
              if (!(obj instanceof TerminalOutput)) {
                throw new TypeError('Resource error: Not a valid \"TerminalOutput\" resource.');
              }
              let handle = obj[symbolRscHandle];
              if (!handle) {
                const rep = obj[symbolRscRep] || ++captureCnt1;
                captureTable1.set(rep, obj);
                handle = rscTableCreateOwn(handleTable1, rep);
              }
              return handle;
            }
            ,
          }), 4, 4, 1],
          ],
          variantSize32: 8,
          variantAlign32: 4,
          variantPayloadOffset32: 4,
          variantFlatCount: 2,
          payloadMaybeNull: false,
        })
        ],
        hasResultPointer: true,
        funcTypeIsAsync: false,
        getCallbackFn: () => null,
        getPostReturnFn: () => null,
        isCancellable: false,
        memoryIdx: 0,
        stringEncoding: 'utf8',
        getMemoryFn: () => memory0,
        getReallocFn: undefined,
        importFn: _trampoline61,
      },
      );
      Promise.all([module0, module1, module2]).catch(() => {});
      ({ exports: exports0 } = yield instantiateCore(yield module1));
      ({ exports: exports1 } = yield instantiateCore(yield module0, {
        $root: {
          '[subtask-cancel]': trampoline17,
          '[subtask-drop]': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline18), true), { _jcoMaySuspend: false }),
          '[waitable-join]': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline20), true), { _jcoMaySuspend: false }),
          '[waitable-set-drop]': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline21), true), { _jcoMaySuspend: false }),
          '[waitable-set-new]': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline19), true), { _jcoMaySuspend: false }),
          '[waitable-set-poll]': exports0['22'],
          '[waitable-set-wait]': exports0['21'],
        },
        'wasi:cli/environment@0.3.0': {
          'get-arguments': exports0['24'],
          'get-environment': exports0['23'],
          'get-initial-cwd': exports0['25'],
        },
        'wasi:cli/exit@0.3.0': {
          exit: Object.assign(_guardTrap(0, trampoline26, false), { _jcoMaySuspend: false }),
        },
        'wasi:cli/stderr@0.3.0': {
          '[async-lower][future-read-1]write-via-stream': exports0['5'],
          '[future-drop-readable-1]write-via-stream': Object.assign(_guardTrap(0, trampoline3, true), { _jcoMaySuspend: false }),
          'write-via-stream': Object.assign(_guardTrap(0, trampoline25, false), { _jcoMaySuspend: false }),
        },
        'wasi:cli/stdin@0.3.0': {
          '[async-lower][future-read-1]read-via-stream': exports0['2'],
          '[async-lower][stream-read-0]read-via-stream': exports0['0'],
          '[async-lower][stream-write-0]read-via-stream': exports0['1'],
          '[future-drop-readable-1]read-via-stream': Object.assign(_guardTrap(0, trampoline3, true), { _jcoMaySuspend: false }),
          '[stream-drop-readable-0]read-via-stream': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline1), true), { _jcoMaySuspend: false }),
          '[stream-drop-writable-0]read-via-stream': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline2), true), { _jcoMaySuspend: false }),
          '[stream-new-0]read-via-stream': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline0), true), { _jcoMaySuspend: false }),
          'read-via-stream': exports0['3'],
        },
        'wasi:cli/stdout@0.3.0': {
          '[async-lower][future-read-1]write-via-stream': exports0['4'],
          '[future-drop-readable-1]write-via-stream': Object.assign(_guardTrap(0, trampoline3, true), { _jcoMaySuspend: false }),
          'write-via-stream': Object.assign(_guardTrap(0, trampoline24, false), { _jcoMaySuspend: false }),
        },
        'wasi:cli/terminal-input@0.3.0': {
          '[resource-drop]terminal-input': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline31), true), { _jcoMaySuspend: false }),
        },
        'wasi:cli/terminal-output@0.3.0': {
          '[resource-drop]terminal-output': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline32), true), { _jcoMaySuspend: false }),
        },
        'wasi:cli/terminal-stderr@0.3.0': {
          'get-terminal-stderr': exports0['30'],
        },
        'wasi:cli/terminal-stdin@0.3.0': {
          'get-terminal-stdin': exports0['28'],
        },
        'wasi:cli/terminal-stdout@0.3.0': {
          'get-terminal-stdout': exports0['29'],
        },
        'wasi:clocks/monotonic-clock@0.3.0': {
          '[async-lower]wait-for': trampoline35,
          '[async-lower]wait-until': trampoline23,
          now: Object.assign(_guardTrap(0, trampoline22, false), { _jcoMaySuspend: false }),
        },
        'wasi:filesystem/preopens@0.3.0': {
          'get-directories': exports0['26'],
        },
        'wasi:filesystem/types@0.3.0': {
          '[async-lower][future-read-1][method]descriptor.read-via-stream': exports0['8'],
          '[async-lower][method]descriptor.open-at': exports0['11'],
          '[async-lower][method]descriptor.stat': exports0['10'],
          '[async-lower][stream-read-0][method]descriptor.read-via-stream': exports0['6'],
          '[async-lower][stream-write-0][method]descriptor.read-via-stream': exports0['7'],
          '[future-drop-readable-1][method]descriptor.read-via-stream': Object.assign(_guardTrap(0, trampoline5, true), { _jcoMaySuspend: false }),
          '[method]descriptor.append-via-stream': Object.assign(_guardTrap(0, trampoline28, false), { _jcoMaySuspend: false }),
          '[method]descriptor.read-via-stream': exports0['9'],
          '[method]descriptor.write-via-stream': Object.assign(_guardTrap(0, trampoline27, false), { _jcoMaySuspend: false }),
          '[resource-drop]descriptor': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline4), true), { _jcoMaySuspend: false }),
          '[stream-cancel-read-0][method]descriptor.read-via-stream': trampoline33,
          '[stream-cancel-write-0][method]descriptor.read-via-stream': trampoline34,
          '[stream-drop-readable-0][method]descriptor.read-via-stream': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline1), true), { _jcoMaySuspend: false }),
          '[stream-drop-writable-0][method]descriptor.read-via-stream': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline2), true), { _jcoMaySuspend: false }),
          '[stream-new-0][method]descriptor.read-via-stream': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline0), true), { _jcoMaySuspend: false }),
        },
        'wasi:http/client@0.3.0': {
          '[async-lower]send': exports0['27'],
        },
        'wasi:http/types@0.3.0': {
          '[async-lower][future-read-1][static]request.new': exports0['13'],
          '[async-lower][future-write-1][static]request.new': exports0['14'],
          '[async-lower][future-write-2][static]request.new': exports0['15'],
          '[async-lower][stream-read-0][static]request.new': exports0['12'],
          '[constructor]fields': Object.assign(_guardTrap(0, trampoline29, false), { _jcoMaySuspend: false }),
          '[future-cancel-write-1][static]request.new': trampoline10,
          '[future-cancel-write-2][static]request.new': trampoline14,
          '[future-drop-readable-1][static]request.new': Object.assign(_guardTrap(0, trampoline11, true), { _jcoMaySuspend: false }),
          '[future-drop-readable-2][static]request.new': Object.assign(_guardTrap(0, trampoline15, true), { _jcoMaySuspend: false }),
          '[future-drop-writable-1][static]request.new': Object.assign(_guardTrap(0, trampoline12, true), { _jcoMaySuspend: false }),
          '[future-drop-writable-2][static]request.new': Object.assign(_guardTrap(0, trampoline16, true), { _jcoMaySuspend: false }),
          '[future-new-1][static]request.new': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline9), true), { _jcoMaySuspend: false }),
          '[future-new-2][static]request.new': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline13), true), { _jcoMaySuspend: false }),
          '[method]request.set-authority': exports0['19'],
          '[method]request.set-path-with-query': exports0['17'],
          '[method]request.set-scheme': exports0['18'],
          '[method]response.get-status-code': Object.assign(_guardTrap(0, trampoline30, false), { _jcoMaySuspend: false }),
          '[resource-drop]fields': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline6), true), { _jcoMaySuspend: false }),
          '[resource-drop]request': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline7), true), { _jcoMaySuspend: false }),
          '[resource-drop]response': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline8), true), { _jcoMaySuspend: false }),
          '[static]request.new': exports0['16'],
          '[static]response.consume-body': exports0['20'],
          '[stream-drop-readable-0][static]request.new': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline1), true), { _jcoMaySuspend: false }),
        },
      }));
      memory0 = exports1.memory;
      realloc0 = (oldPtr, oldSize, align, newSize) => exports1.cabi_realloc(oldPtr, oldSize, align, newSize) >>> 0;
      
      try {
        const realloc0Promising = WebAssembly.promising(exports1.cabi_realloc);
        realloc0Async = async (oldPtr, oldSize, align, newSize) => (await realloc0Promising(oldPtr, oldSize, align, newSize)) >>> 0;
      } catch(err) {
        realloc0Async = realloc0;
      }
      
      ({ exports: exports2 } = yield instantiateCore(yield module2, {
        actual: {
          '0': Object.assign(_guardTrap(0, trampoline36, true), { _jcoMaySuspend: false }),
          '1': Object.assign(_guardTrap(0, trampoline37, true), { _jcoMaySuspend: false }),
          '10': trampoline42,
          '11': trampoline43,
          '12': Object.assign(_guardTrap(0, trampoline36, true), { _jcoMaySuspend: false }),
          '13': Object.assign(_guardTrap(0, trampoline44, true), { _jcoMaySuspend: false }),
          '14': Object.assign(_guardTrap(0, trampoline45, true), { _jcoMaySuspend: false }),
          '15': Object.assign(_guardTrap(0, trampoline46, true), { _jcoMaySuspend: false }),
          '16': Object.assign(_guardTrap(0, trampoline47, false), { _jcoMaySuspend: false }),
          '17': Object.assign(_guardTrap(0, trampoline48, false), { _jcoMaySuspend: false }),
          '18': Object.assign(_guardTrap(0, trampoline49, false), { _jcoMaySuspend: false }),
          '19': Object.assign(_guardTrap(0, trampoline50, false), { _jcoMaySuspend: false }),
          '2': Object.assign(_guardTrap(0, trampoline38, true), { _jcoMaySuspend: false }),
          '20': Object.assign(_guardTrap(0, trampoline51, false), { _jcoMaySuspend: false }),
          '21': trampoline52,
          '22': Object.assign(_guardTrap(0, _guardMayLeave(0, trampoline53), true), { _jcoMaySuspend: false }),
          '23': Object.assign(_guardTrap(0, trampoline54, false), { _jcoMaySuspend: false }),
          '24': Object.assign(_guardTrap(0, trampoline55, false), { _jcoMaySuspend: false }),
          '25': Object.assign(_guardTrap(0, trampoline56, false), { _jcoMaySuspend: false }),
          '26': Object.assign(_guardTrap(0, trampoline57, false), { _jcoMaySuspend: false }),
          '27': trampoline58,
          '28': Object.assign(_guardTrap(0, trampoline59, false), { _jcoMaySuspend: false }),
          '29': Object.assign(_guardTrap(0, trampoline60, false), { _jcoMaySuspend: false }),
          '3': Object.assign(_guardTrap(0, trampoline39, false), { _jcoMaySuspend: false }),
          '30': Object.assign(_guardTrap(0, trampoline61, false), { _jcoMaySuspend: false }),
          '4': Object.assign(_guardTrap(0, trampoline38, true), { _jcoMaySuspend: false }),
          '5': Object.assign(_guardTrap(0, trampoline38, true), { _jcoMaySuspend: false }),
          '6': Object.assign(_guardTrap(0, trampoline36, true), { _jcoMaySuspend: false }),
          '7': Object.assign(_guardTrap(0, trampoline37, true), { _jcoMaySuspend: false }),
          '8': Object.assign(_guardTrap(0, trampoline40, true), { _jcoMaySuspend: false }),
          '9': Object.assign(_guardTrap(0, trampoline41, false), { _jcoMaySuspend: false }),
        },
        shim: {
          $imports: exports0.$imports,
        },
      }));
      registerGlobalMemoryForComponent({
        componentIdx: 0,
        memoryIdx: 0,
        memory: memory0,
      });
      registerGlobalMemoryForComponent({
        componentIdx: 0,
        memoryIdx: 0,
        memory: memory0,
      });
      run030Run = WebAssembly.promising(exports1['wasi:cli/run@0.3.0#run']);
      const run030 = {
        run: run,
        
      };
      
      return { run: run030, 'wasi:cli/run@0.3.0': run030,  };
    })();
    let promise, resolve, reject;
    function normalizeInstantiationError(e) {
      // Native JSPI rejects a suspending import called from a
      // core start function before entering its JS wrapper.
      // At component instantiation time that always means the
      // implicit synchronous task attempted to block.
      if (typeof WebAssembly !== 'undefined' && typeof WebAssembly.SuspendError === 'function' && e instanceof WebAssembly.SuspendError) {
        return new WebAssembly.RuntimeError('cannot block a synchronous task before returning');
      }
      return e;
    }
    function runNext(value) {
      try {
        let done;
        do {
          ({ value, done } = gen.next(value));
        } while (!(value instanceof Promise) && !done);
        if (done) {
          if (resolve) return resolve(value);
          else return value;
        }
        if (!promise) promise = new Promise((_resolve, _reject) => (resolve = _resolve, reject= _reject));
        value.then(nextVal => done ? resolve() : runNext(nextVal), e => reject(normalizeInstantiationError(e)));
      }
      catch (e) {
        e = normalizeInstantiationError(e);
        if (reject) reject(e);
        else throw e;
      }
    }
    const maybeSyncReturn = runNext(null);
    return promise || maybeSyncReturn;
  };
  
  export const _util = {
    
    Future: class Future {
      #value;
      #hidden = 0;
      constructor(value) {
        this.#value = value;
      }
      get then() {
        if (this.#hidden !== 0) {
          return undefined;
        }
        return (resolve) => {
          if (this.#value instanceof Future) {
            this.#value.resolveAsValue(resolve);
          } else {
            resolve(this.#value);
          }
        };
      }
      resolveAsValue(resolve) {
        this.#hidden++;
        try {
          resolve(this);
        } finally {
          this.#hidden--;
        }
      }
    },
    
  }
  
  