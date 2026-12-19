// Minimal WASI snapshot_preview1 shim for running GHC WASM reactor modules in the browser.

const ERRNO_SUCCESS = 0;
const ERRNO_BADF = 8;
const ERRNO_INVAL = 28;
const ERRNO_NOSYS = 52;

const FILETYPE_CHARACTER_DEVICE = 2;

export function createWasiShim() {
  let memory = null;
  const decoder = new TextDecoder("utf-8");
  const lineBuffers = { 1: "", 2: "" };

  function flushLine(fd, text) {
    lineBuffers[fd] += text;
    const parts = lineBuffers[fd].split("\n");
    lineBuffers[fd] = parts.pop();
    for (const line of parts) {
      if (fd === 2) {
        console.error(line);
      } else {
        console.log(line);
      }
    }
  }

  function flushAll() {
    for (const fd of [1, 2]) {
      if (lineBuffers[fd].length > 0) {
        if (fd === 2) {
          console.error(lineBuffers[fd]);
        } else {
          console.log(lineBuffers[fd]);
        }
        lineBuffers[fd] = "";
      }
    }
  }

  function view() {
    return new DataView(memory.buffer);
  }

  function u8() {
    return new Uint8Array(memory.buffer);
  }

  const baseImports = {
    args_sizes_get(argcPtr, argvBufSizePtr) {
      const dv = view();
      dv.setUint32(argcPtr, 0, true);
      dv.setUint32(argvBufSizePtr, 0, true);
      return ERRNO_SUCCESS;
    },

    args_get(_argv, _argvBuf) {
      return ERRNO_SUCCESS;
    },

    environ_sizes_get(countPtr, bufSizePtr) {
      const dv = view();
      dv.setUint32(countPtr, 0, true);
      dv.setUint32(bufSizePtr, 0, true);
      return ERRNO_SUCCESS;
    },

    environ_get(_environ, _environBuf) {
      return ERRNO_SUCCESS;
    },

    clock_res_get(_id, resPtr) {
      view().setBigUint64(resPtr, 1_000_000n, true);
      return ERRNO_SUCCESS;
    },

    clock_time_get(id, _precision, timePtr) {
      let ns;
      if (id === 0) {
        // CLOCK_REALTIME
        ns = BigInt(Date.now()) * 1_000_000n;
      } else {
        // CLOCK_MONOTONIC / others
        ns = BigInt(Math.round(performance.now() * 1_000_000));
      }
      view().setBigUint64(timePtr, ns, true);
      return ERRNO_SUCCESS;
    },

    fd_fdstat_get(fd, statPtr) {
      if (fd < 0 || fd > 2) return ERRNO_BADF;
      const dv = view();
      // fs_filetype (u8), pad (u8), fs_flags (u16), pad (u32),
      // fs_rights_base (u64), fs_rights_inheriting (u64)
      dv.setUint8(statPtr, FILETYPE_CHARACTER_DEVICE);
      dv.setUint16(statPtr + 2, 0, true);
      dv.setBigUint64(statPtr + 8, 0xffffffffffffffffn, true);
      dv.setBigUint64(statPtr + 16, 0xffffffffffffffffn, true);
      return ERRNO_SUCCESS;
    },

    fd_fdstat_set_flags(_fd, _flags) {
      return ERRNO_SUCCESS;
    },

    fd_prestat_get(_fd, _prestatPtr) {
      return ERRNO_BADF;
    },

    fd_prestat_dir_name(_fd, _pathPtr, _pathLen) {
      return ERRNO_BADF;
    },

    fd_close(_fd) {
      return ERRNO_SUCCESS;
    },

    fd_seek(_fd, _offset, _whence, _newOffsetPtr) {
      return ERRNO_INVAL;
    },

    fd_read(fd, _iovsPtr, _iovsLen, nreadPtr) {
      if (fd === 0) {
        view().setUint32(nreadPtr, 0, true);
        return ERRNO_SUCCESS;
      }
      return ERRNO_BADF;
    },

    fd_write(fd, iovsPtr, iovsLen, nwrittenPtr) {
      if (fd !== 1 && fd !== 2) return ERRNO_BADF;
      const dv = view();
      const mem = u8();
      let written = 0;
      for (let i = 0; i < iovsLen; i++) {
        const ptr = dv.getUint32(iovsPtr + i * 8, true);
        const len = dv.getUint32(iovsPtr + i * 8 + 4, true);
        const chunk = decoder.decode(mem.subarray(ptr, ptr + len), { stream: true });
        flushLine(fd, chunk);
        written += len;
      }
      dv.setUint32(nwrittenPtr, written, true);
      return ERRNO_SUCCESS;
    },

    random_get(bufPtr, bufLen) {
      const mem = u8();
      // crypto.getRandomValues is limited to 65536 bytes per call
      const maxChunk = 65536;
      for (let offset = 0; offset < bufLen; offset += maxChunk) {
        const len = Math.min(maxChunk, bufLen - offset);
        crypto.getRandomValues(mem.subarray(bufPtr + offset, bufPtr + offset + len));
      }
      return ERRNO_SUCCESS;
    },

    poll_oneoff(_inPtr, _outPtr, _nsubscriptions, neventsPtr) {
      view().setUint32(neventsPtr, 0, true);
      return ERRNO_SUCCESS;
    },

    proc_exit(code) {
      flushAll();
      throw new Error(`WASI proc_exit(${code})`);
    },

    sched_yield() {
      return ERRNO_SUCCESS;
    },
  };

  // Fallback for any other WASI imports that GHC RTS may reference but not call
  const wasiImport = new Proxy(baseImports, {
    get(target, prop) {
      if (prop in target) return target[prop];
      return () => ERRNO_NOSYS;
    },
  });

  return {
    wasiImport,
    initialize(instance) {
      memory = instance.exports.memory;
      if (typeof instance.exports._initialize === "function") {
        instance.exports._initialize();
      }
    },
    flushAll,
  };
}
