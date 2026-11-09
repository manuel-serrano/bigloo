/*=====================================================================*/
/*    .../prgm/project/bigloo/5.0.x/runtime/Wlib/bigloo-web.mjs        */
/*    -------------------------------------------------------------    */
/*    Author      :  manuel serrano                                    */
/*    Creation    :  Wed Sep  4 06:42:43 2024                          */
/*    Last change :  Mon Nov  9 09:38:33 2026 (serrano)                */
/*    Copyright   :  2024-26 manuel serrano                            */
/*    -------------------------------------------------------------    */
/*    Bigloo-wasm JavaScript binding, node specific                    */
/*=====================================================================*/

/*---------------------------------------------------------------------*/
/*    Imports                                                          */
/*---------------------------------------------------------------------*/
import { BglRuntime } from "./bigloo-common.mjs";

/*---------------------------------------------------------------------*/
/*    Compatibility kit                                                */
/*---------------------------------------------------------------------*/
const scriptArgs = [];
const os = {
   getenv: n => false
}
function quit(n) {
   return -1;
}

const process = {
   argv: [navigator?.userAgentData?.brands[1].brand, "bigloo-web.mjs", "browser"].concat(scriptArgs),
   env: { HOME: os.getenv("HOME") },
   exit: n => quit(n > 127 ? 1 : n),
   cwd: () => os.getenv("PWD")
}

console.error = console.log;

function readFileSync(o) {
   return os.file.readFile(o, "binary");
}

const stdioBuf = [ null, null, null ];

function flushStdio(fd, str) {
   let j = str.lastIndexOf("\n");
   if (j < 0) {
      if (stdioBuf[fd]) {
	 stdioBuf[fd] = stdioBuf[fd].concat(str);
	 return null;
      } else {
	 stdioBuf[fd] = str;
	 return null;
      }
   } else if (stdioBuf[fd]) {
      const r = stdioBuf[fd].concat(str.substring(0, j - 1));
      if (j === str.length - 1) {
	 stdioBuf[fd] = null;
      } else {
	 stdioBuf[fd] = str.substring(j+1, str.length);
      }
      return r;
   } else if (j === str.length - 1) {
      return str;
   } else {
      stdioBuf[fd] = str.substring(j+1, str.length);
      return str.substring(0, j - 1);
   }
}

function writeSync(fd, buffer, offset, length) {
   const buf = buffer.subarray(offset, length);
   const str = Array.from(buf, byte => String.fromCharCode(byte)).join('')
   const chars = flushStdio(fd, str);

   if (chars) {
      if (fd === 1) {
	 console.log(chars);
      } if (fd === 2) {
	 console.error(chars);
      }
   }
}

function existsSync(path) {
   if (os?.file?.exists) {
      return os.file.exists(path);
   } else {
      try {
	 read(path);
	 return true;
      } catch (e) {
	 return false;
      }
   }
}

function extname(path) {
   if (typeof path !== 'string' || path === '') return '';

   const lastSlash = path.lastIndexOf('/');
   const lastDot = path.lastIndexOf('.');

   if (lastDot <= lastSlash) return '';

   if (lastDot === path.length - 1) return '.';

   return path.slice(lastDot);
}

function dirname(path) {
   const i = path.lastIndexOf("/");
   if (i < 0) {
      return ".";
   } else {
      return path.substring(0, i);
   }
}
/*---------------------------------------------------------------------*/
/*    BglWebRuntime                                                    */
/*---------------------------------------------------------------------*/
class BglWebRuntime extends BglRuntime {

   getCurrentLocale() {
      return os.getenv("LC_ALL")
	 || os.getenv("LC_MESSAGES")
	 || os.getenv("LANG")
	 || os.getenv("LANGUAGE")
	 || "en_US";
   }
   
   stringEncode(str) {
      const buf = new Uint8Array(str.length);
      for (let i = 0; i < str.length; i++) {
	 buf[i] = str.charCodeAt(i);
      }
      return buf;
   }

   stringDecode(buffer) {
      return Array.from(buffer, byte => String.fromCharCode(byte)).join('');
   }

   js_io(self) {
      return {
	 file_separator: 47,
	 path_separator: 58,
	 open_file: (path_addr, path_length, flags) => {
	    const path = self.loadString(path_addr, path_length);

	    let fs_flags;
	    switch (flags) {
               case 0: // read-only
		  fs_flags = 'r';
		  break;
               case 1: // write-only
		  fs_flags = 'w';
		  break;
               case 2: // write-only in append mode
		  fs_flags = 'r+';
		  break;
               default:
		  throw WebAssembly.RuntimeError("invalid open flags");
	    }
	    try {
               return openSync(path, fs_flags);
	    } catch(e) {
	       return -1;
	    }
	 },
	 
	 open_fd: (fd, flags, addr) => {
	    const buf = fd.toString();
	    self.storeString(buf, addr);
	    return buf.length;
	 },
	 
	 close_file: (fd) => closeSync(fd),

	 close_socket: (sock) => sock.end(),
	 
	 read_file: (fd, offset, length, position) => {
	    if (fd < 0) {
               throw WebAssembly.RuntimeError("invalid file descriptor");
	    }
	    const memory = new Uint8Array(self.memory.buffer, offset, length, position);
	    const nbread = readSync(fd, memory, 0, length, position);

	    return nbread;
	 },

	 read_socket: (socket, addr, size) => {
	    return 0;
	 },
	 
	 write_socket: (socket, offset, length) => {
	    return 0;
	 },
	 
	 password: (prompt_addr, prompt_length, res_addr) => {
	    const memory = new Uint8Array(self.memory.buffer, offset, length, position);
	    const buf = "toto";

	    self.storeString(buf, addr);
	    return buf.length;
	 },

	 ftruncate: (fd, pos) => {
	    return 0;
	 }, 
	 
	 truncate: (path_addr, path_length, pos) => {
	    const path = self.loadString(path_addr, path_length);
	    return 0;
	 }, 
	 
	 rename: (old_addr, old_length, new_addr, new_length) => {
	    const oldf = self.loadString(old_addr, old_length);
	    const newf = self.loadString(new_addr, new_length);
	    return 0;
	 },
	 
	 symlink: (target_addr, target_length, path_addr, path_length) => {
	    const target = self.loadString(target_addr, target_length);
	    const path = self.loadString(path_addr, path_length);
	    return 0;
	 },
	 
	 path_size: (path_addr, path_length) => {
	    const path = self.loadString(path_addr, path_length);
	    try {
	       return lstatSync(path).size;
	    } catch (err) {
               return -1;
	    }
	 },

	 last_modification_time: (path_addr, path_length) => {
	    const path = self.loadString(path_addr, path_length);
	    try {
	       return lstatSync(path).mtime;
	    } catch (err) {
               return -1;
	    }
	 },

	 last_access_time: (path_addr, path_length) => {
	    const path = self.loadString(path_addr, path_length);
	    try {
	       return lstatSync(path).atime;
	    } catch (err) {
               return -1;
	    }
	 },

	 last_change_time: (path_addr, path_length) => {
	    const path = self.loadString(path_addr, path_length);
	    try {
	       return lstatSync(path).ctime;
	    } catch (err) {
               return -1;
	    }
	 },

	 utime: (path_addr, path_length, atime, mtime) => {
	    const path = self.loadString(path_addr, path_length);

	    return 0;
	 },

	 file_size: (fd) => {
	    try {
	       return fstatSync(fd).size;
	    } catch (err) {
               return -1;
	    }
	 },

	 path_mode: (path_addr, path_length) => {
	    const path = self.loadString(path_addr, path_length);
	    try {
	       return fstatSync(fd).mode;
	    } catch (err) {
               return -1;
	    }
	 },

	 bgl_chmod: (path_addr, path_length, read, write, exec) => {
	    const path = self.loadString(path_addr, path_length);

	    return 0;
	 },

	 chmod: (path_addr, path_length, mod) => {
	    const path = self.loadString(path_addr, path_length);

	    return 0;
	 },

	 path_gid: (path_addr, path_length) => {
	    const path = self.loadString(path_addr, path_length);
	    try {
	       return fstatSync(fd).gid;
	    } catch (err) {
               return -1;
	    }
	 },

	 path_uid: (path_addr, path_length) => {
	    const path = self.loadString(path_addr, path_length);
	    try {
	       return fstatSync(fd).uid;
	    } catch (err) {
               return -1;
	    }
	 },

	 path_type: (path_addr, path_length, addr) => {
	    const path = self.loadString(path_addr, path_length);
	    let res;
	    
	    try {
	       const s = lstatSync(path);

	       if (s.isBlockDevice()) {
		  res = "block";
	       } else if (s.isCharacterDevice()) {
		  res = "character";
	       } else if (s.isDirectory()) {
		  res = "directory";
	       } else if (s.FIFO()) {
		  res = "fifo";
	       } else if (s.isFile()) {
		  res = "regular";
	       } else if (s.isSocket()) {
		  res = "socket";
	       } else if (s.isSymbolLink()) {
		  res = "link";
	       }
	    } catch (err) {
               res = "does-not-exist";
	    }
	    self.storeString(res, addr)
	    return res.length;
	 },

	 isatty: (fd) => {
	    return false;
	 },
	 
	 file_exists: (path_addr, path_length) => {
	    const path = self.loadString(path_addr, path_length);
	    try {
               accessSync(path, constants.F_OK);
               return true;
	    } catch (err) {
               return false;
	    }
	 },

	 file_delete: (path_addr, path_length) => {
	    const path = self.loadString(path_addr, path_length);
	    try {
	       if (existsSync(path)) {
		  unlinkSync(path);
		  return false;
	       } else {
		  return true;
	       }
	    } catch (err) {
               return true;
	    }
	 },

	 dir_remove: (path_addr, path_length) => {
	    const path = self.loadString(path_addr, path_length);
	    try {
               rmdirSync(path);
               return false;
	    } catch (err) {
               return true;
	    }
	 },

	 is_dir: (path_addr, path_length) => {
	    const path = self.loadString(path_addr, path_length);

	    try {
               return lstatSync(path).isDirectory();
	    } catch (err) {
               return false;
	    }
	 },

	 make_dir: (path_addr, path_length, mod) => {
	    const path = self.loadString(path_addr, path_length);
	    try {
	       mkdirSync(path, {mod: mod});
	       return true;
	    } catch(e) {
	       return false;
	    }
	 },

	 append_file: (fd, offset, length) => {
	    if (fd < 0) {
               throw WebAssembly.RuntimeError("invalid file descriptor");
	    }

	    const buffer = new Uint8Array(self.memory.buffer, offset, length);
	    return writeSync(fd, buffer, 0, length);
	 },
	 
	 write_file: (fd, offset, length, position) => {
	    if (fd < 0) {
               throw WebAssembly.RuntimeError("invalid file descriptor");
	    }

	    const buffer = new Uint8Array(self.memory.buffer, offset, length);
	    return writeSync(fd, buffer, 0, length, position);
	 },
	 
	 append_char: (fd, c) => {
	    if (fd < 0) {
               throw WebAssembly.RuntimeError("invalid file descriptor");
	    }
	    charBuffer[0] = c;
	    return writeSync(fd, charBuffer, 0, 1);
	 },

	 write_char: (fd, c, position) => {
	    if (fd < 0) {
               throw WebAssembly.RuntimeError("invalid file descriptor");
	    }
	    charBuffer[0] = c;
	    return writeSync(fd, charBuffer, 0, 1, position);
	 },

	 write_bignum: (fd, n) => {
	    if (fd < 0) {
               throw WebAssembly.RuntimeError("invalid file descriptor");
	    }
	    return writeSync(fd, n.toString());
	 },

	 read_dir_init: (path_addr, path_length) => {
	    const path = self.loadString(path_addr, path_length);
	    try {
	       return readdirSync(path);
	    } catch(e) {
	       return null;
	    }
	 },
	 read_dir_size: (dir) => dir.length,
	 read_dir_entry: (dir, num, addr) => {
	    return self.storeString(dir[num], addr);
	 },

	 mmap_init: (path_addr, path_length, read, write) => {
	    const path = self.loadString(path_addr, path_length);
	    try {
	       return readFile(path);
	    } catch(e) {
	       return null;
	    }
	 }
      }
   }

   js_socket(self) {
      return {
	 self: undefined,

	 nullsocket: () => {
	    return undefined;
	 },
	 
	 make_server: (hostname_addr, hostname_len, portnum, backlog, family) => {
	    return undefined;
	 },

	 accept: (srv) => {
	    return 0;
	 },

	 make_client: (hostname_addr, hostname_len, portnum, timeout) => {
	    return undefined;
	 },

	 close: sock => { return undefined },

    	 downp: (o) => { return true },

         hostaddr: (o, addr) => {
            if (o instanceof Socket) {
               const s = socket.remoteAddress;
               self.storeString(s, addr);
               return s.length;
            } else {
               return 0;
            }
         }
      };
   }

   js_process(self) {
      return {
	 nullprocess: () => {
	    return undefined;
	 },
	 
	 run: (nbargs, addr, fork, wait, out_addr, out_len) => {
	 },
	 
	 xstatus: proc => -1,

	 alive: proc => 0,
	 
	 getoutport: (proc, fd, addr) => 1,
	 
	 getinport: (proc, addr) => 0,

	 getportsock: (proc, fd) => undefined,
	 
	 pid: proc => proc.pid,

	 kill: proc => proc.kill()
      };
   }

   js_system(self) {
      return {
	 argc: process.argv.length - 2,
	 
	 command_line_size: () => process.argv.length,
	 
	 command_line_entry: (num, addr) => self.storeString(process.argv[num], addr),
	 
	 executable_name: (addr) => self.storeString(process.argv[0], addr),
	 
	 get_arg: function (idx, addr) {
            let arg = process.argv[idx + 2];
            return self.storeString(arg, addr);
	 },

	 getcwd: (addr) => {
	    const s = process.cwd();
	    self.storeString(s, addr);
	    return s.length;
	 },

	 getenv: (addr, len) => {
            const v = self.loadString(addr, len);

	    if (v in process.env) {
	       self.storeString(process.env[v], addr);
	       return process.env[v].length;
	    } else {
	       return -1;
	    } 
	 },

	 getenv_len: () => {
	    return Object.keys(process.env).length;
	 },
	 
	 getenv_var: (i, addr) => {
	    const val = process.env[Object.keys(process.env)];
	    self.storeString(val, addr);
	    return val.length;
	 },
	 
	 setenv: (addr_id, len_id, addr_val, len_val, addr) => {
	    const id = self.loadString(id_addr, id_length);
	    const val = self.loadString(val_addr, val_length);
	    process.env[id] = val;
	    return 0;
	 },

	 getuid: () => 0,
	 getgid: () => 0,

	 date: (addr) => {
	    const d = Date();
	    const a = Days[d.getDay()];
	    const m = Months[d.getMonth()];
	    const b = `${a} ${m} ${d.getDay()} ${d.getHours()}:${d.getMinutes()}:${d.getSeconds()} ${d.getYear()}`
	    self.storeString(b, addr);
	    return b.length;
	 },

	 umask: (mask) => {
	    return 0;
	 },
	 
	 chdir: (mask) => {
	    const v = self.loadString(addr, len);

	    return 0;
	 },
	 
	 system: (addr, len) => {
	    const v = self.loadString(addr, len);
	    return 1;
	 },
	 
	 exit: process.exit,

	 sleep: async (tmt) => new Promise((res, rej) => setTimeout(res, tmt)),
	 
	 signal: (sig, hdl) => {
	    // console.log("NOT IMPLEMENTED SIGNAL sig=", sig, "hdl=", hdl);
	 }
      };
   }
}

/*---------------------------------------------------------------------*/
/*    WasmInstantiate ...                                              */
/*---------------------------------------------------------------------*/
async function WasmInstantiate(wasm, jsenv) {
   const f = await fetch(wasm);
   const buf = await f.arrayBuffer();
   const mach = await WebAssembly.instantiate(buf, jsenv);
   
   return mach.instance;
}

/* {*---------------------------------------------------------------------*} */
/* {*    runStatic ...                                                    *} */
/* {*    -------------------------------------------------------------    *} */
/* {*    Run a whole wasm program in a single self.instance.              *} */
/* {*---------------------------------------------------------------------*} */
/* export async function runStatic(client) {                           */
/*    const __js = new BglWebRuntime();                                */
/*    const instanceClient = await WasmInstantiate(client, __js);      */
/*                                                                     */
/*    __js.link(instanceClient, instanceClient);                       */
/*                                                                     */
/*    if (!instanceClient.exports.bigloo_main) {                       */
/*       console.error(`*** ERROR: missing 'bigloo_main' export in "${client}".`); */
/*       process.exit(1);                                              */
/*    }                                                                */
/*                                                                     */
/*    if (!instanceClient.exports.__bigloo_main) {                     */
/*       console.error(`*** ERROR: missing '__bigloo_main' export in "${client}".`); */
/*       process.exit(1);                                              */
/*    }                                                                */
/*                                                                     */
/*    instanceClient.exports.__bigloo_main();                          */
/* }                                                                   */
/*                                                                     */
/* {*---------------------------------------------------------------------*} */
/* {*    libRuntime ...                                                   *} */
/* {*---------------------------------------------------------------------*} */
/* async function libRuntime(lib) {                                    */
/*    lib.rts = new BglWebRuntime();                                   */
/*                                                                     */
/*    if (lib.js !== "none") {                                         */
/*       const path = `${dirname(lib.lib)}/${lib.js}-web.mjs`;         */
/*       try {                                                         */
/* 	 const mod = await import(path);                               */
/* 	 mod.init(lib.rts);                                            */
/*       } catch(e) {                                                  */
/* 	 console.error(`*** ERROR:${process.argv[0]}:${path}`);        */
/* 	 console.error(e);                                             */
/* 	 process.exit(1);                                              */
/*       }                                                             */
/*    }                                                                */
/*                                                                     */
/*    return lib.rts;                                                  */
/* }                                                                   */
/*                                                                     */
/* {*---------------------------------------------------------------------*} */
/* {*    runDynamic ...                                                   *} */
/* {*    -------------------------------------------------------------    *} */
/* {*    Run a wasm in several instances, one for client, and one by libs *} */
/* {*---------------------------------------------------------------------*} */
/* export async function runDynamic(client, rts, libs) {               */
/*    const __jsRts = new BglWebRuntime();                             */
/*    const __jsLibs = await Promise.all(libs.map(libRuntime));        */
/*    const __jsClient = new BglWebRuntime();                          */
/*                                                                     */
/*    const instanceRts = await WasmInstantiate(rts, __jsRts);         */
/*    __jsLibs.forEach(l => l.__bigloo = instanceRts.exports);         */
/*    __jsClient.__bigloo = instanceRts.exports;                       */
/*                                                                     */
/*    const instanceLibs = await Promise.all(libs.map((l, i) => WasmInstantiate(l.lib, __jsLibs[i]))); */
/*                                                                     */
/*    libs.forEach((l, i) => __jsClient[l.exports] = instanceLibs[i].exports); */
/*                                                                     */
/*    const instanceClient = await WasmInstantiate(client, __jsClient); */
/*                                                                     */
/*    __jsClient.link(instanceClient);                                 */
/*    libs.forEach((l, i) => __jsLibs[i].link(instanceRts));           */
/*    __jsRts.link(instanceRts, instanceClient);                       */
/*                                                                     */
/*    if (!instanceClient.exports.bigloo_main) {                       */
/*       console.error(`*** ERROR: missing 'bigloo_main' export in "${client}".`); */
/*       process.exit(1);                                              */
/*    }                                                                */
/*                                                                     */
/*    if (!instanceRts.exports.__bigloo_main) {                        */
/*       console.error(`*** ERROR: missing '__bigloo_main' export in "${rts}".`); */
/*       process.exit(1);                                              */
/*    }                                                                */
/*                                                                     */
/*    instanceRts.exports.__bigloo_main();                             */
/*                                                                     */
/*    return instanceClient.exports;                                   */
/* }                                                                   */

/*---------------------------------------------------------------------*/
/*    libRuntime ...                                                   */
/*---------------------------------------------------------------------*/
async function libRuntime(lib, rts = null) {
   if (rts === null) {
      rts = lib.rts = new BglWebRuntime();
   }
   
   if (lib.js !== "none") {
      const path = `${dirname(lib.lib)}/${lib.js}-web.mjs`;
      try {
	 const mod = await import(path);
	 mod.init(rts);
      } catch(e) {
	 console.error(`*** ERROR:${process.argv[0]}:${path}`);
	 console.error(e);
	 process.exit(1);
      }
   }

   return rts;
}

/*---------------------------------------------------------------------*/
/*    runStatic ...                                                    */
/*    -------------------------------------------------------------    */
/*    Run a whole wasm program in a single self.instance.              */
/*---------------------------------------------------------------------*/
export async function runStatic(client, libs) {
   const __jsRtsClient = new BglWebRuntime();
   const __jsLibs = await Promise.all(libs.map(l => libRuntime(l, __jsRtsClient)));
   const instanceRtsClient = await WasmInstantiate(client, __jsRtsClient);

   if (!instanceRtsClient.exports.bigloo_main) {
      console.error(`*** ERROR: missing 'bigloo_main' export in "${client}".`);
      process.exit(1);
   }

   if (!instanceRtsClient.exports.__bigloo_main) {
      console.error(`*** ERROR: missing '__bigloo_main' export in "${rts}".`);
      process.exit(1);
   }

   __jsRtsClient.link(instanceRtsClient, instanceRtsClient);
   instanceRtsClient.exports.__bigloo_main();
   
   return instanceRtsClient.exports;
}

/*---------------------------------------------------------------------*/
/*    runDynamic ...                                                   */
/*    -------------------------------------------------------------    */
/*    Run a wasm in several instances, one for client, and one by libs */
/*---------------------------------------------------------------------*/
export async function runDynamic(client, rts, libs) {
   const __jsRts = new BglWebRuntime();
   const __jsLibs = await Promise.all(libs.map(l => libRuntime(l, null)));
   const __jsClient = new BglWebRuntime();

   const instanceRts = await WasmInstantiate(rts, __jsRts);
   __jsLibs.forEach(l => l.__bigloo = instanceRts.exports);
   __jsClient.__bigloo = instanceRts.exports;

   const instanceLibs = await Promise.all(libs.map((l, i) => WasmInstantiate(l.lib, __jsLibs[i])));

   libs.forEach((l, i) => __jsClient[l.exports] = instanceLibs[i].exports);

   const instanceClient = await WasmInstantiate(client, __jsClient);

   __jsClient.link(instanceClient);
   libs.forEach((l, i) => __jsLibs[i].link(instanceRts));
   __jsRts.link(instanceRts, instanceClient);

   if (!instanceClient.exports.bigloo_main) {
      console.error(`*** ERROR: missing 'bigloo_main' export in "${client}".`);
      process.exit(1);
   }

   if (!instanceRts.exports.__bigloo_main) {
      console.error(`*** ERROR: missing '__bigloo_main' export in "${rts}".`);
      process.exit(1);
   }

   instanceRts.exports.__bigloo_main();

   return instanceClient.exports;
}

