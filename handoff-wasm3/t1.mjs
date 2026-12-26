import fs from 'fs'; const m=new WebAssembly.Module(fs.readFileSync(process.argv[2]));
const i=await WebAssembly.instantiate(m,{env:{syscall:(...a)=>{console.log(a);return 0n}}}); console.log(i.exports.start(0n));
