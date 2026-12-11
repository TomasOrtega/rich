// A small JavaScript module
import { readFile } from 'fs/promises';
const PI = 3.14159, answer = 0x2A;
/* block
   comment */
export default class Shape extends Base {
  #secret = 42;
  constructor(name = "shape") {
    super();
    this.name = name;
  }
  async load(path) {
    const data = await readFile(path, 'utf8');
    return JSON.parse(data)?.items ?? [];
  }
  static area(r) { return PI * r ** 2; }
}
const re = /ab+c/gi;
let tpl = `Hello ${user.name}, you have ${count + 1} messages`;
function* gen() { yield* [1, 2, 3]; }
if (typeof x === 'undefined' && !null) console.log(`ok`, 1e-3, 10n);
