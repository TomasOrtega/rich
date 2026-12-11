// TypeScript example
interface User {
  id: number;
  name: string;
  email?: string;
  readonly tags: string[];
}
type Result<T> = { ok: true; value: T } | { ok: false; error: Error };
enum Color { Red = "RED", Green = "GREEN" }
export abstract class Repo<T extends { id: number }> implements Iterable<T> {
  private items: Map<number, T> = new Map();
  constructor(protected readonly name: string) {}
  public add(item: T): void { this.items.set(item.id, item); }
  get size(): number { return this.items.size; }
  *[Symbol.iterator](): Iterator<T> { yield* this.items.values(); }
}
declare module "x" { export const v: unknown; }
function assert(cond: any, msg?: string): asserts cond {
  if (!cond) throw new Error(msg ?? `failed: ${cond as string}`);
}
const u = <User>{ id: 1, name: "a", tags: [] };
@Component({ selector: 'app' })
class App {}
