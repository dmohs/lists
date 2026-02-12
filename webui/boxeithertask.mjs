//
// ** Box **
//

const BoxSym = Symbol('Box');
export const Box = x => ({
  [BoxSym]: true,
  map: f => Box(f(x)),
  chain: f => f(x),
  fold: f => f(x),
  ap: bx => bx.map(x),
  inspect: () => `Box(${x})`
});
Box.is = x => Boolean(x?.[BoxSym]);
Box.of = x => Box(x);

//
// ** Either **
//

const RightSym = Symbol('Right');
export const Right = x => ({
  [RightSym]: true,
  map: f => Right(f(x)),
  bimap: (f, g) => Right(g(x)),
  chain: f => f(x),
  ap: e => e.map(x),
  fold: (f, g) => g(x),
  or: y => x,
  get: () => x,
});

const LeftSym = Symbol('Left');
export const Left = x => ({
  [LeftSym]: true,
  map: f => Left(x),
  bimap: (f, g) => Left(f(x)),
  chain: f => Left(x),
  ap: _ => Left(x),
  fold: (f, g) => f(x),
  or: y => y,
  get: () => x,
});

export const Either = {};
Either.isRight = x => Boolean(x?.[RightSym]);
Either.isLeft = x => Boolean(x?.[LeftSym]);
Either.fromNullable = x => x === undefined || x === null ? Left(x) : Right(x);
Either.try = (f, ...args) => {
  try { return Right(f(...args)); } catch (e) { return Left(e); }
};
Either.fromBoolean = x => x ? Right(x) : Left(x);

//
// ** Task **
//

const id = x => x;
const noop = () => {};

function* range(start, end) {
  for (let i = start; i < end; ++i) {
    yield i;
  }
}

// Tasks executed sequentially.
export const traverse = (of, l, f = id) => {
  const acc = xs => x => [...xs, x];
  return l.reduce((xs_, x_) => xs_.map(acc).ap(f(x_)), of([]));
};
// Tasks executed in parallel.
export const parTraverse = (of, l, f = id) => {
  const acc = xs => x => [...xs, x];
  return l.reduce((xs_, x_) => xs_.map(acc).parAp(f(x_)), of([]));
};

const TaskSym = Symbol('Task');

const parAp = ftFork => vt => Task((rej, res) => {
  let f, v;
  let hasF = false;
  let hasV = false;
  let done = false;

  const maybeResolve = () => {
    if (done) return;
    if (hasF && hasV) {
      done = true;
      res(f(v));
    }
  };

  ftFork(
    e => { if (!done) { done = true; rej(e); }},
    fn => { f = fn; hasF = true; maybeResolve(); }
  );
  vt.fork(
    e => { if (!done) { done = true; rej(e); }},
    val => { v = val; hasV = true; maybeResolve(); }
  );
});

export const Task = fork => ({
  [TaskSym]: true,
  fork,
  forkOut: () => fork(console.error, console.log),
  fquiet: () => fork(console.error, _ => null),
  map: f => Task((rej, res) =>
    fork(rej, x => { try { res(f(x)); } catch (e) { rej(e); }})),
  bimap: (f, g) => Task((rej, res) =>
    fork(e => { try { rej(f(e)); } catch (eNew) { rej(eNew); }}, // cause?
         x => { try { res(g(x)); } catch (e) { rej(e); }})),
  chain: f => Task((rej, res) =>
    fork(rej, x => { try { f(x).fork(rej, res); } catch (e) { rej(e); }})),
  chainFromP: f => Task((rej, res) =>
    fork(rej, x => { try { f(x).then(res).catch(rej); } catch (e) { rej(e); }})),
  fold: (f, g) => Task((rej, res) => fork(e => res(f(e)), x => res(g(x)))),
  ap: vt => Task((rej, res) => fork(rej, f => vt.fork(rej, x => res(f(x))))),
  parAp: parAp(fork),
  ensure: f => Task((rej, res) => {
    const callF = next => {
      try { Task.toTask(f()).fork(rej, next); } catch (e) { rej(e); }
    };
    fork(e => callF(() => rej(e)), x => callF(() => res(x)));
  }),
  pass: f => Task((rej, res) =>
    Task.try(() => fork(e => rej(e), x => { f(x); res(x); })).fork(rej, noop)),
  toPromise: () => new Promise((resolve, reject) => fork(reject, resolve))
});
Task.of = x => Task((rej, res) => res(x));
Task.rejected = e => Task((rej, res) => rej(e));
Task.fromEither = e => e.fold(Task.rejected, Task.of);
Task.fromP = p => Task((rej, res) => p.then(res).catch(rej));
Task.frompf = f => Task((rej, res) => f().then(res).catch(rej));
Task.fromCb = (f, ...args) => Task((rej, res) => f(...[...args, (e, r) => e ? rej(e) : res(r)]));
Task.fromList = l => Task((rej, res) => l.length === 0 ? rej(l) : res(l));
Task.try = (f, ...args) => Task((rej, res) => { try { res(f(...args)); } catch (e) { rej(e); }});
Task.is = x => Boolean(x?.[TaskSym]);
Task.traverse = (l, f = id) => traverse(Task.of, l, f);
Task.parTraverse = (l, f = id) => parTraverse(Task.of, l, f);
Task.toTask = x => Task.is(x) ? x : Task.of(x);

//
// ** Task Utilities **
//

export const log = (...args) => { console.log(...args); return args.slice(-1)[0]; };

export const delay = ms => Task((rej, res) => setTimeout(res, ms));

export const parseJson = s => Task.try(JSON.parse, s);
