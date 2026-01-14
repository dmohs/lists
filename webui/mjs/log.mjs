import {isString, qid, qs, qsOrThrow} from './utils.mjs'

export const log = (msg) => {
  // console.trace(msg);
  qs('#log').map(el => {
    let s = null;
    if (isString(msg)) { s = msg; }
    else if (msg instanceof Response) {
      s = JSON.stringify({
        ok: msg.ok, status: msg.status, statusText: msg.statusText
      });
    } else if (msg instanceof Event) {
      s = JSON.stringify({type: msg.type});
    } else { s = JSON.stringify(msg); }
    el.appendChild(new Text(s+'\n'));
    // el.scrollTop = el.scrollHeight;
  });
  return msg;
}

export const logn = (msg) => {
  log(msg)
}

export const showLog = () => {
  qs('.log-root').map(el => { el.classList.remove('hidden'); });
  qid('show-logs').map(el => { el.classList.add('hidden'); });
  qid('hide-logs').map(el => { el.classList.remove('hidden'); });
  // qid('log').map(el => { el.scrollTop = el.scrollHeight; });
  const d = document.documentElement;
  d.scrollTop = d.scrollHeight;
}

export const hideLog = () => {
  qs('.log-root').map(el => { el.classList.add('hidden'); });
  qid('hide-logs').map(el => { el.classList.add('hidden'); });
  qid('show-logs').map(el => { el.classList.remove('hidden'); })
}

export const addListeners = () => {
  qid('show-logs').map(el => {
    el.addEventListener('click', e => { showLog(); });
  });
  qid('hide-logs').map(el => {
    el.addEventListener('click', e => { hideLog(); })
  });
}
