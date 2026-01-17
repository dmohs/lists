import {isString, eqs, qid, qs, qsOrThrow} from './utils.mjs';

export const log = (msg) => {
  // console.trace(msg);
  qs('#log').map(el => {
    let s = null;
    if (isString(msg)) { s = msg; }
    else if (msg instanceof Error) {
      s = JSON.stringify({type: 'Error', name: msg.name, message: msg.message});
    } else if (msg instanceof Response) {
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
};

export const showLog = () => {
  qs('.log-root').map(el => { el.classList.remove('hidden'); });
  eqs('#button-bar button.logs.show')().then(el => { el.classList.add('hidden'); });
  qid('hide-logs').map(el => { el.classList.remove('hidden'); });
  // qid('log').map(el => { el.scrollTop = el.scrollHeight; });
  const d = document.documentElement;
  d.scrollTop = d.scrollHeight;
};

export const hideLog = () => {
  qs('.log-root').map(el => { el.classList.add('hidden'); });
  qid('hide-logs').map(el => { el.classList.add('hidden'); });
  eqs('#button-bar button.logs.show')().then(el => { el.classList.remove('hidden'); });
};

export const addListeners = (onClear) => {
  eqs('#button-bar button.logs.show')().then(el => {
    el.addEventListener('click', e => { showLog(); });
  });
  qid('hide-logs').map(el => {
    el.addEventListener('click', e => { hideLog(); });
  });
  eqs('.log-root button.clear')().then(b => b.addEventListener('click', e => {
    eqs('#log')().then(el => { el.textContent = ''; });
    hideLog();
    if (onClear) { setTimeout(onClear, 0); }
  }));
};
