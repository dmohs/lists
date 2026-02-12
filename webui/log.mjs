import {isString, eqs, closest, qid, qs, qsa} from './utils.mjs';

export const log = (msg) => {
  // console.trace(msg);
  qs('#log').then(el => {
    let s = null;
    if (isString(msg)) { s = msg; }
    else if (msg instanceof Error) {
      s = JSON.stringify({type: 'Error', name: msg.name, message: msg.message});
    } else if (msg instanceof Response) {
      s = JSON.stringify({
        ok: msg.ok, status: msg.status, statusText: msg.statusText,
        ...(msg.ok ? {} : {body: msg.bodyText})
      });
    } else if (msg instanceof Event) {
      s = JSON.stringify({type: msg.type});
    } else { s = JSON.stringify(msg); }
    el.appendChild(new Text(s+'\n'));
    // el.scrollTop = el.scrollHeight;
  });
  return msg;
};

const scrollToBottom = () => {
  const d = document.documentElement;
  d.scrollTop = d.scrollHeight;
};

export const showLog = () => {
  eqs('button.logs.show')().then(el => { el.disabled = true; });
  eqs('.log-root')().then(el => {
    el.classList.remove('hidden');
    scrollToBottom();
  });
};

export const hideLog = () => {
  eqs('.log-root')().then(el => el.classList.add('hidden'));
  eqs('button.logs.show')().then(el => { el.disabled = false; });
};

export const addListeners = (onClear) => {
  eqs('button.logs.show')().then(el => {
    el.addEventListener('click', e => { showLog(); });
  });
  eqs('.log-root button.close')().then(el => {
    el.addEventListener('click', e => { hideLog(); });
  });
  eqs('.log-root button.clear')().then(b => b.addEventListener('click', e => {
    eqs('#log')().then(el => { el.textContent = ''; });
    if (onClear) { setTimeout(onClear, 0); }
  }));
};
