// Detect coarse (finger) vs fine (mouse) pointer
const isCoarse = window.matchMedia('(pointer: coarse)').matches;
const isFine   = window.matchMedia('(pointer: fine)').matches;

// Detect hover capability
const canHover = window.matchMedia('(hover: hover)').matches;
const cannotHover = window.matchMedia('(hover: none)').matches;

const isString = s => {
  return (typeof s === 'string' || s instanceof String)
}

const qsOrThrow = s => {
  const el = document.querySelector(s);
  if (el === null) { throw new Error('No element found for selector \''+s+'\'') }
  return [el];
}

const qs = qsOrThrow;

const qsOrIgnore = s => {
  const el = document.querySelector(s);
  if (el === null) { return [] }
  return [el];
}

const log = (msg) => {
  qsOrThrow('#log').map(el => {
    const s = isString(msg) ? msg : JSON.stringify(msg, null, 2)
    el.appendChild(new Text(s))
    el.scrollTop = el.scrollHeight
  })
}
const logn = (msg) => {
  log(msg)
  log('\n')
}

const solveChallenge = async (challenge, difficulty) => {
  const maxAttemptCount = 100
  logn('solveChallenge: '+challenge+', difficulty: '+difficulty
       +', max attempts: '+maxAttemptCount);
  const encoder = new TextEncoder()
  const crypto = window.crypto.subtle
  const attempt = suffix => new Promise((res, rej) =>
    crypto.digest('SHA-256', encoder.encode(challenge+suffix))
      .then(hash => new Uint8Array(hash).toHex())
      .then(solution => {
        logn('attempt '+suffix+': '+solution)
        if (solution.startsWith('0'.repeat(difficulty))) {
          logn('solveChallenge: solved after '+suffix+' attempts.')
          res(suffix)
        } else {
          rej(new Error('No solution with suffix '+suffix))
        }
      }))
  for (let i = 1; i <= maxAttemptCount; ++i) {
    try {
      return await attempt(i)
    } catch (e) {
      logn('attempt failed: '+e.toString())
    }
  }
  throw new Error('No solution found after '+maxAttemptCount+' attempts')
}

const renderListItem = item => {
  const [status, order, label] = item
  const [root, statusEl, checkEl, labelEl, orderEl] =
        ['div', 'span', 'span', 'span', 'span']
          .map(tag => document.createElement(tag))
  root.className = 'list-item'
  root.classList.add(status === 'c' ? 'checked' : 'unchecked')
  statusEl.className = 'status'
  checkEl.className = 'check'
  checkEl.appendChild(new Text('X'))
  statusEl.appendChild(checkEl)
  labelEl.className = 'label'
  labelEl.appendChild(new Text(label))
  orderEl.className = 'order'
  orderEl.appendChild(new Text(order))
  root.appendChild(statusEl)
  root.appendChild(labelEl)
  root.appendChild(orderEl)
  return root
}

const renderList = list => {
  const asText = list.map(item => (item[0] === 'c' ? 'X' : '_')+' '+item[2]).join('\n');
  [document.querySelector('#list')].map(el => {
    list.map(item => el.appendChild(renderListItem(item)))
  })
}

const listClickEventListener = e => {
  const el = e.target.closest('.list .list-item'+(isFine ? ' .status' : ''))
  if (!el) { return }
  const listItem = el.closest('.list .list-item')
  const checked = listItem.classList.contains('checked')
  const label = listItem.querySelector('.label')
  if (checked) {
    logn('X->_ '+label.textContent)
    listItem.classList.remove('checked')
    listItem.classList.add('unchecked')
  } else {
    logn('_->X '+label.textContent)
    listItem.classList.remove('unchecked')
    listItem.classList.add('checked')
  }
}

const displayAddItemPanel = () => {
  qs('.btn.add').map(el => el.classList.add('hidden'));
  [document.querySelector('#add-item')].map(el => {
    el.classList.remove('hidden');
    [el.querySelector('input')].map(el => el.select());
  });
}

const maxOrder = () =>
      Math.max(...[...document.querySelectorAll('.list .list-item .order')]
               .map(el => parseFloat(el.textContent)))

const addItem = inputEl => {
  const label = inputEl.value.trim();
  if (label === '') {
    qs('#add-item').map(el => { el.classList.add('hidden') });
    qs('.btn.add').map(el => { el.classList.remove('hidden') });
    return;
  }
  qs('#list').map(el => el.appendChild(renderListItem(['u', maxOrder() + 1, label])));
  inputEl.value = '';
}

const main = () => {
  logn({isCoarse, isFine, canHover, cannotHover});

  const listId = window.location.pathname.split('/').slice(-1)[0]
  const fetchList = (suffix, fetchArgs) => fetch('/api/'+listId+suffix, fetchArgs)
  fetchList('/challenge').then(r => r.json())
    .then(({challenge, difficulty}) => solveChallenge(challenge, difficulty))
    .then(solution => fetchList('', {headers: {pow: solution}})).then(r => r.json())
    .then(list => renderList(list));
  [document.querySelector('.list')].map(el => {
    el.addEventListener('click', listClickEventListener)
  });
  [document.querySelector('.btn.add')].map(el => {
    el.addEventListener('click', e => { displayAddItemPanel() })
  });
  qsOrThrow('#add-item input').map(el => {
    // el.addEventListener('keydown', e => logn({key: e.key, keyCode: e.keyCode}))
    el.addEventListener('keydown', e => {
      if (e.keyCode === 13) { // Enter
        addItem(e.target)
      }
    })
  });
}

document.addEventListener('DOMContentLoaded', main)



// Root-level error capture for both sync and async errors
function installRootErrorHandler() {

  function formatError(err) {
    if (err instanceof Error) {
      return `${err.name}: ${err.message}\n${err.stack || ""}`;
    }
    try {
      return JSON.stringify(err);
    } catch {
      return String(err);
    }
  }

  // Synchronous errors
  window.onerror = function (message, source, lineno, colno, error) {
    logn(formatError(error ?? message));
    return false; // allow default logging
  };

  // Unhandled promise rejections
  window.onunhandledrejection = function (event) {
    logn(formatError(event.reason));
  };
}

installRootErrorHandler();

const testErrorHandling = () => {
  setTimeout(() => {
    throw new Error("Boom (sync via timer)");
  }, 0);

  setTimeout(() => {
    Promise.reject(new Error("Boom (async rejection)"));
  }, 0);
}
// testErrorHandling()
