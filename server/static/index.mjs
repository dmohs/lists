// Detect coarse (finger) vs fine (mouse) pointer
const isCoarse = window.matchMedia('(pointer: coarse)').matches;
const isFine   = window.matchMedia('(pointer: fine)').matches;

// Detect hover capability
const canHover = window.matchMedia('(hover: hover)').matches;
const cannotHover = window.matchMedia('(hover: none)').matches;

const listId = window.location.pathname.split('/').slice(-1)[0]
document.title = 'List '+listId;
let pow = undefined;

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
    const s = isString(msg) ? msg : JSON.stringify(msg)
    el.appendChild(new Text(s))
    el.scrollTop = el.scrollHeight
  })
}
const logn = (msg) => {
  log(msg)
  log('\n')
}

const solveChallenge = async (challenge, difficulty) => {
  const maxAttemptCount = 1000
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
          res(null)
        }
      }))
  for (let i = 1; i <= maxAttemptCount; ++i) {
    const solution = await attempt(i)
    if (solution) { return solution; }
  }
  throw new Error('No solution found after '+maxAttemptCount+' attempts')
}

const toggleDeleteButton = () => {
  const btn = document.getElementById('delete-btn');
  if (document.querySelectorAll('.list-item.checked').length > 0) {
    btn.disabled = false;
  } else {
    btn.disabled = true;
  }
}

const renderListItem = item => {
  const [status, order, label] = item;
  const el = document.getElementById('list-item-template').content.cloneNode(true);
  if (status === 'c') {
    el.querySelector('.list-item').classList.add('checked');
  } else {
    el.querySelector('.list-item').classList.add('unchecked');
  }
  el.querySelector('.label').textContent = label;
  el.querySelector('.order').textContent = order;
  return el;
}

const renderList = list => {
  const asText = list.map(item => (item[0] === 'c' ? 'X' : '_')+' '+item[2]).join('\n');
  [document.querySelector('#list')].map(el => {
    list.map(item => el.appendChild(renderListItem(item)))
  })
  toggleDeleteButton();
}

const postChanges = changes =>
  fetch('/api/'+listId+'/changes', {
    method: 'POST',
    headers: {pow},
    body: JSON.stringify(changes)
  }).then(r => r.json()).then(logn);

const listClickEventListener = e => {
  const el = e.target.closest('.list .list-item'+(isFine ? ' .status' : ''))
  if (!el) { return; }
  const listItem = el.closest('.list .list-item');
  const checked = listItem.classList.contains('checked');
  const labelEl = listItem.querySelector('.label');
  const label = labelEl.textContent.trim();
  if (checked) {
    logn('X->_ '+label);
    listItem.classList.remove('checked');
    listItem.classList.add('unchecked');
    postChanges([['s', label, 'u']]);
  } else {
    logn('_->X '+label);
    listItem.classList.remove('unchecked');
    listItem.classList.add('checked');
    postChanges([['s', label, 'c']]);
  }
  toggleDeleteButton();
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
  qs('#list').map(el =>
    el.appendChild(renderListItem(['u', Math.min(maxOrder(), 0) + 1, label])));
  inputEl.value = '';
  postChanges([['a', label]])
}

const deleteCheckedItems = () => {
  const labels = [...document.querySelectorAll('.list-item.checked')]
        .map(el => el.querySelector('.label').textContent.trim());
  if (window.confirm('Delete '+labels.length+' checked items?')) {
    postChanges(labels.map(l => ['x', l]));
    [...document.querySelectorAll('.list-item.checked')].map(el => { el.remove(); });
  }
}

const main = () => {
  document.getElementById('list-title').textContent = 'List '+listId;
  logn({isCoarse, isFine, canHover, cannotHover});

  document.documentElement.style.visibility = 'visible';
  const fetchList = (suffix, fetchArgs) => fetch('/api/'+listId+(suffix ?? ''), fetchArgs)
  fetchList('/challenge').then(r => r.json())
    .then(({challenge, difficulty}) => solveChallenge(challenge, difficulty))
    .then(solution => { pow = solution; return solution; })
    .then(solution => fetchList(null, {headers: {pow: solution}})).then(r => r.json())
    .then(list => renderList(list));
  [document.querySelector('.list')].map(el => {
    el.addEventListener('click', listClickEventListener)
  });
  qs('.btn.add').map(el => {
    el.addEventListener('click', e => { displayAddItemPanel() })
  });
  qs('#add-item input').map(el => {
    // el.addEventListener('keydown', e => logn({key: e.key, keyCode: e.keyCode}))
    el.addEventListener('keydown', e => {
      if (e.keyCode === 13) { // Enter
        addItem(e.target)
      }
    })
  });
  qs('.btn.delete').map(el => {
    el.addEventListener('click', e => { deleteCheckedItems() })
  });
  document.getElementById('show-logs').addEventListener('click', e => {
    document.getElementById('log').classList.remove('hidden');
    document.getElementById('show-logs').classList.add('hidden');
    document.getElementById('hide-logs').classList.remove('hidden');
  });
  document.getElementById('hide-logs').addEventListener('click', e => {
    document.getElementById('log').classList.add('hidden');
    document.getElementById('hide-logs').classList.add('hidden');
    document.getElementById('show-logs').classList.remove('hidden');
  });
}

// document.addEventListener('DOMContentLoaded', main)
window.addEventListener('load', main)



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
