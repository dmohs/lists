import * as eh from '../common/error-handling.mjs';
import * as ch from '../common/challenge.mjs';
import {log} from '../common/log.mjs';
import * as l from '../common/log.mjs';
import {isString, eqs, eqsa, qid, qs, qsa} from '../common/utils.mjs';
import * as u from '../common/utils.mjs';

const gap = 1_000_000_000;
let pow = null;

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
  qs('#list').map(el => {
    list.map(item => el.appendChild(renderListItem(item)));
  });
  qs('.list-body').map(el => { el.classList.remove('hidden'); });
  toggleDeleteButton();
}

const setStatusColorFromResponse = r => {
  const bgColor = getComputedStyle(document.documentElement)
        .getPropertyValue('--bgcolor');
  qid('status').map(el => {
    el.style.backgroundColor = r.ok ? '#080' : '#800';
    setTimeout(() => { el.style.backgroundColor = bgColor; }, 3_000);
  });
  return r;
}

const postChanges = changes => {
  const url = '/api/lists/'+listId+'/changes';
  const method = 'POST';
  log([method, url, changes]);
  return fetch(url, {method, headers: {pow}, body: JSON.stringify(changes)})
  .then(log).then(setStatusColorFromResponse).then(u.rejectBadResponse)
  .then(r => r.json())
  .then(changes => changes.map(c => {
    if (c[0] === 'a') {
      qsa('.list .list-item').map(el => {
        if (el.querySelector('.label').textContent === c[1]) { // added label
          el.querySelector('.order').textContent = c[2]; // new saved order
        }
      });
    }
  }));
}

const listClickEventListener = e => {
  const el = e.target.closest('.list .list-item'+(u.isPointerFine() ? ' .status' : ''))
  if (!el) { return; }
  const listItem = el.closest('.list .list-item');
  const checked = listItem.classList.contains('checked');
  const labelEl = listItem.querySelector('.label');
  const label = labelEl.textContent.trim();
  if (checked) {
    log('X->_ '+label);
    listItem.classList.remove('checked');
    listItem.classList.add('unchecked');
    postChanges([['s', label, 'u']]);
  } else {
    log('_->X '+label);
    listItem.classList.remove('unchecked');
    listItem.classList.add('checked');
    postChanges([['s', label, 'c']]);
  }
  toggleDeleteButton();
}

const showAddItemPanel = () => {
  qs('.btn.add').map(el => el.classList.add('hidden'));
  qid('add-item').map(el => {
    el.classList.remove('hidden');
    qs('input').map(el => el.select());
  });
}

const hideAddItemPanel = () => {
  qid('add-item').map(el => { el.classList.add('hidden') });
  qs('.btn.add').map(el => { el.classList.remove('hidden') });
}

const maxOrder = () =>
      Math.max(...qsa('.list .list-item .order')
               .map(el => parseFloat(el.textContent))) ?? 0;

const addItem = inputEl => {
  const label = inputEl.value.trim();
  if (label === '') {
    hideAddItemPanel();
    return;
  }
  u.withFixedScroll('#add-item', () => {
    qs('#list').map(el =>
      el.appendChild(renderListItem(['u', maxOrder() + gap, label])));
    inputEl.value = '';
    postChanges([['a', label]]);
  });
}

const deleteCheckedItems = () => {
  const labels = qsa('.list-item.checked')
        .map(el => el.querySelector('.label').textContent.trim());
  const confirm = () => window.confirm('Delete '+labels.length+' checked items?');
  if (labels.length < 2 || confirm()) {
    postChanges(labels.map(l => ['x', l]));
    u.withFixedScroll('#delete-btn', () => {
      qsa('.list-item.checked').map(el => { el.remove(); });
    });
    toggleDeleteButton();
  }
};

const apiDelayMs = 0;

const fetchApi = (path, fetchArgs) =>
  u.delay(apiDelayMs)
  .then(_ => fetch('/api/lists/'+listId+(path ?? ''), fetchArgs));

const createList = () => fetchApi('', {method: 'POST', headers: {pow}});

const fetchList = () =>
      pow
      ? fetchApi('', {headers: {pow}})
      .then(r => {
        if (r.status === 200) { return r.json(); }
        if (r.status === 401 && r.headers.get('error-code') === 'pow-invalid') {
          pow = null;
          return fetchList();
        }
        if (r.status === 404) {
          if (JSON.parse(localStorage.getItem('list-ids')).includes(listId)) {
            return createList().then(u.rejectBadResponse).then(_ => fetchList());
          } else {
            qid('not-found').map(el => { el.classList.remove('hidden'); });
            return null;
          }
        }
        return null;
      })
      : fetchApi('/challenge').then(r => r.json())
      .then(ch.solve)
      .then(solution => { pow = solution; })
      .then(_ => fetchList());

const ignoreIfNull = x => new Promise((res, rej) => { if (x) { res(x); }});

const saveListId = () => u.lsGetOr([])('list-ids').then(ids => {
  if (!ids.includes(listId)) {
    u.lsPut('list-ids')([...ids, listId]);
  }
});

const setPageTitle = n => {
  document.title = 'List '+n;
  document.getElementById('list-title').textContent = n;
};

const addReorderHandlers = () => {
  const fetchMove = (direction, el) => {
    const label = el.closest('.list-item').querySelector('.label');
    fetchApi('/changes', {
      headers: {pow},
      method: 'POST',
      body: JSON.stringify([[direction, label.textContent]])
    }).then(u.rejectBadResponse).then(log).then(r => r.json())
      .then(changes => changes.map(([_, label, order]) => {
        el.closest('.list-item').querySelector('.order').textContent = order;
      }));
  };

  eqs('#list')().then(l => l.addEventListener('click', e => {
    if (e.target.matches('button.move-up')) {
      fetchMove('u', e.target);
      const thisItem = e.target.closest('.list-item');
      const aboveItem = thisItem.previousElementSibling;
      const list = e.target.closest('.list');
      list.insertBefore(thisItem, aboveItem);
    }
    if (e.target.matches('button.move-down')) {
      fetchMove('d', e.target);
      const thisItem = e.target.closest('.list-item');
      const twoBelowItem = thisItem.nextElementSibling.nextElementSibling;
      const list = e.target.closest('.list');
      list.insertBefore(thisItem, twoBelowItem);
    }
  }));

  eqs('#button-bar .reorder.start')().then(btn => btn.addEventListener('click', e => {
    eqs('#list')().then(el => el.classList.add('reordering'));
    btn.classList.add('hidden');
    eqs('#button-bar .reorder.done')().then(btn => btn.classList.remove('hidden'));
  }));
  eqs('#button-bar .reorder.done')().then(btn => btn.addEventListener('click', e => {
    eqs('#list')().then(el => el.classList.remove('reordering'));
    btn.classList.add('hidden');
    eqs('#button-bar .reorder.start')().then(btn => btn.classList.remove('hidden'));
  }));
};

const main = () => {
  document.documentElement.style.visibility = 'visible';
  setPageTitle(listId);

  l.addListeners();
  log({
    coarsePointer: u.isPointerCoarse(),
    finePointer: u.isPointerFine(),
    canHover: u.canHover(),
    cannotHover: u.cannotHover()
  });

  fetchList().then(ignoreIfNull).then(renderList).then(saveListId)
    .then(id => fetchApi('/config', {headers: {pow}})).then(u.rejectBadResponse)
    .then(r => r.json())
    .then(config => config.name).then(name => {
      if (name) {
        setPageTitle(name);
      }
    });

  [document.querySelector('.list')].map(el => {
    el.addEventListener('click', listClickEventListener);
  });
  qs('.btn.add').map(el => {
    el.addEventListener('click', e => { showAddItemPanel() });
  });
  qs('#add-item input').map(el => {
    // el.addEventListener('keydown', e => log({key: e.key, keyCode: e.keyCode}))
    el.addEventListener('keydown', e => {
      if (e.keyCode === 13) { // Enter
        addItem(e.target);
      } else if (e.keyCode === 27) { // Escape
        hideAddItemPanel();
      }
    });
  });
  qs('.btn.delete').map(el => {
    el.addEventListener('click', e => { deleteCheckedItems(); });
  });

  eqs('#title-bar')().then(tb => {
    eqs('h1')(tb).then(el => el.addEventListener('click', e => {
      eqs('.btn.rename')(tb).then(btn => {
        btn.classList.remove('hidden');
        setTimeout(() => { btn.classList.add('hidden'); }, 3_000);
      });
    }));
    eqs('.btn.rename')(tb).then(btn => btn.addEventListener('click', e => {
      btn.classList.add('hidden');
      eqs('.rename-ctr input')(tb).then(input => eqs('h1')(tb).then(h1 => {
        input.value = h1.textContent;
        input.select();
        h1.classList.add('hidden');
      }));
      eqs('.rename-ctr')(tb).then(ctr => {
        ctr.classList.remove('hidden');
      });
    }));
    eqs('.rename-ctr button.cancel')(tb).then(b => b.addEventListener('click', e => {
      eqs('.rename-ctr')(tb).then(ctr => ctr.classList.add('hidden'));
      eqs('h1')(tb).then(h1 => h1.classList.remove('hidden'));
    }));
    eqs('.rename-ctr button.save')(tb).then(b => b.addEventListener('click', e => {
      eqs('.rename-ctr input')(tb).then(input => {
        fetchApi('/config', {
          headers: {pow},
          method: 'POST',
          body: JSON.stringify({name: input.value.trim()})
        });
        eqs('h1')(tb).then(h1 => {
          h1.textContent = input.value.trim();
          h1.classList.remove('hidden');
          eqs('.rename-ctr')(tb).then(ctr => ctr.classList.add('hidden'));
        });
      });
    }));
  });

  addReorderHandlers();

  // l.showLog();
  // eh.testErrorHandling();
};

eh.installRootErrorHandler();

const listId = window.location.pathname.split('/').slice(-1)[0];
document.title = 'List '+listId;

// document.addEventListener('DOMContentLoaded', main)
window.addEventListener('load', main);
