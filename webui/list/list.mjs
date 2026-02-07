import * as eh from '../common/error-handling.mjs';
import * as ch from '../common/challenge.mjs';
import * as c from '../common/common.mjs';
import {log} from '../common/log.mjs';
import * as l from '../common/log.mjs';
import * as s from '../common/status.mjs';
import {isString, qid, qs, qsa, eqs, eqsa, closest, eqsels} from '../common/utils.mjs';
import * as u from '../common/utils.mjs';

const gap = 1_000_000_000;
let pow = null;
const apiDelayMs = 0; // TODO: alert on this somehow

const promiseQueue = [];

const dequeueStartPromise = () => {
  promiseQueue.shift();
  // console.log('dequeued, length is now', promiseQueue.length);
  if (promiseQueue.length > 0) {
    // console.log('executing front of queue');
    promiseQueue[0]();
  }
  return promiseQueue.length;
};

const enqueuePromise = (f, ...args) => { // f is a function that returns a promise
  promiseQueue.push(() => f(...args).finally(() => dequeueStartPromise()));
  // console.trace('promise queued, length is now', promiseQueue.length);
  if (promiseQueue.length === 1) {
    // console.log('executing front of queue');
    promiseQueue[0]();
  }
  return promiseQueue.length;
};

const fetchApi = (path, fetchArgs) => u.delay(apiDelayMs)
      .then(() => {
        s.pushStatusPending('fetchApi: '+(fetchArgs?.method ?? 'GET')+' '+(path ?? '/'));
        return fetch('/api/lists/'+listId+(path ?? ''), fetchArgs);
      }).then(u.rejectBadResponse).catch(u.catchAndReject(s.catchResponse))
      .then(s.logResponse);

const createList = () => fetchApi(null, {method: 'POST', headers: {pow}});

const fetchChallenge = () => fetchApi('/challenge').then(r => r.json());

const fetchAndSetPow = () => fetchChallenge()
      .then(ch.solve).catch(u.catchAndReject(s.pushStatusFailure))
      .then(solution => { pow = solution; });

const fetchList = (attempts = 1) => {
  if (attempts > 3) {
    console.trace(log(`Too many attempts (${attempts}).`));
    return null;
  }
  if (pow) {
    const path = '/api/lists/'+listId;
    log('fetch: GET '+path);
    return fetch(path, {headers: {pow}}).then(r => {
      if (r.status === 200) {
        s.logResponse(r);
        return r.json();
      } else if (r.status === 401 && r.headers.get('error-code') === 'pow-invalid') {
        pow = null;
        return fetchAndSetPow().then(_ => fetchList(attempts+1));
      } else if (r.status === 404) {
        return c.lsGetListIds().then(ids => {
          if(ids.includes(listId)) {
            return createList().then(_ => fetchList(attempts+1));
          } else {
            qs('#not-found').then(el => el.classList.remove('hidden'));
            return null;
          }
        });
      }
      return null;
    });
  } else {
    return fetchAndSetPow().then(_ => fetchList(attempts+1));
  }
};

const fetchConfig = () => fetchApi('/config', {headers: {pow}}).then(r => r.json());

const postChanges = changes => fetchApi('/changes', {
  method: 'POST', headers: {pow}, body: JSON.stringify(changes)
}).then(r => r.json());

//
//
// UI
//
//

const getOrder = orderEl => parseInt(orderEl.dataset.value);
const setOrder = order => orderEl => {
  orderEl.textContent = order.toLocaleString();
  orderEl.dataset.value = order;
};

const toggleDeleteButton = () => eqs('button.delete')().then(btn => {
  if (document.querySelectorAll('.list-item.checked').length > 0) {
    btn.disabled = false;
  } else {
    btn.disabled = true;
  }
});

const renderListItem = item => {
  const [status, order, label] = item;
  const el = document.getElementById('list-item-template').content.cloneNode(true);
  if (status === 'c') {
    el.querySelector('.list-item').classList.add('checked');
  } else {
    el.querySelector('.list-item').classList.add('unchecked');
  }
  el.querySelector('.label').textContent = label;
  eqs('.order')(el).then(setOrder(order));
  return el;
};

const renderList = list => {
  const asText = list.map(item => (item[0] === 'c' ? 'X' : '_')+' '+item[2]).join('\n');
  qs('#list').then(el => {
    list.map(item => el.appendChild(renderListItem(item)));
  });
  qs('.list-body').then(el => { el.classList.remove('hidden'); });
  toggleDeleteButton();
};

const listClickEventListener = e => {
  if (u.isPointerFine()) {
    if (!e.target.closest('.list-item .status')) { return; }
  } else {
    if (!e.target.closest('.list-item .status, .list-item .label')) { return; }
  }
  const listItem = e.target.closest('.list-item');
  const checked = listItem.classList.contains('checked');
  const labelEl = listItem.querySelector('.label');
  const label = labelEl.textContent.trim();
  if (checked) {
    log('X->_ '+label);
    listItem.classList.remove('checked');
    listItem.classList.add('unchecked');
    enqueuePromise(() => postChanges([['s', label, 'u']]));
  } else {
    log('_->X '+label);
    listItem.classList.remove('unchecked');
    listItem.classList.add('checked');
    enqueuePromise(() => postChanges([['s', label, 'c']]));
  }
  toggleDeleteButton();
};

const maxOrder = () =>
      Math.max(...qsa('.list .list-item .order')
               .map(getOrder)) ?? 0;

const addItem = label => {
  u.withFixedScroll('.add-root', () => {
    qs('#list').then(el =>
      el.appendChild(renderListItem(['u', maxOrder() + gap, label])));
  });
  enqueuePromise(() =>
    postChanges([['a', label]])
      .then(changes => changes.map(c => {
        if (c[0] === 'a') {
          qsa('.list .list-item').map(el => {
            if (el.querySelector('.label').textContent === c[1]) { // added label
              eqs('.order')(el).then(setOrder(c[2])); // new saved order
            }
          });
        }
      })));
};

const deleteCheckedItems = () => {
  const labels = qsa('.list-item.checked')
        .map(el => el.querySelector('.label').textContent.trim());
  const confirm = () => window.confirm('Delete '+labels.length+' checked items?');
  if (labels.length < 2 || confirm()) {
    enqueuePromise(() => postChanges(labels.map(l => ['x', l])));
    u.withFixedScroll('button.delete', () => {
      qsa('.list-item.checked').map(el => { el.remove(); });
    });
    toggleDeleteButton();
  }
};

const saveListId = () => u.lsGetOr([])('list-ids').then(ids => {
  if (!ids.includes(listId)) {
    u.lsPut('list-ids')([...ids, listId]);
  }
});

const setPageTitle = n => {
  document.title = 'List '+n;
  document.getElementById('list-title').textContent = n;
  return n;
};

const sizeToFit = sizeToFitRoot =>
      eqs('.mirror')(sizeToFitRoot).then(mirror =>
        eqs('textarea')(sizeToFitRoot).then(ta => {
          mirror.textContent = ta.value;
          const rect = mirror.getBoundingClientRect();
          ta.style.setProperty('--mirror-width', Math.ceil(rect.width) + 'px');
          ta.style.setProperty('--mirror-height', Math.ceil(rect.height) + 'px');
        }));

const handleNewlineInsertion = (e) => {
  const el = e.target;
  const pos = el.selectionStart;
  if (pos === 0) {
    return false;
  }
  if (el.value[pos - 1] === '\\') {
    el.value = el.value.slice(0, pos - 1) + el.value.slice(pos);
    el.selectionStart = el.selectionEnd = pos - 1;
    // Event propagation should now add the newline.
    return true;
  }
  return false;
};

const withNewlinesAndEscapes = (e, onEnter, onEscape) => {
  if (e.keyCode === 13) { // Enter
    if (handleNewlineInsertion(e, onEnter)) {
      u.delay(0).then(() => sizeToFit(e.target.parentElement));
    } else {
      onEnter(e);
    }
  } else if (e.keyCode === 27) { // Escape
    onEscape(e);
  }
};

const addAddItemListeners = () => {
  // el.addEventListener('keydown', e => log({key: e.key, keyCode: e.keyCode}))
  qs('.add-root').then(ctr => {
    const hideInput = () => {
      const transitionTimeMs = 250; // Must match the value in list.css
      document.body.classList.add('done-adding-items');
      u.delay(transitionTimeMs).then(() =>
        document.body.classList.remove('done-adding-items'));
      document.body.classList.remove('adding-items');
      if (u.isPointerCoarse()) {
        ctr.scrollIntoView({behavior: 'smooth', block: 'end'});
      }
    };
    eqs('.btn.add')(ctr).then(btn => {
      btn.addEventListener('click', e => {
        document.body.classList.add('adding-items');
        // Scroll this to the middle first to prevent a snap when the keyboard
        // opens on a phone.
        if (u.isPointerCoarse()) {
          if (ctr.getBoundingClientRect().top > (window.innerHeight / 2)) {
            ctr.scrollIntoView({block: 'center', behavior: 'smooth'});
          }
        }
        sizeToFit(ctr.querySelector('.size-to-fit'));
        ctr.querySelector('textarea').select();
      });
    });
    eqs('textarea')(ctr).then(ta =>
      ta.addEventListener('keydown', e =>
        withNewlinesAndEscapes(e, enterKeyEvent => {
          enterKeyEvent.preventDefault();
          const label = ta.value.trim();
          ta.value = '';
          if (label === '') {
            hideInput();
            return;
          }
          addItem(label);
          sizeToFit(ta.parentElement);
        }, escapeKeyEvent => {
          ta.value = '';
          hideInput();
        })));
  });
};

const postName = name => enqueuePromise(() =>
  fetchApi('/config', {
    headers: {pow},
    method: 'POST',
    body: JSON.stringify({name})
  }).then(c.lsGetConfig(listId))
    .then(config => ({...config, name}))
    .then(c.lsPutConfig(listId)));

const addIndexNavigationListener = () => {
  // This prevents polluting the browser history with a bunch of lists and the
  // index when all of them are on the index anyway.
  qs('#title-bar a').then(u.addListener('click', (a, e) => {
    if (e.button === 0 && !e.metaKey && !e.ctrlKey && !e.shiftKey) {
      if (sessionStorage.getItem('navFromIndex')) {
        e.preventDefault();
        history.back();
      }
    }
  }));
};

const addRenameListeners = () => {
  eqs('#title-bar')().then(tb => {
    const postNameAndExitRename = input => {
      const name = input.value.trim();
      postName(name);
      tb.classList.remove('renaming');
      eqs('h1')(tb).then(h1 => h1.textContent = name);
    };

    eqs('h1')(tb).then(el => el.addEventListener('click', e => {
      eqs('button.rename')(tb).then(btn => {
        btn.classList.add('show');
        u.delay(3_000).then(() => btn.classList.remove('show'));
      });
    }));

    eqs('button.rename')(tb).then(u.addListener('click', (btn, e) => {
      btn.classList.remove('show');
      tb.classList.add('renaming');
      eqs('.ctr.rename input')(tb).then(input => eqs('h1')(tb).then(h1 => {
        input.value = h1.textContent;
        input.select();
      }));
    }));

    eqs('.ctr.rename button.cancel')(tb).then(u.addListener('click', (btn, e) =>
      tb.classList.remove('renaming')));

    eqs('.ctr.rename button.save')(tb).then(u.addListener('click', (btn, e) =>
      u.closest('.ctr.rename')(btn).then(eqs('input')).then(input =>
        postNameAndExitRename(input))));

    eqs('.ctr.rename input')(tb).then(u.addListener('keydown', (input, e) => {
      if (e.keyCode === 13) {
        postNameAndExitRename(input);
      }
    }));
  });
};

const addReorderItemButtonHandlers = () => {
  const fetchMove = (direction, el) => {
    const label = el.closest('.list-item').querySelector('.label');
    enqueuePromise(() =>
      postChanges([[direction, label.textContent]])
        .then(changes => changes.map(([_, label, order]) => {
          eqs('.order')(el.closest('.list-item')).then(setOrder(order));
        })));
  };

  eqs('#list')().then(l => l.addEventListener('click', e => {
    if (e.target.matches('button.move-up')) {
      fetchMove('u', e.target);
      const thisItem = e.target.closest('.list-item');
      const aboveItem = thisItem.previousElementSibling;
      const list = e.target.closest('.list');
      u.withFixedScroll(thisItem, () => {
        list.insertBefore(thisItem, aboveItem);
      });
    }
    if (e.target.matches('button.move-down')) {
      fetchMove('d', e.target);
      const thisItem = e.target.closest('.list-item');
      const twoBelowItem = thisItem.nextElementSibling.nextElementSibling;
      const list = e.target.closest('.list');
      u.withFixedScroll(thisItem, () => {
        list.insertBefore(thisItem, twoBelowItem);
      });
    }
  }));
};

const addReorderHandlers = () => {

  eqsels(['.button-bar button.reorder', '.spacer.top', '.ctr.reorder-done button'])()
    .then(([startBtn, spacer, endBtn]) => {
      startBtn.addEventListener('click', e => {
        startBtn.disabled = true;
        // Adding the "reordering" class to the body will grow the spacer, which will
        // push everything down.
        document.body.classList.add('reordering');
        // Compensate by adjusting the scroll position.
        document.documentElement.scrollTop += spacer.getBoundingClientRect().height;
      });
      endBtn.addEventListener('click', e => {
        startBtn.disabled = false;
        document.documentElement.scrollTop -= spacer.getBoundingClientRect().height;
        document.body.classList.remove('reordering');
      });
    });

  addReorderItemButtonHandlers();
};

const addEditItemsHandlers = () => {
  const editItemsBtn = document.querySelector('button.edit-items');
  editItemsBtn.addEventListener('click', e => {
    editItemsBtn.disabled = true;
    qs('.list').then(u.addClass('editing-items'));
  });
  qs('button.done-editing-items').then(u.addListener('click', (btn, e) => {
    const changes = [];
    qsa('.list-item.deleted').map(li => {
      eqs('.label')(li).then(label => changes.push(['x', label.textContent]));
    });
    qsa('.list-item.editing').map(li => {
      eqs('.label')(li).then(label => eqs('textarea')(li).then(ta => {
        changes.push(['r', label.textContent, ta.value]);
        label.textContent = ta.value;
      }));
    });
    editItemsBtn.disabled = false;
    qs('.list').then(u.remClass('editing-items'));
    qsa('.list .list-item.editing').map(u.remClass('editing'));
    qsa('.list-item.deleted').map(li => li.remove());
    u.delay(0).then(() => enqueuePromise(() => postChanges(changes)));
  }));
  qs('button.cancel-editing-items').then(u.addListener('click', (btn, e) => {
    editItemsBtn.disabled = false;
    qs('.list').then(u.remClass('editing-items'));
    qsa('.list-item.deleted').map(u.remClass('deleted'));
    qsa('.list-item.editing').map(u.remClass('editing'));
  }));
  qs('.list').then(u.addListener('click', (list, e) => {
    if (!list.classList.contains('editing-items')) { return; }
    if (e.target.matches('.label')) {
      u.closest('.list-item')(e.target).then(u.addClass('editing'))
        .then(eqs('textarea.label-editor')).then(ta => {
          ta.value = e.target.textContent;
          sizeToFit(ta.parentElement);
          u.delay(0).then(() => {
            ta.select();
          });
        });
      e.target.closest('.list-item').classList.add('editing');
    } else if (e.target.closest('button.delete-item')) {
      e.target.closest('.list-item').classList.add('deleted');
    }
  }));
  qs('.list').then(u.addListener('keydown', (list, e) => {
    if (e.target.matches('textarea.label-editor')) {
      withNewlinesAndEscapes(e, onEnterKeyEvent => {
        e.target.blur();
      }, onEscapeKeyEvent => {
        u.closest('.list-item')(e.target).then(u.remClass('editing'));
      });
    }
  }));
};

const configureAdvancedPanel = () => {
  qs('button.advanced.show').then(btn => btn.addEventListener('click', e => {
    qs('.panel.advanced').then(pnl => {
      pnl.classList.remove('hidden');
      const st = document.documentElement.scrollTop;
      pnl.scrollIntoView({block: 'nearest'});
    });
    btn.disabled = true;
  }));
  eqs('.panel.advanced button.close')().then(btn => btn.addEventListener('click', e => {
    eqs('button.advanced.show')().then(btn => btn.disabled = false);
    closest('.panel.advanced')(btn).then(pnl => pnl.classList.add('hidden'));
  }));

  const setOrderVisible = visible => eqs('.list')()
        .then(u.setClassEnabled('hidden-order', !visible));
  
  eqs('.panel.advanced input.show-order')().then(el => {
    u.lsGetOr(false)('show-order').then(show => {
      el.checked = show;
      setOrderVisible(show);
    });
    el.addEventListener('click', e => {
      u.lsPut('show-order')(e.target.checked);
      setOrderVisible(e.target.checked);
    });
  });
};

const main = () => {
  document.documentElement.style.visibility = 'visible';
  setPageTitle(listId);
  c.lsGetConfig(listId).then(config => config?.name).then(u.rejectIfNull)
    .then(name => setPageTitle(name)).catch(u.catchNullOrReject);

  l.addListeners(() => {
    s.clearFailure();
    log('Log cleared.');
  });
  log({
    coarsePointer: u.isPointerCoarse(),
    finePointer: u.isPointerFine(),
    canHover: u.canHover(),
    cannotHover: u.cannotHover()
  });

  s.startStatusTics();

  enqueuePromise(() =>
    fetchList().then(u.rejectIfNull).then(renderList).then(() => saveListId())
      .catch(u.catchNullOrReject)
      .then(_ => fetchConfig()).then(u.rejectIfNull)
      .then(c.lsPutConfig(listId))
      .then(config => config?.name).then(u.rejectIfNull)
      .then(name => setPageTitle(name))
      .catch(u.catchNullOrReject));

  addAddItemListeners();

  eqs('.list')().then(el => el.addEventListener('click', listClickEventListener));
  eqs('button.delete')().then(el => el.addEventListener('click', e =>
    deleteCheckedItems()));

  addIndexNavigationListener();
  addRenameListeners();
  addReorderHandlers();
  addEditItemsHandlers();
  configureAdvancedPanel();

  // l.showLog();
  // eh.testErrorHandling();


  window.addEventListener('keydown', e => {
    if (e.ctrlKey && e.keyCode === 67) {
      qs('.mirror').then(el => {
        console.log({
          scrollHeight: el.scrollHeight,
          scrollWidth: el.scrollWidth
        });
      });
    }
  });

  // Check for this periodically and eventually replace mirror technique.
  // if (CSS.supports('field-sizing', 'content')) {
    // use it
  // }
  // qs('body').then(u.addClass('no-field-sizing'));
  qs('body').then(u.addListener('input', (body, e) => {
    if (e.target.matches('.size-to-fit textarea')) {
      sizeToFit(e.target.parentElement);
    }
  }));
};

eh.installRootErrorHandler();

const listId = window.location.pathname.split('/').slice(-1)[0];
document.title = 'List '+listId;

window.addEventListener('load', main);
