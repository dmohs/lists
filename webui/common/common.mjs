import * as u from './utils.mjs';

export const lsGetListIds = () => u.lsGetOr([])('list-ids');
export const lsPutListIds = () => u.lsPut('list-ids');

export const lsGetConfig = listId => u.lsGetOr({})('list.'+listId+'.config');
export const lsPutConfig = listId => {
  if (!listId) {
    return Promise.reject(new Error('Missing listId'));
  }
  return u.lsPut('list.'+listId+'.config');
};
