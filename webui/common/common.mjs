import * as u from './utils.mjs';

export const lsGetListIds = () => u.lsGetOr([])('list-ids');
export const lsPutListIds = () => u.lsPut('list-ids');
