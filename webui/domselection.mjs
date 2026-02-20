export const eqsels3 = (root, tree, f) => {
  if (!Array.isArray(tree)) {
    throw new Error('Tree must be an array');
  }

  const resolvedTree = tree.map(node => resolveNode(root, node));

  if (f) {
    f(resolvedTree);
  }

  return resolvedTree;
};

export const dqsels3 = (tree, f) => eqsels3(document, tree, f);

const resolveNode = (root, node) => {
  // Leaf
  if (typeof node === 'string') {
    const el = root.querySelector(node);
    if (!el) {
      window.currentRoot = root;
      throw new Error(`currentRoot.querySelector('${node}') === null`);
    }
    return el;
  }

  // Parent node
  if (Array.isArray(node)) {
    if (node.length === 0) {
      throw new Error('Invalid node: empty array');
    }

    const [parentSpec, ...children] = node;

    let parent;
    
    if (typeof parentSpec === 'string') {
      parent = root.querySelector(parentSpec);
      if (!parent) {
        window.currentRoot = root;
        throw new Error(`currentRoot.querySelector('${node}') === null`);
      }
    } else if (parentSpec instanceof Element) {
      parent = parentSpec;
    } else {
      throw new Error('Tree node must be a selector or DOM element');
    }

    const resolvedChildren = children.map(child => resolveNode(parent, child));

    return [parent, ...resolvedChildren];
  }

  throw new Error('Invalid tree entry');
};
