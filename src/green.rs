mod node;
mod token;
mod element;
mod builder;
mod node_cache;

use self::element::GreenElement;

pub(crate) use self::{element::GreenElementRef, node::GreenChild};

pub use self::{
    builder::{Checkpoint, GreenNodeBuilder},
    node::{Children, GreenNode, GreenNodeData},
    node_cache::NodeCache,
    token::{GreenToken, GreenTokenData},
};

/// SyntaxKind is a type tag for each token or node.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct SyntaxKind(pub u16);

#[cfg(test)]
mod tests {
    use super::*;
    use crate::{cursor::SyntaxNode, TextRange};

    #[test]
    fn assert_send_sync() {
        fn f<T: Send + Sync>() {}
        f::<GreenNode>();
        f::<GreenToken>();
        f::<GreenElement>();
    }

    #[test]
    fn test_size_of() {
        use std::mem::size_of;

        eprintln!("GreenNode          {}", size_of::<GreenNode>());
        eprintln!("GreenToken         {}", size_of::<GreenToken>());
        eprintln!("GreenElement       {}", size_of::<GreenElement>());
    }

    fn deep_chain(depth: usize) -> GreenNode {
        let mut node = GreenNode::new(SyntaxKind(1), [GreenToken::new(SyntaxKind(2), "x").into()]);
        for _ in 0..depth {
            node = GreenNode::new(SyntaxKind(1), [node.into()]);
        }
        node
    }

    #[test]
    fn drop_deep_tree_on_small_stack() {
        // Dropping used to recurse once per level and overflow the stack.
        std::thread::Builder::new()
            .stack_size(256 * 1024)
            .spawn(|| drop(deep_chain(100_000)))
            .unwrap()
            .join()
            .unwrap();
    }

    #[test]
    fn drop_keeps_shared_subtrees_alive() {
        let shared = deep_chain(1_000);
        let a = GreenNode::new(SyntaxKind(3), [shared.clone().into()]);
        let b = GreenNode::new(SyntaxKind(3), [shared.into()]);
        drop(a);

        let mut depth = 0;
        let mut node = b.children().next().unwrap().into_node().unwrap().to_owned();
        while let Some(child) = node.children().next().and_then(|it| it.into_node()) {
            node = child.to_owned();
            depth += 1;
        }
        assert_eq!(depth, 1_000);
        assert_eq!(node.children().next().unwrap().into_token().unwrap().text(), "x");
    }

    #[test]
    fn covering_element_skips_zero_width() {
        let mut builder = GreenNodeBuilder::new();
        let root = SyntaxKind(0);
        builder.start_node(root);
        let node = SyntaxKind(1);
        builder.start_node(node);
        let ident = SyntaxKind(2);
        builder.token(ident, "x");
        let empty = SyntaxKind(3);
        builder.start_node(empty);
        builder.finish_node();
        builder.finish_node();
        let marker = SyntaxKind(4);
        builder.token(marker, "");
        let ws = SyntaxKind(5);
        builder.token_with_trivia(ident, "", [(ws, " ")], [(ws, "  ")]);
        builder.token(ident, "z");
        builder.finish_node();
        let tree = SyntaxNode::new_root(builder.finish());

        assert_eq!(tree.covering_element(TextRange::empty(1.into())).kind(), empty);
        let token = tree.covering_element(TextRange::empty(2.into())).into_token().unwrap();
        assert_eq!((token.kind(), token.text()), (ws, " "));
    }
}
