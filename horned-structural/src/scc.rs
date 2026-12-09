//! Strongly connected components, by Tarjan's algorithm without recursion.

/// The component of every vertex of the graph `succ`, and the number of
/// components. Vertices share a component when each can reach the other.
pub(crate) fn components(succ: &[Vec<u32>]) -> (Vec<u32>, usize) {
    const NONE: u32 = u32::MAX;
    let n = succ.len();
    let (mut order, mut low, mut component) = (vec![NONE; n], vec![0; n], vec![NONE; n]);
    let (mut visited, mut count) = (0, 0);
    // Visited vertices which have no component yet.
    let mut open = Vec::new();
    // The depth-first path: each vertex with the next successor to look at.
    let mut path: Vec<(usize, usize)> = Vec::new();

    for root in 0..n {
        if order[root] != NONE {
            continue;
        }
        path.push((root, 0));
        while let Some((v, next)) = path.pop() {
            if next == 0 {
                (order[v], low[v]) = (visited, visited);
                visited += 1;
                open.push(v);
            }
            if let Some(&w) = succ[v].get(next) {
                let w = w as usize;
                path.push((v, next + 1));
                if order[w] == NONE {
                    path.push((w, 0));
                } else if component[w] == NONE {
                    low[v] = low[v].min(order[w]);
                }
                continue;
            }
            if let Some(&(parent, _)) = path.last() {
                low[parent] = low[parent].min(low[v]);
            }
            if low[v] == order[v] {
                while let Some(w) = open.pop() {
                    component[w] = count;
                    if w == v {
                        break;
                    }
                }
                count += 1;
            }
        }
    }
    (component, count as usize)
}

#[cfg(test)]
mod test {
    use super::*;

    #[test]
    fn cycles_share_a_component() {
        // 0 <-> 1 -> 2 -> 3 -> 2, and 4 alone with a loop.
        let (c, count) = components(&[vec![1], vec![0, 2], vec![3], vec![2], vec![4]]);
        assert_eq!(count, 3);
        assert_eq!(c[0], c[1]);
        assert_eq!(c[2], c[3]);
        assert_ne!(c[0], c[2]);
        assert_ne!(c[4], c[0]);
    }

    #[test]
    fn deep_chains_do_not_overflow_the_stack() {
        let n = 100_000;
        let chain: Vec<_> = (0..n).map(|v| vec![(v + 1) % n]).collect();
        assert_eq!(components(&chain).1, 1);
    }
}
