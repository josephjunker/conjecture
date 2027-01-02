pub mod Recorder {
    pub enum Recorder[a](List[Recorder[a]], List[a], List[RoseTree[List[a]]])

    pub def create(): Recorder[a] = {
        Recorder(Nil, Nil, Nil)
    }

    pub def push(recorder: Recorder[a], value: a): Recorder[a] = {
        let Recorder(parents, values, children) = recorder;
        Recorder(parents, value :: values, children)
    }

    pub def descend(recorder: Recorder[a]): Recorder[a] = {
        let Recorder(parents, _, _) = recorder;
        Recorder(recorder :: parents, Nil, Nil)
    }

    pub def ascend(recorder: Recorder[a]): Recorder[a] = {
        let Recorder(parents, values, children) = recorder;
        match parents {
            case Nil => recorder
            case parent :: _ => {
                let Recorder(ancestors, parentValues, parentChildren) = parent;
                let childTree = RoseTree(
                    List.reverse(values),
                    List.reverse(children)
                );
                Recorder(ancestors, parentValues, childTree :: parentChildren)
            }
        }
    }

    pub def toTree(recorder: Recorder[a]): RoseTree[List[a]] = {
        let Recorder(_, values, children) = recorder;
        RoseTree(values, List.reverse(children))
    }
}
