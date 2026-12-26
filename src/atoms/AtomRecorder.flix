pub mod AtomRecorder {
    pub enum AtomRecorder(List[AtomRecorder], List[DrawAtom], List[RoseTree[List[DrawAtom]]])

    pub def create(): AtomRecorder = {
        AtomRecorder(Nil, Nil, Nil)
    }

    pub def push(recorder: AtomRecorder, value: DrawAtom): AtomRecorder = {
        let AtomRecorder(parents, values, children) = recorder;
        AtomRecorder(parents, value :: values, children)
    }

    pub def descend(recorder: AtomRecorder): AtomRecorder = {
        let AtomRecorder(parents, _, _) = recorder;
        AtomRecorder(recorder :: parents, Nil, Nil)
    }

    pub def ascend(recorder: AtomRecorder): AtomRecorder = {
        let AtomRecorder(parents, values, children) = recorder;
        match parents {
            case Nil => recorder
            case parent :: _ => {
                let AtomRecorder(ancestors, parentValues, parentChildren) = parent;
                let childTree = RoseTree(
                    List.reverse(values),
                    List.reverse(children)
                );
                AtomRecorder(ancestors, parentValues, childTree :: parentChildren)
            }
        }
    }

    pub def toTree(recorder: AtomRecorder): RoseTree[List[DrawAtom]] = {
        let AtomRecorder(_, values, children) = recorder;
        RoseTree(values, children)
    }
}
