"""The v0.2.0 tree contract: type names, the basic event, the legacy "not" leaf."""
import warnings

import pandas as pd
import pytest

import tidyfault as tf
from tidyfault import tree as tree_mod

ALL = ["top", "and", "or", "not", "xor", "vote", "basic", "true", "false"]


def _tree(types, categorical=False):
    nodes = pd.DataFrame({"id": [1, 2, 3, 4], "event": ["T", "G", "A", "B"], "type": types})
    if categorical:
        nodes["type"] = pd.Categorical(nodes["type"], categories=ALL)
    return nodes, pd.DataFrame({"from": [1, 2, 2], "to": [2, 3, 4]})


@pytest.fixture(autouse=True)
def _fresh_warning():
    tree_mod._reset_legacy_warning()


def test_every_type_name_is_known():
    assert tree_mod.tree_types() == ALL
    for t in ["true", "false", "xor", "vote"]:
        nodes, edges = _tree(["top", "or", "basic", t])
        if t in ("true", "false"):
            assert tree_mod.as_tree(nodes, edges)["type"].tolist()[3] == t
        else:
            nodes.loc[3, "type"] = t
            assert tree_mod.as_nodes(nodes)["type"].tolist()[3] == t


def test_unknown_type_is_refused():
    nodes, edges = _tree(["top", "or", "basic", "nope"])
    with pytest.raises(ValueError, match="unknown node type"):
        tree_mod.as_tree(nodes, edges)


def test_type_is_lower_cased_and_text_stays_text():
    nodes, edges = _tree(["TOP", "Or", "BASIC", "basic"])
    out = tree_mod.as_tree(nodes, edges)
    assert out["type"].tolist() == ["top", "or", "basic", "basic"]
    assert not isinstance(out["type"].dtype, pd.CategoricalDtype)


def test_categorical_stays_categorical():
    nodes, edges = _tree(["top", "or", "basic", "basic"], categorical=True)
    out = tree_mod.as_tree(nodes, edges)
    assert isinstance(out["type"].dtype, pd.CategoricalDtype)
    assert out["type"].astype(str).tolist() == ["top", "or", "basic", "basic"]


def test_childless_not_is_read_as_basic_with_one_warning():
    nodes, edges = _tree(["top", "or", "not", "not"])
    with pytest.warns(UserWarning, match='type "not" with no children'):
        out = tree_mod.as_tree(nodes, edges)
    assert out["type"].tolist() == ["top", "or", "basic", "basic"]
    with warnings.catch_warnings():
        warnings.simplefilter("error")
        tree_mod.as_tree(nodes, edges)          # second time in the process: silent
    tree_mod._reset_legacy_warning()
    with pytest.warns(UserWarning):
        tree_mod.as_tree(nodes, edges)


def test_legacy_categorical_levels_follow_r():
    nodes, edges = _tree(["top", "or", "not", "not"], categorical=True)
    with pytest.warns(UserWarning):
        out = tree_mod.as_tree(nodes, edges)
    assert out["type"].astype(str).tolist() == ["top", "or", "basic", "basic"]
    assert "not" not in out["type"].cat.categories


def test_basic_event_with_children_is_refused():
    nodes, edges = _tree(["top", "or", "basic", "basic"])
    edges = pd.concat([edges, pd.DataFrame({"from": [3], "to": [4]})], ignore_index=True)
    with pytest.raises(ValueError, match="basic event `A` has 1 child"):
        tree_mod.as_tree(nodes, edges)


def test_reserved_event_names_are_refused():
    nodes, edges = _tree(["top", "or", "basic", "basic"])
    nodes.loc[2, "event"] = "xor"
    with pytest.raises(ValueError, match="reserved for a gate function"):
        tree_mod.as_tree(nodes, edges)


@pytest.mark.parametrize("t", ["not", "xor", "vote"])
def test_curate_refuses_new_gates_for_now(t):
    nodes = pd.DataFrame({"id": [1, 2, 3, 4], "event": ["T", "G", "H", "A"],
                          "type": ["top", "or", t, "basic"]})
    edges = pd.DataFrame({"from": [1, 2, 3], "to": [2, 3, 4]})
    with pytest.raises(ValueError, match=f'"{t}" is not supported yet'):
        tf.curate(nodes, edges)


@pytest.mark.parametrize("t", ["true", "false"])
def test_curate_refuses_house_events_for_now(t):
    nodes, edges = _tree(["top", "or", "basic", t])
    with pytest.raises(ValueError, match=f'"{t}" is not supported yet'):
        tf.curate(nodes, edges)


def test_bundled_data_uses_basic():
    for name in ("fakenodes", "db_nodes", "ai_nodes", "breach_nodes", "security_nodes", "it_security_nodes"):
        d = tf.data.load_data(name)
        assert d["type"].cat.categories.tolist() == ["top", "and", "or", "basic"]
        assert "basic" in set(d["type"].astype(str)) and "not" not in set(d["type"].astype(str))


def test_simulate_basic_events_are_basic():
    sim = tf.simulate(seed=3)
    assert set(sim["nodes"]["type"].astype(str)) == {"top", "and", "or", "basic"} or \
        set(sim["nodes"]["type"].astype(str)) <= {"top", "and", "or", "basic"}
    assert "not" not in set(sim["nodes"]["type"].astype(str))
    assert tf.curate(sim["nodes"], sim["edges"]).shape[0] >= 2
