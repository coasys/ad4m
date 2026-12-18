"""Path parsing for check-prolog-stub.py.

A nested use group must reach expand whole. Flat paths and aliases stay as they were.

Usage: python3 -I scripts/web-executor/test_check_prolog_stub.py
"""

import sys

sys.dont_write_bytecode = True

import importlib.util
import os
import unittest

HERE = os.path.dirname(os.path.abspath(__file__))
_spec = importlib.util.spec_from_file_location(
    "check_prolog_stub", os.path.join(HERE, "check-prolog-stub.py")
)
mod = importlib.util.module_from_spec(_spec)
_spec.loader.exec_module(mod)


def expanded(code):
    out = []
    for root, tree in mod.path_trees(code):
        out += [(root, p) for p in mod.expand(tree)]
    return out


class PathTrees(unittest.TestCase):
    def test_nested_group_is_not_cut_at_the_inner_brace(self):
        code = "use crate::prolog_service::{engine_pool::{self}, PrologService};"
        self.assertEqual(
            expanded(code),
            [
                ("prolog_service", "engine_pool::self"),
                ("prolog_service", "PrologService"),
            ],
        )

    def test_flat_path_stops_before_an_alias(self):
        code = "use crate::prolog_service::PrologService as S;"
        self.assertEqual(expanded(code), [("prolog_service", "PrologService")])

    def test_flat_group_and_alias_inside_the_group(self):
        code = "use crate::prolog_service::{get_prolog_service, PrologMode, PROLOG_MODE};"
        self.assertEqual(
            expanded(code),
            [
                ("prolog_service", "get_prolog_service"),
                ("prolog_service", "PrologMode"),
                ("prolog_service", "PROLOG_MODE"),
            ],
        )
        code = "use crate::prolog_service::{Foo as Bar, Baz};"
        self.assertEqual(
            expanded(code),
            [("prolog_service", "Foo"), ("prolog_service", "Baz")],
        )

    def test_prefix_plus_group_and_scryer_path(self):
        self.assertEqual(
            expanded("use crate::prolog_service::engine_pool::{self};"),
            [("prolog_service", "engine_pool::self")],
        )
        self.assertEqual(
            expanded("use scryer_prolog::Term::String;"),
            [("scryer_prolog", "Term::String")],
        )

    def test_multiline_group_matches_ring2(self):
        code = """use crate::prolog_service::{
            engine_pool::FILTERING_THRESHOLD, DEFAULT_POOL_SIZE, DEFAULT_POOL_SIZE_WITH_FILTERING,
        };"""
        self.assertEqual(
            expanded(code),
            [
                ("prolog_service", "engine_pool::FILTERING_THRESHOLD"),
                ("prolog_service", "DEFAULT_POOL_SIZE"),
                ("prolog_service", "DEFAULT_POOL_SIZE_WITH_FILTERING"),
            ],
        )


if __name__ == "__main__":
    unittest.main()
