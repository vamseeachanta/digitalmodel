# ABOUTME: Tests for the APDL input-deck parser and macro call chain on synthetic decks
"""Synthetic APDL decks; no ANSYS needed."""

from digitalmodel.ansys.apdl_deck import call_chain, parse_deck

DECK = """\
! synthetic batch
RESUME,'model','db',,0,0
/INPUT,prep_mass,ANS      ! add masses
/PREP7
ET,1,BEAM188 $ ET,3,SHELL181
nGroups = 4
*DO,i,1,nGroups,1
  *IF,i,LT,3,THEN
    F,i,FY,-10.0
  *ENDIF
*ENDDO
*TREAD,table1,loads,csv
/SOLU
ACEL,0,-9810,0
SOLVE
/POST1
/OUTPUT,reactions,out
PRRSOL
/OUTPUT
"""


def test_parse_deck_collects_structure():
    d = parse_deck(DECK)
    assert d.reads == [("RESUME", "model.db"), ("*TREAD", "loads.csv")]
    assert d.inputs == [("prep_mass", "ANS", "")]
    assert d.element_types == {"1": "BEAM188", "3": "SHELL181"}
    assert d.parameters["NGROUPS"] == "4"
    assert d.acel == [(0.0, -9810.0, 0.0)]
    assert d.solves == 1
    assert d.processors == ["/PREP7", "/SOLU", "/POST1"]
    assert d.max_block_depth == 2
    assert d.loads["F"] == 1
    assert ("/OUTPUT", "reactions.out") in d.writes


def test_comment_inside_quotes_is_kept():
    d = parse_deck("/TITLE,'load ! case'\n")
    assert d.commands[0].args == ["'load ! case'"]


def test_call_chain_follows_inputs_and_flags_missing(tmp_path):
    (tmp_path / "BATCH.ANS").write_text("/INPUT,prep_mass,ANS\n/INPUT,absent,ANS\n/INPUT,solu,ans\n", encoding="utf-8")
    (tmp_path / "PREP_MASS.ANS").write_text("*TREAD,t,mass,csv\n", encoding="utf-8")
    (tmp_path / "solu.ans").write_text("ACEL,0,-9.81,0\nSOLVE\n", encoding="utf-8")
    steps = call_chain(tmp_path / "BATCH.ANS")
    names = [(s.path, s.depth, s.missing) for s in steps]
    assert names == [("BATCH.ANS", 0, False), ("PREP_MASS.ANS", 1, False),
                     ("absent.ANS", 1, True), ("solu.ans", 1, False)]
    assert steps[1].deck.reads == [("*TREAD", "mass.csv")]
    assert steps[3].deck.solves == 1
