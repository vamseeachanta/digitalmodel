# ABOUTME: Tug analysis toolkit — bollard pull, stability/girting, fendering, towline, emissions
# ABOUTME: Engineering capability behind the tug performance & safety service (epic #1193)
"""Tug performance & safety analysis.

Submodules:
    constants          — propulsion BP factors, pull fractions, fuel factors
    bollard_pull       — bollard pull (ahead/astern) and escort steering/braking force
    rom31_bollard_pull — assumed ROM 3.1-99 5.4.4 bollard pull from brake power, spread against the toolkit factors
    rom31_speed_thrust — ROM 3.1-99 Figure 5.05 ahead thrust against tug speed by propulsion system (digitised)
    stability_girting  — towline heeling-arm vs GZ; girting equilibrium & self-righting
    fendering          — fender-height optimization and berthing-energy check
    towline            — towline load, required MBL by cited class rule, snap-back recoil energy
    jackup_wet_tow     — one or two tugs, loss of a towline and forecast window
    emissions          — hybrid power sizing and fuel/CO2/NOx with IMO Tier III check
"""
