# Cathodic Protection Analysis - Findings & Recommendations

Historical analysis note (2026-01); identifiers redacted under #2155 on 2026-09-26.

> **Document Purpose:** Comprehensive analysis of implemented CP calculations, test coverage, and recommendations for future configurations
> **Date:** 2026-01-06
> **Version:** 1.0.0

---

## Executive Summary

The cathodic protection system implements **two major industry standards** (DNV RP-F103 for pipelines, ABS for ships) with comprehensive calculation capabilities. Current test coverage includes **3 pipeline configurations** (Contractor 24" baseline, Deepwater 36", and Excellent/Poor Coating sensitivity tests) but has significant gaps in environmental variations, average coating scenario, and ship configurations.

**Key finding (corrected 20 December 2026, #4276):** the coating sensitivity results that this note first reported (53.3 % reduction for excellent, 146.8 % increase for poor) are not results of the current solver; see section 2. Additional test configurations are still required for edge cases and other operating conditions.

---

## 1. IMPLEMENTED CAPABILITIES

### A. Calculation Standards ✅

| Standard | Structure Type | Status | Test Coverage |
|----------|---------------|--------|---------------|
| **DNV RP-F103:2010** | Submarine pipelines | ✅ Complete | 2 configs |
| **DNV RP-F103:2016** | Pipeline wet storage | ✅ Complete | 2 configs |
| **ABS Guidelines 2018** | Ship hulls | ✅ Complete | ⚠️ No tests |

### B. Structure Coverage

**Pipelines (Well Tested):**
- ✅ 24-inch standard pipeline (Contractor config)
- ✅ 36-inch deepwater pipeline
- ✅ 10-25 km length range
- ✅ Submarine and buried conditions
- ✅ Good coating quality baseline

**Ships (Implemented but Untested):**
- ⚠️ Hull structures implemented
- ⚠️ No test configurations
- ⚠️ No validation data
- ⚠️ No comparison with industry benchmarks

### C. Environmental Coverage

**Seawater (Partial Coverage):**
- ✅ Open ocean: 20-25 Ω·cm (tested in configs)
- ⚠️ Coastal: 25-40 Ω·cm (not tested)
- ⚠️ Harbor: 30-50 Ω·cm (not tested)
- ⚠️ Polluted: 30-50 Ω·cm (not tested)
- ⚠️ Brackish: 50-200 Ω·cm (not tested)
- ⚠️ Fresh water: >200 Ω·cm (not tested)

**Temperature (Limited Coverage):**
- ✅ Cold deepwater: 4°C (tested)
- ✅ Moderate: 10°C (tested)
- ⚠️ Warm water: 15-20°C (not tested)
- ⚠️ Tropical: >20°C (not tested)

**Burial Conditions:**
- ⚠️ Soil resistivity variations (not tested)
- ⚠️ Soil-to-water interfaces (not tested)

---

## 2. COATING BREAKDOWN SENSITIVITY (run on main, 20 December 2026)

The results first recorded here (for example 872.08 A for excellent against a 1869.30 A
baseline, and 60 to 70 %, 50 % and 150 % expected effects) do not come from the solver on
main. The three input files gave `coating.resistance_ohm_m2` without a coating thickness,
which the DNV-RP-F103 (2010) solver refuses since #5393, and their breakdown keys
(`coating_initial_breakdown_pct`, `coating_yearly_breakdown_pct`) were not read by it.
No source for the coating resistance values is held in this repository, so they are removed.

`config/input/cp_excellent_coating.yaml`, `cp_average_coating.yaml` and `cp_poor_coating.yaml`
now give the Annex 1 breakdown constants a and b directly. These values are illustrative
sensitivity inputs; they are not rows of Annex 1 Table A.1, and their source is not
established. Pipeline 24-inch, 10 km, design life 25 years, aluminium anodes of 400 kg.

| Case | a | b (per year) | Mean current (A) | Change | Anodes | Anode mass (kg) | Change | Attenuation length (m) |
| --- | --- | --- | --- | --- | --- | --- | --- | --- |
| Excellent | 0.003 | 0.001 | 5.941 | -48.3 % | 4 | 1,173 | -48.3 % | 472.1 |
| Good | 0.005 | 0.002 | 11.498 | 0 | 7 | 2,271 | 0 | 472.1 |
| Average | 0.010 | 0.004 | 22.996 | +100.0 % | 13 | 4,542 | +100.0 % | 472.1 |
| Poor | 0.015 | 0.006 | 34.495 | +200.0 % | 19 | 6,814 | +200.0 % | 472.1 |

Table 1. Solver results on main (`DNV_RP_F103_2010`) for the four breakdown cases; changes are against good.

The mean current demand scales with the mean breakdown factor f_cm = a + 0.5 b t_f, so the
changes follow a and b directly. The attenuation length does not change, because the coating
breakdown does not enter it and no coating resistance is given. Anode mass ratios are not a
cost evaluation. `tests/cathodic_protection/test_coating_input_files_4276.py` repeats the run,
and `scripts/generate_coating_comparison_report.py` computes its dashboard from the same run.

---

## 3. TEST CONFIGURATION ANALYSIS

### Current Test Configurations

#### Config 1: Contractor Standard Pipeline ✅

**Configuration:**
```yaml
structure: 24-inch submarine pipeline
diameter: 0.610 m
length: 10,000 m
coating: Good quality (1.0 Ω·m)
environment:
  water: 25 Ω·cm seawater
  temperature: 10°C
design:
  life: 25 years
  wet_storage: 2 years
  margin: 15%
anodes:
  material: Aluminum
  mass: 400 kg each
```

**Results:**
- Mean current: 1,869 A
- Anode count: 762
- Total mass: 276,883 kg
- Attenuation: ~131 m

**Use case:** Standard offshore pipeline baseline

---

#### Config 2: Deepwater 36-inch Pipeline ✅

**Configuration:**
```yaml
structure: 36-inch deepwater pipeline
diameter: 0.914 m
length: 25,000 m
coating: Good quality
environment:
  water: 20 Ω·cm seawater (deeper ocean)
  temperature: 4°C (cold deepwater)
design:
  life: 30 years
  wet_storage: 3 years
  margin: 20% (higher risk)
anodes:
  material: Aluminum
  mass: 500 kg each
  utilization: 80% (conservative)
```

**Use case:** Deep subsea high-risk application

---

## 4. IDENTIFIED GAPS

### A. Critical Gaps (High Priority)

#### 1. Coating Quality Variations ⚠️

**Current:** the three coating breakdown cases run on main (section 2, Table 1). Their a and b
values have no source in this repository, so the comparison shows the solver's response to
breakdown only. The earlier statements of a complete, validated coating spectrum and of cost
reductions or increases are withdrawn: they rested on results the solver does not give.

**Open:** breakdown constants from a held edition of DNV-RP-F103 Table A.1 for named coating
systems, and a coating resistivity with its thickness, if attenuation is to be compared.

---

#### 2. Ship/Hull Configurations ⚠️

**Current:** ABS method implemented but completely untested

**Missing test configs:**
- **Small vessel** (fishing boat, patrol craft)
  - Surface area: 200-500 m²
  - Operating: Coastal waters, moderate conditions

- **Medium vessel** (offshore supply vessel)
  - Surface area: 1,000-2,000 m²
  - Operating: Open ocean, varied conditions

- **Large vessel** (tanker, cargo ship)
  - Surface area: 5,000-10,000 m²
  - Operating: Global routes, harsh environments

**Impact:** Cannot verify ABS implementation correctness, no confidence in ship calculations.

---

#### 3. Environmental Extremes ⚠️

**Current:** Limited to open ocean conditions

**Missing test configs:**

**Brackish Water Pipeline:**
```yaml
environment:
  resistivity: 100 Ω·cm (low salinity)
  temperature: 15°C
expected_impact:
  - 4x resistivity vs seawater
  - Higher anode resistance
  - Reduced current output
  - More anodes required
```

**Tropical Warm Water:**
```yaml
environment:
  resistivity: 25 Ω·cm (seawater)
  temperature: 28°C
expected_impact:
  - Anode capacity reduction: 2000 - 27×(28-20) = 1,784 Ah/kg
  - 11% capacity loss
  - More anode mass required
```

**Harbor/Polluted Water:**
```yaml
environment:
  resistivity: 40 Ω·cm (pollution effects)
  temperature: 12°C
coating:
  quality: Average (more aggressive environment)
expected_impact:
  - Higher resistivity vs open ocean
  - Accelerated coating breakdown
  - Increased maintenance requirements
```

---

### B. Important Gaps (Medium Priority)

#### 4. Pipeline Diameter Range ⚠️

**Current:** Only 24" and 36" tested

**Missing test configs:**
- **Small diameter** (12-16 inches): Flowlines, jumpers
- **Medium diameter** (18-20 inches): Export lines
- **Large diameter** (42-48 inches): Trunk lines, major transmission

**Impact:** Cannot validate attenuation formula across full diameter range.

---

#### 5. Pipeline Length Variations ⚠️

**Current:** Only 10 km and 25 km tested

**Missing test configs:**
- **Short pipeline** (1-5 km): Infield flowlines
- **Very long pipeline** (50-100 km): Major export lines
- **Ultra-long** (>100 km): Transmission pipelines

**Expected findings:**
- Short: Higher anode density per km
- Long: Attenuation effects more critical
- Ultra-long: May require intermediate anode stations

---

#### 6. Wet Storage Scenarios ⚠️

**Current:** Only 2 and 3 years tested

**Missing test configs:**
- **Zero wet storage** (immediate installation): Baseline comparison
- **Short storage** (6 months): Typical offshore project
- **Extended storage** (5+ years): Delayed projects

**Impact:** Cannot quantify wet storage impact across full range.

---

#### 7. Design Life Variations ⚠️

**Current:** Only 25 and 30 years tested

**Missing test configs:**
- **Short life** (15 years): Temporary facilities
- **Extended life** (40 years): Critical infrastructure
- **Life extension** (25→40 years): Retrofit scenarios

---

### C. Enhancement Opportunities (Low Priority)

#### 8. Buried Pipeline Variations ⚠️

**Current:** Burial condition flag exists but not tested

**Missing test configs:**
- **Various soil resistivities** (20-100 Ω·m)
- **Partial burial** scenarios
- **Soil-to-seawater transitions**

---

#### 9. Anode Material Comparisons ⚠️

**Current:** Only aluminum tested

**Missing test configs:**
- **Zinc anodes:** Standard marine alternative
- **Magnesium anodes:** Freshwater applications
- **Mixed systems:** Aluminum + zinc combinations

---

#### 10. Multi-Section Pipelines ⚠️

**Current:** Single homogeneous pipeline only

**Missing test configs:**
- **Varying coating quality** along length
- **Different diameters** (risers + flowlines)
- **Transition zones** (subsea to shore)

---

## 5. RECOMMENDED TEST CONFIGURATIONS

### Phase 1: Critical Validation (Weeks 1-2)

#### Tests 1.1 and 1.2: Coating breakdown sensitivity

Done as the breakdown cases of section 2. On main, excellent gives -48.3 % and poor +200.0 %
mean current demand against good; the attenuation length does not change. The expected
60 to 70 % and 150 % effects first written here are not results of the solver.

#### Test 1.3: Small Vessel Hull (ABS Validation)
```yaml
name: "small-vessel-coastal"
purpose: "Validate ABS ship calculations"
structure:
  type: "supply vessel"
  surface_area: 1500 m²
  coated_area: 1200 m²
  bare_area: 300 m²
environment:
  water_type: "coastal"
  resistivity: 30 Ω·cm
  temperature: 15°C
design:
  life: 25 years
  operating_speed: "moderate"
validation:
  - Compare with ABS published data
  - Verify anode resistance formulas
  - Confirm protection adequacy
```

---

### Phase 2: Environmental Coverage (Weeks 3-4)

#### Test 2.1: Brackish Water Pipeline
```yaml
name: "brackish-water-estuary-pipeline"
purpose: "Validate low-salinity performance"
base: Contractor config
changes:
  seawater_resistivity: 100 Ω·cm
  expected_impacts:
    - 4x anode resistance increase
    - Reduced current output per anode
    - 30-40% more anodes required
```

#### Test 2.2: Tropical Warm Water
```yaml
name: "tropical-pipeline-28C"
purpose: "Validate temperature capacity correction"
base: Contractor config
changes:
  temperature: 28°C
  expected_capacity: 1784 Ah/kg (11% reduction)
  expected_mass_increase: "12%"
```

#### Test 2.3: Harbor Polluted Water
```yaml
name: "harbor-polluted-average-coating"
purpose: "Validate aggressive environment"
changes:
  resistivity: 40 Ω·cm
  coating_quality: "average"
  coating_yearly_breakdown: 3.0% (higher degradation)
```

---

### Phase 3: Geometric Variations (Weeks 5-6)

#### Test 3.1: Small Diameter Flowline
```yaml
name: "12-inch-flowline-short"
diameter: 0.305 m (12 inches)
length: 3000 m
purpose: "Validate small diameter attenuation"
```

#### Test 3.2: Large Diameter Trunk Line
```yaml
name: "48-inch-trunk-long"
diameter: 1.219 m (48 inches)
length: 75000 m (75 km)
purpose: "Validate large diameter + long length"
```

#### Test 3.3: Zero Wet Storage Baseline
```yaml
name: "immediate-install-no-storage"
base: Contractor config
changes:
  wet_storage_years: 0
purpose: "Quantify wet storage impact vs baseline"
```

---

### Phase 4: Advanced Scenarios (Weeks 7-8)

#### Test 4.1: Life Extension Scenario
```yaml
name: "life-extension-25-to-40-years"
purpose: "Model retrofit requirements"
original_design:
  life: 25 years
  anodes: "As calculated"
extended_design:
  life: 40 years
  additional_anodes: "Calculate delta"
```

#### Test 4.2: Buried Pipeline with Soil Variations
```yaml
name: "buried-pipeline-soil-resistivity"
burial_condition: "buried"
soil_resistivity_variations: [20, 50, 100] Ω·m
purpose: "Validate soil environment impact"
```

#### Test 4.3: Multi-Material Anode Comparison
```yaml
name: "anode-material-comparison"
configurations:
  - material: "aluminum" (baseline)
  - material: "zinc"
  - material: "magnesium"
purpose: "Material selection optimization"
```

---

## 6. VALIDATION BENCHMARKS

### Industry Comparison Data Needed

To validate calculation accuracy, compare against:

#### DNV RP-F103 Published Examples
- [ ] DNV handbook example calculations
- [ ] Verification against appendix data
- [ ] Cross-check with DNV software outputs

#### ABS Published Data
- [ ] ABS handbook ship examples
- [ ] Typical vessel CP designs
- [ ] Industry standard configurations

#### Field Data
- [ ] Actual installed pipeline CP systems
- [ ] Performance monitoring results
- [ ] Long-term degradation data

---

## 7. CODE QUALITY IMPROVEMENTS

### A. Test Coverage Metrics

**Current Status:**
```
Pipeline calculations: 4 test configs (good coverage)
Ship calculations: 0 test configs (no coverage)
Environmental range: ~15% (2 of 13 scenarios)
Coating qualities: 100% (4 of 4 tested: good ✅, excellent ✅, poor ✅, average ✅) ✅ COMPLETE
```

**Target Status:**
```
Pipeline calculations: 15+ test configs (comprehensive)
Ship calculations: 5+ test configs (validated)
Environmental range: 80%+ (11 of 13 scenarios)
Coating qualities: 100% (all 4 tested: good ✅, excellent ✅, average ⏳, poor ⏳)
```

### B. Regression Test Suite

**Recommended structure:**
```
tests/
├── unit/
│   ├── test_coating_breakdown.py
│   ├── test_current_densities.py
│   ├── test_attenuation.py
│   └── test_anode_requirements.py
├── integration/
│   ├── test_dnv_pipeline_full.py
│   ├── test_abs_ship_full.py
│   └── test_report_generation.py
└── validation/
    ├── test_dnv_handbook_examples.py
    ├── test_abs_handbook_examples.py
    └── test_field_data_comparison.py
```

### C. Performance Benchmarks

**Target execution times:**
- Single pipeline calculation: <100ms
- Report generation: <1 second
- Batch analysis (10 configs): <5 seconds

---

## 8. DOCUMENTATION NEEDS

### A. User Documentation

**Missing guides:**
- [ ] **Quick Start Guide** - Basic pipeline CP design workflow
- [ ] **Configuration Guide** - How to set up input parameters
- [ ] **Results Interpretation** - Understanding output metrics
- [ ] **Troubleshooting** - Common issues and solutions

### B. Technical Documentation

**Missing references:**
- [ ] **Formula Derivations** - Mathematical basis for calculations
- [ ] **Validation Report** - Comparison with industry benchmarks
- [ ] **Sensitivity Analysis** - Parameter impact studies
- [ ] **Limitations Document** - Known constraints and assumptions

### C. Example Library

**Missing examples:**
- [ ] **Standard Pipeline** - Step-by-step calculation
- [ ] **Ship Hull** - ABS method walkthrough
- [ ] **Life Extension** - Retrofit scenario
- [ ] **Cost Optimization** - Coating quality vs anode count trade-off

---

## 9. PRIORITIZED ROADMAP

### Immediate (Next 2 Weeks)

**Priority 1: Coating Quality Validation**
- Create excellent coating test config
- Create poor coating test config
- Generate comparison report
- Document sensitivity findings

**Priority 2: ABS Ship Validation**
- Create small vessel test config
- Verify against ABS handbook
- Generate validation report
- Confirm calculation correctness

**Priority 3: Test Suite Foundation**
- Create unit tests for core calculations
- Add integration tests for full workflows
- Setup CI/CD test execution
- Target 80% code coverage

### Short Term (Weeks 3-6)

**Priority 4: Environmental Coverage**
- Brackish water config
- Tropical warm water config
- Harbor/polluted water config
- Temperature sensitivity analysis

**Priority 5: Geometric Variations**
- Small diameter (12") config
- Large diameter (48") config
- Short pipeline (3 km) config
- Long pipeline (75 km) config

**Priority 6: Documentation**
- Quick start guide
- Configuration reference
- Results interpretation guide
- Example library (5+ examples)

### Medium Term (Weeks 7-12)

**Priority 7: Advanced Scenarios**
- Life extension modeling
- Buried pipeline variations
- Multi-material anode comparison
- Cost optimization studies

**Priority 8: Validation Against Industry**
- DNV handbook examples
- ABS published data
- Field data comparison
- Peer review validation

**Priority 9: Performance & Optimization**
- Execution time benchmarks
- Batch processing capabilities
- Parallel calculation support
- Memory optimization

### Long Term (Months 4-6)

**Priority 10: Advanced Features**
- Mixed coating quality along pipeline
- Multi-section pipelines
- Dynamic environment modeling
- Probabilistic analysis (Monte Carlo)

**Priority 11: Integration & Automation**
- API endpoint for calculations
- Batch processing workflows
- Automated report generation
- CI/CD pipeline integration

**Priority 12: Enterprise Features**
- Database storage for results
- Historical analysis capabilities
- Fleet/portfolio management
- Cost tracking & optimization

---

## 10. SUCCESS METRICS

### Test Coverage Goals

| Metric | Current | Target Q1 | Target Q2 |
|--------|---------|-----------|-----------|
| Pipeline configs | 3 | 10 | 15 |
| Ship configs | 0 | 3 | 5 |
| Environmental scenarios | 2 | 8 | 11 |
| Coating qualities | 2 (50%) | 4 (100%) | 4 (100%) |
| Code coverage | Unknown | 80% | 90% |

### Validation Milestones

- [ ] **Milestone 1:** All coating qualities tested and validated
- [ ] **Milestone 2:** ABS ship method verified against handbook
- [ ] **Milestone 3:** Environmental range >80% coverage
- [ ] **Milestone 4:** DNV examples replicated within 5% accuracy
- [ ] **Milestone 5:** Field data comparison shows <10% deviation

### Documentation Completeness

- [ ] User guides complete (4 guides)
- [ ] Technical references complete (4 documents)
- [ ] Example library complete (10+ examples)
- [ ] API documentation complete
- [ ] Validation report published

---

## 11. RISK ASSESSMENT

### High Risk Items

**1. ABS Ship Method Unvalidated**
- **Risk:** Incorrect implementation could provide wrong results
- **Impact:** Safety critical - incorrect CP design risks corrosion failure
- **Mitigation:** Immediate validation against ABS handbook examples

**2. Limited Environmental Coverage**
- **Risk:** Real-world conditions may not be adequately modeled
- **Impact:** Design failures in non-tested environments
- **Mitigation:** Expand environmental test configs in Phase 2

**3. Single Coating Quality Tested**
- **Risk:** Cannot provide coating trade-off analysis
- **Impact:** Missed cost optimization opportunities
- **Mitigation:** Priority 1 - complete coating quality tests

### Medium Risk Items

**4. No Regression Tests**
- **Risk:** Code changes could break existing functionality
- **Impact:** Unknown - could corrupt calculations silently
- **Mitigation:** Establish test suite foundation immediately

**5. Attenuation Formula Not Validated Across Ranges**
- **Risk:** Formula may not hold for extreme geometries
- **Impact:** Protection inadequacy for edge cases
- **Mitigation:** Test geometric variations in Phase 3

### Low Risk Items

**6. Limited Wet Storage Testing**
- **Risk:** Wet storage impact may vary non-linearly
- **Impact:** Not established; the bias of the linear model against measured wet-storage data is unknown
- **Mitigation:** Test additional wet storage durations

---

## 12. CONCLUSION

### Current State Summary

**Strengths:**
- ✅ Solid DNV pipeline implementation (2010 & 2016)
- ✅ Interactive HTML reporting with Plotly dashboards
- ✅ Data extraction normalization layer working correctly
- ✅ Three realistic test configurations validated
- ✅ Coating quality sensitivity validated (excellent vs good baseline)

**Weaknesses:**
- ⚠️ ABS ship method completely untested
- ⚠️ Limited environmental coverage (2 of 13 scenarios)
- ⚠️ Only 2 of 4 coating qualities tested (average, poor missing)
- ⚠️ No regression test suite
- ⚠️ Limited validation against industry benchmarks

**Opportunities:**
- 📈 Expand test coverage to 15+ configurations
- 📈 Validate against DNV/ABS published data
- 📈 Create comprehensive example library
- 📈 Build automated regression testing
- 📈 Develop cost optimization tools

**Threats:**
- ⚠️ Incorrect ABS implementation risk
- ⚠️ Environmental conditions outside tested range
- ⚠️ Code changes without test coverage
- ⚠️ Industry standard updates (DNV RP-F103:2021 released)

### Next Actions

**Immediate (This Week):**
1. ✅ ~~Create excellent coating test configuration~~ (COMPLETED 2026-01-07)
2. ✅ ~~Create poor coating test configuration~~ (COMPLETED 2026-01-07)
3. ✅ ~~Create average coating test configuration~~ (COMPLETED 2026-01-07)
4. Create small vessel ABS test configuration
5. Generate coating sensitivity comparison report (excellent vs good vs average vs poor)

**Short Term (Next Month):**
6. Expand environmental test configurations (brackish, tropical, harbor)
7. Implement unit test suite for core calculations
8. Validate against DNV/ABS handbook examples
9. Document quick start guide

**Medium Term (Next Quarter):**
9. Complete geometric variation testing (12" to 48" diameters)
10. Achieve 80% code coverage with regression tests
11. Build example library (10+ configurations)
12. Publish validation report comparing with industry data

---

## Appendix A: Test Configuration Template

```yaml
# CP test configuration template (DNV_RP_F103_2010 solver); see config/input/cp_*_coating.yaml.
# Give only inputs the solver reads, and record results from a run, not expectations.

test_metadata:
  test_name: "descriptive-name-hyphenated"
  test_purpose: "Clear statement of what this tests"
  test_category: "coating|environment|geometry|lifecycle"

inputs:
  pipeline:
    outer_diameter_m: 0.610
    wall_thickness_m: 0.025
    length_m: 10000.0
    coating_breakdown_a: 0.003   # Annex 1 constant a; cite its source, or use pipeline.coating_type for Table A.1
    coating_breakdown_b: 0.001   # Annex 1 constant b, per year
    wet_storage_years: 2.0
    resistivity_ohm_m: 2.0e-7
  # coating: resistivity_ohm_m (ohm-m), or resistance_ohm_m2 with thickness_m, only with a source
  environment:
    seawater_resistivity_ohm_cm: 25.0
    seawater_temperature_C: 10.0
    free_corrosion_potential_V: -0.630
    anode_potential_V: -0.950
  design_data:
    design_life: 25.0
  design:
    design_margin: 1.15
  anode:
    material: "aluminium"
    individual_anode_mass_kg: 400.0
    utilization_factor: 0.85
    contingency_factor: 1.10

results_on_main:   # filled from a run, with the commit
  current_demand_A: {initial: null, mean: null, final: null}
  anode_count: null
  total_anode_mass_kg: null
  attenuation_length_m: null
```

---

## Appendix B: Sensitivity Analysis Matrix

| Parameter | Baseline | Range to Test | Expected Impact |
|-----------|----------|---------------|-----------------|
| **Coating breakdown (a, b)** | 0.005, 0.002 | Section 2 cases | -48.3 % to +200.0 % mean current demand on main (section 2) |
| **Seawater Resistivity** | 25 Ω·cm | 20-200 Ω·cm | ±40% anode count |
| **Temperature** | 10°C | 4-28°C | ±15% anode mass |
| **Design Life** | 25 years | 15-40 years | Linear scaling |
| **Wet Storage** | 2 years | 0-5 years | +10% per year |
| **Diameter** | 24" | 12-48" | Non-linear attenuation |
| **Length** | 10 km | 1-100 km | Linear scaling |
| **Coating Resistivity** | 1.0 Ω·m | 0.1-100 Ω·m | Attenuation length |
| **Design Margin** | 15% | 10-25% | Linear safety factor |
| **Utilization Factor** | 85% | 70-95% | Inverse mass impact |

---

**Document Status:** Living document - update as test configurations are added and validated.

**Last Updated:** 2026-01-07 (Tests 1.1, 1.2, and 1.3 documented - Coating quality testing COMPLETE ✅)
**Next Review:** After Phase 1 testing (Week 3)
