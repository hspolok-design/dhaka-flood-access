# Where each result comes from

All table files are in `outputs/tables/`; all figure scripts are in `figure_code/` and read `outputs/figure_data/`, which `15_export_for_figures.R` writes.

## Article tables

| Table | Output file(s) | Script |
|---|---|---|
| 1. Studies of flooding, road networks and access to services | (none; literature) | |
| 2. Data sources | (none) | |
| 3. Network and model settings | (none; parameters in `scripts/00_config.R`) | |
| 4. Flood scenarios and flooded road length | `06_flooded_roads.csv`, `06_bridge_culvert_reset.csv` | `06_flood_scenarios.R` |
| 5. Sensitivity and validation tests | (none; test design) | |
| 6. Access loss by scenario | `07_scenario_summary.csv`, `07_hospitals_isolated.csv` | `07_flood_routing.R` |
| 7. Most critical flooded roads under S2 | `09_critical_links_S2.csv`, `09_top10_joint_S2.csv` | `09_critical_links.R` |
| 8. Access and access loss by RWI quintile | `08_wealth_quintiles.csv` | `08_equity.R` |
| 9. Spatial lag models of S2 access loss | `08_regression_coefficients.csv`, `08_regression_output.txt` | `08_equity.R` |
| 10. Sensitivity of S2 closure results | `10_sensitivity.csv`, `16A_wide_buffer_outcomes.csv`, `16B_full_directed_graph.csv`, `16O_hospital_gates.csv`, `16M_sensitivity_cohorts.csv` | `10_sensitivity.R`, `16_revision2.R` |

Baseline (S0) values reported in Section 4.1 come from `05_s0_summary.csv` and `05_excluded_hexagons.csv` (`05_dry_routing.R`).

## Article figures

| Figure | Script | Output name in `outputs/figures/` |
|---|---|---|
| 1 | `fig_framework.py` | `Fig1_framework` |
| 2 | `fig1.py` | `Fig1_study_area` |
| 3, 4, 5 and A1 | `fig2_4.py` | `Fig2_baseline_travel_time`, `Fig3_flooded_roads`, `Fig4_extra_travel_time`, `FigS1_travel_time_scenarios` |
| 6 and A2 | `fig5.py` | `Fig5_critical_links_S2`, `FigS2_critical_links_S3` |
| 7, 8, 9 | `fig6_8.py` | `Fig6_benefit_concentration`, `Fig7_wealth_and_loss`, `Fig8_inequality` |
| S1 (supplementary material) | `figS3.py` | `FigS3_unmatched_hexagons` |

Output file names follow the earlier figure numbering; the table above gives the figure number in the article.

## Supplementary data files

| File in `data/supplementary/` | Content | Script |
|---|---|---|
| `Supplementary_Data_S1_facilities.csv` | Facility inventory with review decision | `03b_review_helper.R`, manual review |
| `Supplementary_Data_S1b_facility_review_log.csv` | Records changed during review, with reason | manual review |
| `Supplementary_Data_S2_hotspots.csv` | S3 hotspot locations | manual geocoding |
| `Supplementary_Data_S2b_hotspot_records_by_event.csv` | Hotspot records by event and source | `16_revision2.R` (section H) |
| `Supplementary_Data_S8a_all_flooded_ways_S2.csv` | All 5,403 flooded ways under S2 with both rankings | `09_critical_links.R` |
| `Supplementary_Data_S8b_all_flooded_ways_S3.csv` | All 1,448 flooded ways under S3 with both rankings | `09_critical_links.R` |

## All output tables by script

The prefix of each file name gives the script that writes it (`08r_` files come from the robustness part of `08_equity.R`; `13` and `16` files carry a section letter, A to P, that matches the section headings inside the script).

| File | Script |
|---|---|
| `04_population_check.csv` | `04_population_hex.R` |
| `05_excluded_hexagons.csv` | `05_dry_routing.R` |
| `05_far_hospitals.csv` | `05_dry_routing.R` |
| `05_s0_summary.csv` | `05_dry_routing.R` |
| `06_bridge_culvert_reset.csv` | `06_flood_scenarios.R` |
| `06_flooded_roads.csv` | `06_flood_scenarios.R` |
| `07_hospitals_isolated.csv` | `07_flood_routing.R` |
| `07_hospitals_isolated_list.csv` | `07_flood_routing.R` |
| `07_scenario_summary.csv` | `07_flood_routing.R` |
| `08_gini.csv` | `08_equity.R` |
| `08_regression_coefficients.csv` | `08_equity.R` |
| `08_regression_output.txt` | `08_equity.R` |
| `08_spatial_weights.csv` | `08_equity.R` |
| `08_ward_table.csv` | `08_equity.R` |
| `08_wealth_quintiles.csv` | `08_equity.R` |
| `08r_alt_weights.csv` | `08_equity.R` |
| `08r_diagnostics.csv` | `08_equity.R` |
| `08r_fractional_logit.csv` | `08_equity.R` |
| `08r_impacts_ci.csv` | `08_equity.R` |
| `08r_influence.csv` | `08_equity.R` |
| `08r_paired_contrast.csv` | `08_equity.R` |
| `08r_quintile_sensitivity.csv` | `08_equity.R` |
| `09_candidate_summary_S1.csv` | `09_critical_links.R` |
| `09_candidate_summary_S2.csv` | `09_critical_links.R` |
| `09_candidate_summary_S3.csv` | `09_critical_links.R` |
| `09_critical_links_S1.csv` | `09_critical_links.R` |
| `09_critical_links_S2.csv` | `09_critical_links.R` |
| `09_critical_links_S3.csv` | `09_critical_links.R` |
| `09_top10_joint_S1.csv` | `09_critical_links.R` |
| `09_top10_joint_S2.csv` | `09_critical_links.R` |
| `09_top10_joint_S3.csv` | `09_critical_links.R` |
| `10_sensitivity.csv` | `10_sensitivity.R` |
| `10_validation.csv` | `10_sensitivity.R` |
| `10_validation_hotspots.csv` | `10_sensitivity.R` |
| `11_flood_depth_summary.csv` | `11b_flood_depth_check.R` |
| `11_threshold_scan.csv` | `11b_flood_depth_check.R` |
| `12_tpi_sensitivity.csv` | `12_tpi_sensitivity.R` |
| `13A_network_hexagons.csv` | `13_revision_analyses.R` |
| `13B_alt_access_nodes.csv` | `13_revision_analyses.R` |
| `13C_midpoint_vs_sampling.csv` | `13_revision_analyses.R` |
| `13C_s2_rule_components.csv` | `13_revision_analyses.R` |
| `13D_exemption_by_reason.csv` | `13_revision_analyses.R` |
| `13D_exemption_tests.csv` | `13_revision_analyses.R` |
| `13E_residual_speed.csv` | `13_revision_analyses.R` |
| `13F_slow_sensitivity.csv` | `13_revision_analyses.R` |
| `13G_s3_buffers.csv` | `13_revision_analyses.R` |
| `13H_s1_exposure.csv` | `13_revision_analyses.R` |
| `13H_threshold_outcomes.csv` | `13_revision_analyses.R` |
| `13I_paired_slow_closure.csv` | `13_revision_analyses.R` |
| `13J_gini_fixed_cohort.csv` | `13_revision_analyses.R` |
| `13J_loss_concentration.csv` | `13_revision_analyses.R` |
| `13K_dmch.csv` | `13_revision_analyses.R` |
| `13K_hospital_isolation_overlap.csv` | `13_revision_analyses.R` |
| `13L_clinic_reconnection.csv` | `13_revision_analyses.R` |
| `13M_candidate_stability.csv` | `13_revision_analyses.R` |
| `13M_cutoff_partition.csv` | `13_revision_analyses.R` |
| `13M_extra_candidates_S2.csv` | `13_revision_analyses.R` |
| `13M_extra_candidates_S3.csv` | `13_revision_analyses.R` |
| `13M_worked_example.csv` | `13_revision_analyses.R` |
| `13N_validation_uncertainty.csv` | `13_revision_analyses.R` |
| `13O_matched_extent.csv` | `13_revision_analyses.R` |
| `13P_buffer_check.csv` | `13_revision_analyses.R` |
| `13_sessionInfo.txt` | `13_revision_analyses.R` |
| `16A_ring_hospitals_osm.csv` | `16_revision2.R` |
| `16A_wide_buffer_corridors.csv` | `16_revision2.R` |
| `16A_wide_buffer_outcomes.csv` | `16_revision2.R` |
| `16A_wide_network_match.csv` | `16_revision2.R` |
| `16B_full_directed_graph.csv` | `16_revision2.R` |
| `16B_graph_construction.csv` | `16_revision2.R` |
| `16C_alt_nodes_quintiles.csv` | `16_revision2.R` |
| `16C_rank_single_vs_alt.csv` | `16_revision2.R` |
| `16D_crosswalk_mapped_ways.csv` | `16_revision2.R` |
| `16E_population_flow.csv` | `16_revision2.R` |
| `16E_population_weight_test.csv` | `16_revision2.R` |
| `16E_unmatched_vs_matched.csv` | `16_revision2.R` |
| `16F_s1_overlay_and_mask.csv` | `16_revision2.R` |
| `16G_s2_stage_table.csv` | `16_revision2.R` |
| `16G_top_ways_flooded_km_by_variant.csv` | `16_revision2.R` |
| `16H_s3_event_tests.csv` | `16_revision2.R` |
| `16H_s3_events.csv` | `16_revision2.R` |
| `16H_s3_inventory.csv` | `16_revision2.R` |
| `16H_s3_records_by_event.csv` | `16_revision2.R` |
| `16I_exemption_candidate_ranks.csv` | `16_revision2.R` |
| `16I_exemption_joint.csv` | `16_revision2.R` |
| `16I_high_impact_approaches_S2.csv` | `16_revision2.R` |
| `16J_direction_check.csv` | `16_revision2.R` |
| `16K_isolation_reconciliation.csv` | `16_revision2.R` |
| `16L_paired_contrast_alt_nodes.csv` | `16_revision2.R` |
| `16M_sensitivity_cohorts.csv` | `16_revision2.R` |
| `16N_validation_block_bootstrap.csv` | `16_revision2.R` |
| `16O_hospital_gates.csv` | `16_revision2.R` |
| `16O_hospitals_city_buffer.csv` | `16_revision2.R` |
| `16_sessionInfo.txt` | `16_revision2.R` |
