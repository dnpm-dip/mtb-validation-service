# Changelog

## [1.1.17](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.1.16...v1.1.17) (2026-12-17)


### Bug Fixes

* Added validation of TumorGrading on MTBDiagnosis ([#41](https://github.com/dnpm-dip/mtb-validation-service/issues/41)) ([4f25877](https://github.com/dnpm-dip/mtb-validation-service/commit/4f258777c53dd153ae948c2926cc276efc5f6add))
* Added validation that Patient.dateOfDeath be defined when Therapy.statusReason 'patient-death' is declared ([#42](https://github.com/dnpm-dip/mtb-validation-service/issues/42)) ([d9e8c93](https://github.com/dnpm-dip/mtb-validation-service/commit/d9e8c938341bbbef0d2ae110f06161e5c6ba9bf7))
* Blacklist obsolete Response values ([#39](https://github.com/dnpm-dip/mtb-validation-service/issues/39)) ([f3f87b2](https://github.com/dnpm-dip/mtb-validation-service/commit/f3f87b270b759cbd80758c082477ea10a91e2e39))

## [1.1.16](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.1.15...v1.1.16) (2026-11-24)


### Bug Fixes

* Added validation of IHCReports and ProteinExpression findings ([#36](https://github.com/dnpm-dip/mtb-validation-service/issues/36)) ([d622b82](https://github.com/dnpm-dip/mtb-validation-service/commit/d622b8294531b13bd3ddc8a68de251164cb66113))
* Bump service-base to 1.5.6 ([97f1853](https://github.com/dnpm-dip/mtb-validation-service/commit/97f1853840f305fc6edffd3ce27ee3b1e6e53955))

## [1.1.15](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.1.14...v1.1.15) (2026-11-06)


### Bug Fixes

* Bump service-base to 1.5.5 ([eedcc30](https://github.com/dnpm-dip/mtb-validation-service/commit/eedcc30dc0012e8808cf615c2d0d5627dcd52d1b))

## [1.1.14](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.1.13...v1.1.14) (2026-10-21)


### Bug Fixes

* Added consistency check: If an ECOG status 5 occurs (death), Patient.dateOfDeath must be defined ([#32](https://github.com/dnpm-dip/mtb-validation-service/issues/32)) ([b014258](https://github.com/dnpm-dip/mtb-validation-service/commit/b0142586be181b91810d88faba2487e244ea3295))
* Added validation of StudyInclusions introducted in mtb-model 1.2.4 ([#34](https://github.com/dnpm-dip/mtb-validation-service/issues/34)) ([c22d638](https://github.com/dnpm-dip/mtb-validation-service/commit/c22d6385076085f7dd30ec3a79e8e9f749e98c1c))

## [1.1.13](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.1.12...v1.1.13) (2026-10-01)


### Bug Fixes

* Fixed erroneous equality check in indication careplan filter ([#30](https://github.com/dnpm-dip/mtb-validation-service/issues/30)) ([8cdb5a7](https://github.com/dnpm-dip/mtb-validation-service/commit/8cdb5a7502aecda2ea0ab559ec0a0f9d38740792))

## [1.1.12](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.1.11...v1.1.12) (2026-09-30)


### Bug Fixes

* Corrected filtering logic to extract only therapy-board careplans for recommendations check ([5cc9173](https://github.com/dnpm-dip/mtb-validation-service/commit/5cc91739038334173196b67ff654b4e0c09fa648))
* follow up validation ([#28](https://github.com/dnpm-dip/mtb-validation-service/issues/28)) ([5cc9173](https://github.com/dnpm-dip/mtb-validation-service/commit/5cc91739038334173196b67ff654b4e0c09fa648))

## [1.1.11](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.1.10...v1.1.11) (2026-09-14)


### Bug Fixes

* Bump service-base to 1.5.1 ([96b0dde](https://github.com/dnpm-dip/mtb-validation-service/commit/96b0dde3acb9b0703be956e9449970dfe52bd71b))

## [1.1.10](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.1.9...v1.1.10) (2026-08-12)


### Bug Fixes

* Added missing validation of medication in MTBMedicationRecommendation ([#22](https://github.com/dnpm-dip/mtb-validation-service/issues/22)) ([2551065](https://github.com/dnpm-dip/mtb-validation-service/commit/2551065fc685cd07c744efdec375297c2fed34a8))
* Bump dependencies: service-base to 1.5.0 and codesystems for tests ([#26](https://github.com/dnpm-dip/mtb-validation-service/issues/26)) ([0ad6784](https://github.com/dnpm-dip/mtb-validation-service/commit/0ad67844150524a167ab5ca90d3ecfdc01a1d3fb))
* Corrected validation of OS and PFS durations ([#24](https://github.com/dnpm-dip/mtb-validation-service/issues/24)) ([f223be9](https://github.com/dnpm-dip/mtb-validation-service/commit/f223be90085eb0d9274cc7df6d281e4863469280))
* Re-added check for presence of ECOG in follow-ups, but on 'warning' level ([#25](https://github.com/dnpm-dip/mtb-validation-service/issues/25)) ([e10d54f](https://github.com/dnpm-dip/mtb-validation-service/commit/e10d54f24544c34779f163e536096a9e3a8a9a3c))
* Removed check for presence of ECOG in Follow-Up, because this makes it implicitly mandatory ([#21](https://github.com/dnpm-dip/mtb-validation-service/issues/21)) ([2f5524e](https://github.com/dnpm-dip/mtb-validation-service/commit/2f5524ee20a8fbe9475eb3df5ddc01beadbbf4a0))

## [1.1.9](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.1.8...v1.1.9) (2026-06-01)


### Bug Fixes

* Bump service-base to 1.4.0 ([2010ca0](https://github.com/dnpm-dip/mtb-validation-service/commit/2010ca0333cff876106f0a70faa97c17d0af85cb))

## [1.1.8](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.1.7...v1.1.8) (2026-05-11)


### Bug Fixes

* Adapted validation diagnoses to ensure that exactly 1 'main' dia… ([#19](https://github.com/dnpm-dip/mtb-validation-service/issues/19)) ([1345f09](https://github.com/dnpm-dip/mtb-validation-service/commit/1345f09209d5f702717a1ef49b8eeec4ea60cbe8))
* Added validation for MTBRecommendation.supportingFindings ([#17](https://github.com/dnpm-dip/mtb-validation-service/issues/17)) ([06e2909](https://github.com/dnpm-dip/mtb-validation-service/commit/06e290996b371b6e18548a1704884d83cfd32c60))
* Bump service-base to 1.3.0, mtb-model to 1.2.1 and code-system dependencies for tests ([e4d78c9](https://github.com/dnpm-dip/mtb-validation-service/commit/e4d78c9a76cb06e550199a7225b391510f00bd7b))

## [1.1.7](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.1.6...v1.1.7) (2026-01-12)


### Bug Fixes

* Fixed problem that NGS report validation is conditional on 'CarePlan.noSequencingPerformedReason' being defined, to ensure (potential prior) diagnostic reports be always validated ([070fdc0](https://github.com/dnpm-dip/mtb-validation-service/commit/070fdc0cc8198a4ac8a3588c9c0e8aad25392713))

## [1.1.6](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.1.5...v1.1.6) (2025-12-15)


### Bug Fixes

* bump service-base to 1.2.3 ([1ef6b66](https://github.com/dnpm-dip/mtb-validation-service/commit/1ef6b669992d69b54e0d7f11b17afc50e97c5b24))

## [1.1.5](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.1.4...v1.1.5) (2025-12-15)


### Bug Fixes

* bump service-base to 1.2.2 ([ba5fc3a](https://github.com/dnpm-dip/mtb-validation-service/commit/ba5fc3a07594ebdead85e58106d4b1ba02b911c2))

## [1.1.4](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.1.3...v1.1.4) (2025-12-15)


### Bug Fixes

* TNM validation ([#10](https://github.com/dnpm-dip/mtb-validation-service/issues/10)) ([44e472f](https://github.com/dnpm-dip/mtb-validation-service/commit/44e472f1e0aa5c85b92fa848449282e17e4c4c38))
* tnm validation ([#12](https://github.com/dnpm-dip/mtb-validation-service/issues/12)) ([5ebe576](https://github.com/dnpm-dip/mtb-validation-service/commit/5ebe576896378e617b5dab503c66d7c681feb77c))

## [1.1.3](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.1.2...v1.1.3) (2025-11-19)


### Bug Fixes

* Adaptations to updated core and service-base ([cf1dbee](https://github.com/dnpm-dip/mtb-validation-service/commit/cf1dbee765174fa2f4d72f5054d067652876709d))
* bump core to 1.1.4, service-base to 1.2.0, icd* to 1.1.2 ([cf1dbee](https://github.com/dnpm-dip/mtb-validation-service/commit/cf1dbee765174fa2f4d72f5054d067652876709d))

## [1.1.2](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.1.1...v1.1.2) (2025-10-15)


### Bug Fixes

* Upgraded to fixed service-base ([f0ce94b](https://github.com/dnpm-dip/mtb-validation-service/commit/f0ce94b369636e73caae969698c54ba1d444c976))

## [1.1.1](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.1.0...v1.1.1) (2025-10-13)


### Bug Fixes

* Upgraded dependency version service-base ([a45789d](https://github.com/dnpm-dip/mtb-validation-service/commit/a45789da505dd362cdbbe48fb590777b8e2f0fc5))

## [1.1.0](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.0.4...v1.1.0) (2025-10-10)


### Features

* Added implementation for (quarterly) MVH reporting ([e47c6b6](https://github.com/dnpm-dip/mtb-validation-service/commit/e47c6b6eaac900b3409f146f3450e616cdc4bd3e))


### Bug Fixes

* Corrected M-group regex for TNM ([047253b](https://github.com/dnpm-dip/mtb-validation-service/commit/047253b27e8972dddc97e6f9da61c2661f29ace8))

## [1.0.4](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.0.3...v1.0.4) (2025-09-08)


### Bug Fixes

* Upgraded service-base version ([c343117](https://github.com/dnpm-dip/mtb-validation-service/commit/c34311741105c4311659d79feec0424dfc3e4457))

## [1.0.3](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.0.2...v1.0.3) (2025-08-21)


### Bug Fixes

* Updated service-base version ([8e31298](https://github.com/dnpm-dip/mtb-validation-service/commit/8e31298516ed94892e731b83ca120b5fd1076a6c))

## [1.0.2](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.0.1...v1.0.2) (2025-08-19)


### Bug Fixes

* Upgraded dependency versions ([426bbf0](https://github.com/dnpm-dip/mtb-validation-service/commit/426bbf09e549db419d00fb944a95d8602e74d1e0))

## [1.0.1](https://github.com/dnpm-dip/mtb-validation-service/compare/v1.0.0...v1.0.1) (2025-08-11)


### Bug Fixes

* Updated dependency version ([3ea76ab](https://github.com/dnpm-dip/mtb-validation-service/commit/3ea76ab6bb8977009364e9f46252de411adf654b))

## 1.0.0 (2025-08-06)


### Features

* Adapted validators and tests to updated model: Upgraded to Scala 2.13.16 ([22f1f9b](https://github.com/dnpm-dip/mtb-validation-service/commit/22f1f9b29f0fa25799830c38d25c263c25856421))
* Added check for presence of therapy documentations when follow-ups are declared ([e9803ca](https://github.com/dnpm-dip/mtb-validation-service/commit/e9803ca701de3485598ecee435cc198a5c5b971e))
* Added further validations to MTBPatientRecord; Adapted Tests to refactored base ([1f7d99e](https://github.com/dnpm-dip/mtb-validation-service/commit/1f7d99eabd85156ba77e69ad387a1b0d56e0b16b))
* Added regex-based (i.e. plausibility) validation of TNM classification codes ([869fe8a](https://github.com/dnpm-dip/mtb-validation-service/commit/869fe8aea5a32150ded4f24223827cde6c0323ed))
* Added validator for MSI finding ([979c662](https://github.com/dnpm-dip/mtb-validation-service/commit/979c662582b767bc19c507d6b3885ba204ef4556))
* Aligned validation rules with documentation ([23f6112](https://github.com/dnpm-dip/mtb-validation-service/commit/23f6112d54f27687998477d4c0f5b7da8a166a9f))


### Bug Fixes

* Adapted MTBCarePlan validator to refactored model object ([3b7647f](https://github.com/dnpm-dip/mtb-validation-service/commit/3b7647fcf0f6189c3bb90fc6259da5771d8de8f3))
* Adapted scalac linting and fixed many reported errors (mostly unused imports) ([b8ef64b](https://github.com/dnpm-dip/mtb-validation-service/commit/b8ef64bf0d50ca83490a340dc13b6b2e06dd046b))
* Adapted validation rules; Fixed bug with reference resolution in OncoProcedure validation ([c9778df](https://github.com/dnpm-dip/mtb-validation-service/commit/c9778dfa92d29b5a95f168dfc845ee378a3b79c2))
* Added forgotten changes ([236d6f0](https://github.com/dnpm-dip/mtb-validation-service/commit/236d6f087a6cd91a018514e414558beec477c7a5))
* Clean-up ([efc6674](https://github.com/dnpm-dip/mtb-validation-service/commit/efc66747328777bab325f1a8358837f6512f2d98))
* Corrected TNM validation regexes ([176f0c6](https://github.com/dnpm-dip/mtb-validation-service/commit/176f0c6b1b1d8b87eef3fa4c5a93abbad96ccd36))
* Correction to TNM-code regexes ([356f42c](https://github.com/dnpm-dip/mtb-validation-service/commit/356f42c11f1713e93267119538e6914f63eaaac0))
* Factored out TNM validation regexes and added tests for them ([6a1cdbc](https://github.com/dnpm-dip/mtb-validation-service/commit/6a1cdbc30fd325a9cb08cb370cb47cdc64c82460))
* Fixes/imrpvements to validators ([50d9a5a](https://github.com/dnpm-dip/mtb-validation-service/commit/50d9a5a5e8f14655db6bb5f866e6a6637188ab21))
* Improved/corrected RegExes for TNM code validation ([c0af16c](https://github.com/dnpm-dip/mtb-validation-service/commit/c0af16c1ebe8a878aa8d19c7e54e3ab5519426cd))
