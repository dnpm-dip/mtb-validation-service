package de.dnpm.dip.mtb.validation.impl


import java.time.LocalDate
import cats.Applicative
import cats.syntax.validated._
import de.ekut.tbi.validation.Validator
import de.ekut.tbi.validation.dsl._
import de.dnpm.dip.util.DisplayLabel
import de.dnpm.dip.util.Displays
import de.dnpm.dip.coding.{
  CodedEnum,
  Coding,
  CodeSystem,
  CodeSystemProvider
}
import de.dnpm.dip.coding.atc.ATC
import de.dnpm.dip.coding.icd.ICD10GM
import de.dnpm.dip.coding.icd.ICDO3
import de.dnpm.dip.coding.hgnc.HGNC
import de.dnpm.dip.model.{
  CarePlan,
  ClosedInterval,
  FollowUp,
  History,
  Id,
  NGSReport,
  Patient,
  Reference,
  Recommendation,
  Therapy
}
import CarePlan.BoardType.IndicationBoard
import Therapy.Status.{
  NotDone,
  Ongoing,
  Completed,
  Stopped
}
import de.dnpm.dip.service.validation.{
  Issue,
  Validators
}
import de.dnpm.dip.mtb.model._
import MTBRecommendation.SupportingFinding
import MTBTherapy.StatusReason.Progression
import TumorCellContent.Method.{
  Bioinformatic,
  Histologic
}
import Issue.{
  Error,
  Fatal,
  Path,
  Severity,
  Warning
}
import Path.root


trait MTBValidators extends Validators
{

  private implicit def displayEnumValue[E <: CodedEnum](
    implicit cs: CodeSystem[E#Value]
  ): Displays[E#Value] =
    Displays[E#Value](e => cs.conceptWithCode(e.toString).get.display)


  implicit val performanceStatusNode: Path.Node[PerformanceStatus] =
    Path.Node("Performance-Status")

  implicit val tumorSpecimenNode: Path.Node[TumorSpecimen] =
    Path.Node("Tumor-Probe")

  implicit val tumorCellContentNode: Path.Node[TumorCellContent] =
    Path.Node("Tumor-Zellgehalt")

  implicit val tumorMorphologyNode: Path.Node[TumorMorphology] =
    Path.Node("Tumor-Morphologie")

  implicit val tumorGradingNode: Path.Node[TumorGrading] =
    Path.Node("Tumor-Grading")

  implicit val tumorStagingNode: Path.Node[TumorStaging] =
    Path.Node("Tumor-Staging")

  implicit val histologyReportNode: Path.Node[HistologyReport] =
    Path.Node("Histologie-Bericht")

  implicit val ngsReportNode: Path.Node[SomaticNGSReport] =
    Path.Node("NGS-Bericht")

  implicit val misNode: Path.Node[MSI] =
    Path.Node("MSI-Befund")

  implicit val tmbNode: Path.Node[TMB] =
    Path.Node("TMB-Befund")

  implicit val brcanessNode: Path.Node[BRCAness] =
    Path.Node("BRCAness")

  implicit val hrdScoreNode: Path.Node[HRDScore] =
    Path.Node("HRD-Score")

  implicit val variantNode: Path.Node[Variant] =
    Path.Node("Variante")

  implicit val snvNode: Path.Node[SNV] =
    Path.Node("SNV")

  implicit val cnvNode: Path.Node[CNV] =
    Path.Node("CNV")

  implicit val dnaFusionNode: Path.Node[DNAFusion] =
    Path.Node("DNA-Fusion")

  implicit val rnaFusionNode: Path.Node[RNAFusion] =
    Path.Node("RNA-Fusion")

  implicit val ihcReportNode: Path.Node[IHCReport] =
    Path.Node("IHC-Bericht")

  implicit val proteinExpressionNode: Path.Node[ProteinExpression] =
    Path.Node("Protein-Expression")

  implicit val mtbMedicationRecommendationNode: Path.Node[MTBMedicationRecommendation] =
    Path.Node("MTB-Therapie-Empfehlung")

  implicit val mtbCarePlanNode: Path.Node[MTBCarePlan] =
    Path.Node("MTB-Beschluss")

  implicit val studyInclusionNode: Path.Node[StudyInclusion] =
    Path.Node("Studien-Einschluss")

  implicit val claimNode: Path.Node[Claim] =
    Path.Node("Kostenübernahme-Antrag")

  implicit val claimResponseNode: Path.Node[ClaimResponse] =
    Path.Node("Kostenübernahme-Antwort")

  implicit val responseNode: Path.Node[Response] =
    Path.Node("Response")


  implicit val icd10gm: CodeSystemProvider[ICD10GM,cats.Id,Applicative[cats.Id]]

  implicit val icdo3: ICDO3.Catalogs[cats.Id,Applicative[cats.Id]]

  implicit val atc: CodeSystemProvider[ATC,cats.Id,Applicative[cats.Id]]

  implicit val hgnc: CodeSystemProvider[HGNC,cats.Id,Applicative[cats.Id]] 



  implicit lazy val icdo3TCodingValidator: Validator[Issue.Builder,Coding[ICDO3.T]] = {
    coding =>

      val icdo3t =
        coding.version
          .flatMap(icdo3.topography(_))
          .getOrElse(icdo3.topography)

      csCodingValidator(icdo3t)(coding)
  }

  implicit lazy val icdo3MCodingValidator: Validator[Issue.Builder,Coding[ICDO3.M]] = {
    coding =>

      val icdo3m =
        coding.version
          .flatMap(icdo3.morphology(_))
          .getOrElse(icdo3.morphology)

      csCodingValidator(icdo3m)(coding)
  }


  private def dateOfDeathOrCensoring(
    patient: Patient
  )(
    implicit
    therapies: Seq[History[MTBSystemicTherapy]]
  ): LocalDate =
    patient
      .dateOfDeath
      .getOrElse(
        // 1. Censoring time strategy: fall back to date of last therapy follow-up
        therapies
          .flatMap(_.history.toList.map(_.recordedOn))
          .maxOption
          // 2. Censoring time strategy: fall back to upload date, i.e. now
          .getOrElse(LocalDate.now)
        )

  private val progressionRecist =
    Set(
      Coding(RECIST.PD),
      Coding(RECIST.SD)
    )

  private def dateOfProgressionOrCensoring(
    therapy: MTBSystemicTherapy,
    patient: Patient
  )(
    implicit lastResponses: Map[Id[MTBSystemicTherapy],Response]
  ): LocalDate =
    lastResponses
      .get(therapy.id)
      // 1. Look for date of latest response with recorded progression
      .collect {
        case response if progressionRecist contains response.value => response.effectiveDate
      }
      // 2. Check whether therapy was stopped due to progression and take the end or recording date
      .orElse(
        therapy
          .statusReason
          .collect {
            case MTBTherapy.StatusReason(Progression) =>
              therapy.period
                .flatMap(_.endOption)
                .getOrElse(therapy.recordedOn)
          }
      )
      // 3. Use patient date of death as "progression" date
      .orElse(patient.dateOfDeath)
      // 4. Censoring: therapy recording date
      .getOrElse(therapy.recordedOn)


  implicit val tumorStagingValidator: Validator[Issue,TumorStaging] = 
    staging => 
      (
        (staging.tnmClassification orElse staging.otherClassifications.filter(_.nonEmpty)) must be (defined) otherwise (
          Error("Entweder TNM- oder sonstige Klassifizierungen müssen definiert sein") at "Klassifikationen"
        ),
        ifDefined(staging.tnmClassification){
          case tnm @ TumorStaging.TNM(t,n,m) =>
            (
              t.code.value must matchRegex (TNM.tGroupPattern) otherwise (Error(s"Ungültiger Code '${t.code.value}'") at "T-Code"), 
              n.code.value must matchRegex (TNM.nGroupPattern) otherwise (Error(s"Ungültiger Code '${n.code.value}'") at "N-Code"), 
              m.code.value must matchRegex (TNM.mGroupPattern) otherwise (Error(s"Ungültiger Code '${m.code.value}'") at "M-Code") 
            )
            .errorsOr(tnm) on "TNM"
        }
      )
      .errorsOr(staging)
 

  implicit val tumorGradingValidator: Validator[Issue,TumorGrading] = {

    implicit val whoGradingCsp: CodeSystemProvider[WHOGrading,cats.Id,Applicative[cats.Id]] =
      new WHOGrading.Provider.Facade[cats.Id]

    grading => (
      validateEach(grading.codes) at "Kodierung"
    )
    .map(_ => grading)
  }

  implicit def diagnosisValidator(
    implicit
    patient: Patient,
    therapies: Seq[History[MTBSystemicTherapy]],
    histology: Seq[HistologyReport]
  ): Validator[Issue,MTBDiagnosis] =
    diagnosis =>
      (
        validate(diagnosis.patient) at "Patient",
        validate(diagnosis.code) at "Code",
        validate(diagnosis.topography) at "Topographie",
        ifDefined(diagnosis.germlineCodes.map(_.toList))(validateEach(_) at "Keimbahndiagnose-Codes"),
        diagnosis.grading must be (defined) otherwise (MissingValue("Tumor-Grading")) andThen (
          _.get.history.toList.zipWithIndex.validateEach
        ),
        diagnosis.staging must be (defined) otherwise (MissingValue("Tumor-Staging")) andThen (
          _.get.history.toList.zipWithIndex.validateEach
        ),
        diagnosis.guidelineTreatmentStatus must be (defined) otherwise (MissingValue("Leitlinien-Behandlungsstatus")),
        dateOfDeathOrCensoring(patient) must not (be (before (diagnosis.recordedOn))) otherwise (
          Error("Die aus Erst-Diagnosedatum und Todes- bzw Zensierungsdatum ermittelte Zeit wäre negativ!") at "Overall-Survival"
        ) map (_ => diagnosis.recordedOn),
        diagnosis.`type`.latestBy(_.date).value.code.enumValue match { 
          case MTBDiagnosis.Type.Main =>
            diagnosis.histology.filter(_.nonEmpty) must be (defined) otherwise (
              Error("Fehlende Referenz auf Histologie-Bericht mit Morphologie-Befund zur Haupt-Diagnose")
            ) map (_.get) andThen (
              validateEach(_)
            ) at "Histologie"
          case _ => None.validNel
        }
      )
      .errorsOr(diagnosis) on diagnosis


  implicit class TherapyExtensions[T <: Therapy](val therapy: T)
  {
    def wasStarted = therapy.status.code.enumValue match { 
      case Ongoing | Completed | Stopped => true
      case _                             => false
    }

  }

  def GuidelineTherapyValidator(
    implicit
    patient: Patient,
    diagnoses: Iterable[MTBDiagnosis],
    recommendations: Iterable[MTBMedicationRecommendation],
  ): Validator[Issue,MTBSystemicTherapy] =
    TherapyValidator[MTBSystemicTherapy] combineWith (
      therapy =>
        (
          therapy.therapyLine must be (defined) otherwise (MissingValue("Therapie-Linie")),
          therapy.medication must be (defined) otherwise (MissingValue("Medikation")) map (_.get.toList) andThen (
            validateEach(_) at "Medikation"
          )
        )
        .errorsOr(therapy) on therapy
    )


  def MTBTherapyValidator(
    implicit
    patient: Patient,
    diagnoses: Iterable[MTBDiagnosis],
    recommendations: Iterable[MTBMedicationRecommendation],
    lastResponsesByTherapy: Map[Id[MTBSystemicTherapy],Response]
  ): Validator[Issue,MTBSystemicTherapy] =
    TherapyValidator[MTBSystemicTherapy] combineWith {
      therapy =>
        val status = therapy.status.code.enumValue
        (
          if (therapy.wasStarted)
            therapy.medication.getOrElse(Set.empty).toList must be (nonEmpty) otherwise (
              Error("Fehlende Angabe bei begonnener Therapie")
            ) andThen ( validateEach(_) ) at "Medikation"
          else None.validNel,

          status match {
            case Ongoing =>
              therapy.period must be (defined) otherwise (Error("Fehlende Angabe bei begonnener Therapie") at "Zeitraum")
            case Completed | Stopped =>
              therapy.period must be (defined) otherwise (Error("Fehlende Angabe bei begonnener Therapie") at "Zeitraum") andThen (
                _.get.endOption must be (defined) otherwise (Error("Fehlende Angabe bei abgeschlossener Therapie") at "End-Datum") on "Zeitraum"
              )
            case _ => None.validNel
          },
          status match {
            case NotDone | Stopped => therapy.statusReason must be (defined) otherwise (MissingValue("Status-Grund"))
            case _                 => None.validNel
          },
          ifDefined(therapy.period.map(_.start)){
            start =>
              dateOfProgressionOrCensoring(therapy,patient) must not (be (before (start))) otherwise (
                Error("Die aus Therapie-Start und Progressions- bzw Zensierungsdatum ermittelte PFS-Zeit wäre negativ!") at "PFS-Zeit"
              ) map (_ => start)
          }
        )
        .errorsOr(therapy) on therapy
    }


  implicit def OncoProcedureValidator(
    implicit
    patient: Patient,
    diagnoses: Iterable[MTBDiagnosis],
    recommendations: Iterable[MTBProcedureRecommendation],
  ): Validator[Issue,OncoProcedure] =
    TherapyValidator[OncoProcedure]


  implicit def performanceStatusValidator(
    implicit
    patient: Patient
  ): Validator[Issue,PerformanceStatus] =
    ObservationValidator[PerformanceStatus]

  
  implicit def specimenValidator(
    implicit
    patient: Patient,
    diagnoses: Iterable[MTBDiagnosis],
  ): Validator[Issue,TumorSpecimen] = {
    specimen =>
      (
        validate(specimen.patient) at "Patient",
        validate(specimen.diagnosis) at "Diagnose",
        specimen.collection must be (defined) otherwise (MissingValue("Entnahme-Angaben")) map (_.get) andThen (
          _.date must be (defined) otherwise (MissingValue("Entnahme-Datum"))
        )
      )
      .errorsOr(specimen) on specimen
  }


  private def TumorCellContentValidator(
    method: TumorCellContent.Method.Value
  )(
    implicit
    patient: Patient,
    specimens: Iterable[TumorSpecimen],
  ): Validator[Issue,TumorCellContent] =
    ObservationValidator[TumorCellContent](ClosedInterval(0.0 -> 1.0))
      .combineWith {
        tcc =>
          val expectedMethod = Coding(method)
          (
            validate(tcc.specimen) at "Probe",
            tcc.method must be (expectedMethod) otherwise (
              Error(s"Ungültige Bestimmungs-Methode, '${DisplayLabel.of(expectedMethod)}' erwartet")
            ) at "Methode",
          )
          .errorsOr(tcc) on tcc
      }
  

  implicit def tumorMorphologyValidator(
    implicit
    patient: Patient,
    specimens: Iterable[TumorSpecimen],
  ): Validator[Issue,TumorMorphology] =
    ObservationValidator[TumorMorphology] combineWith (
      obs => (validate(obs.specimen) at "Probe") map (_ => obs) on obs
    )


  implicit def histologyReportValidator(
    implicit
    patient: Patient,
    specimens: Iterable[TumorSpecimen],
  ): Validator[Issue,HistologyReport] = {
     report =>

      implicit val tumorCellContentValidator =
        TumorCellContentValidator(Histologic)

      val tumorCellContent = report.results.tumorCellContent

      (
        validate(report.patient) at "Patient",
        validate(report.specimen) at "Probe",
        tumorCellContent must be (defined) otherwise (MissingResult[TumorCellContent]) andThen (
          validateOpt(_) 
        ) on "Ergebnisse"
      )
      .errorsOr(report) on report
  }


  private implicit def msiValidator(
    implicit
    patient: Patient,
    specimens: Iterable[TumorSpecimen]
  ): Validator[Issue,MSI] =
    ObservationValidator[MSI](MSI.Result.referenceRange) combineWith {
      obs => 
        (validate(obs.specimen) at "Probe").map(_ => obs)
    }


  private implicit def tmbValidator(
    implicit
    patient: Patient
  ): Validator[Issue,TMB] =
    ObservationValidator[TMB](TMB.referenceRange)


  private implicit def brcanessValidator(
    implicit
    patient: Patient
  ): Validator[Issue,BRCAness] =
    ObservationValidator[BRCAness](BRCAness.referenceRange)


  private implicit def hrdScoreValidator(
    implicit
    patient: Patient
  ): Validator[Issue,HRDScore] =
    ObservationValidator[HRDScore](HRDScore.referenceRange) combineWith { 
      hrd => 
        (
          hrd.components.lst must be (in (HRDScore.lstRefererenceRange)) otherwise (Error(s"Ungültiger Wert, nicht in Referenz-Bereich ${HRDScore.lstRefererenceRange}") at "LST"),
          hrd.components.loh must be (in (HRDScore.lohRefererenceRange)) otherwise (Error(s"Ungültiger Wert, nicht in Referenz-Bereich ${HRDScore.lohRefererenceRange}") at "LOH"),
          hrd.components.tai must be (in (HRDScore.taiRefererenceRange)) otherwise (Error(s"Ungültiger Wert, nicht in Referenz-Bereich ${HRDScore.taiRefererenceRange}") at "TAI")
        )
        .errorsOr(hrd) on hrd
    }


  private implicit def snvValidator(
    implicit
    patient: Patient,
  ): Validator[Issue,SNV] =
    snv =>
      (
        validate(snv.patient) at "Patient",
        validate(snv.gene) at "Gen",
        validateOpt(snv.proteinChange)
      )
      .errorsOr(snv) on snv

  private implicit def cnvValidator(
    implicit
    patient: Patient,
  ): Validator[Issue,CNV] =
    cnv =>
      (
        validate(cnv.patient) at "Patient",
        validateEach(cnv.reportedAffectedGenes.getOrElse(Set.empty).toList) at "Reported Affected Genes",
        validateEach(cnv.copyNumberNeutralLoH.getOrElse(Set.empty).toList) at "CopyNumber Neutral LoH"
      )
      .errorsOr(cnv) on cnv
  
  private implicit def dnaFusionValidator(
    implicit
    patient: Patient,
  ): Validator[Issue,DNAFusion] = {
    fusion =>
      (
        validate(fusion.patient) at "Patient",
        validate(fusion.fusionPartner5prime.gene) at "Fusions-Gen 5'",
        validate(fusion.fusionPartner3prime.gene) at "Fusions-Gen 3'",
      )
      .errorsOr(fusion) on fusion
  }

  private implicit def rnaFusionValidator(
    implicit
    patient: Patient,
  ): Validator[Issue,RNAFusion] = {
    fusion =>
      (
        validate(fusion.patient) at "Patient",
        validate(fusion.fusionPartner5prime.gene) at "Fusions-Gen 5'",
        validate(fusion.fusionPartner3prime.gene) at "Fusions-Gen 3'",
      )
      .errorsOr(fusion) on fusion
  }


  import NGSReport.Type._

  private val ngsTypes =
    Set(
      Panel,
      Exome,
      GenomeShortRead,
      GenomeLongRead
    )

  implicit def ngsReportValidator(
    implicit
    patient: Patient,
    specimens: Iterable[TumorSpecimen],
  ): Validator[Issue,SomaticNGSReport] = {
    report =>
      implicit val tumorCellContentValidator =
        TumorCellContentValidator(Bioinformatic)

      (
        validate(report.patient) at "Patient",
        validate(report.specimen) at "Probe",
        report.`type`.code.enumValue must be (in (ngsTypes)) otherwise (
          Error(s"Wert ist nicht unter den erwarteten Werten {${ngsTypes.mkString(", ")}}") at "Befund-/Sequenzier-Typ"
        ), 
        report.results.tumorCellContent must be (defined) otherwise (MissingResult[TumorCellContent]) andThen (
          validateOpt(_)
        ) on "Ergebnisse",
        report.results.tmb must be (defined) otherwise (MissingResult[TMB]) map (_.get) andThen (
          validate(_)
        ) on "Ergebnisse",
        report.results.brcaness must be (defined) otherwise (MissingResult[BRCAness]) map (_.get) andThen (
          validate(_)
        ) on "Ergebnisse",
        report.results.hrdScore must be (defined) otherwise (MissingResult[HRDScore]) map (_.get) andThen (
          validate(_)
        ) on "Ergebnisse",
        report.results.simpleVariants.getOrElse(List.empty) must be (nonEmpty) otherwise (MissingResult("Einfache Varianten")) andThen(
          validateEach(_)
        ) on "Ergebnisse",
        report.results.copyNumberVariants.getOrElse(List.empty) must be (nonEmpty) otherwise (MissingResult("CNVs")) andThen(
          validateEach(_)
        ) on "Ergebnisse",
        report.results.dnaFusions.getOrElse(List.empty) must be (nonEmpty) otherwise (MissingResult("DNA-Fusionen",Severity.Info)) andThen(
          validateEach(_)
        ) on "Ergebnisse",
        report.results.rnaFusions.getOrElse(List.empty) must be (nonEmpty) otherwise (MissingResult("RNA-Fusionen",Severity.Info)) andThen(
          validateEach(_)
        ) on "Ergebnisse"
      )
      .errorsOr(report) on report
  }


  private val tpsScoreRange = ClosedInterval(0,100) 
  private val cpsScoreRange = ClosedInterval(0,100) 

  private def ProteinExpressionValidator(
    codeSystem: CodeSystem[IHCReport.Protein]
  )(
    implicit patient: Patient
  ): Validator[Issue,ProteinExpression] = {

    // Implicit for resolvability in Coding-Validator
    implicit val cs = codeSystem

    proteinExpression => (
      validate(proteinExpression.patient) at "Patient",
      validate(proteinExpression.protein) at "Protein-Code",
      valueIn(proteinExpression.tpsScore) must be (in (tpsScoreRange)) otherwise (Error(s"Wert nicht im Referenz-Bereich $tpsScoreRange")) at "TPS-Score",
      valueIn(proteinExpression.cpsScore) must be (in (cpsScoreRange)) otherwise (Error(s"Wert nicht im Referenz-Bereich $cpsScoreRange")) at "CPS-Score"
    )
    .errorsOr(proteinExpression) on proteinExpression
  }
  
  private def GeneralProteinExpressionValidator(
    implicit patient: Patient
  ): Validator[Issue,ProteinExpression] =
    ProteinExpressionValidator(
      IHCReport.Protein.codeSystem.filter(concept => IHCReport.Protein.baseProteins.contains(concept.code.value))
    )

  private def MSIMMRProteinExpressionValidator(
    implicit patient: Patient
  ): Validator[Issue,ProteinExpression] =
    ProteinExpressionValidator(
      IHCReport.Protein.codeSystem.filter(IHCReport.Protein.msiMmrProteinFilter)
    )
  
  implicit def ihcReportValidator(
    implicit
    patient: Patient,
    specimens: Reference.Resolver[TumorSpecimen]
  ): Validator[Issue,IHCReport] =
    ihcReport => (
      validate(ihcReport.patient) at "Patient",
      validate(ihcReport.specimen) at "Tumor-Probe",
      // Validate general ProteinExpression and MSI/MMR-Proteinxpressions differently, i.e. against the respective CodeSystem subsets
      {
        implicit val proteinExpressionValidator: Validator[Issue,ProteinExpression] = GeneralProteinExpressionValidator
    
        validateEach(ihcReport.results.proteinExpression) on "Ergebnisse"
      },
      {
        implicit lazy val proteinExpressionValidator: Validator[Issue,ProteinExpression] = MSIMMRProteinExpressionValidator
    
        ihcReport.results.msiMmr.map(_.protein.code.value) must contain (allOf (IHCReport.Protein.msiMmrProteins)) otherwise (
          Error(s"Es müssen alle MSI/MMR-Proteine {${IHCReport.Protein.msiMmrProteins.mkString(",")}} untersucht worden sein") at "MSI-MMR-Ergebnisse"
        ) andThen (
          _ => validateEach(ihcReport.results.msiMmr) on "MSI-MMR-Ergebnisse"
        )
      }
    )
    .errorsOr(ihcReport) on ihcReport


  private def MTBRecommendationValidator[T <: Recommendation with MTBRecommendation: Path.Node](
    implicit
    patient: Patient,
    variants: Iterable[Variant],
    findings: Reference.Resolver[SupportingFinding]
  ): Validator[Issue,T] =
    RecommendationValidator[T] combineWith {
      rec =>
        ifDefined(rec.supportingFindings)(
          _.validateEach(
            ref => ref.resolve must be (defined) otherwise (
              Fatal(s"Nicht auflösbare Referenz-ID '${ref.id}' auf stützendes Befund-Objekt") at "Stützender (Molekular-)Befund"
            ) map (_ => ref)
          )
        )
        .map(_ => rec) on rec
    }


  implicit def medicationRecommendationValidator(
    implicit
    patient: Patient,
    diagnoses: Iterable[MTBDiagnosis],
    variants: Iterable[Variant],
    findings: Reference.Resolver[SupportingFinding],
  ): Validator[Issue,MTBMedicationRecommendation] =
    MTBRecommendationValidator[MTBMedicationRecommendation] combineWith {
      rec =>
        (
          validateOpt(rec.reason) at "Therapie-Grund (Diagnose)",
          rec.levelOfEvidence must be (defined) otherwise (MissingValue("Evidenz-Level")),
          rec.medication must be (nonEmpty) otherwise (MissingValue("Medikation",Severity.Error)) andThen (
            meds => validateEach(meds.toList) at "Medikation"
          ),
          rec.useType must be (defined) otherwise (MissingValue("Empfehlungsart")),
          rec.category must be (defined) otherwise (MissingValue("Art der Therapie")),
        )
        .errorsOr(rec) on rec
    }


  implicit def MTBStudyRecommendationValidator(
    implicit
    patient: Patient,
    diagnoses: Iterable[MTBDiagnosis],
    variants: Iterable[Variant],
    findings: Reference.Resolver[SupportingFinding],
  ): Validator[Issue,MTBStudyEnrollmentRecommendation] =
    StudyRecommendationValidator[MTBStudyEnrollmentRecommendation]
      .combineWith(MTBRecommendationValidator[MTBStudyEnrollmentRecommendation])
      .combineWith { 
        recommendation => (
          validateOpt(recommendation.reason) at "Grund (Diagnose)",
          ifDefined(recommendation.medication.map(_.toList))(validateEach(_)) at "Medikation"
        )
        .errorsOr(recommendation) on recommendation
      }


  implicit def StudyInclusionValidator(
    implicit
    patient: Patient,
    diagnoses: Iterable[MTBDiagnosis],
    recommendations: Iterable[MTBStudyEnrollmentRecommendation],
  ): Validator[Issue,StudyInclusion] =
    studyInclusion => (
      validate(studyInclusion.patient) at "Patient",
      validateOpt(studyInclusion.reason) at "Grund (Diagnose)",
      validateOpt(studyInclusion.basedOn) at "Empfehlung",
      validateEach(studyInclusion.study) at "Studien-Referenz",
      ifDefined(studyInclusion.medication.map(_.toList))(validateEach(_)) at "Medikation"
    )
    .errorsOr(studyInclusion) on studyInclusion


  implicit def carePlanValidator(
    implicit
    patient: Patient,
    diagnoses: Iterable[MTBDiagnosis],
    variants: Iterable[Variant],
    findings: Reference.Resolver[SupportingFinding]
  ): Validator[Issue,MTBCarePlan] =
    carePlan =>
      (
        validate(carePlan.patient) at "Patient",
        validateOpt(carePlan.reason) at "Therapie-Grund (Diagnose)",
        ifDefined(carePlan.medicationRecommendations)(validateEach(_)),
        ifDefined(carePlan.studyEnrollmentRecommendations)(validateEach(_))
      )
      .errorsOr(carePlan) on carePlan


  implicit def claimValidator(
    implicit
    patient: Patient,
    recommendations: Iterable[MTBMedicationRecommendation],
    claimResponses: Iterable[ClaimResponse]
  ): Validator[Issue,Claim] =
    claim =>
      (
        validate(claim.patient) at "Patient",
        validate(claim.recommendation) at Path.Node[MTBMedicationRecommendation].name,
        claim.id must be (in (claimResponses.map(_.claim.id))) otherwise (
          Warning(s"Keine zugehörige ${Path.Node[ClaimResponse].name} vorhanden") at root
        ) 
      )
      .errorsOr(claim) on claim


  implicit def claimResponseValidator(
    implicit
    patient: Patient,
    claims: Iterable[Claim]
  ): Validator[Issue,ClaimResponse] = {
    import ClaimResponse.Status.Rejected

    response =>
      (
        validate(response.patient) at "Patient",
        validate(response.claim) at Path.Node[Claim].name,
        response.status must be (defined) otherwise (MissingValue("Status")) andThen {
          case Some(ClaimResponse.Status(Rejected)) =>
            response.statusReason must be (defined) otherwise (Warning("Fehlender Grund bei angelehnter Kostenübernahme") at "Status-Grund")
            
          case _ => None.validNel
        }
      )
      .errorsOr(response) on response
  }



  val recistCodingValidator: Validator[Issue.Builder,Coding[RECIST.Value]] = {

    val admissibleResponses = RECIST.values -- Set(RECIST.MR,RECIST.NA)

    coding => coding.code.enumValue must be (in (admissibleResponses)) otherwise (
      Error(s"Obsoleter Response-Wert ${coding.code.enumValue}, nur noch erlaubt: {${admissibleResponses.mkString(",")}}")
    ) map (_ => coding)
  }

  implicit def responseValidator(
    implicit patient: Patient
  ): Validator[Issue,Response] =
    ObservationValidator[Response](recistCodingValidator)


  val patientRecordValidator: Validator[Issue,MTBPatientRecord] = 
    PatientRecordValidator[MTBPatientRecord] combineWith {
      record =>
  
        implicit val patient                   = record.patient
        implicit val diagnoses                 = record.diagnoses.toList
        implicit val medicationRecommendations = record.getCarePlans.flatMap(_.medicationRecommendations.getOrElse(List.empty))
        implicit val studyRecommendations      = record.getCarePlans.flatMap(_.studyEnrollmentRecommendations.getOrElse(List.empty))
        implicit val procedureRecommendations  = record.getCarePlans.flatMap(_.procedureRecommendations.getOrElse(List.empty))
        implicit val specimens                 = record.getSpecimens
        implicit val histologyReports          = record.getHistologyReports
        implicit val variants                  = record.getNgsReports.flatMap(_.variants)

        // Reference[SupportingFinding](t).id used here as a workaround to widen the respective Id into Id[SupportingFinding]
        implicit val supportingFindings = (
          record.msiFindings.getOrElse(List.empty).map(t => Reference[SupportingFinding](t).id -> SupportingFinding(t)) ++
          record.getNgsReports.map(_.results).flatMap(
            results =>
              results.tmb.map(t => Reference[SupportingFinding](t).id -> SupportingFinding(t)) ++
              results.brcaness.map(t => Reference[SupportingFinding](t).id -> SupportingFinding(t)) ++
              results.hrdScore.map(t => Reference[SupportingFinding](t).id -> SupportingFinding(t))
          ) ++
          record.getIhcReports.flatMap(ihc => ihc.results.proteinExpression.toList ++ ihc.results.msiMmr)
            .map(t => Reference[SupportingFinding](t).id -> SupportingFinding(t))
        )
        .toMap

        implicit val claims           = record.getClaims
        implicit val claimResponses   = record.getClaimResponses
        implicit val therapyHistories = record.getSystemicTherapies
        implicit val lastResponsesByTherapy =
          record.getResponses.groupBy(_.therapy).collect {
             case (ref,responses) => ref.id -> responses.maxBy(_.effectiveDate)
           }
  
        (
          validateEach(diagnoses),
          diagnoses.filter(_.`type`.latestBy(_.date).value.code.enumValue == MTBDiagnosis.Type.Main) must have (size (1)) otherwise (
            Error(s"Es muss genau eine Haupt-Diagnose definiert sein") at "Diagnosen"
          ),
          record.getGuidelineTherapies must be (nonEmpty) otherwise (Warning(s"Fehlende Angabe") at "Leitlinien-Therapien") andThen {
            implicit val v = GuidelineTherapyValidator
            validateEach(_)
          },
          record.getGuidelineProcedures must be (nonEmpty) otherwise (Warning(s"Fehlende Angabe") at "Leitlinien-Prozeduren") andThen ( validateEach(_) ),
          record.getPerformanceStatus must be (nonEmpty) otherwise (Warning(s"Fehlende Angabe") at "Performance-Status") andThen (
            ecogs => (
              validateEach(ecogs), 
              ifDefined (ecogs.find(_.value.code.enumValue == ECOG.Five))(
                ecog => patient.dateOfDeath must be (defined) otherwise (
                  Error(s"Es ist ein ECOG Status ${ECOG.Five} (Tod) erfasst, aber kein Todesdatum am Patient-Objekt definiert") at "ECOG-Status"
                ) map (_ => ecog)
              )
            )
            errorsOr(ecogs)
          ),
          specimens must be (nonEmpty) otherwise (Warning(s"Fehlende Angabe") at "Tumor-Proben") andThen ( validateEach(_) ),
          ifDefined(record.msiFindings)(validateEach(_)),
          record.getHistologyReports must be (nonEmpty) otherwise (Warning(s"Fehlende Angabe") at "Histologie-Berichte") andThen ( validateEach(_)),
          ifDefined(record.ihcReports)(validateEach(_)),
          record.getNgsReports must be (nonEmpty) otherwise (Warning(s"Fehlende Angabe") at "NGS-Berichte") andThen (validateEach(_)),
          record.getCarePlans must be (nonEmpty) otherwise (Warning(s"Fehlende Angabe") at "MTB-Beschlüsse") andThen ( validateEach(_)) andThen {
            carePlans =>

              // Exclude indication board CarePlans from the recommendations check.
              val therapyCarePlans =
                // If attribute CarePlan.boardType is used at all, assume that at least indication board plans are explicitly marked as such.
                if (carePlans.exists(_.boardType.isDefined)) carePlans.filterNot(_.boardType.exists(_.code.enumValue == IndicationBoard))
                // Else assume the first by date is
                else carePlans.sortBy(_.issuedOn).drop(1)
            
              therapyCarePlans validateEach (
                cp => (
                  cp.medicationRecommendations.filter(_.nonEmpty) orElse
                  cp.studyEnrollmentRecommendations.filter(_.nonEmpty) orElse
                  cp.recommendationsMissingReason
                ) must be (defined) otherwise (
                  Error(s"Fehlende Angabe: Es müssen entweder Therapie-/Studien-Einschluss-Empfehlungen oder explizit Grund '${DisplayLabel.of(MTBCarePlan.RecommendationsMissingReason.NoTarget)}' aufgeführt sein") at "Status"
                ) map (_ => cp) on cp
              )
          },
          // Follow-up sub-checks
          (
            // Only perform FollowUp-dependent checks if not all FU are declared as "lost to follow-up"
            ifDefined(record.followUps.map(_.filterNot(_.patientStatus.exists(_.code.enumValue == FollowUp.PatientStatus.LostToFU))).filter(_.nonEmpty)){
              followUps =>
                (
                  record.getPerformanceStatus must have (size (greaterThanOrEqual (followUps.size))) otherwise (
                    Warning(s"Es sind ${followUps.size} Follow-ups deklariert, aber nur ${record.getPerformanceStatus.size} ECOG-Werte vorhanden: Bei jedem FU sollte nach Möglichkeit der ECOG-Status erfasst worden sein.")
                      at "ECOG-Status"
                  ),
                  if (medicationRecommendations.nonEmpty)
                    record.getSystemicTherapies must be (nonEmpty) otherwise (
                      Error(s"Es sind ${followUps.size} Follow-ups deklariert, aber obwohl ${medicationRecommendations.size} Therapie-Empfehlungen vorliegen sind keine Therapie-Verläufe dokumentiert")
                        at "MTB-Therapien"
                    )
                  else Nil.validNel,
                  // Check for presence of Response in case started therapies occur
                  ifDefined (record.systemicTherapies.map(_.collect { case history if history.latest.wasStarted => history.latest }).filter(_.nonEmpty))(
                    startedTherapies => record.getResponses must be (nonEmpty) otherwise (
                      Warning(s"Es sind keine Responses erfasst, obwohl ${startedTherapies.size} begonnene/durchgeführte Therapien vorkommen") at "Responses"
                    ) map (_ => startedTherapies)
                  )
            
                )
                .errorsOr(followUps)
            },
            claims must be (nonEmpty) otherwise (Warning(s"Fehlende Angabe") at "Kostenübernahme-Anträge") andThen ( validateEach(_) ),
            claimResponses must be (nonEmpty) otherwise (Warning(s"Fehlende Angabe") at "Kostenübernahme-Antworten") andThen ( validateEach(_) ),
            record.getSystemicTherapies must be (nonEmpty) otherwise (Warning(s"Fehlende Angabe") at "MTB-Therapien") map (_.flatMap(_.history.toList)) andThen {
              implicit val v = MTBTherapyValidator
              validateEach(_)
            },
            ifDefined(record.studyInclusions.map(_.flatMap(_.history.toList)))(validateEach(_))
          )
          .errorsOr(record),
          ifDefined(record.responses)(validateEach(_))
        )
        .errorsOr(record)
  }

}

object MTBValidators extends MTBValidators
{

  implicit lazy val hgnc: CodeSystemProvider[HGNC,cats.Id,Applicative[cats.Id]] =
    HGNC.GeneSet
      .getInstance[cats.Id]
      .get

  implicit lazy val atc: CodeSystemProvider[ATC,cats.Id,Applicative[cats.Id]] =
    ATC.Catalogs
      .getInstance[cats.Id]
      .get

  implicit lazy val icd10gm: CodeSystemProvider[ICD10GM,cats.Id,Applicative[cats.Id]] =
    ICD10GM.Catalogs
      .getInstance[cats.Id]
      .get

  implicit lazy val icdo3: ICDO3.Catalogs[cats.Id,Applicative[cats.Id]] =
    ICDO3.Catalogs
      .getInstance[cats.Id]
      .get

}
