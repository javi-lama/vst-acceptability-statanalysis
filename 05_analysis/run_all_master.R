tryCatch(
    {
        message("Starting Audit Execution (Wrapper for Organized Folders)...")

        # 1. Data Cleaning
        message("\n==== Running Dataframe_Cleaning_Organization.R ====")
        source("05_analysis/scripts/01_data_transformation/Dataframe_Cleaning_Organization.R", echo = TRUE)

        # 2. Variable Transformation Pipeline
        message("\n==== Running Variable Transformation Pipeline ====")

        message("Running Variable_Transformation_demog_PATCHED.R...")
        source("05_analysis/scripts/01_data_transformation/Variable_Transformation_demog_PATCHED.R", echo = TRUE)

        message("Running Variable_Transformation_tbkb.R...")
        source("05_analysis/scripts/01_data_transformation/Variable_Transformation_tbkb.R", echo = TRUE)

        message("Running Variable_Transformation_barfac.R...")
        source("05_analysis/scripts/01_data_transformation/Variable_Transformation_barfac.R", echo = TRUE)

        message("Running Variable_Transformation_tech.R...")
        source("05_analysis/scripts/01_data_transformation/Variable_Transformation_tech.R", echo = TRUE)

        message("Running Variable_Transformation_stigma.R...")
        source("05_analysis/scripts/01_data_transformation/Variable_Transformation_stigma.R", echo = TRUE)

        message("Running Variable_Transformation_vdot.R...")
        source("05_analysis/scripts/01_data_transformation/Variable_Transformation_vdot.R", echo = TRUE)

        # 3. Phase 0: Forensic Audit
        message("\n==== Running Phase 0: N Forensic Audit ====")
        source("05_analysis/scripts/03_multivariable_analysis/Phase0_N_Forensic_Audit.R", echo = TRUE)

        # 4. Phase 1: Corrected Dataframe Construction
        message("\n==== Running Phase 1: df_bivar Corrected_PATCHED ====")
        source("05_analysis/scripts/03_multivariable_analysis/Phase1_df_bivar_Corrected_PATCHED.R", echo = TRUE)

        # 5. Phase 2: EPV Preflight
        message("\n==== Running Phase 2: EPV Preflight ====")
        source("05_analysis/scripts/03_multivariable_analysis/Phase2_EPV_Preflight.R", echo = TRUE)

        # 6. Phase 3: Final Models
        message("\n==== Running Phase 3: MV vdot gustaria FINAL ====")
        source("05_analysis/scripts/03_multivariable_analysis/Phase3_MV_vdot_gustaria_FINAL.R", echo = TRUE)

        message("\n==== Running Phase 3: MV vdot dispuesto FINAL ====")
        source("05_analysis/scripts/03_multivariable_analysis/Phase3_MV_vdot_dispuesto_FINAL.R", echo = TRUE)

        # 7. Phase 4: Sensitivity Analysis
        message("\n==== Running Phase 4: Sensitivity Analysis ====")
        source("05_analysis/scripts/03_multivariable_analysis/Phase4_Sensitivity_Analysis_Cluster.R", echo = TRUE)

        message("\nAudit Execution Complete Successfully.")
        print(sessionInfo())
    },
    error = function(e) {
        message("\nCRITICAL ERROR in Audit Execution:")
        message(e)
        quit(status = 1)
    }
)
