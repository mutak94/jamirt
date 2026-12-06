

IRTEQOptions <- if (requireNamespace("jmvcore", quietly=TRUE)) R6::R6Class(
    "IRTEQOptions",
    inherit = jmvcore::Options,
    public = list(
        initialize = function(
            items = NULL,
            itemtype = "Rasch",
            altitemtype = "none",
            altasymptote = "lower",
            comparison = list(),
            delta_based = "G2",
            nn_itemtype = "none",
            nn_asymptote = "lower",
            relfit = list(),
            plot_items = list(),
            plot_items_set = FALSE,
            facet_items = FALSE,
            facet_cats = FALSE,
            item_label = FALSE,
            plot_range = "auto",
            plot_theta_l = -3,
            plot_theta_u = 3,
            fit_items = list(),
            iic = FALSE,
            cic = FALSE,
            icc = FALSE,
            ccc = FALSE,
            tcc = FALSE,
            occ = FALSE,
            scc = FALSE,
            scc_facet = FALSE,
            pid = FALSE,
            tic = FALSE,
            tic_se = FALSE,
            rxx = FALSE,
            theta_dist = FALSE,
            areainfo = FALSE,
            areainfo_l = -6,
            areainfo_u = 6,
            info_loss = FALSE,
            loss_items = list(),
            distractor_info = FALSE,
            fit = list(),
            rmsea_ci = FALSE,
            test_fit_curve = FALSE,
            test_fit_plot = FALSE,
            itemfit = list(),
            item_fit_plot = FALSE,
            cat_fit_plot = FALSE,
            catfit_facet = FALSE,
            fit_adjust = "none",
            ld_chisq = FALSE,
            ld_g2 = FALSE,
            ld_adjust = "none",
            ld_corr = "cramer",
            ld_hide = FALSE,
            ld_hide_value = 0.2,
            estimator = "EM",
            iter = 500,
            tol = 0.0001,
            optimizer = "BFGS",
            accelerate = "Ramsay",
            maxquad = 20000,
            fit_bins = 10,
            pf_stat = "none",
            flag_stat = "none",
            flag_rule = "bootstrap",
            flag_level = 5,
            flag_user = "",
            prf_on = FALSE,
            prf_bands = FALSE,
            guess_adv = FALSE,
            pf_plot = FALSE,
            examinee_id = NULL,
            examinee_value = "1",
            guess_mode = "plot",
            plot_timer = 60,
            coef_ci = FALSE,
            coef_se = FALSE,
            ci_level = 95,
            seed = 172,
            se_type = "Oakes",
            dentype = "Gaussian",
            davidian = 6,
            parameterization = "discdiff",
            restrict_grsm = FALSE,
            restrict_rsm = FALSE,
            restrict_pcm = FALSE,
            restrict_gum = FALSE,
            restrict_hcm = FALSE,
            show_ak = FALSE,
            use_theta = FALSE,
            known_theta = NULL,
            use_fixed = FALSE,
            fixed_mode = "precal",
            use_nested = FALSE,
            key_table = list(),
            latent_pars = "fixed",
            latent_mean = 0,
            latent_var = 1,
            pars_ncat = "2",
            pars_Rasch = list(),
            pars_2PL = list(),
            pars_3PL = list(),
            pars_3PLu = list(),
            pars_4PL = list(),
            pars_5PL = list(),
            pars_ideal = list(),
            pars_graded_2 = list(),
            pars_graded_3 = list(),
            pars_graded_4 = list(),
            pars_graded_5 = list(),
            pars_graded_6 = list(),
            pars_graded_7 = list(),
            pars_graded_8 = list(),
            pars_graded_9 = list(),
            pars_graded_10 = list(),
            pars_gpcmIRT_2 = list(),
            pars_gpcmIRT_3 = list(),
            pars_gpcmIRT_4 = list(),
            pars_gpcmIRT_5 = list(),
            pars_gpcmIRT_6 = list(),
            pars_gpcmIRT_7 = list(),
            pars_gpcmIRT_8 = list(),
            pars_gpcmIRT_9 = list(),
            pars_gpcmIRT_10 = list(),
            pars_nominal_2 = list(),
            pars_nominal_3 = list(),
            pars_nominal_4 = list(),
            pars_nominal_5 = list(),
            pars_nominal_6 = list(),
            pars_nominal_7 = list(),
            pars_nominal_8 = list(),
            pars_nominal_9 = list(),
            pars_nominal_10 = list(),
            pars_ggum_2 = list(),
            pars_ggum_3 = list(),
            pars_ggum_4 = list(),
            pars_ggum_5 = list(),
            pars_ggum_6 = list(),
            pars_ggum_7 = list(),
            pars_ggum_8 = list(),
            pars_ggum_9 = list(),
            pars_ggum_10 = list(),
            pars_ghcm_2 = list(),
            pars_ghcm_3 = list(),
            pars_ghcm_4 = list(),
            pars_ghcm_5 = list(),
            pars_ghcm_6 = list(),
            pars_ghcm_7 = list(),
            pars_ghcm_8 = list(),
            pars_ghcm_9 = list(),
            pars_ghcm_10 = list(),
            pars_ULL_2 = list(),
            pars_ULL_3 = list(),
            pars_ULL_4 = list(),
            pars_ULL_5 = list(),
            pars_ULL_6 = list(),
            pars_ULL_7 = list(),
            pars_ULL_8 = list(),
            pars_ULL_9 = list(),
            pars_ULL_10 = list(),
            pars_Rasch_si = list(),
            pars_2PL_si = list(),
            pars_3PL_si = list(),
            pars_3PLu_si = list(),
            pars_4PL_si = list(),
            pars_5PL_si = list(),
            pars_graded_si_2 = list(),
            pars_graded_si_3 = list(),
            pars_graded_si_4 = list(),
            pars_graded_si_5 = list(),
            pars_graded_si_6 = list(),
            pars_graded_si_7 = list(),
            pars_graded_si_8 = list(),
            pars_graded_si_9 = list(),
            pars_graded_si_10 = list(),
            pars_gpcmIRT_si_2 = list(),
            pars_gpcmIRT_si_3 = list(),
            pars_gpcmIRT_si_4 = list(),
            pars_gpcmIRT_si_5 = list(),
            pars_gpcmIRT_si_6 = list(),
            pars_gpcmIRT_si_7 = list(),
            pars_gpcmIRT_si_8 = list(),
            pars_gpcmIRT_si_9 = list(),
            pars_gpcmIRT_si_10 = list(),
            pars_nominal_si_2 = list(),
            pars_nominal_si_3 = list(),
            pars_nominal_si_4 = list(),
            pars_nominal_si_5 = list(),
            pars_nominal_si_6 = list(),
            pars_nominal_si_7 = list(),
            pars_nominal_si_8 = list(),
            pars_nominal_si_9 = list(),
            pars_nominal_si_10 = list(),
            std_loadings = FALSE,
            emp_range = FALSE,
            emp_method = "eap",
            emp_clip = 0.3,
            thr_equi = FALSE,
            thr_items = list(),
            gen_difficulty = FALSE,
            ideal_location = FALSE,
            nested_compact = FALSE,
            ab_scatter = FALSE,
            wright_map = FALSE,
            guttman = FALSE,
            modal_plot = FALSE,
            asymptote = "lower",
            save_fscores_method = "none",
            fscores_method = "EAP",
            exp_items = list(),
            bl_cutoff_on = FALSE,
            bl_cutoff = 0,
            eq_direction = "first",
            eq_anchor_mode = "common",
            eq_anchors = list(),
            eq_form = NULL,
            eq_m_sl = TRUE,
            eq_m_hb = FALSE,
            eq_m_mm = FALSE,
            eq_m_ms = FALSE,
            eq_m_mg = FALSE,
            eq_sym_sl = FALSE,
            eq_sym_hb = FALSE,
            eq_anchor_tab = FALSE,
            eq_tse = FALSE,
            eq_ose = FALSE,
            eq_plot_info = FALSE,
            eq_plot_drift = FALSE,
            eq_info_items = "all",
            eq_name1 = "",
            eq_name2 = "", ...) {

            super$initialize(
                package="jamirt",
                name="IRTEQ",
                requiresData=TRUE,
                ...)

            private$..items <- jmvcore::OptionVariables$new(
                "items",
                items)
            private$..itemtype <- jmvcore::OptionList$new(
                "itemtype",
                itemtype,
                options=list(
                    "Rasch",
                    "2PL",
                    "3PL",
                    "4PL",
                    "5PL",
                    "ideal",
                    "graded",
                    "gpcmIRT",
                    "nominal",
                    "ggum",
                    "ghcm",
                    "ULL"),
                default="Rasch")
            private$..altitemtype <- jmvcore::OptionList$new(
                "altitemtype",
                altitemtype,
                options=list(
                    "none",
                    "Rasch",
                    "2PL",
                    "3PL",
                    "4PL",
                    "3PLu",
                    "grsm",
                    "rsm",
                    "pcm",
                    "gum",
                    "hcm"),
                default="none",
                hidden=TRUE)
            private$..altasymptote <- jmvcore::OptionList$new(
                "altasymptote",
                altasymptote,
                options=list(
                    "lower",
                    "upper"),
                default="lower",
                hidden=TRUE)
            private$..comparison <- jmvcore::OptionNMXList$new(
                "comparison",
                comparison,
                default=list(),
                options=list(
                    "aic",
                    "bic",
                    "sabic",
                    "hq"),
                hidden=TRUE)
            private$..delta_based <- jmvcore::OptionList$new(
                "delta_based",
                delta_based,
                options=list(
                    "G2",
                    "M2",
                    "M2star",
                    "C2"),
                default="G2",
                hidden=TRUE)
            private$..nn_itemtype <- jmvcore::OptionList$new(
                "nn_itemtype",
                nn_itemtype,
                options=list(
                    "none",
                    "Rasch",
                    "2PL",
                    "3PL",
                    "4PL",
                    "3PLu",
                    "5PL",
                    "ideal",
                    "graded",
                    "gpcmIRT",
                    "nominal",
                    "ggum",
                    "ghcm",
                    "hcm",
                    "ULL",
                    "2PLNRM",
                    "3PLNRM",
                    "4PLNRM",
                    "3PLuNRM"),
                default="none",
                hidden=TRUE)
            private$..nn_asymptote <- jmvcore::OptionList$new(
                "nn_asymptote",
                nn_asymptote,
                options=list(
                    "lower",
                    "upper"),
                default="lower",
                hidden=TRUE)
            private$..relfit <- jmvcore::OptionNMXList$new(
                "relfit",
                relfit,
                default=list(),
                options=list(
                    "aic",
                    "bic",
                    "sabic",
                    "hq"),
                hidden=TRUE)
            private$..plot_items <- jmvcore::OptionVariables$new(
                "plot_items",
                plot_items,
                default=list())
            private$..plot_items_set <- jmvcore::OptionBool$new(
                "plot_items_set",
                plot_items_set,
                hidden=TRUE,
                default=FALSE)
            private$..facet_items <- jmvcore::OptionBool$new(
                "facet_items",
                facet_items,
                default=FALSE)
            private$..facet_cats <- jmvcore::OptionBool$new(
                "facet_cats",
                facet_cats,
                default=FALSE)
            private$..item_label <- jmvcore::OptionBool$new(
                "item_label",
                item_label,
                default=FALSE)
            private$..plot_range <- jmvcore::OptionList$new(
                "plot_range",
                plot_range,
                options=list(
                    "auto",
                    "fixed"),
                default="auto")
            private$..plot_theta_l <- jmvcore::OptionNumber$new(
                "plot_theta_l",
                plot_theta_l,
                default=-3)
            private$..plot_theta_u <- jmvcore::OptionNumber$new(
                "plot_theta_u",
                plot_theta_u,
                default=3)
            private$..fit_items <- jmvcore::OptionVariables$new(
                "fit_items",
                fit_items,
                default=list(),
                hidden=TRUE)
            private$..iic <- jmvcore::OptionBool$new(
                "iic",
                iic,
                default=FALSE,
                hidden=TRUE)
            private$..cic <- jmvcore::OptionBool$new(
                "cic",
                cic,
                default=FALSE,
                hidden=TRUE)
            private$..icc <- jmvcore::OptionBool$new(
                "icc",
                icc,
                default=FALSE)
            private$..ccc <- jmvcore::OptionBool$new(
                "ccc",
                ccc,
                default=FALSE)
            private$..tcc <- jmvcore::OptionBool$new(
                "tcc",
                tcc,
                default=FALSE)
            private$..occ <- jmvcore::OptionBool$new(
                "occ",
                occ,
                default=FALSE,
                hidden=TRUE)
            private$..scc <- jmvcore::OptionBool$new(
                "scc",
                scc,
                default=FALSE,
                hidden=TRUE)
            private$..scc_facet <- jmvcore::OptionBool$new(
                "scc_facet",
                scc_facet,
                default=FALSE,
                hidden=TRUE)
            private$..pid <- jmvcore::OptionBool$new(
                "pid",
                pid,
                default=FALSE,
                hidden=TRUE)
            private$..tic <- jmvcore::OptionBool$new(
                "tic",
                tic,
                default=FALSE,
                hidden=TRUE)
            private$..tic_se <- jmvcore::OptionBool$new(
                "tic_se",
                tic_se,
                default=FALSE,
                hidden=TRUE)
            private$..rxx <- jmvcore::OptionBool$new(
                "rxx",
                rxx,
                default=FALSE,
                hidden=TRUE)
            private$..theta_dist <- jmvcore::OptionBool$new(
                "theta_dist",
                theta_dist,
                default=FALSE,
                hidden=TRUE)
            private$..areainfo <- jmvcore::OptionBool$new(
                "areainfo",
                areainfo,
                default=FALSE,
                hidden=TRUE)
            private$..areainfo_l <- jmvcore::OptionNumber$new(
                "areainfo_l",
                areainfo_l,
                default=-6,
                hidden=TRUE)
            private$..areainfo_u <- jmvcore::OptionNumber$new(
                "areainfo_u",
                areainfo_u,
                default=6,
                hidden=TRUE)
            private$..info_loss <- jmvcore::OptionBool$new(
                "info_loss",
                info_loss,
                default=FALSE,
                hidden=TRUE)
            private$..loss_items <- jmvcore::OptionVariables$new(
                "loss_items",
                loss_items,
                default=list(),
                hidden=TRUE)
            private$..distractor_info <- jmvcore::OptionBool$new(
                "distractor_info",
                distractor_info,
                default=FALSE,
                hidden=TRUE)
            private$..fit <- jmvcore::OptionNMXList$new(
                "fit",
                fit,
                default=list(),
                options=list(
                    "G2",
                    "M2",
                    "M2star",
                    "C2"),
                hidden=TRUE)
            private$..rmsea_ci <- jmvcore::OptionBool$new(
                "rmsea_ci",
                rmsea_ci,
                default=FALSE,
                hidden=TRUE)
            private$..test_fit_curve <- jmvcore::OptionBool$new(
                "test_fit_curve",
                test_fit_curve,
                default=FALSE,
                hidden=TRUE)
            private$..test_fit_plot <- jmvcore::OptionBool$new(
                "test_fit_plot",
                test_fit_plot,
                default=FALSE,
                hidden=TRUE)
            private$..itemfit <- jmvcore::OptionNMXList$new(
                "itemfit",
                itemfit,
                default=list(),
                options=list(
                    "X2",
                    "G2",
                    "S_X2",
                    "Zh",
                    "PV_Q1",
                    "infit",
                    "z_infit"),
                hidden=TRUE)
            private$..item_fit_plot <- jmvcore::OptionBool$new(
                "item_fit_plot",
                item_fit_plot,
                default=FALSE,
                hidden=TRUE)
            private$..cat_fit_plot <- jmvcore::OptionBool$new(
                "cat_fit_plot",
                cat_fit_plot,
                default=FALSE,
                hidden=TRUE)
            private$..catfit_facet <- jmvcore::OptionBool$new(
                "catfit_facet",
                catfit_facet,
                default=FALSE,
                hidden=TRUE)
            private$..fit_adjust <- jmvcore::OptionList$new(
                "fit_adjust",
                fit_adjust,
                options=list(
                    "none",
                    "holm",
                    "hochberg",
                    "hommel",
                    "bonferroni"),
                default="none",
                hidden=TRUE)
            private$..ld_chisq <- jmvcore::OptionBool$new(
                "ld_chisq",
                ld_chisq,
                default=FALSE,
                hidden=TRUE)
            private$..ld_g2 <- jmvcore::OptionBool$new(
                "ld_g2",
                ld_g2,
                default=FALSE,
                hidden=TRUE)
            private$..ld_adjust <- jmvcore::OptionList$new(
                "ld_adjust",
                ld_adjust,
                options=list(
                    "none",
                    "holm",
                    "hochberg",
                    "hommel",
                    "bonferroni"),
                default="none",
                hidden=TRUE)
            private$..ld_corr <- jmvcore::OptionList$new(
                "ld_corr",
                ld_corr,
                options=list(
                    "cramer",
                    "q3"),
                default="cramer",
                hidden=TRUE)
            private$..ld_hide <- jmvcore::OptionBool$new(
                "ld_hide",
                ld_hide,
                default=FALSE,
                hidden=TRUE)
            private$..ld_hide_value <- jmvcore::OptionNumber$new(
                "ld_hide_value",
                ld_hide_value,
                min=0,
                default=0.2,
                hidden=TRUE)
            private$..estimator <- jmvcore::OptionList$new(
                "estimator",
                estimator,
                options=list(
                    "EM",
                    "QMCEM",
                    "MCEM",
                    "SEM",
                    "MHRM",
                    "BL"),
                default="EM")
            private$..iter <- jmvcore::OptionNumber$new(
                "iter",
                iter,
                default=500)
            private$..tol <- jmvcore::OptionNumber$new(
                "tol",
                tol,
                min=0,
                default=0.0001)
            private$..optimizer <- jmvcore::OptionList$new(
                "optimizer",
                optimizer,
                options=list(
                    "BFGS",
                    "NR"),
                default="BFGS")
            private$..accelerate <- jmvcore::OptionList$new(
                "accelerate",
                accelerate,
                options=list(
                    "Ramsay",
                    "squarem"),
                default="Ramsay")
            private$..maxquad <- jmvcore::OptionInteger$new(
                "maxquad",
                maxquad,
                min=100,
                default=20000)
            private$..fit_bins <- jmvcore::OptionInteger$new(
                "fit_bins",
                fit_bins,
                min=2,
                max=100,
                default=10)
            private$..pf_stat <- jmvcore::OptionList$new(
                "pf_stat",
                pf_stat,
                options=list(
                    "none",
                    "lz",
                    "lzstar",
                    "G",
                    "Gnormed",
                    "NCI",
                    "Csato",
                    "Cstar",
                    "U3",
                    "ZU3"),
                default="none",
                hidden=TRUE)
            private$..flag_stat <- jmvcore::OptionList$new(
                "flag_stat",
                flag_stat,
                options=list(
                    "none",
                    "lz",
                    "lzstar",
                    "G",
                    "Gnormed",
                    "NCI",
                    "Csato",
                    "Cstar",
                    "U3",
                    "ZU3"),
                default="none",
                hidden=TRUE)
            private$..flag_rule <- jmvcore::OptionList$new(
                "flag_rule",
                flag_rule,
                options=list(
                    "bootstrap",
                    "user"),
                default="bootstrap",
                hidden=TRUE)
            private$..flag_level <- jmvcore::OptionNumber$new(
                "flag_level",
                flag_level,
                min=0,
                max=100,
                default=5,
                hidden=TRUE)
            private$..flag_user <- jmvcore::OptionString$new(
                "flag_user",
                flag_user,
                default="",
                hidden=TRUE)
            private$..prf_on <- jmvcore::OptionBool$new(
                "prf_on",
                prf_on,
                default=FALSE,
                hidden=TRUE)
            private$..prf_bands <- jmvcore::OptionBool$new(
                "prf_bands",
                prf_bands,
                default=FALSE,
                hidden=TRUE)
            private$..guess_adv <- jmvcore::OptionBool$new(
                "guess_adv",
                guess_adv,
                default=FALSE,
                hidden=TRUE)
            private$..pf_plot <- jmvcore::OptionBool$new(
                "pf_plot",
                pf_plot,
                default=FALSE,
                hidden=TRUE)
            private$..examinee_id <- jmvcore::OptionVariable$new(
                "examinee_id",
                examinee_id,
                default=NULL,
                permitted=list(
                    "numeric",
                    "factor",
                    "id"),
                hidden=TRUE)
            private$..examinee_value <- jmvcore::OptionString$new(
                "examinee_value",
                examinee_value,
                default="1",
                hidden=TRUE)
            private$..guess_mode <- jmvcore::OptionList$new(
                "guess_mode",
                guess_mode,
                options=list(
                    "plot",
                    "save"),
                default="plot",
                hidden=TRUE)
            private$..guess_scores <- jmvcore::OptionOutput$new(
                "guess_scores")
            private$..plot_timer <- jmvcore::OptionNumber$new(
                "plot_timer",
                plot_timer,
                min=1,
                max=3600,
                default=60)
            private$..coef_ci <- jmvcore::OptionBool$new(
                "coef_ci",
                coef_ci,
                default=FALSE)
            private$..coef_se <- jmvcore::OptionBool$new(
                "coef_se",
                coef_se,
                default=FALSE)
            private$..ci_level <- jmvcore::OptionNumber$new(
                "ci_level",
                ci_level,
                min=0,
                max=100,
                default=95)
            private$..seed <- jmvcore::OptionInteger$new(
                "seed",
                seed,
                default=172)
            private$..se_type <- jmvcore::OptionList$new(
                "se_type",
                se_type,
                options=list(
                    "Oakes",
                    "Richardson",
                    "forward",
                    "central",
                    "crossprod",
                    "sandwich",
                    "Fisher",
                    "SEM",
                    "MHRM",
                    "numerical"),
                default="Oakes")
            private$..dentype <- jmvcore::OptionList$new(
                "dentype",
                dentype,
                options=list(
                    "Gaussian",
                    "EH",
                    "EHW",
                    "Davidian"),
                default="Gaussian")
            private$..davidian <- jmvcore::OptionInteger$new(
                "davidian",
                davidian,
                min=2,
                max=10,
                default=6)
            private$..parameterization <- jmvcore::OptionList$new(
                "parameterization",
                parameterization,
                options=list(
                    "slopeint",
                    "discdiff"),
                default="discdiff")
            private$..restrict_grsm <- jmvcore::OptionBool$new(
                "restrict_grsm",
                restrict_grsm,
                default=FALSE)
            private$..restrict_rsm <- jmvcore::OptionBool$new(
                "restrict_rsm",
                restrict_rsm,
                default=FALSE)
            private$..restrict_pcm <- jmvcore::OptionBool$new(
                "restrict_pcm",
                restrict_pcm,
                default=FALSE)
            private$..restrict_gum <- jmvcore::OptionBool$new(
                "restrict_gum",
                restrict_gum,
                default=FALSE)
            private$..restrict_hcm <- jmvcore::OptionBool$new(
                "restrict_hcm",
                restrict_hcm,
                default=FALSE)
            private$..show_ak <- jmvcore::OptionBool$new(
                "show_ak",
                show_ak,
                default=FALSE,
                hidden=TRUE)
            private$..use_theta <- jmvcore::OptionBool$new(
                "use_theta",
                use_theta,
                hidden=TRUE,
                default=FALSE)
            private$..known_theta <- jmvcore::OptionVariable$new(
                "known_theta",
                known_theta,
                default=NULL,
                hidden=TRUE)
            private$..use_fixed <- jmvcore::OptionBool$new(
                "use_fixed",
                use_fixed,
                hidden=TRUE,
                default=FALSE)
            private$..fixed_mode <- jmvcore::OptionList$new(
                "fixed_mode",
                fixed_mode,
                hidden=TRUE,
                options=list(
                    "precal",
                    "test",
                    "calibrated"),
                default="precal")
            private$..use_nested <- jmvcore::OptionBool$new(
                "use_nested",
                use_nested,
                default=FALSE)
            private$..key_table <- jmvcore::OptionArray$new(
                "key_table",
                key_table,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "key_table",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "key",
                            NULL))))
            private$..latent_pars <- jmvcore::OptionList$new(
                "latent_pars",
                latent_pars,
                options=list(
                    "free",
                    "fixed"),
                default="fixed")
            private$..latent_mean <- jmvcore::OptionNumber$new(
                "latent_mean",
                latent_mean,
                default=0)
            private$..latent_var <- jmvcore::OptionNumber$new(
                "latent_var",
                latent_var,
                default=1,
                min=0.0001)
            private$..pars_ncat <- jmvcore::OptionList$new(
                "pars_ncat",
                pars_ncat,
                options=list(
                    "2",
                    "3",
                    "4",
                    "5",
                    "6",
                    "7",
                    "8",
                    "9",
                    "10"),
                default="2",
                hidden=TRUE)
            private$..pars_Rasch <- jmvcore::OptionArray$new(
                "pars_Rasch",
                pars_Rasch,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_Rasch",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "b",
                            NULL))),
                hidden=TRUE)
            private$..pars_2PL <- jmvcore::OptionArray$new(
                "pars_2PL",
                pars_2PL,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_2PL",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b",
                            NULL))),
                hidden=TRUE)
            private$..pars_3PL <- jmvcore::OptionArray$new(
                "pars_3PL",
                pars_3PL,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_3PL",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b",
                            NULL),
                        jmvcore::OptionString$new(
                            "c",
                            NULL))),
                hidden=TRUE)
            private$..pars_3PLu <- jmvcore::OptionArray$new(
                "pars_3PLu",
                pars_3PLu,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_3PLu",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b",
                            NULL),
                        jmvcore::OptionString$new(
                            "d",
                            NULL))),
                hidden=TRUE)
            private$..pars_4PL <- jmvcore::OptionArray$new(
                "pars_4PL",
                pars_4PL,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_4PL",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b",
                            NULL),
                        jmvcore::OptionString$new(
                            "c",
                            NULL),
                        jmvcore::OptionString$new(
                            "d",
                            NULL))),
                hidden=TRUE)
            private$..pars_5PL <- jmvcore::OptionArray$new(
                "pars_5PL",
                pars_5PL,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_5PL",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b",
                            NULL),
                        jmvcore::OptionString$new(
                            "c",
                            NULL),
                        jmvcore::OptionString$new(
                            "d",
                            NULL),
                        jmvcore::OptionString$new(
                            "e",
                            NULL))),
                hidden=TRUE)
            private$..pars_ideal <- jmvcore::OptionArray$new(
                "pars_ideal",
                pars_ideal,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ideal",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "alpha",
                            NULL),
                        jmvcore::OptionString$new(
                            "d",
                            NULL))),
                hidden=TRUE)
            private$..pars_graded_2 <- jmvcore::OptionArray$new(
                "pars_graded_2",
                pars_graded_2,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_graded_2",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL))),
                hidden=TRUE)
            private$..pars_graded_3 <- jmvcore::OptionArray$new(
                "pars_graded_3",
                pars_graded_3,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_graded_3",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL))),
                hidden=TRUE)
            private$..pars_graded_4 <- jmvcore::OptionArray$new(
                "pars_graded_4",
                pars_graded_4,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_graded_4",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL))),
                hidden=TRUE)
            private$..pars_graded_5 <- jmvcore::OptionArray$new(
                "pars_graded_5",
                pars_graded_5,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_graded_5",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL),
                        jmvcore::OptionString$new(
                            "b4",
                            NULL))),
                hidden=TRUE)
            private$..pars_graded_6 <- jmvcore::OptionArray$new(
                "pars_graded_6",
                pars_graded_6,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_graded_6",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL),
                        jmvcore::OptionString$new(
                            "b4",
                            NULL),
                        jmvcore::OptionString$new(
                            "b5",
                            NULL))),
                hidden=TRUE)
            private$..pars_graded_7 <- jmvcore::OptionArray$new(
                "pars_graded_7",
                pars_graded_7,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_graded_7",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL),
                        jmvcore::OptionString$new(
                            "b4",
                            NULL),
                        jmvcore::OptionString$new(
                            "b5",
                            NULL),
                        jmvcore::OptionString$new(
                            "b6",
                            NULL))),
                hidden=TRUE)
            private$..pars_graded_8 <- jmvcore::OptionArray$new(
                "pars_graded_8",
                pars_graded_8,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_graded_8",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL),
                        jmvcore::OptionString$new(
                            "b4",
                            NULL),
                        jmvcore::OptionString$new(
                            "b5",
                            NULL),
                        jmvcore::OptionString$new(
                            "b6",
                            NULL),
                        jmvcore::OptionString$new(
                            "b7",
                            NULL))),
                hidden=TRUE)
            private$..pars_graded_9 <- jmvcore::OptionArray$new(
                "pars_graded_9",
                pars_graded_9,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_graded_9",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL),
                        jmvcore::OptionString$new(
                            "b4",
                            NULL),
                        jmvcore::OptionString$new(
                            "b5",
                            NULL),
                        jmvcore::OptionString$new(
                            "b6",
                            NULL),
                        jmvcore::OptionString$new(
                            "b7",
                            NULL),
                        jmvcore::OptionString$new(
                            "b8",
                            NULL))),
                hidden=TRUE)
            private$..pars_graded_10 <- jmvcore::OptionArray$new(
                "pars_graded_10",
                pars_graded_10,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_graded_10",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL),
                        jmvcore::OptionString$new(
                            "b4",
                            NULL),
                        jmvcore::OptionString$new(
                            "b5",
                            NULL),
                        jmvcore::OptionString$new(
                            "b6",
                            NULL),
                        jmvcore::OptionString$new(
                            "b7",
                            NULL),
                        jmvcore::OptionString$new(
                            "b8",
                            NULL),
                        jmvcore::OptionString$new(
                            "b9",
                            NULL))),
                hidden=TRUE)
            private$..pars_gpcmIRT_2 <- jmvcore::OptionArray$new(
                "pars_gpcmIRT_2",
                pars_gpcmIRT_2,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_gpcmIRT_2",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL))),
                hidden=TRUE)
            private$..pars_gpcmIRT_3 <- jmvcore::OptionArray$new(
                "pars_gpcmIRT_3",
                pars_gpcmIRT_3,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_gpcmIRT_3",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL))),
                hidden=TRUE)
            private$..pars_gpcmIRT_4 <- jmvcore::OptionArray$new(
                "pars_gpcmIRT_4",
                pars_gpcmIRT_4,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_gpcmIRT_4",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL))),
                hidden=TRUE)
            private$..pars_gpcmIRT_5 <- jmvcore::OptionArray$new(
                "pars_gpcmIRT_5",
                pars_gpcmIRT_5,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_gpcmIRT_5",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL),
                        jmvcore::OptionString$new(
                            "b4",
                            NULL))),
                hidden=TRUE)
            private$..pars_gpcmIRT_6 <- jmvcore::OptionArray$new(
                "pars_gpcmIRT_6",
                pars_gpcmIRT_6,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_gpcmIRT_6",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL),
                        jmvcore::OptionString$new(
                            "b4",
                            NULL),
                        jmvcore::OptionString$new(
                            "b5",
                            NULL))),
                hidden=TRUE)
            private$..pars_gpcmIRT_7 <- jmvcore::OptionArray$new(
                "pars_gpcmIRT_7",
                pars_gpcmIRT_7,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_gpcmIRT_7",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL),
                        jmvcore::OptionString$new(
                            "b4",
                            NULL),
                        jmvcore::OptionString$new(
                            "b5",
                            NULL),
                        jmvcore::OptionString$new(
                            "b6",
                            NULL))),
                hidden=TRUE)
            private$..pars_gpcmIRT_8 <- jmvcore::OptionArray$new(
                "pars_gpcmIRT_8",
                pars_gpcmIRT_8,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_gpcmIRT_8",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL),
                        jmvcore::OptionString$new(
                            "b4",
                            NULL),
                        jmvcore::OptionString$new(
                            "b5",
                            NULL),
                        jmvcore::OptionString$new(
                            "b6",
                            NULL),
                        jmvcore::OptionString$new(
                            "b7",
                            NULL))),
                hidden=TRUE)
            private$..pars_gpcmIRT_9 <- jmvcore::OptionArray$new(
                "pars_gpcmIRT_9",
                pars_gpcmIRT_9,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_gpcmIRT_9",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL),
                        jmvcore::OptionString$new(
                            "b4",
                            NULL),
                        jmvcore::OptionString$new(
                            "b5",
                            NULL),
                        jmvcore::OptionString$new(
                            "b6",
                            NULL),
                        jmvcore::OptionString$new(
                            "b7",
                            NULL),
                        jmvcore::OptionString$new(
                            "b8",
                            NULL))),
                hidden=TRUE)
            private$..pars_gpcmIRT_10 <- jmvcore::OptionArray$new(
                "pars_gpcmIRT_10",
                pars_gpcmIRT_10,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_gpcmIRT_10",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL),
                        jmvcore::OptionString$new(
                            "b4",
                            NULL),
                        jmvcore::OptionString$new(
                            "b5",
                            NULL),
                        jmvcore::OptionString$new(
                            "b6",
                            NULL),
                        jmvcore::OptionString$new(
                            "b7",
                            NULL),
                        jmvcore::OptionString$new(
                            "b8",
                            NULL),
                        jmvcore::OptionString$new(
                            "b9",
                            NULL))),
                hidden=TRUE)
            private$..pars_nominal_2 <- jmvcore::OptionArray$new(
                "pars_nominal_2",
                pars_nominal_2,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_nominal_2",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a1",
                            NULL),
                        jmvcore::OptionString$new(
                            "a2",
                            NULL),
                        jmvcore::OptionString$new(
                            "c1",
                            NULL),
                        jmvcore::OptionString$new(
                            "c2",
                            NULL))),
                hidden=TRUE)
            private$..pars_nominal_3 <- jmvcore::OptionArray$new(
                "pars_nominal_3",
                pars_nominal_3,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_nominal_3",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a1",
                            NULL),
                        jmvcore::OptionString$new(
                            "a2",
                            NULL),
                        jmvcore::OptionString$new(
                            "a3",
                            NULL),
                        jmvcore::OptionString$new(
                            "c1",
                            NULL),
                        jmvcore::OptionString$new(
                            "c2",
                            NULL),
                        jmvcore::OptionString$new(
                            "c3",
                            NULL))),
                hidden=TRUE)
            private$..pars_nominal_4 <- jmvcore::OptionArray$new(
                "pars_nominal_4",
                pars_nominal_4,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_nominal_4",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a1",
                            NULL),
                        jmvcore::OptionString$new(
                            "a2",
                            NULL),
                        jmvcore::OptionString$new(
                            "a3",
                            NULL),
                        jmvcore::OptionString$new(
                            "a4",
                            NULL),
                        jmvcore::OptionString$new(
                            "c1",
                            NULL),
                        jmvcore::OptionString$new(
                            "c2",
                            NULL),
                        jmvcore::OptionString$new(
                            "c3",
                            NULL),
                        jmvcore::OptionString$new(
                            "c4",
                            NULL))),
                hidden=TRUE)
            private$..pars_nominal_5 <- jmvcore::OptionArray$new(
                "pars_nominal_5",
                pars_nominal_5,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_nominal_5",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a1",
                            NULL),
                        jmvcore::OptionString$new(
                            "a2",
                            NULL),
                        jmvcore::OptionString$new(
                            "a3",
                            NULL),
                        jmvcore::OptionString$new(
                            "a4",
                            NULL),
                        jmvcore::OptionString$new(
                            "a5",
                            NULL),
                        jmvcore::OptionString$new(
                            "c1",
                            NULL),
                        jmvcore::OptionString$new(
                            "c2",
                            NULL),
                        jmvcore::OptionString$new(
                            "c3",
                            NULL),
                        jmvcore::OptionString$new(
                            "c4",
                            NULL),
                        jmvcore::OptionString$new(
                            "c5",
                            NULL))),
                hidden=TRUE)
            private$..pars_nominal_6 <- jmvcore::OptionArray$new(
                "pars_nominal_6",
                pars_nominal_6,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_nominal_6",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a1",
                            NULL),
                        jmvcore::OptionString$new(
                            "a2",
                            NULL),
                        jmvcore::OptionString$new(
                            "a3",
                            NULL),
                        jmvcore::OptionString$new(
                            "a4",
                            NULL),
                        jmvcore::OptionString$new(
                            "a5",
                            NULL),
                        jmvcore::OptionString$new(
                            "a6",
                            NULL),
                        jmvcore::OptionString$new(
                            "c1",
                            NULL),
                        jmvcore::OptionString$new(
                            "c2",
                            NULL),
                        jmvcore::OptionString$new(
                            "c3",
                            NULL),
                        jmvcore::OptionString$new(
                            "c4",
                            NULL),
                        jmvcore::OptionString$new(
                            "c5",
                            NULL),
                        jmvcore::OptionString$new(
                            "c6",
                            NULL))),
                hidden=TRUE)
            private$..pars_nominal_7 <- jmvcore::OptionArray$new(
                "pars_nominal_7",
                pars_nominal_7,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_nominal_7",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a1",
                            NULL),
                        jmvcore::OptionString$new(
                            "a2",
                            NULL),
                        jmvcore::OptionString$new(
                            "a3",
                            NULL),
                        jmvcore::OptionString$new(
                            "a4",
                            NULL),
                        jmvcore::OptionString$new(
                            "a5",
                            NULL),
                        jmvcore::OptionString$new(
                            "a6",
                            NULL),
                        jmvcore::OptionString$new(
                            "a7",
                            NULL),
                        jmvcore::OptionString$new(
                            "c1",
                            NULL),
                        jmvcore::OptionString$new(
                            "c2",
                            NULL),
                        jmvcore::OptionString$new(
                            "c3",
                            NULL),
                        jmvcore::OptionString$new(
                            "c4",
                            NULL),
                        jmvcore::OptionString$new(
                            "c5",
                            NULL),
                        jmvcore::OptionString$new(
                            "c6",
                            NULL),
                        jmvcore::OptionString$new(
                            "c7",
                            NULL))),
                hidden=TRUE)
            private$..pars_nominal_8 <- jmvcore::OptionArray$new(
                "pars_nominal_8",
                pars_nominal_8,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_nominal_8",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a1",
                            NULL),
                        jmvcore::OptionString$new(
                            "a2",
                            NULL),
                        jmvcore::OptionString$new(
                            "a3",
                            NULL),
                        jmvcore::OptionString$new(
                            "a4",
                            NULL),
                        jmvcore::OptionString$new(
                            "a5",
                            NULL),
                        jmvcore::OptionString$new(
                            "a6",
                            NULL),
                        jmvcore::OptionString$new(
                            "a7",
                            NULL),
                        jmvcore::OptionString$new(
                            "a8",
                            NULL),
                        jmvcore::OptionString$new(
                            "c1",
                            NULL),
                        jmvcore::OptionString$new(
                            "c2",
                            NULL),
                        jmvcore::OptionString$new(
                            "c3",
                            NULL),
                        jmvcore::OptionString$new(
                            "c4",
                            NULL),
                        jmvcore::OptionString$new(
                            "c5",
                            NULL),
                        jmvcore::OptionString$new(
                            "c6",
                            NULL),
                        jmvcore::OptionString$new(
                            "c7",
                            NULL),
                        jmvcore::OptionString$new(
                            "c8",
                            NULL))),
                hidden=TRUE)
            private$..pars_nominal_9 <- jmvcore::OptionArray$new(
                "pars_nominal_9",
                pars_nominal_9,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_nominal_9",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a1",
                            NULL),
                        jmvcore::OptionString$new(
                            "a2",
                            NULL),
                        jmvcore::OptionString$new(
                            "a3",
                            NULL),
                        jmvcore::OptionString$new(
                            "a4",
                            NULL),
                        jmvcore::OptionString$new(
                            "a5",
                            NULL),
                        jmvcore::OptionString$new(
                            "a6",
                            NULL),
                        jmvcore::OptionString$new(
                            "a7",
                            NULL),
                        jmvcore::OptionString$new(
                            "a8",
                            NULL),
                        jmvcore::OptionString$new(
                            "a9",
                            NULL),
                        jmvcore::OptionString$new(
                            "c1",
                            NULL),
                        jmvcore::OptionString$new(
                            "c2",
                            NULL),
                        jmvcore::OptionString$new(
                            "c3",
                            NULL),
                        jmvcore::OptionString$new(
                            "c4",
                            NULL),
                        jmvcore::OptionString$new(
                            "c5",
                            NULL),
                        jmvcore::OptionString$new(
                            "c6",
                            NULL),
                        jmvcore::OptionString$new(
                            "c7",
                            NULL),
                        jmvcore::OptionString$new(
                            "c8",
                            NULL),
                        jmvcore::OptionString$new(
                            "c9",
                            NULL))),
                hidden=TRUE)
            private$..pars_nominal_10 <- jmvcore::OptionArray$new(
                "pars_nominal_10",
                pars_nominal_10,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_nominal_10",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a1",
                            NULL),
                        jmvcore::OptionString$new(
                            "a2",
                            NULL),
                        jmvcore::OptionString$new(
                            "a3",
                            NULL),
                        jmvcore::OptionString$new(
                            "a4",
                            NULL),
                        jmvcore::OptionString$new(
                            "a5",
                            NULL),
                        jmvcore::OptionString$new(
                            "a6",
                            NULL),
                        jmvcore::OptionString$new(
                            "a7",
                            NULL),
                        jmvcore::OptionString$new(
                            "a8",
                            NULL),
                        jmvcore::OptionString$new(
                            "a9",
                            NULL),
                        jmvcore::OptionString$new(
                            "a10",
                            NULL),
                        jmvcore::OptionString$new(
                            "c1",
                            NULL),
                        jmvcore::OptionString$new(
                            "c2",
                            NULL),
                        jmvcore::OptionString$new(
                            "c3",
                            NULL),
                        jmvcore::OptionString$new(
                            "c4",
                            NULL),
                        jmvcore::OptionString$new(
                            "c5",
                            NULL),
                        jmvcore::OptionString$new(
                            "c6",
                            NULL),
                        jmvcore::OptionString$new(
                            "c7",
                            NULL),
                        jmvcore::OptionString$new(
                            "c8",
                            NULL),
                        jmvcore::OptionString$new(
                            "c9",
                            NULL),
                        jmvcore::OptionString$new(
                            "c10",
                            NULL))),
                hidden=TRUE)
            private$..pars_ggum_2 <- jmvcore::OptionArray$new(
                "pars_ggum_2",
                pars_ggum_2,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ggum_2",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "alpha",
                            NULL),
                        jmvcore::OptionString$new(
                            "delta",
                            NULL),
                        jmvcore::OptionString$new(
                            "t1",
                            NULL))),
                hidden=TRUE)
            private$..pars_ggum_3 <- jmvcore::OptionArray$new(
                "pars_ggum_3",
                pars_ggum_3,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ggum_3",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "alpha",
                            NULL),
                        jmvcore::OptionString$new(
                            "delta",
                            NULL),
                        jmvcore::OptionString$new(
                            "t1",
                            NULL),
                        jmvcore::OptionString$new(
                            "t2",
                            NULL))),
                hidden=TRUE)
            private$..pars_ggum_4 <- jmvcore::OptionArray$new(
                "pars_ggum_4",
                pars_ggum_4,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ggum_4",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "alpha",
                            NULL),
                        jmvcore::OptionString$new(
                            "delta",
                            NULL),
                        jmvcore::OptionString$new(
                            "t1",
                            NULL),
                        jmvcore::OptionString$new(
                            "t2",
                            NULL),
                        jmvcore::OptionString$new(
                            "t3",
                            NULL))),
                hidden=TRUE)
            private$..pars_ggum_5 <- jmvcore::OptionArray$new(
                "pars_ggum_5",
                pars_ggum_5,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ggum_5",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "alpha",
                            NULL),
                        jmvcore::OptionString$new(
                            "delta",
                            NULL),
                        jmvcore::OptionString$new(
                            "t1",
                            NULL),
                        jmvcore::OptionString$new(
                            "t2",
                            NULL),
                        jmvcore::OptionString$new(
                            "t3",
                            NULL),
                        jmvcore::OptionString$new(
                            "t4",
                            NULL))),
                hidden=TRUE)
            private$..pars_ggum_6 <- jmvcore::OptionArray$new(
                "pars_ggum_6",
                pars_ggum_6,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ggum_6",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "alpha",
                            NULL),
                        jmvcore::OptionString$new(
                            "delta",
                            NULL),
                        jmvcore::OptionString$new(
                            "t1",
                            NULL),
                        jmvcore::OptionString$new(
                            "t2",
                            NULL),
                        jmvcore::OptionString$new(
                            "t3",
                            NULL),
                        jmvcore::OptionString$new(
                            "t4",
                            NULL),
                        jmvcore::OptionString$new(
                            "t5",
                            NULL))),
                hidden=TRUE)
            private$..pars_ggum_7 <- jmvcore::OptionArray$new(
                "pars_ggum_7",
                pars_ggum_7,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ggum_7",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "alpha",
                            NULL),
                        jmvcore::OptionString$new(
                            "delta",
                            NULL),
                        jmvcore::OptionString$new(
                            "t1",
                            NULL),
                        jmvcore::OptionString$new(
                            "t2",
                            NULL),
                        jmvcore::OptionString$new(
                            "t3",
                            NULL),
                        jmvcore::OptionString$new(
                            "t4",
                            NULL),
                        jmvcore::OptionString$new(
                            "t5",
                            NULL),
                        jmvcore::OptionString$new(
                            "t6",
                            NULL))),
                hidden=TRUE)
            private$..pars_ggum_8 <- jmvcore::OptionArray$new(
                "pars_ggum_8",
                pars_ggum_8,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ggum_8",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "alpha",
                            NULL),
                        jmvcore::OptionString$new(
                            "delta",
                            NULL),
                        jmvcore::OptionString$new(
                            "t1",
                            NULL),
                        jmvcore::OptionString$new(
                            "t2",
                            NULL),
                        jmvcore::OptionString$new(
                            "t3",
                            NULL),
                        jmvcore::OptionString$new(
                            "t4",
                            NULL),
                        jmvcore::OptionString$new(
                            "t5",
                            NULL),
                        jmvcore::OptionString$new(
                            "t6",
                            NULL),
                        jmvcore::OptionString$new(
                            "t7",
                            NULL))),
                hidden=TRUE)
            private$..pars_ggum_9 <- jmvcore::OptionArray$new(
                "pars_ggum_9",
                pars_ggum_9,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ggum_9",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "alpha",
                            NULL),
                        jmvcore::OptionString$new(
                            "delta",
                            NULL),
                        jmvcore::OptionString$new(
                            "t1",
                            NULL),
                        jmvcore::OptionString$new(
                            "t2",
                            NULL),
                        jmvcore::OptionString$new(
                            "t3",
                            NULL),
                        jmvcore::OptionString$new(
                            "t4",
                            NULL),
                        jmvcore::OptionString$new(
                            "t5",
                            NULL),
                        jmvcore::OptionString$new(
                            "t6",
                            NULL),
                        jmvcore::OptionString$new(
                            "t7",
                            NULL),
                        jmvcore::OptionString$new(
                            "t8",
                            NULL))),
                hidden=TRUE)
            private$..pars_ggum_10 <- jmvcore::OptionArray$new(
                "pars_ggum_10",
                pars_ggum_10,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ggum_10",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "alpha",
                            NULL),
                        jmvcore::OptionString$new(
                            "delta",
                            NULL),
                        jmvcore::OptionString$new(
                            "t1",
                            NULL),
                        jmvcore::OptionString$new(
                            "t2",
                            NULL),
                        jmvcore::OptionString$new(
                            "t3",
                            NULL),
                        jmvcore::OptionString$new(
                            "t4",
                            NULL),
                        jmvcore::OptionString$new(
                            "t5",
                            NULL),
                        jmvcore::OptionString$new(
                            "t6",
                            NULL),
                        jmvcore::OptionString$new(
                            "t7",
                            NULL),
                        jmvcore::OptionString$new(
                            "t8",
                            NULL),
                        jmvcore::OptionString$new(
                            "t9",
                            NULL))),
                hidden=TRUE)
            private$..pars_ghcm_2 <- jmvcore::OptionArray$new(
                "pars_ghcm_2",
                pars_ghcm_2,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ghcm_2",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho1",
                            NULL))),
                hidden=TRUE)
            private$..pars_ghcm_3 <- jmvcore::OptionArray$new(
                "pars_ghcm_3",
                pars_ghcm_3,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ghcm_3",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho1",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho2",
                            NULL))),
                hidden=TRUE)
            private$..pars_ghcm_4 <- jmvcore::OptionArray$new(
                "pars_ghcm_4",
                pars_ghcm_4,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ghcm_4",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho1",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho2",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho3",
                            NULL))),
                hidden=TRUE)
            private$..pars_ghcm_5 <- jmvcore::OptionArray$new(
                "pars_ghcm_5",
                pars_ghcm_5,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ghcm_5",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho1",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho2",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho3",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho4",
                            NULL))),
                hidden=TRUE)
            private$..pars_ghcm_6 <- jmvcore::OptionArray$new(
                "pars_ghcm_6",
                pars_ghcm_6,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ghcm_6",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho1",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho2",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho3",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho4",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho5",
                            NULL))),
                hidden=TRUE)
            private$..pars_ghcm_7 <- jmvcore::OptionArray$new(
                "pars_ghcm_7",
                pars_ghcm_7,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ghcm_7",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho1",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho2",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho3",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho4",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho5",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho6",
                            NULL))),
                hidden=TRUE)
            private$..pars_ghcm_8 <- jmvcore::OptionArray$new(
                "pars_ghcm_8",
                pars_ghcm_8,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ghcm_8",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho1",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho2",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho3",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho4",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho5",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho6",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho7",
                            NULL))),
                hidden=TRUE)
            private$..pars_ghcm_9 <- jmvcore::OptionArray$new(
                "pars_ghcm_9",
                pars_ghcm_9,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ghcm_9",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho1",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho2",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho3",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho4",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho5",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho6",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho7",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho8",
                            NULL))),
                hidden=TRUE)
            private$..pars_ghcm_10 <- jmvcore::OptionArray$new(
                "pars_ghcm_10",
                pars_ghcm_10,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ghcm_10",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho1",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho2",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho3",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho4",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho5",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho6",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho7",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho8",
                            NULL),
                        jmvcore::OptionString$new(
                            "rho9",
                            NULL))),
                hidden=TRUE)
            private$..pars_ULL_2 <- jmvcore::OptionArray$new(
                "pars_ULL_2",
                pars_ULL_2,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ULL_2",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL))),
                hidden=TRUE)
            private$..pars_ULL_3 <- jmvcore::OptionArray$new(
                "pars_ULL_3",
                pars_ULL_3,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ULL_3",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL))),
                hidden=TRUE)
            private$..pars_ULL_4 <- jmvcore::OptionArray$new(
                "pars_ULL_4",
                pars_ULL_4,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ULL_4",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL))),
                hidden=TRUE)
            private$..pars_ULL_5 <- jmvcore::OptionArray$new(
                "pars_ULL_5",
                pars_ULL_5,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ULL_5",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL),
                        jmvcore::OptionString$new(
                            "b4",
                            NULL))),
                hidden=TRUE)
            private$..pars_ULL_6 <- jmvcore::OptionArray$new(
                "pars_ULL_6",
                pars_ULL_6,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ULL_6",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL),
                        jmvcore::OptionString$new(
                            "b4",
                            NULL),
                        jmvcore::OptionString$new(
                            "b5",
                            NULL))),
                hidden=TRUE)
            private$..pars_ULL_7 <- jmvcore::OptionArray$new(
                "pars_ULL_7",
                pars_ULL_7,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ULL_7",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL),
                        jmvcore::OptionString$new(
                            "b4",
                            NULL),
                        jmvcore::OptionString$new(
                            "b5",
                            NULL),
                        jmvcore::OptionString$new(
                            "b6",
                            NULL))),
                hidden=TRUE)
            private$..pars_ULL_8 <- jmvcore::OptionArray$new(
                "pars_ULL_8",
                pars_ULL_8,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ULL_8",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL),
                        jmvcore::OptionString$new(
                            "b4",
                            NULL),
                        jmvcore::OptionString$new(
                            "b5",
                            NULL),
                        jmvcore::OptionString$new(
                            "b6",
                            NULL),
                        jmvcore::OptionString$new(
                            "b7",
                            NULL))),
                hidden=TRUE)
            private$..pars_ULL_9 <- jmvcore::OptionArray$new(
                "pars_ULL_9",
                pars_ULL_9,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ULL_9",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL),
                        jmvcore::OptionString$new(
                            "b4",
                            NULL),
                        jmvcore::OptionString$new(
                            "b5",
                            NULL),
                        jmvcore::OptionString$new(
                            "b6",
                            NULL),
                        jmvcore::OptionString$new(
                            "b7",
                            NULL),
                        jmvcore::OptionString$new(
                            "b8",
                            NULL))),
                hidden=TRUE)
            private$..pars_ULL_10 <- jmvcore::OptionArray$new(
                "pars_ULL_10",
                pars_ULL_10,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_ULL_10",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "b1",
                            NULL),
                        jmvcore::OptionString$new(
                            "b2",
                            NULL),
                        jmvcore::OptionString$new(
                            "b3",
                            NULL),
                        jmvcore::OptionString$new(
                            "b4",
                            NULL),
                        jmvcore::OptionString$new(
                            "b5",
                            NULL),
                        jmvcore::OptionString$new(
                            "b6",
                            NULL),
                        jmvcore::OptionString$new(
                            "b7",
                            NULL),
                        jmvcore::OptionString$new(
                            "b8",
                            NULL),
                        jmvcore::OptionString$new(
                            "b9",
                            NULL))),
                hidden=TRUE)
            private$..pars_Rasch_si <- jmvcore::OptionArray$new(
                "pars_Rasch_si",
                pars_Rasch_si,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_Rasch_si",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "d",
                            NULL))),
                hidden=TRUE)
            private$..pars_2PL_si <- jmvcore::OptionArray$new(
                "pars_2PL_si",
                pars_2PL_si,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_2PL_si",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d",
                            NULL))),
                hidden=TRUE)
            private$..pars_3PL_si <- jmvcore::OptionArray$new(
                "pars_3PL_si",
                pars_3PL_si,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_3PL_si",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d",
                            NULL),
                        jmvcore::OptionString$new(
                            "g",
                            NULL))),
                hidden=TRUE)
            private$..pars_3PLu_si <- jmvcore::OptionArray$new(
                "pars_3PLu_si",
                pars_3PLu_si,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_3PLu_si",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d",
                            NULL),
                        jmvcore::OptionString$new(
                            "u",
                            NULL))),
                hidden=TRUE)
            private$..pars_4PL_si <- jmvcore::OptionArray$new(
                "pars_4PL_si",
                pars_4PL_si,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_4PL_si",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d",
                            NULL),
                        jmvcore::OptionString$new(
                            "g",
                            NULL),
                        jmvcore::OptionString$new(
                            "u",
                            NULL))),
                hidden=TRUE)
            private$..pars_5PL_si <- jmvcore::OptionArray$new(
                "pars_5PL_si",
                pars_5PL_si,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_5PL_si",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d",
                            NULL),
                        jmvcore::OptionString$new(
                            "g",
                            NULL),
                        jmvcore::OptionString$new(
                            "u",
                            NULL),
                        jmvcore::OptionString$new(
                            "logS",
                            NULL))),
                hidden=TRUE)
            private$..pars_graded_si_2 <- jmvcore::OptionArray$new(
                "pars_graded_si_2",
                pars_graded_si_2,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_graded_si_2",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL))),
                hidden=TRUE)
            private$..pars_graded_si_3 <- jmvcore::OptionArray$new(
                "pars_graded_si_3",
                pars_graded_si_3,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_graded_si_3",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL))),
                hidden=TRUE)
            private$..pars_graded_si_4 <- jmvcore::OptionArray$new(
                "pars_graded_si_4",
                pars_graded_si_4,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_graded_si_4",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL))),
                hidden=TRUE)
            private$..pars_graded_si_5 <- jmvcore::OptionArray$new(
                "pars_graded_si_5",
                pars_graded_si_5,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_graded_si_5",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d4",
                            NULL))),
                hidden=TRUE)
            private$..pars_graded_si_6 <- jmvcore::OptionArray$new(
                "pars_graded_si_6",
                pars_graded_si_6,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_graded_si_6",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d4",
                            NULL),
                        jmvcore::OptionString$new(
                            "d5",
                            NULL))),
                hidden=TRUE)
            private$..pars_graded_si_7 <- jmvcore::OptionArray$new(
                "pars_graded_si_7",
                pars_graded_si_7,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_graded_si_7",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d4",
                            NULL),
                        jmvcore::OptionString$new(
                            "d5",
                            NULL),
                        jmvcore::OptionString$new(
                            "d6",
                            NULL))),
                hidden=TRUE)
            private$..pars_graded_si_8 <- jmvcore::OptionArray$new(
                "pars_graded_si_8",
                pars_graded_si_8,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_graded_si_8",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d4",
                            NULL),
                        jmvcore::OptionString$new(
                            "d5",
                            NULL),
                        jmvcore::OptionString$new(
                            "d6",
                            NULL),
                        jmvcore::OptionString$new(
                            "d7",
                            NULL))),
                hidden=TRUE)
            private$..pars_graded_si_9 <- jmvcore::OptionArray$new(
                "pars_graded_si_9",
                pars_graded_si_9,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_graded_si_9",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d4",
                            NULL),
                        jmvcore::OptionString$new(
                            "d5",
                            NULL),
                        jmvcore::OptionString$new(
                            "d6",
                            NULL),
                        jmvcore::OptionString$new(
                            "d7",
                            NULL),
                        jmvcore::OptionString$new(
                            "d8",
                            NULL))),
                hidden=TRUE)
            private$..pars_graded_si_10 <- jmvcore::OptionArray$new(
                "pars_graded_si_10",
                pars_graded_si_10,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_graded_si_10",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d4",
                            NULL),
                        jmvcore::OptionString$new(
                            "d5",
                            NULL),
                        jmvcore::OptionString$new(
                            "d6",
                            NULL),
                        jmvcore::OptionString$new(
                            "d7",
                            NULL),
                        jmvcore::OptionString$new(
                            "d8",
                            NULL),
                        jmvcore::OptionString$new(
                            "d9",
                            NULL))),
                hidden=TRUE)
            private$..pars_gpcmIRT_si_2 <- jmvcore::OptionArray$new(
                "pars_gpcmIRT_si_2",
                pars_gpcmIRT_si_2,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_gpcmIRT_si_2",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL))),
                hidden=TRUE)
            private$..pars_gpcmIRT_si_3 <- jmvcore::OptionArray$new(
                "pars_gpcmIRT_si_3",
                pars_gpcmIRT_si_3,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_gpcmIRT_si_3",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL))),
                hidden=TRUE)
            private$..pars_gpcmIRT_si_4 <- jmvcore::OptionArray$new(
                "pars_gpcmIRT_si_4",
                pars_gpcmIRT_si_4,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_gpcmIRT_si_4",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL))),
                hidden=TRUE)
            private$..pars_gpcmIRT_si_5 <- jmvcore::OptionArray$new(
                "pars_gpcmIRT_si_5",
                pars_gpcmIRT_si_5,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_gpcmIRT_si_5",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d4",
                            NULL))),
                hidden=TRUE)
            private$..pars_gpcmIRT_si_6 <- jmvcore::OptionArray$new(
                "pars_gpcmIRT_si_6",
                pars_gpcmIRT_si_6,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_gpcmIRT_si_6",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d4",
                            NULL),
                        jmvcore::OptionString$new(
                            "d5",
                            NULL))),
                hidden=TRUE)
            private$..pars_gpcmIRT_si_7 <- jmvcore::OptionArray$new(
                "pars_gpcmIRT_si_7",
                pars_gpcmIRT_si_7,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_gpcmIRT_si_7",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d4",
                            NULL),
                        jmvcore::OptionString$new(
                            "d5",
                            NULL),
                        jmvcore::OptionString$new(
                            "d6",
                            NULL))),
                hidden=TRUE)
            private$..pars_gpcmIRT_si_8 <- jmvcore::OptionArray$new(
                "pars_gpcmIRT_si_8",
                pars_gpcmIRT_si_8,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_gpcmIRT_si_8",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d4",
                            NULL),
                        jmvcore::OptionString$new(
                            "d5",
                            NULL),
                        jmvcore::OptionString$new(
                            "d6",
                            NULL),
                        jmvcore::OptionString$new(
                            "d7",
                            NULL))),
                hidden=TRUE)
            private$..pars_gpcmIRT_si_9 <- jmvcore::OptionArray$new(
                "pars_gpcmIRT_si_9",
                pars_gpcmIRT_si_9,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_gpcmIRT_si_9",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d4",
                            NULL),
                        jmvcore::OptionString$new(
                            "d5",
                            NULL),
                        jmvcore::OptionString$new(
                            "d6",
                            NULL),
                        jmvcore::OptionString$new(
                            "d7",
                            NULL),
                        jmvcore::OptionString$new(
                            "d8",
                            NULL))),
                hidden=TRUE)
            private$..pars_gpcmIRT_si_10 <- jmvcore::OptionArray$new(
                "pars_gpcmIRT_si_10",
                pars_gpcmIRT_si_10,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_gpcmIRT_si_10",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d4",
                            NULL),
                        jmvcore::OptionString$new(
                            "d5",
                            NULL),
                        jmvcore::OptionString$new(
                            "d6",
                            NULL),
                        jmvcore::OptionString$new(
                            "d7",
                            NULL),
                        jmvcore::OptionString$new(
                            "d8",
                            NULL),
                        jmvcore::OptionString$new(
                            "d9",
                            NULL))),
                hidden=TRUE)
            private$..pars_nominal_si_2 <- jmvcore::OptionArray$new(
                "pars_nominal_si_2",
                pars_nominal_si_2,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_nominal_si_2",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL))),
                hidden=TRUE)
            private$..pars_nominal_si_3 <- jmvcore::OptionArray$new(
                "pars_nominal_si_3",
                pars_nominal_si_3,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_nominal_si_3",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL))),
                hidden=TRUE)
            private$..pars_nominal_si_4 <- jmvcore::OptionArray$new(
                "pars_nominal_si_4",
                pars_nominal_si_4,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_nominal_si_4",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak1",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL))),
                hidden=TRUE)
            private$..pars_nominal_si_5 <- jmvcore::OptionArray$new(
                "pars_nominal_si_5",
                pars_nominal_si_5,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_nominal_si_5",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak1",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak2",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d4",
                            NULL))),
                hidden=TRUE)
            private$..pars_nominal_si_6 <- jmvcore::OptionArray$new(
                "pars_nominal_si_6",
                pars_nominal_si_6,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_nominal_si_6",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak1",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak2",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak3",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak4",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d4",
                            NULL),
                        jmvcore::OptionString$new(
                            "d5",
                            NULL))),
                hidden=TRUE)
            private$..pars_nominal_si_7 <- jmvcore::OptionArray$new(
                "pars_nominal_si_7",
                pars_nominal_si_7,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_nominal_si_7",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak1",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak2",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak3",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak4",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak5",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d4",
                            NULL),
                        jmvcore::OptionString$new(
                            "d5",
                            NULL),
                        jmvcore::OptionString$new(
                            "d6",
                            NULL))),
                hidden=TRUE)
            private$..pars_nominal_si_8 <- jmvcore::OptionArray$new(
                "pars_nominal_si_8",
                pars_nominal_si_8,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_nominal_si_8",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak1",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak2",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak3",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak4",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak5",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak6",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d4",
                            NULL),
                        jmvcore::OptionString$new(
                            "d5",
                            NULL),
                        jmvcore::OptionString$new(
                            "d6",
                            NULL),
                        jmvcore::OptionString$new(
                            "d7",
                            NULL))),
                hidden=TRUE)
            private$..pars_nominal_si_9 <- jmvcore::OptionArray$new(
                "pars_nominal_si_9",
                pars_nominal_si_9,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_nominal_si_9",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak1",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak2",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak3",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak4",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak5",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak6",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak7",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d4",
                            NULL),
                        jmvcore::OptionString$new(
                            "d5",
                            NULL),
                        jmvcore::OptionString$new(
                            "d6",
                            NULL),
                        jmvcore::OptionString$new(
                            "d7",
                            NULL),
                        jmvcore::OptionString$new(
                            "d8",
                            NULL))),
                hidden=TRUE)
            private$..pars_nominal_si_10 <- jmvcore::OptionArray$new(
                "pars_nominal_si_10",
                pars_nominal_si_10,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "pars_nominal_si_10",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "item",
                            NULL),
                        jmvcore::OptionString$new(
                            "a",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak1",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak2",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak3",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak4",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak5",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak6",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak7",
                            NULL),
                        jmvcore::OptionString$new(
                            "ak8",
                            NULL),
                        jmvcore::OptionString$new(
                            "d1",
                            NULL),
                        jmvcore::OptionString$new(
                            "d2",
                            NULL),
                        jmvcore::OptionString$new(
                            "d3",
                            NULL),
                        jmvcore::OptionString$new(
                            "d4",
                            NULL),
                        jmvcore::OptionString$new(
                            "d5",
                            NULL),
                        jmvcore::OptionString$new(
                            "d6",
                            NULL),
                        jmvcore::OptionString$new(
                            "d7",
                            NULL),
                        jmvcore::OptionString$new(
                            "d8",
                            NULL),
                        jmvcore::OptionString$new(
                            "d9",
                            NULL))),
                hidden=TRUE)
            private$..std_loadings <- jmvcore::OptionBool$new(
                "std_loadings",
                std_loadings,
                default=FALSE,
                hidden=TRUE)
            private$..emp_range <- jmvcore::OptionBool$new(
                "emp_range",
                emp_range,
                default=FALSE)
            private$..emp_method <- jmvcore::OptionList$new(
                "emp_method",
                emp_method,
                options=list(
                    "total",
                    "eap"),
                default="eap")
            private$..emp_clip <- jmvcore::OptionNumber$new(
                "emp_clip",
                emp_clip,
                min=0,
                max=0.99,
                default=0.3)
            private$..thr_equi <- jmvcore::OptionBool$new(
                "thr_equi",
                thr_equi,
                default=FALSE,
                hidden=TRUE)
            private$..thr_items <- jmvcore::OptionVariables$new(
                "thr_items",
                thr_items,
                default=list(),
                hidden=TRUE)
            private$..gen_difficulty <- jmvcore::OptionBool$new(
                "gen_difficulty",
                gen_difficulty,
                default=FALSE,
                hidden=TRUE)
            private$..ideal_location <- jmvcore::OptionBool$new(
                "ideal_location",
                ideal_location,
                default=FALSE,
                hidden=TRUE)
            private$..nested_compact <- jmvcore::OptionBool$new(
                "nested_compact",
                nested_compact,
                default=FALSE,
                hidden=TRUE)
            private$..ab_scatter <- jmvcore::OptionBool$new(
                "ab_scatter",
                ab_scatter,
                default=FALSE,
                hidden=TRUE)
            private$..wright_map <- jmvcore::OptionBool$new(
                "wright_map",
                wright_map,
                default=FALSE,
                hidden=TRUE)
            private$..guttman <- jmvcore::OptionBool$new(
                "guttman",
                guttman,
                default=FALSE,
                hidden=TRUE)
            private$..modal_plot <- jmvcore::OptionBool$new(
                "modal_plot",
                modal_plot,
                default=FALSE,
                hidden=TRUE)
            private$..asymptote <- jmvcore::OptionList$new(
                "asymptote",
                asymptote,
                options=list(
                    "lower",
                    "upper"),
                default="lower")
            private$..factor_scores <- jmvcore::OptionOutput$new(
                "factor_scores")
            private$..save_fscores_method <- jmvcore::OptionList$new(
                "save_fscores_method",
                save_fscores_method,
                options=list(
                    "none",
                    "EAP",
                    "MAP",
                    "ML",
                    "WML"),
                default="none",
                hidden=TRUE)
            private$..fscores_method <- jmvcore::OptionList$new(
                "fscores_method",
                fscores_method,
                options=list(
                    "EAP",
                    "MAP",
                    "ML",
                    "WML",
                    "EAPsum"),
                default="EAP",
                hidden=TRUE)
            private$..expected_test <- jmvcore::OptionOutput$new(
                "expected_test")
            private$..expected_item <- jmvcore::OptionOutput$new(
                "expected_item")
            private$..exp_items <- jmvcore::OptionVariables$new(
                "exp_items",
                exp_items,
                default=list(),
                hidden=TRUE)
            private$..aberrant_flag <- jmvcore::OptionOutput$new(
                "aberrant_flag")
            private$..bl_cutoff_on <- jmvcore::OptionBool$new(
                "bl_cutoff_on",
                bl_cutoff_on,
                default=FALSE,
                hidden=TRUE)
            private$..bl_cutoff <- jmvcore::OptionNumber$new(
                "bl_cutoff",
                bl_cutoff,
                default=0,
                min=0,
                hidden=TRUE)
            private$..borderline_flag <- jmvcore::OptionOutput$new(
                "borderline_flag")
            private$..person_fit <- jmvcore::OptionOutput$new(
                "person_fit")
            private$..eq_direction <- jmvcore::OptionList$new(
                "eq_direction",
                eq_direction,
                options=list(
                    "first",
                    "second"),
                default="first")
            private$..eq_anchor_mode <- jmvcore::OptionList$new(
                "eq_anchor_mode",
                eq_anchor_mode,
                options=list(
                    "common",
                    "custom"),
                default="common")
            private$..eq_anchors <- jmvcore::OptionVariables$new(
                "eq_anchors",
                eq_anchors,
                default=list())
            private$..eq_form <- jmvcore::OptionVariable$new(
                "eq_form",
                eq_form,
                default=NULL,
                suggested=list(
                    "nominal"),
                permitted=list(
                    "factor"))
            private$..eq_m_sl <- jmvcore::OptionBool$new(
                "eq_m_sl",
                eq_m_sl,
                default=TRUE)
            private$..eq_m_hb <- jmvcore::OptionBool$new(
                "eq_m_hb",
                eq_m_hb,
                default=FALSE)
            private$..eq_m_mm <- jmvcore::OptionBool$new(
                "eq_m_mm",
                eq_m_mm,
                default=FALSE)
            private$..eq_m_ms <- jmvcore::OptionBool$new(
                "eq_m_ms",
                eq_m_ms,
                default=FALSE)
            private$..eq_m_mg <- jmvcore::OptionBool$new(
                "eq_m_mg",
                eq_m_mg,
                default=FALSE)
            private$..eq_sym_sl <- jmvcore::OptionBool$new(
                "eq_sym_sl",
                eq_sym_sl,
                default=FALSE)
            private$..eq_sym_hb <- jmvcore::OptionBool$new(
                "eq_sym_hb",
                eq_sym_hb,
                default=FALSE)
            private$..eq_anchor_tab <- jmvcore::OptionBool$new(
                "eq_anchor_tab",
                eq_anchor_tab,
                default=FALSE)
            private$..eq_tse <- jmvcore::OptionBool$new(
                "eq_tse",
                eq_tse,
                default=FALSE)
            private$..eq_ose <- jmvcore::OptionBool$new(
                "eq_ose",
                eq_ose,
                default=FALSE)
            private$..eq_plot_info <- jmvcore::OptionBool$new(
                "eq_plot_info",
                eq_plot_info,
                default=FALSE)
            private$..eq_plot_drift <- jmvcore::OptionBool$new(
                "eq_plot_drift",
                eq_plot_drift,
                default=FALSE)
            private$..eq_info_items <- jmvcore::OptionList$new(
                "eq_info_items",
                eq_info_items,
                options=list(
                    "all",
                    "anchors"),
                default="all")
            private$..eq_theta <- jmvcore::OptionOutput$new(
                "eq_theta")
            private$..eq_score <- jmvcore::OptionOutput$new(
                "eq_score")
            private$..eq_true <- jmvcore::OptionOutput$new(
                "eq_true")
            private$..eq_name1 <- jmvcore::OptionString$new(
                "eq_name1",
                eq_name1,
                default="")
            private$..eq_name2 <- jmvcore::OptionString$new(
                "eq_name2",
                eq_name2,
                default="")

            self$.addOption(private$..items)
            self$.addOption(private$..itemtype)
            self$.addOption(private$..altitemtype)
            self$.addOption(private$..altasymptote)
            self$.addOption(private$..comparison)
            self$.addOption(private$..delta_based)
            self$.addOption(private$..nn_itemtype)
            self$.addOption(private$..nn_asymptote)
            self$.addOption(private$..relfit)
            self$.addOption(private$..plot_items)
            self$.addOption(private$..plot_items_set)
            self$.addOption(private$..facet_items)
            self$.addOption(private$..facet_cats)
            self$.addOption(private$..item_label)
            self$.addOption(private$..plot_range)
            self$.addOption(private$..plot_theta_l)
            self$.addOption(private$..plot_theta_u)
            self$.addOption(private$..fit_items)
            self$.addOption(private$..iic)
            self$.addOption(private$..cic)
            self$.addOption(private$..icc)
            self$.addOption(private$..ccc)
            self$.addOption(private$..tcc)
            self$.addOption(private$..occ)
            self$.addOption(private$..scc)
            self$.addOption(private$..scc_facet)
            self$.addOption(private$..pid)
            self$.addOption(private$..tic)
            self$.addOption(private$..tic_se)
            self$.addOption(private$..rxx)
            self$.addOption(private$..theta_dist)
            self$.addOption(private$..areainfo)
            self$.addOption(private$..areainfo_l)
            self$.addOption(private$..areainfo_u)
            self$.addOption(private$..info_loss)
            self$.addOption(private$..loss_items)
            self$.addOption(private$..distractor_info)
            self$.addOption(private$..fit)
            self$.addOption(private$..rmsea_ci)
            self$.addOption(private$..test_fit_curve)
            self$.addOption(private$..test_fit_plot)
            self$.addOption(private$..itemfit)
            self$.addOption(private$..item_fit_plot)
            self$.addOption(private$..cat_fit_plot)
            self$.addOption(private$..catfit_facet)
            self$.addOption(private$..fit_adjust)
            self$.addOption(private$..ld_chisq)
            self$.addOption(private$..ld_g2)
            self$.addOption(private$..ld_adjust)
            self$.addOption(private$..ld_corr)
            self$.addOption(private$..ld_hide)
            self$.addOption(private$..ld_hide_value)
            self$.addOption(private$..estimator)
            self$.addOption(private$..iter)
            self$.addOption(private$..tol)
            self$.addOption(private$..optimizer)
            self$.addOption(private$..accelerate)
            self$.addOption(private$..maxquad)
            self$.addOption(private$..fit_bins)
            self$.addOption(private$..pf_stat)
            self$.addOption(private$..flag_stat)
            self$.addOption(private$..flag_rule)
            self$.addOption(private$..flag_level)
            self$.addOption(private$..flag_user)
            self$.addOption(private$..prf_on)
            self$.addOption(private$..prf_bands)
            self$.addOption(private$..guess_adv)
            self$.addOption(private$..pf_plot)
            self$.addOption(private$..examinee_id)
            self$.addOption(private$..examinee_value)
            self$.addOption(private$..guess_mode)
            self$.addOption(private$..guess_scores)
            self$.addOption(private$..plot_timer)
            self$.addOption(private$..coef_ci)
            self$.addOption(private$..coef_se)
            self$.addOption(private$..ci_level)
            self$.addOption(private$..seed)
            self$.addOption(private$..se_type)
            self$.addOption(private$..dentype)
            self$.addOption(private$..davidian)
            self$.addOption(private$..parameterization)
            self$.addOption(private$..restrict_grsm)
            self$.addOption(private$..restrict_rsm)
            self$.addOption(private$..restrict_pcm)
            self$.addOption(private$..restrict_gum)
            self$.addOption(private$..restrict_hcm)
            self$.addOption(private$..show_ak)
            self$.addOption(private$..use_theta)
            self$.addOption(private$..known_theta)
            self$.addOption(private$..use_fixed)
            self$.addOption(private$..fixed_mode)
            self$.addOption(private$..use_nested)
            self$.addOption(private$..key_table)
            self$.addOption(private$..latent_pars)
            self$.addOption(private$..latent_mean)
            self$.addOption(private$..latent_var)
            self$.addOption(private$..pars_ncat)
            self$.addOption(private$..pars_Rasch)
            self$.addOption(private$..pars_2PL)
            self$.addOption(private$..pars_3PL)
            self$.addOption(private$..pars_3PLu)
            self$.addOption(private$..pars_4PL)
            self$.addOption(private$..pars_5PL)
            self$.addOption(private$..pars_ideal)
            self$.addOption(private$..pars_graded_2)
            self$.addOption(private$..pars_graded_3)
            self$.addOption(private$..pars_graded_4)
            self$.addOption(private$..pars_graded_5)
            self$.addOption(private$..pars_graded_6)
            self$.addOption(private$..pars_graded_7)
            self$.addOption(private$..pars_graded_8)
            self$.addOption(private$..pars_graded_9)
            self$.addOption(private$..pars_graded_10)
            self$.addOption(private$..pars_gpcmIRT_2)
            self$.addOption(private$..pars_gpcmIRT_3)
            self$.addOption(private$..pars_gpcmIRT_4)
            self$.addOption(private$..pars_gpcmIRT_5)
            self$.addOption(private$..pars_gpcmIRT_6)
            self$.addOption(private$..pars_gpcmIRT_7)
            self$.addOption(private$..pars_gpcmIRT_8)
            self$.addOption(private$..pars_gpcmIRT_9)
            self$.addOption(private$..pars_gpcmIRT_10)
            self$.addOption(private$..pars_nominal_2)
            self$.addOption(private$..pars_nominal_3)
            self$.addOption(private$..pars_nominal_4)
            self$.addOption(private$..pars_nominal_5)
            self$.addOption(private$..pars_nominal_6)
            self$.addOption(private$..pars_nominal_7)
            self$.addOption(private$..pars_nominal_8)
            self$.addOption(private$..pars_nominal_9)
            self$.addOption(private$..pars_nominal_10)
            self$.addOption(private$..pars_ggum_2)
            self$.addOption(private$..pars_ggum_3)
            self$.addOption(private$..pars_ggum_4)
            self$.addOption(private$..pars_ggum_5)
            self$.addOption(private$..pars_ggum_6)
            self$.addOption(private$..pars_ggum_7)
            self$.addOption(private$..pars_ggum_8)
            self$.addOption(private$..pars_ggum_9)
            self$.addOption(private$..pars_ggum_10)
            self$.addOption(private$..pars_ghcm_2)
            self$.addOption(private$..pars_ghcm_3)
            self$.addOption(private$..pars_ghcm_4)
            self$.addOption(private$..pars_ghcm_5)
            self$.addOption(private$..pars_ghcm_6)
            self$.addOption(private$..pars_ghcm_7)
            self$.addOption(private$..pars_ghcm_8)
            self$.addOption(private$..pars_ghcm_9)
            self$.addOption(private$..pars_ghcm_10)
            self$.addOption(private$..pars_ULL_2)
            self$.addOption(private$..pars_ULL_3)
            self$.addOption(private$..pars_ULL_4)
            self$.addOption(private$..pars_ULL_5)
            self$.addOption(private$..pars_ULL_6)
            self$.addOption(private$..pars_ULL_7)
            self$.addOption(private$..pars_ULL_8)
            self$.addOption(private$..pars_ULL_9)
            self$.addOption(private$..pars_ULL_10)
            self$.addOption(private$..pars_Rasch_si)
            self$.addOption(private$..pars_2PL_si)
            self$.addOption(private$..pars_3PL_si)
            self$.addOption(private$..pars_3PLu_si)
            self$.addOption(private$..pars_4PL_si)
            self$.addOption(private$..pars_5PL_si)
            self$.addOption(private$..pars_graded_si_2)
            self$.addOption(private$..pars_graded_si_3)
            self$.addOption(private$..pars_graded_si_4)
            self$.addOption(private$..pars_graded_si_5)
            self$.addOption(private$..pars_graded_si_6)
            self$.addOption(private$..pars_graded_si_7)
            self$.addOption(private$..pars_graded_si_8)
            self$.addOption(private$..pars_graded_si_9)
            self$.addOption(private$..pars_graded_si_10)
            self$.addOption(private$..pars_gpcmIRT_si_2)
            self$.addOption(private$..pars_gpcmIRT_si_3)
            self$.addOption(private$..pars_gpcmIRT_si_4)
            self$.addOption(private$..pars_gpcmIRT_si_5)
            self$.addOption(private$..pars_gpcmIRT_si_6)
            self$.addOption(private$..pars_gpcmIRT_si_7)
            self$.addOption(private$..pars_gpcmIRT_si_8)
            self$.addOption(private$..pars_gpcmIRT_si_9)
            self$.addOption(private$..pars_gpcmIRT_si_10)
            self$.addOption(private$..pars_nominal_si_2)
            self$.addOption(private$..pars_nominal_si_3)
            self$.addOption(private$..pars_nominal_si_4)
            self$.addOption(private$..pars_nominal_si_5)
            self$.addOption(private$..pars_nominal_si_6)
            self$.addOption(private$..pars_nominal_si_7)
            self$.addOption(private$..pars_nominal_si_8)
            self$.addOption(private$..pars_nominal_si_9)
            self$.addOption(private$..pars_nominal_si_10)
            self$.addOption(private$..std_loadings)
            self$.addOption(private$..emp_range)
            self$.addOption(private$..emp_method)
            self$.addOption(private$..emp_clip)
            self$.addOption(private$..thr_equi)
            self$.addOption(private$..thr_items)
            self$.addOption(private$..gen_difficulty)
            self$.addOption(private$..ideal_location)
            self$.addOption(private$..nested_compact)
            self$.addOption(private$..ab_scatter)
            self$.addOption(private$..wright_map)
            self$.addOption(private$..guttman)
            self$.addOption(private$..modal_plot)
            self$.addOption(private$..asymptote)
            self$.addOption(private$..factor_scores)
            self$.addOption(private$..save_fscores_method)
            self$.addOption(private$..fscores_method)
            self$.addOption(private$..expected_test)
            self$.addOption(private$..expected_item)
            self$.addOption(private$..exp_items)
            self$.addOption(private$..aberrant_flag)
            self$.addOption(private$..bl_cutoff_on)
            self$.addOption(private$..bl_cutoff)
            self$.addOption(private$..borderline_flag)
            self$.addOption(private$..person_fit)
            self$.addOption(private$..eq_direction)
            self$.addOption(private$..eq_anchor_mode)
            self$.addOption(private$..eq_anchors)
            self$.addOption(private$..eq_form)
            self$.addOption(private$..eq_m_sl)
            self$.addOption(private$..eq_m_hb)
            self$.addOption(private$..eq_m_mm)
            self$.addOption(private$..eq_m_ms)
            self$.addOption(private$..eq_m_mg)
            self$.addOption(private$..eq_sym_sl)
            self$.addOption(private$..eq_sym_hb)
            self$.addOption(private$..eq_anchor_tab)
            self$.addOption(private$..eq_tse)
            self$.addOption(private$..eq_ose)
            self$.addOption(private$..eq_plot_info)
            self$.addOption(private$..eq_plot_drift)
            self$.addOption(private$..eq_info_items)
            self$.addOption(private$..eq_theta)
            self$.addOption(private$..eq_score)
            self$.addOption(private$..eq_true)
            self$.addOption(private$..eq_name1)
            self$.addOption(private$..eq_name2)
        }),
    active = list(
        items = function() private$..items$value,
        itemtype = function() private$..itemtype$value,
        altitemtype = function() private$..altitemtype$value,
        altasymptote = function() private$..altasymptote$value,
        comparison = function() private$..comparison$value,
        delta_based = function() private$..delta_based$value,
        nn_itemtype = function() private$..nn_itemtype$value,
        nn_asymptote = function() private$..nn_asymptote$value,
        relfit = function() private$..relfit$value,
        plot_items = function() private$..plot_items$value,
        plot_items_set = function() private$..plot_items_set$value,
        facet_items = function() private$..facet_items$value,
        facet_cats = function() private$..facet_cats$value,
        item_label = function() private$..item_label$value,
        plot_range = function() private$..plot_range$value,
        plot_theta_l = function() private$..plot_theta_l$value,
        plot_theta_u = function() private$..plot_theta_u$value,
        fit_items = function() private$..fit_items$value,
        iic = function() private$..iic$value,
        cic = function() private$..cic$value,
        icc = function() private$..icc$value,
        ccc = function() private$..ccc$value,
        tcc = function() private$..tcc$value,
        occ = function() private$..occ$value,
        scc = function() private$..scc$value,
        scc_facet = function() private$..scc_facet$value,
        pid = function() private$..pid$value,
        tic = function() private$..tic$value,
        tic_se = function() private$..tic_se$value,
        rxx = function() private$..rxx$value,
        theta_dist = function() private$..theta_dist$value,
        areainfo = function() private$..areainfo$value,
        areainfo_l = function() private$..areainfo_l$value,
        areainfo_u = function() private$..areainfo_u$value,
        info_loss = function() private$..info_loss$value,
        loss_items = function() private$..loss_items$value,
        distractor_info = function() private$..distractor_info$value,
        fit = function() private$..fit$value,
        rmsea_ci = function() private$..rmsea_ci$value,
        test_fit_curve = function() private$..test_fit_curve$value,
        test_fit_plot = function() private$..test_fit_plot$value,
        itemfit = function() private$..itemfit$value,
        item_fit_plot = function() private$..item_fit_plot$value,
        cat_fit_plot = function() private$..cat_fit_plot$value,
        catfit_facet = function() private$..catfit_facet$value,
        fit_adjust = function() private$..fit_adjust$value,
        ld_chisq = function() private$..ld_chisq$value,
        ld_g2 = function() private$..ld_g2$value,
        ld_adjust = function() private$..ld_adjust$value,
        ld_corr = function() private$..ld_corr$value,
        ld_hide = function() private$..ld_hide$value,
        ld_hide_value = function() private$..ld_hide_value$value,
        estimator = function() private$..estimator$value,
        iter = function() private$..iter$value,
        tol = function() private$..tol$value,
        optimizer = function() private$..optimizer$value,
        accelerate = function() private$..accelerate$value,
        maxquad = function() private$..maxquad$value,
        fit_bins = function() private$..fit_bins$value,
        pf_stat = function() private$..pf_stat$value,
        flag_stat = function() private$..flag_stat$value,
        flag_rule = function() private$..flag_rule$value,
        flag_level = function() private$..flag_level$value,
        flag_user = function() private$..flag_user$value,
        prf_on = function() private$..prf_on$value,
        prf_bands = function() private$..prf_bands$value,
        guess_adv = function() private$..guess_adv$value,
        pf_plot = function() private$..pf_plot$value,
        examinee_id = function() private$..examinee_id$value,
        examinee_value = function() private$..examinee_value$value,
        guess_mode = function() private$..guess_mode$value,
        guess_scores = function() private$..guess_scores$value,
        plot_timer = function() private$..plot_timer$value,
        coef_ci = function() private$..coef_ci$value,
        coef_se = function() private$..coef_se$value,
        ci_level = function() private$..ci_level$value,
        seed = function() private$..seed$value,
        se_type = function() private$..se_type$value,
        dentype = function() private$..dentype$value,
        davidian = function() private$..davidian$value,
        parameterization = function() private$..parameterization$value,
        restrict_grsm = function() private$..restrict_grsm$value,
        restrict_rsm = function() private$..restrict_rsm$value,
        restrict_pcm = function() private$..restrict_pcm$value,
        restrict_gum = function() private$..restrict_gum$value,
        restrict_hcm = function() private$..restrict_hcm$value,
        show_ak = function() private$..show_ak$value,
        use_theta = function() private$..use_theta$value,
        known_theta = function() private$..known_theta$value,
        use_fixed = function() private$..use_fixed$value,
        fixed_mode = function() private$..fixed_mode$value,
        use_nested = function() private$..use_nested$value,
        key_table = function() private$..key_table$value,
        latent_pars = function() private$..latent_pars$value,
        latent_mean = function() private$..latent_mean$value,
        latent_var = function() private$..latent_var$value,
        pars_ncat = function() private$..pars_ncat$value,
        pars_Rasch = function() private$..pars_Rasch$value,
        pars_2PL = function() private$..pars_2PL$value,
        pars_3PL = function() private$..pars_3PL$value,
        pars_3PLu = function() private$..pars_3PLu$value,
        pars_4PL = function() private$..pars_4PL$value,
        pars_5PL = function() private$..pars_5PL$value,
        pars_ideal = function() private$..pars_ideal$value,
        pars_graded_2 = function() private$..pars_graded_2$value,
        pars_graded_3 = function() private$..pars_graded_3$value,
        pars_graded_4 = function() private$..pars_graded_4$value,
        pars_graded_5 = function() private$..pars_graded_5$value,
        pars_graded_6 = function() private$..pars_graded_6$value,
        pars_graded_7 = function() private$..pars_graded_7$value,
        pars_graded_8 = function() private$..pars_graded_8$value,
        pars_graded_9 = function() private$..pars_graded_9$value,
        pars_graded_10 = function() private$..pars_graded_10$value,
        pars_gpcmIRT_2 = function() private$..pars_gpcmIRT_2$value,
        pars_gpcmIRT_3 = function() private$..pars_gpcmIRT_3$value,
        pars_gpcmIRT_4 = function() private$..pars_gpcmIRT_4$value,
        pars_gpcmIRT_5 = function() private$..pars_gpcmIRT_5$value,
        pars_gpcmIRT_6 = function() private$..pars_gpcmIRT_6$value,
        pars_gpcmIRT_7 = function() private$..pars_gpcmIRT_7$value,
        pars_gpcmIRT_8 = function() private$..pars_gpcmIRT_8$value,
        pars_gpcmIRT_9 = function() private$..pars_gpcmIRT_9$value,
        pars_gpcmIRT_10 = function() private$..pars_gpcmIRT_10$value,
        pars_nominal_2 = function() private$..pars_nominal_2$value,
        pars_nominal_3 = function() private$..pars_nominal_3$value,
        pars_nominal_4 = function() private$..pars_nominal_4$value,
        pars_nominal_5 = function() private$..pars_nominal_5$value,
        pars_nominal_6 = function() private$..pars_nominal_6$value,
        pars_nominal_7 = function() private$..pars_nominal_7$value,
        pars_nominal_8 = function() private$..pars_nominal_8$value,
        pars_nominal_9 = function() private$..pars_nominal_9$value,
        pars_nominal_10 = function() private$..pars_nominal_10$value,
        pars_ggum_2 = function() private$..pars_ggum_2$value,
        pars_ggum_3 = function() private$..pars_ggum_3$value,
        pars_ggum_4 = function() private$..pars_ggum_4$value,
        pars_ggum_5 = function() private$..pars_ggum_5$value,
        pars_ggum_6 = function() private$..pars_ggum_6$value,
        pars_ggum_7 = function() private$..pars_ggum_7$value,
        pars_ggum_8 = function() private$..pars_ggum_8$value,
        pars_ggum_9 = function() private$..pars_ggum_9$value,
        pars_ggum_10 = function() private$..pars_ggum_10$value,
        pars_ghcm_2 = function() private$..pars_ghcm_2$value,
        pars_ghcm_3 = function() private$..pars_ghcm_3$value,
        pars_ghcm_4 = function() private$..pars_ghcm_4$value,
        pars_ghcm_5 = function() private$..pars_ghcm_5$value,
        pars_ghcm_6 = function() private$..pars_ghcm_6$value,
        pars_ghcm_7 = function() private$..pars_ghcm_7$value,
        pars_ghcm_8 = function() private$..pars_ghcm_8$value,
        pars_ghcm_9 = function() private$..pars_ghcm_9$value,
        pars_ghcm_10 = function() private$..pars_ghcm_10$value,
        pars_ULL_2 = function() private$..pars_ULL_2$value,
        pars_ULL_3 = function() private$..pars_ULL_3$value,
        pars_ULL_4 = function() private$..pars_ULL_4$value,
        pars_ULL_5 = function() private$..pars_ULL_5$value,
        pars_ULL_6 = function() private$..pars_ULL_6$value,
        pars_ULL_7 = function() private$..pars_ULL_7$value,
        pars_ULL_8 = function() private$..pars_ULL_8$value,
        pars_ULL_9 = function() private$..pars_ULL_9$value,
        pars_ULL_10 = function() private$..pars_ULL_10$value,
        pars_Rasch_si = function() private$..pars_Rasch_si$value,
        pars_2PL_si = function() private$..pars_2PL_si$value,
        pars_3PL_si = function() private$..pars_3PL_si$value,
        pars_3PLu_si = function() private$..pars_3PLu_si$value,
        pars_4PL_si = function() private$..pars_4PL_si$value,
        pars_5PL_si = function() private$..pars_5PL_si$value,
        pars_graded_si_2 = function() private$..pars_graded_si_2$value,
        pars_graded_si_3 = function() private$..pars_graded_si_3$value,
        pars_graded_si_4 = function() private$..pars_graded_si_4$value,
        pars_graded_si_5 = function() private$..pars_graded_si_5$value,
        pars_graded_si_6 = function() private$..pars_graded_si_6$value,
        pars_graded_si_7 = function() private$..pars_graded_si_7$value,
        pars_graded_si_8 = function() private$..pars_graded_si_8$value,
        pars_graded_si_9 = function() private$..pars_graded_si_9$value,
        pars_graded_si_10 = function() private$..pars_graded_si_10$value,
        pars_gpcmIRT_si_2 = function() private$..pars_gpcmIRT_si_2$value,
        pars_gpcmIRT_si_3 = function() private$..pars_gpcmIRT_si_3$value,
        pars_gpcmIRT_si_4 = function() private$..pars_gpcmIRT_si_4$value,
        pars_gpcmIRT_si_5 = function() private$..pars_gpcmIRT_si_5$value,
        pars_gpcmIRT_si_6 = function() private$..pars_gpcmIRT_si_6$value,
        pars_gpcmIRT_si_7 = function() private$..pars_gpcmIRT_si_7$value,
        pars_gpcmIRT_si_8 = function() private$..pars_gpcmIRT_si_8$value,
        pars_gpcmIRT_si_9 = function() private$..pars_gpcmIRT_si_9$value,
        pars_gpcmIRT_si_10 = function() private$..pars_gpcmIRT_si_10$value,
        pars_nominal_si_2 = function() private$..pars_nominal_si_2$value,
        pars_nominal_si_3 = function() private$..pars_nominal_si_3$value,
        pars_nominal_si_4 = function() private$..pars_nominal_si_4$value,
        pars_nominal_si_5 = function() private$..pars_nominal_si_5$value,
        pars_nominal_si_6 = function() private$..pars_nominal_si_6$value,
        pars_nominal_si_7 = function() private$..pars_nominal_si_7$value,
        pars_nominal_si_8 = function() private$..pars_nominal_si_8$value,
        pars_nominal_si_9 = function() private$..pars_nominal_si_9$value,
        pars_nominal_si_10 = function() private$..pars_nominal_si_10$value,
        std_loadings = function() private$..std_loadings$value,
        emp_range = function() private$..emp_range$value,
        emp_method = function() private$..emp_method$value,
        emp_clip = function() private$..emp_clip$value,
        thr_equi = function() private$..thr_equi$value,
        thr_items = function() private$..thr_items$value,
        gen_difficulty = function() private$..gen_difficulty$value,
        ideal_location = function() private$..ideal_location$value,
        nested_compact = function() private$..nested_compact$value,
        ab_scatter = function() private$..ab_scatter$value,
        wright_map = function() private$..wright_map$value,
        guttman = function() private$..guttman$value,
        modal_plot = function() private$..modal_plot$value,
        asymptote = function() private$..asymptote$value,
        factor_scores = function() private$..factor_scores$value,
        save_fscores_method = function() private$..save_fscores_method$value,
        fscores_method = function() private$..fscores_method$value,
        expected_test = function() private$..expected_test$value,
        expected_item = function() private$..expected_item$value,
        exp_items = function() private$..exp_items$value,
        aberrant_flag = function() private$..aberrant_flag$value,
        bl_cutoff_on = function() private$..bl_cutoff_on$value,
        bl_cutoff = function() private$..bl_cutoff$value,
        borderline_flag = function() private$..borderline_flag$value,
        person_fit = function() private$..person_fit$value,
        eq_direction = function() private$..eq_direction$value,
        eq_anchor_mode = function() private$..eq_anchor_mode$value,
        eq_anchors = function() private$..eq_anchors$value,
        eq_form = function() private$..eq_form$value,
        eq_m_sl = function() private$..eq_m_sl$value,
        eq_m_hb = function() private$..eq_m_hb$value,
        eq_m_mm = function() private$..eq_m_mm$value,
        eq_m_ms = function() private$..eq_m_ms$value,
        eq_m_mg = function() private$..eq_m_mg$value,
        eq_sym_sl = function() private$..eq_sym_sl$value,
        eq_sym_hb = function() private$..eq_sym_hb$value,
        eq_anchor_tab = function() private$..eq_anchor_tab$value,
        eq_tse = function() private$..eq_tse$value,
        eq_ose = function() private$..eq_ose$value,
        eq_plot_info = function() private$..eq_plot_info$value,
        eq_plot_drift = function() private$..eq_plot_drift$value,
        eq_info_items = function() private$..eq_info_items$value,
        eq_theta = function() private$..eq_theta$value,
        eq_score = function() private$..eq_score$value,
        eq_true = function() private$..eq_true$value,
        eq_name1 = function() private$..eq_name1$value,
        eq_name2 = function() private$..eq_name2$value),
    private = list(
        ..items = NA,
        ..itemtype = NA,
        ..altitemtype = NA,
        ..altasymptote = NA,
        ..comparison = NA,
        ..delta_based = NA,
        ..nn_itemtype = NA,
        ..nn_asymptote = NA,
        ..relfit = NA,
        ..plot_items = NA,
        ..plot_items_set = NA,
        ..facet_items = NA,
        ..facet_cats = NA,
        ..item_label = NA,
        ..plot_range = NA,
        ..plot_theta_l = NA,
        ..plot_theta_u = NA,
        ..fit_items = NA,
        ..iic = NA,
        ..cic = NA,
        ..icc = NA,
        ..ccc = NA,
        ..tcc = NA,
        ..occ = NA,
        ..scc = NA,
        ..scc_facet = NA,
        ..pid = NA,
        ..tic = NA,
        ..tic_se = NA,
        ..rxx = NA,
        ..theta_dist = NA,
        ..areainfo = NA,
        ..areainfo_l = NA,
        ..areainfo_u = NA,
        ..info_loss = NA,
        ..loss_items = NA,
        ..distractor_info = NA,
        ..fit = NA,
        ..rmsea_ci = NA,
        ..test_fit_curve = NA,
        ..test_fit_plot = NA,
        ..itemfit = NA,
        ..item_fit_plot = NA,
        ..cat_fit_plot = NA,
        ..catfit_facet = NA,
        ..fit_adjust = NA,
        ..ld_chisq = NA,
        ..ld_g2 = NA,
        ..ld_adjust = NA,
        ..ld_corr = NA,
        ..ld_hide = NA,
        ..ld_hide_value = NA,
        ..estimator = NA,
        ..iter = NA,
        ..tol = NA,
        ..optimizer = NA,
        ..accelerate = NA,
        ..maxquad = NA,
        ..fit_bins = NA,
        ..pf_stat = NA,
        ..flag_stat = NA,
        ..flag_rule = NA,
        ..flag_level = NA,
        ..flag_user = NA,
        ..prf_on = NA,
        ..prf_bands = NA,
        ..guess_adv = NA,
        ..pf_plot = NA,
        ..examinee_id = NA,
        ..examinee_value = NA,
        ..guess_mode = NA,
        ..guess_scores = NA,
        ..plot_timer = NA,
        ..coef_ci = NA,
        ..coef_se = NA,
        ..ci_level = NA,
        ..seed = NA,
        ..se_type = NA,
        ..dentype = NA,
        ..davidian = NA,
        ..parameterization = NA,
        ..restrict_grsm = NA,
        ..restrict_rsm = NA,
        ..restrict_pcm = NA,
        ..restrict_gum = NA,
        ..restrict_hcm = NA,
        ..show_ak = NA,
        ..use_theta = NA,
        ..known_theta = NA,
        ..use_fixed = NA,
        ..fixed_mode = NA,
        ..use_nested = NA,
        ..key_table = NA,
        ..latent_pars = NA,
        ..latent_mean = NA,
        ..latent_var = NA,
        ..pars_ncat = NA,
        ..pars_Rasch = NA,
        ..pars_2PL = NA,
        ..pars_3PL = NA,
        ..pars_3PLu = NA,
        ..pars_4PL = NA,
        ..pars_5PL = NA,
        ..pars_ideal = NA,
        ..pars_graded_2 = NA,
        ..pars_graded_3 = NA,
        ..pars_graded_4 = NA,
        ..pars_graded_5 = NA,
        ..pars_graded_6 = NA,
        ..pars_graded_7 = NA,
        ..pars_graded_8 = NA,
        ..pars_graded_9 = NA,
        ..pars_graded_10 = NA,
        ..pars_gpcmIRT_2 = NA,
        ..pars_gpcmIRT_3 = NA,
        ..pars_gpcmIRT_4 = NA,
        ..pars_gpcmIRT_5 = NA,
        ..pars_gpcmIRT_6 = NA,
        ..pars_gpcmIRT_7 = NA,
        ..pars_gpcmIRT_8 = NA,
        ..pars_gpcmIRT_9 = NA,
        ..pars_gpcmIRT_10 = NA,
        ..pars_nominal_2 = NA,
        ..pars_nominal_3 = NA,
        ..pars_nominal_4 = NA,
        ..pars_nominal_5 = NA,
        ..pars_nominal_6 = NA,
        ..pars_nominal_7 = NA,
        ..pars_nominal_8 = NA,
        ..pars_nominal_9 = NA,
        ..pars_nominal_10 = NA,
        ..pars_ggum_2 = NA,
        ..pars_ggum_3 = NA,
        ..pars_ggum_4 = NA,
        ..pars_ggum_5 = NA,
        ..pars_ggum_6 = NA,
        ..pars_ggum_7 = NA,
        ..pars_ggum_8 = NA,
        ..pars_ggum_9 = NA,
        ..pars_ggum_10 = NA,
        ..pars_ghcm_2 = NA,
        ..pars_ghcm_3 = NA,
        ..pars_ghcm_4 = NA,
        ..pars_ghcm_5 = NA,
        ..pars_ghcm_6 = NA,
        ..pars_ghcm_7 = NA,
        ..pars_ghcm_8 = NA,
        ..pars_ghcm_9 = NA,
        ..pars_ghcm_10 = NA,
        ..pars_ULL_2 = NA,
        ..pars_ULL_3 = NA,
        ..pars_ULL_4 = NA,
        ..pars_ULL_5 = NA,
        ..pars_ULL_6 = NA,
        ..pars_ULL_7 = NA,
        ..pars_ULL_8 = NA,
        ..pars_ULL_9 = NA,
        ..pars_ULL_10 = NA,
        ..pars_Rasch_si = NA,
        ..pars_2PL_si = NA,
        ..pars_3PL_si = NA,
        ..pars_3PLu_si = NA,
        ..pars_4PL_si = NA,
        ..pars_5PL_si = NA,
        ..pars_graded_si_2 = NA,
        ..pars_graded_si_3 = NA,
        ..pars_graded_si_4 = NA,
        ..pars_graded_si_5 = NA,
        ..pars_graded_si_6 = NA,
        ..pars_graded_si_7 = NA,
        ..pars_graded_si_8 = NA,
        ..pars_graded_si_9 = NA,
        ..pars_graded_si_10 = NA,
        ..pars_gpcmIRT_si_2 = NA,
        ..pars_gpcmIRT_si_3 = NA,
        ..pars_gpcmIRT_si_4 = NA,
        ..pars_gpcmIRT_si_5 = NA,
        ..pars_gpcmIRT_si_6 = NA,
        ..pars_gpcmIRT_si_7 = NA,
        ..pars_gpcmIRT_si_8 = NA,
        ..pars_gpcmIRT_si_9 = NA,
        ..pars_gpcmIRT_si_10 = NA,
        ..pars_nominal_si_2 = NA,
        ..pars_nominal_si_3 = NA,
        ..pars_nominal_si_4 = NA,
        ..pars_nominal_si_5 = NA,
        ..pars_nominal_si_6 = NA,
        ..pars_nominal_si_7 = NA,
        ..pars_nominal_si_8 = NA,
        ..pars_nominal_si_9 = NA,
        ..pars_nominal_si_10 = NA,
        ..std_loadings = NA,
        ..emp_range = NA,
        ..emp_method = NA,
        ..emp_clip = NA,
        ..thr_equi = NA,
        ..thr_items = NA,
        ..gen_difficulty = NA,
        ..ideal_location = NA,
        ..nested_compact = NA,
        ..ab_scatter = NA,
        ..wright_map = NA,
        ..guttman = NA,
        ..modal_plot = NA,
        ..asymptote = NA,
        ..factor_scores = NA,
        ..save_fscores_method = NA,
        ..fscores_method = NA,
        ..expected_test = NA,
        ..expected_item = NA,
        ..exp_items = NA,
        ..aberrant_flag = NA,
        ..bl_cutoff_on = NA,
        ..bl_cutoff = NA,
        ..borderline_flag = NA,
        ..person_fit = NA,
        ..eq_direction = NA,
        ..eq_anchor_mode = NA,
        ..eq_anchors = NA,
        ..eq_form = NA,
        ..eq_m_sl = NA,
        ..eq_m_hb = NA,
        ..eq_m_mm = NA,
        ..eq_m_ms = NA,
        ..eq_m_mg = NA,
        ..eq_sym_sl = NA,
        ..eq_sym_hb = NA,
        ..eq_anchor_tab = NA,
        ..eq_tse = NA,
        ..eq_ose = NA,
        ..eq_plot_info = NA,
        ..eq_plot_drift = NA,
        ..eq_info_items = NA,
        ..eq_theta = NA,
        ..eq_score = NA,
        ..eq_true = NA,
        ..eq_name1 = NA,
        ..eq_name2 = NA)
)

IRTEQResults <- if (requireNamespace("jmvcore", quietly=TRUE)) R6::R6Class(
    "IRTEQResults",
    inherit = jmvcore::Group,
    active = list(
        eqPars = function() private$.items[["eqPars"]],
        eqCoefs = function() private$.items[["eqCoefs"]],
        eqAnchors = function() private$.items[["eqAnchors"]],
        eqTSE = function() private$.items[["eqTSE"]],
        eqOSE = function() private$.items[["eqOSE"]],
        eq_info_plot = function() private$.items[["eq_info_plot"]],
        eq_drift_plot = function() private$.items[["eq_drift_plot"]],
        eq_theta = function() private$.items[["eq_theta"]],
        eq_score = function() private$.items[["eq_score"]],
        eq_true = function() private$.items[["eq_true"]],
        iccGroup = function() private$.items[["iccGroup"]],
        tcc_plot = function() private$.items[["tcc_plot"]],
        eqPars1 = function() private$.items[["eqPars1"]],
        eqPars2 = function() private$.items[["eqPars2"]],
        modelState = function() private$.items[["modelState"]],
        seModelState = function() private$.items[["seModelState"]],
        comparisonState = function() private$.items[["comparisonState"]],
        eqModelState = function() private$.items[["eqModelState"]],
        eqSeState = function() private$.items[["eqSeState"]]),
    private = list(),
    public=list(
        initialize=function(options) {
            super$initialize(
                options=options,
                name="",
                title="Test Form Equating",
                refs=list(
                    "mirt"))
            self$add(jmvcore::Table$new(
                options=options,
                name="eqPars",
                title="Item Parameters",
                clearWith=list(
                    "parameterization",
                    "nested_compact",
                    "show_ak",
                    "items",
                    "itemtype",
                    "restrict_grsm",
                    "restrict_rsm",
                    "restrict_pcm",
                    "restrict_gum",
                    "restrict_hcm",
                    "estimator",
                    "iter",
                    "tol",
                    "optimizer",
                    "accelerate",
                    "maxquad",
                    "dentype",
                    "latent_pars",
                    "latent_mean",
                    "latent_var",
                    "davidian",
                    "known_theta",
                    "use_fixed",
                    "fixed_mode",
                    "use_nested",
                    "key_table",
                    "pars_ncat",
                    "use_theta",
                    "asymptote",
                    "pars_Rasch",
                    "pars_2PL",
                    "pars_3PL",
                    "pars_3PLu",
                    "pars_4PL",
                    "pars_5PL",
                    "pars_ideal",
                    "pars_graded_2",
                    "pars_graded_3",
                    "pars_graded_4",
                    "pars_graded_5",
                    "pars_graded_6",
                    "pars_graded_7",
                    "pars_graded_8",
                    "pars_graded_9",
                    "pars_graded_10",
                    "pars_gpcmIRT_2",
                    "pars_gpcmIRT_3",
                    "pars_gpcmIRT_4",
                    "pars_gpcmIRT_5",
                    "pars_gpcmIRT_6",
                    "pars_gpcmIRT_7",
                    "pars_gpcmIRT_8",
                    "pars_gpcmIRT_9",
                    "pars_gpcmIRT_10",
                    "pars_nominal_2",
                    "pars_nominal_3",
                    "pars_nominal_4",
                    "pars_nominal_5",
                    "pars_nominal_6",
                    "pars_nominal_7",
                    "pars_nominal_8",
                    "pars_nominal_9",
                    "pars_nominal_10",
                    "pars_ggum_2",
                    "pars_ggum_3",
                    "pars_ggum_4",
                    "pars_ggum_5",
                    "pars_ggum_6",
                    "pars_ggum_7",
                    "pars_ggum_8",
                    "pars_ggum_9",
                    "pars_ggum_10",
                    "pars_ghcm_2",
                    "pars_ghcm_3",
                    "pars_ghcm_4",
                    "pars_ghcm_5",
                    "pars_ghcm_6",
                    "pars_ghcm_7",
                    "pars_ghcm_8",
                    "pars_ghcm_9",
                    "pars_ghcm_10",
                    "pars_ULL_2",
                    "pars_ULL_3",
                    "pars_ULL_4",
                    "pars_ULL_5",
                    "pars_ULL_6",
                    "pars_ULL_7",
                    "pars_ULL_8",
                    "pars_ULL_9",
                    "pars_ULL_10",
                    "pars_Rasch_si",
                    "pars_2PL_si",
                    "pars_3PL_si",
                    "pars_3PLu_si",
                    "pars_4PL_si",
                    "pars_5PL_si",
                    "pars_graded_si_2",
                    "pars_graded_si_3",
                    "pars_graded_si_4",
                    "pars_graded_si_5",
                    "pars_graded_si_6",
                    "pars_graded_si_7",
                    "pars_graded_si_8",
                    "pars_graded_si_9",
                    "pars_graded_si_10",
                    "pars_gpcmIRT_si_2",
                    "pars_gpcmIRT_si_3",
                    "pars_gpcmIRT_si_4",
                    "pars_gpcmIRT_si_5",
                    "pars_gpcmIRT_si_6",
                    "pars_gpcmIRT_si_7",
                    "pars_gpcmIRT_si_8",
                    "pars_gpcmIRT_si_9",
                    "pars_gpcmIRT_si_10",
                    "pars_nominal_si_2",
                    "pars_nominal_si_3",
                    "pars_nominal_si_4",
                    "pars_nominal_si_5",
                    "pars_nominal_si_6",
                    "pars_nominal_si_7",
                    "pars_nominal_si_8",
                    "pars_nominal_si_9",
                    "pars_nominal_si_10",
                    "se_type",
                    "eq_direction",
                    "eq_anchor_mode",
                    "eq_anchors",
                    "eq_form",
                    "eq_name1",
                    "eq_name2"),
                columns=list(
                    list(
                        `name`="form", 
                        `title`="Form", 
                        `type`="text"),
                    list(
                        `name`="item", 
                        `title`="Item", 
                        `type`="text"))))
            self$add(jmvcore::Table$new(
                options=options,
                name="eqCoefs",
                title="Linking Coefficients",
                columns=list(
                    list(
                        `name`="method", 
                        `title`="Method", 
                        `type`="text"),
                    list(
                        `name`="A", 
                        `title`="A", 
                        `type`="number"),
                    list(
                        `name`="B", 
                        `title`="B", 
                        `type`="number"),
                    list(
                        `name`="covAB", 
                        `title`="Cov(A, B)", 
                        `type`="number")),
                visible=TRUE,
                clearWith=list(
                    "items",
                    "itemtype",
                    "restrict_grsm",
                    "restrict_rsm",
                    "restrict_pcm",
                    "restrict_gum",
                    "restrict_hcm",
                    "estimator",
                    "iter",
                    "tol",
                    "optimizer",
                    "accelerate",
                    "maxquad",
                    "dentype",
                    "latent_pars",
                    "latent_mean",
                    "latent_var",
                    "davidian",
                    "known_theta",
                    "use_fixed",
                    "fixed_mode",
                    "use_nested",
                    "key_table",
                    "pars_ncat",
                    "use_theta",
                    "asymptote",
                    "pars_Rasch",
                    "pars_2PL",
                    "pars_3PL",
                    "pars_3PLu",
                    "pars_4PL",
                    "pars_5PL",
                    "pars_ideal",
                    "pars_graded_2",
                    "pars_graded_3",
                    "pars_graded_4",
                    "pars_graded_5",
                    "pars_graded_6",
                    "pars_graded_7",
                    "pars_graded_8",
                    "pars_graded_9",
                    "pars_graded_10",
                    "pars_gpcmIRT_2",
                    "pars_gpcmIRT_3",
                    "pars_gpcmIRT_4",
                    "pars_gpcmIRT_5",
                    "pars_gpcmIRT_6",
                    "pars_gpcmIRT_7",
                    "pars_gpcmIRT_8",
                    "pars_gpcmIRT_9",
                    "pars_gpcmIRT_10",
                    "pars_nominal_2",
                    "pars_nominal_3",
                    "pars_nominal_4",
                    "pars_nominal_5",
                    "pars_nominal_6",
                    "pars_nominal_7",
                    "pars_nominal_8",
                    "pars_nominal_9",
                    "pars_nominal_10",
                    "pars_ggum_2",
                    "pars_ggum_3",
                    "pars_ggum_4",
                    "pars_ggum_5",
                    "pars_ggum_6",
                    "pars_ggum_7",
                    "pars_ggum_8",
                    "pars_ggum_9",
                    "pars_ggum_10",
                    "pars_ghcm_2",
                    "pars_ghcm_3",
                    "pars_ghcm_4",
                    "pars_ghcm_5",
                    "pars_ghcm_6",
                    "pars_ghcm_7",
                    "pars_ghcm_8",
                    "pars_ghcm_9",
                    "pars_ghcm_10",
                    "pars_ULL_2",
                    "pars_ULL_3",
                    "pars_ULL_4",
                    "pars_ULL_5",
                    "pars_ULL_6",
                    "pars_ULL_7",
                    "pars_ULL_8",
                    "pars_ULL_9",
                    "pars_ULL_10",
                    "pars_Rasch_si",
                    "pars_2PL_si",
                    "pars_3PL_si",
                    "pars_3PLu_si",
                    "pars_4PL_si",
                    "pars_5PL_si",
                    "pars_graded_si_2",
                    "pars_graded_si_3",
                    "pars_graded_si_4",
                    "pars_graded_si_5",
                    "pars_graded_si_6",
                    "pars_graded_si_7",
                    "pars_graded_si_8",
                    "pars_graded_si_9",
                    "pars_graded_si_10",
                    "pars_gpcmIRT_si_2",
                    "pars_gpcmIRT_si_3",
                    "pars_gpcmIRT_si_4",
                    "pars_gpcmIRT_si_5",
                    "pars_gpcmIRT_si_6",
                    "pars_gpcmIRT_si_7",
                    "pars_gpcmIRT_si_8",
                    "pars_gpcmIRT_si_9",
                    "pars_gpcmIRT_si_10",
                    "pars_nominal_si_2",
                    "pars_nominal_si_3",
                    "pars_nominal_si_4",
                    "pars_nominal_si_5",
                    "pars_nominal_si_6",
                    "pars_nominal_si_7",
                    "pars_nominal_si_8",
                    "pars_nominal_si_9",
                    "pars_nominal_si_10",
                    "eq_direction",
                    "eq_anchor_mode",
                    "eq_anchors",
                    "eq_form",
                    "eq_m_sl",
                    "eq_m_hb",
                    "eq_m_mm",
                    "eq_m_ms",
                    "eq_m_mg",
                    "eq_sym_sl",
                    "eq_sym_hb",
                    "eq_name1",
                    "eq_name2",
                    "coef_ci",
                    "coef_se",
                    "ci_level",
                    "se_type")))
            self$add(jmvcore::Table$new(
                options=options,
                name="eqAnchors",
                title="Anchor Items",
                columns=list(
                    list(
                        `name`="item", 
                        `title`="Item", 
                        `type`="text"),
                    list(
                        `name`="rmsd", 
                        `title`="RMSD", 
                        `type`="number"),
                    list(
                        `name`="max", 
                        `title`="Maximum difference", 
                        `type`="number"),
                    list(
                        `name`="a_source", 
                        `title`="Source", 
                        `type`="number", 
                        `superTitle`="a"),
                    list(
                        `name`="a_target", 
                        `title`="Target", 
                        `type`="number", 
                        `superTitle`="a"),
                    list(
                        `name`="b_source", 
                        `title`="Source", 
                        `type`="number", 
                        `superTitle`="b"),
                    list(
                        `name`="b_target", 
                        `title`="Target", 
                        `type`="number", 
                        `superTitle`="b")),
                visible="(eq_anchor_tab)",
                clearWith=list(
                    "items",
                    "itemtype",
                    "restrict_grsm",
                    "restrict_rsm",
                    "restrict_pcm",
                    "restrict_gum",
                    "restrict_hcm",
                    "estimator",
                    "iter",
                    "tol",
                    "optimizer",
                    "accelerate",
                    "maxquad",
                    "dentype",
                    "latent_pars",
                    "latent_mean",
                    "latent_var",
                    "davidian",
                    "known_theta",
                    "use_fixed",
                    "fixed_mode",
                    "use_nested",
                    "key_table",
                    "pars_ncat",
                    "use_theta",
                    "asymptote",
                    "pars_Rasch",
                    "pars_2PL",
                    "pars_3PL",
                    "pars_3PLu",
                    "pars_4PL",
                    "pars_5PL",
                    "pars_ideal",
                    "pars_graded_2",
                    "pars_graded_3",
                    "pars_graded_4",
                    "pars_graded_5",
                    "pars_graded_6",
                    "pars_graded_7",
                    "pars_graded_8",
                    "pars_graded_9",
                    "pars_graded_10",
                    "pars_gpcmIRT_2",
                    "pars_gpcmIRT_3",
                    "pars_gpcmIRT_4",
                    "pars_gpcmIRT_5",
                    "pars_gpcmIRT_6",
                    "pars_gpcmIRT_7",
                    "pars_gpcmIRT_8",
                    "pars_gpcmIRT_9",
                    "pars_gpcmIRT_10",
                    "pars_nominal_2",
                    "pars_nominal_3",
                    "pars_nominal_4",
                    "pars_nominal_5",
                    "pars_nominal_6",
                    "pars_nominal_7",
                    "pars_nominal_8",
                    "pars_nominal_9",
                    "pars_nominal_10",
                    "pars_ggum_2",
                    "pars_ggum_3",
                    "pars_ggum_4",
                    "pars_ggum_5",
                    "pars_ggum_6",
                    "pars_ggum_7",
                    "pars_ggum_8",
                    "pars_ggum_9",
                    "pars_ggum_10",
                    "pars_ghcm_2",
                    "pars_ghcm_3",
                    "pars_ghcm_4",
                    "pars_ghcm_5",
                    "pars_ghcm_6",
                    "pars_ghcm_7",
                    "pars_ghcm_8",
                    "pars_ghcm_9",
                    "pars_ghcm_10",
                    "pars_ULL_2",
                    "pars_ULL_3",
                    "pars_ULL_4",
                    "pars_ULL_5",
                    "pars_ULL_6",
                    "pars_ULL_7",
                    "pars_ULL_8",
                    "pars_ULL_9",
                    "pars_ULL_10",
                    "pars_Rasch_si",
                    "pars_2PL_si",
                    "pars_3PL_si",
                    "pars_3PLu_si",
                    "pars_4PL_si",
                    "pars_5PL_si",
                    "pars_graded_si_2",
                    "pars_graded_si_3",
                    "pars_graded_si_4",
                    "pars_graded_si_5",
                    "pars_graded_si_6",
                    "pars_graded_si_7",
                    "pars_graded_si_8",
                    "pars_graded_si_9",
                    "pars_graded_si_10",
                    "pars_gpcmIRT_si_2",
                    "pars_gpcmIRT_si_3",
                    "pars_gpcmIRT_si_4",
                    "pars_gpcmIRT_si_5",
                    "pars_gpcmIRT_si_6",
                    "pars_gpcmIRT_si_7",
                    "pars_gpcmIRT_si_8",
                    "pars_gpcmIRT_si_9",
                    "pars_gpcmIRT_si_10",
                    "pars_nominal_si_2",
                    "pars_nominal_si_3",
                    "pars_nominal_si_4",
                    "pars_nominal_si_5",
                    "pars_nominal_si_6",
                    "pars_nominal_si_7",
                    "pars_nominal_si_8",
                    "pars_nominal_si_9",
                    "pars_nominal_si_10",
                    "eq_direction",
                    "eq_anchor_mode",
                    "eq_anchors",
                    "eq_form",
                    "eq_m_sl",
                    "eq_m_hb",
                    "eq_m_mm",
                    "eq_m_ms",
                    "eq_m_mg",
                    "eq_sym_sl",
                    "eq_sym_hb",
                    "eq_name1",
                    "eq_name2")))
            self$add(jmvcore::Table$new(
                options=options,
                name="eqTSE",
                title="Equated True Scores",
                columns=list(
                    list(
                        `name`="score", 
                        `title`="Source", 
                        `type`="integer"),
                    list(
                        `name`="equated", 
                        `title`="Target", 
                        `type`="number")),
                visible="(eq_tse)",
                clearWith=list(
                    "items",
                    "itemtype",
                    "restrict_grsm",
                    "restrict_rsm",
                    "restrict_pcm",
                    "restrict_gum",
                    "restrict_hcm",
                    "estimator",
                    "iter",
                    "tol",
                    "optimizer",
                    "accelerate",
                    "maxquad",
                    "dentype",
                    "latent_pars",
                    "latent_mean",
                    "latent_var",
                    "davidian",
                    "known_theta",
                    "use_fixed",
                    "fixed_mode",
                    "use_nested",
                    "key_table",
                    "pars_ncat",
                    "use_theta",
                    "asymptote",
                    "pars_Rasch",
                    "pars_2PL",
                    "pars_3PL",
                    "pars_3PLu",
                    "pars_4PL",
                    "pars_5PL",
                    "pars_ideal",
                    "pars_graded_2",
                    "pars_graded_3",
                    "pars_graded_4",
                    "pars_graded_5",
                    "pars_graded_6",
                    "pars_graded_7",
                    "pars_graded_8",
                    "pars_graded_9",
                    "pars_graded_10",
                    "pars_gpcmIRT_2",
                    "pars_gpcmIRT_3",
                    "pars_gpcmIRT_4",
                    "pars_gpcmIRT_5",
                    "pars_gpcmIRT_6",
                    "pars_gpcmIRT_7",
                    "pars_gpcmIRT_8",
                    "pars_gpcmIRT_9",
                    "pars_gpcmIRT_10",
                    "pars_nominal_2",
                    "pars_nominal_3",
                    "pars_nominal_4",
                    "pars_nominal_5",
                    "pars_nominal_6",
                    "pars_nominal_7",
                    "pars_nominal_8",
                    "pars_nominal_9",
                    "pars_nominal_10",
                    "pars_ggum_2",
                    "pars_ggum_3",
                    "pars_ggum_4",
                    "pars_ggum_5",
                    "pars_ggum_6",
                    "pars_ggum_7",
                    "pars_ggum_8",
                    "pars_ggum_9",
                    "pars_ggum_10",
                    "pars_ghcm_2",
                    "pars_ghcm_3",
                    "pars_ghcm_4",
                    "pars_ghcm_5",
                    "pars_ghcm_6",
                    "pars_ghcm_7",
                    "pars_ghcm_8",
                    "pars_ghcm_9",
                    "pars_ghcm_10",
                    "pars_ULL_2",
                    "pars_ULL_3",
                    "pars_ULL_4",
                    "pars_ULL_5",
                    "pars_ULL_6",
                    "pars_ULL_7",
                    "pars_ULL_8",
                    "pars_ULL_9",
                    "pars_ULL_10",
                    "pars_Rasch_si",
                    "pars_2PL_si",
                    "pars_3PL_si",
                    "pars_3PLu_si",
                    "pars_4PL_si",
                    "pars_5PL_si",
                    "pars_graded_si_2",
                    "pars_graded_si_3",
                    "pars_graded_si_4",
                    "pars_graded_si_5",
                    "pars_graded_si_6",
                    "pars_graded_si_7",
                    "pars_graded_si_8",
                    "pars_graded_si_9",
                    "pars_graded_si_10",
                    "pars_gpcmIRT_si_2",
                    "pars_gpcmIRT_si_3",
                    "pars_gpcmIRT_si_4",
                    "pars_gpcmIRT_si_5",
                    "pars_gpcmIRT_si_6",
                    "pars_gpcmIRT_si_7",
                    "pars_gpcmIRT_si_8",
                    "pars_gpcmIRT_si_9",
                    "pars_gpcmIRT_si_10",
                    "pars_nominal_si_2",
                    "pars_nominal_si_3",
                    "pars_nominal_si_4",
                    "pars_nominal_si_5",
                    "pars_nominal_si_6",
                    "pars_nominal_si_7",
                    "pars_nominal_si_8",
                    "pars_nominal_si_9",
                    "pars_nominal_si_10",
                    "eq_direction",
                    "eq_anchor_mode",
                    "eq_anchors",
                    "eq_form",
                    "eq_m_sl",
                    "eq_m_hb",
                    "eq_m_mm",
                    "eq_m_ms",
                    "eq_m_mg",
                    "eq_sym_sl",
                    "eq_sym_hb",
                    "eq_name1",
                    "eq_name2")))
            self$add(jmvcore::Table$new(
                options=options,
                name="eqOSE",
                title="Equated Observed Scores",
                columns=list(
                    list(
                        `name`="score", 
                        `title`="Source", 
                        `type`="integer"),
                    list(
                        `name`="equated", 
                        `title`="Target", 
                        `type`="number")),
                visible="(eq_ose)",
                clearWith=list(
                    "items",
                    "itemtype",
                    "restrict_grsm",
                    "restrict_rsm",
                    "restrict_pcm",
                    "restrict_gum",
                    "restrict_hcm",
                    "estimator",
                    "iter",
                    "tol",
                    "optimizer",
                    "accelerate",
                    "maxquad",
                    "dentype",
                    "latent_pars",
                    "latent_mean",
                    "latent_var",
                    "davidian",
                    "known_theta",
                    "use_fixed",
                    "fixed_mode",
                    "use_nested",
                    "key_table",
                    "pars_ncat",
                    "use_theta",
                    "asymptote",
                    "pars_Rasch",
                    "pars_2PL",
                    "pars_3PL",
                    "pars_3PLu",
                    "pars_4PL",
                    "pars_5PL",
                    "pars_ideal",
                    "pars_graded_2",
                    "pars_graded_3",
                    "pars_graded_4",
                    "pars_graded_5",
                    "pars_graded_6",
                    "pars_graded_7",
                    "pars_graded_8",
                    "pars_graded_9",
                    "pars_graded_10",
                    "pars_gpcmIRT_2",
                    "pars_gpcmIRT_3",
                    "pars_gpcmIRT_4",
                    "pars_gpcmIRT_5",
                    "pars_gpcmIRT_6",
                    "pars_gpcmIRT_7",
                    "pars_gpcmIRT_8",
                    "pars_gpcmIRT_9",
                    "pars_gpcmIRT_10",
                    "pars_nominal_2",
                    "pars_nominal_3",
                    "pars_nominal_4",
                    "pars_nominal_5",
                    "pars_nominal_6",
                    "pars_nominal_7",
                    "pars_nominal_8",
                    "pars_nominal_9",
                    "pars_nominal_10",
                    "pars_ggum_2",
                    "pars_ggum_3",
                    "pars_ggum_4",
                    "pars_ggum_5",
                    "pars_ggum_6",
                    "pars_ggum_7",
                    "pars_ggum_8",
                    "pars_ggum_9",
                    "pars_ggum_10",
                    "pars_ghcm_2",
                    "pars_ghcm_3",
                    "pars_ghcm_4",
                    "pars_ghcm_5",
                    "pars_ghcm_6",
                    "pars_ghcm_7",
                    "pars_ghcm_8",
                    "pars_ghcm_9",
                    "pars_ghcm_10",
                    "pars_ULL_2",
                    "pars_ULL_3",
                    "pars_ULL_4",
                    "pars_ULL_5",
                    "pars_ULL_6",
                    "pars_ULL_7",
                    "pars_ULL_8",
                    "pars_ULL_9",
                    "pars_ULL_10",
                    "pars_Rasch_si",
                    "pars_2PL_si",
                    "pars_3PL_si",
                    "pars_3PLu_si",
                    "pars_4PL_si",
                    "pars_5PL_si",
                    "pars_graded_si_2",
                    "pars_graded_si_3",
                    "pars_graded_si_4",
                    "pars_graded_si_5",
                    "pars_graded_si_6",
                    "pars_graded_si_7",
                    "pars_graded_si_8",
                    "pars_graded_si_9",
                    "pars_graded_si_10",
                    "pars_gpcmIRT_si_2",
                    "pars_gpcmIRT_si_3",
                    "pars_gpcmIRT_si_4",
                    "pars_gpcmIRT_si_5",
                    "pars_gpcmIRT_si_6",
                    "pars_gpcmIRT_si_7",
                    "pars_gpcmIRT_si_8",
                    "pars_gpcmIRT_si_9",
                    "pars_gpcmIRT_si_10",
                    "pars_nominal_si_2",
                    "pars_nominal_si_3",
                    "pars_nominal_si_4",
                    "pars_nominal_si_5",
                    "pars_nominal_si_6",
                    "pars_nominal_si_7",
                    "pars_nominal_si_8",
                    "pars_nominal_si_9",
                    "pars_nominal_si_10",
                    "eq_direction",
                    "eq_anchor_mode",
                    "eq_anchors",
                    "eq_form",
                    "eq_m_sl",
                    "eq_m_hb",
                    "eq_m_mm",
                    "eq_m_ms",
                    "eq_m_mg",
                    "eq_sym_sl",
                    "eq_sym_hb",
                    "eq_name1",
                    "eq_name2")))
            self$add(jmvcore::Image$new(
                options=options,
                name="eq_info_plot",
                title="Test Information on Source Scale",
                width=450,
                height=350,
                renderFun=".eq_info_plot",
                visible="(eq_plot_info)",
                clearWith=list(
                    "items",
                    "itemtype",
                    "restrict_grsm",
                    "restrict_rsm",
                    "restrict_pcm",
                    "restrict_gum",
                    "restrict_hcm",
                    "estimator",
                    "iter",
                    "tol",
                    "optimizer",
                    "accelerate",
                    "maxquad",
                    "dentype",
                    "latent_pars",
                    "latent_mean",
                    "latent_var",
                    "davidian",
                    "known_theta",
                    "use_fixed",
                    "fixed_mode",
                    "use_nested",
                    "key_table",
                    "pars_ncat",
                    "use_theta",
                    "asymptote",
                    "pars_Rasch",
                    "pars_2PL",
                    "pars_3PL",
                    "pars_3PLu",
                    "pars_4PL",
                    "pars_5PL",
                    "pars_ideal",
                    "pars_graded_2",
                    "pars_graded_3",
                    "pars_graded_4",
                    "pars_graded_5",
                    "pars_graded_6",
                    "pars_graded_7",
                    "pars_graded_8",
                    "pars_graded_9",
                    "pars_graded_10",
                    "pars_gpcmIRT_2",
                    "pars_gpcmIRT_3",
                    "pars_gpcmIRT_4",
                    "pars_gpcmIRT_5",
                    "pars_gpcmIRT_6",
                    "pars_gpcmIRT_7",
                    "pars_gpcmIRT_8",
                    "pars_gpcmIRT_9",
                    "pars_gpcmIRT_10",
                    "pars_nominal_2",
                    "pars_nominal_3",
                    "pars_nominal_4",
                    "pars_nominal_5",
                    "pars_nominal_6",
                    "pars_nominal_7",
                    "pars_nominal_8",
                    "pars_nominal_9",
                    "pars_nominal_10",
                    "pars_ggum_2",
                    "pars_ggum_3",
                    "pars_ggum_4",
                    "pars_ggum_5",
                    "pars_ggum_6",
                    "pars_ggum_7",
                    "pars_ggum_8",
                    "pars_ggum_9",
                    "pars_ggum_10",
                    "pars_ghcm_2",
                    "pars_ghcm_3",
                    "pars_ghcm_4",
                    "pars_ghcm_5",
                    "pars_ghcm_6",
                    "pars_ghcm_7",
                    "pars_ghcm_8",
                    "pars_ghcm_9",
                    "pars_ghcm_10",
                    "pars_ULL_2",
                    "pars_ULL_3",
                    "pars_ULL_4",
                    "pars_ULL_5",
                    "pars_ULL_6",
                    "pars_ULL_7",
                    "pars_ULL_8",
                    "pars_ULL_9",
                    "pars_ULL_10",
                    "pars_Rasch_si",
                    "pars_2PL_si",
                    "pars_3PL_si",
                    "pars_3PLu_si",
                    "pars_4PL_si",
                    "pars_5PL_si",
                    "pars_graded_si_2",
                    "pars_graded_si_3",
                    "pars_graded_si_4",
                    "pars_graded_si_5",
                    "pars_graded_si_6",
                    "pars_graded_si_7",
                    "pars_graded_si_8",
                    "pars_graded_si_9",
                    "pars_graded_si_10",
                    "pars_gpcmIRT_si_2",
                    "pars_gpcmIRT_si_3",
                    "pars_gpcmIRT_si_4",
                    "pars_gpcmIRT_si_5",
                    "pars_gpcmIRT_si_6",
                    "pars_gpcmIRT_si_7",
                    "pars_gpcmIRT_si_8",
                    "pars_gpcmIRT_si_9",
                    "pars_gpcmIRT_si_10",
                    "pars_nominal_si_2",
                    "pars_nominal_si_3",
                    "pars_nominal_si_4",
                    "pars_nominal_si_5",
                    "pars_nominal_si_6",
                    "pars_nominal_si_7",
                    "pars_nominal_si_8",
                    "pars_nominal_si_9",
                    "pars_nominal_si_10",
                    "eq_direction",
                    "eq_anchor_mode",
                    "eq_anchors",
                    "eq_form",
                    "eq_m_sl",
                    "eq_m_hb",
                    "eq_m_mm",
                    "eq_m_ms",
                    "eq_m_mg",
                    "eq_sym_sl",
                    "eq_sym_hb",
                    "eq_name1",
                    "eq_name2",
                    "eq_info_items")))
            self$add(jmvcore::Image$new(
                options=options,
                name="eq_drift_plot",
                title="Anchor Items Drift",
                width=600,
                height=450,
                renderFun=".eq_drift_plot",
                visible="(eq_plot_drift)",
                clearWith=list(
                    "items",
                    "itemtype",
                    "restrict_grsm",
                    "restrict_rsm",
                    "restrict_pcm",
                    "restrict_gum",
                    "restrict_hcm",
                    "estimator",
                    "iter",
                    "tol",
                    "optimizer",
                    "accelerate",
                    "maxquad",
                    "dentype",
                    "latent_pars",
                    "latent_mean",
                    "latent_var",
                    "davidian",
                    "known_theta",
                    "use_fixed",
                    "fixed_mode",
                    "use_nested",
                    "key_table",
                    "pars_ncat",
                    "use_theta",
                    "asymptote",
                    "pars_Rasch",
                    "pars_2PL",
                    "pars_3PL",
                    "pars_3PLu",
                    "pars_4PL",
                    "pars_5PL",
                    "pars_ideal",
                    "pars_graded_2",
                    "pars_graded_3",
                    "pars_graded_4",
                    "pars_graded_5",
                    "pars_graded_6",
                    "pars_graded_7",
                    "pars_graded_8",
                    "pars_graded_9",
                    "pars_graded_10",
                    "pars_gpcmIRT_2",
                    "pars_gpcmIRT_3",
                    "pars_gpcmIRT_4",
                    "pars_gpcmIRT_5",
                    "pars_gpcmIRT_6",
                    "pars_gpcmIRT_7",
                    "pars_gpcmIRT_8",
                    "pars_gpcmIRT_9",
                    "pars_gpcmIRT_10",
                    "pars_nominal_2",
                    "pars_nominal_3",
                    "pars_nominal_4",
                    "pars_nominal_5",
                    "pars_nominal_6",
                    "pars_nominal_7",
                    "pars_nominal_8",
                    "pars_nominal_9",
                    "pars_nominal_10",
                    "pars_ggum_2",
                    "pars_ggum_3",
                    "pars_ggum_4",
                    "pars_ggum_5",
                    "pars_ggum_6",
                    "pars_ggum_7",
                    "pars_ggum_8",
                    "pars_ggum_9",
                    "pars_ggum_10",
                    "pars_ghcm_2",
                    "pars_ghcm_3",
                    "pars_ghcm_4",
                    "pars_ghcm_5",
                    "pars_ghcm_6",
                    "pars_ghcm_7",
                    "pars_ghcm_8",
                    "pars_ghcm_9",
                    "pars_ghcm_10",
                    "pars_ULL_2",
                    "pars_ULL_3",
                    "pars_ULL_4",
                    "pars_ULL_5",
                    "pars_ULL_6",
                    "pars_ULL_7",
                    "pars_ULL_8",
                    "pars_ULL_9",
                    "pars_ULL_10",
                    "pars_Rasch_si",
                    "pars_2PL_si",
                    "pars_3PL_si",
                    "pars_3PLu_si",
                    "pars_4PL_si",
                    "pars_5PL_si",
                    "pars_graded_si_2",
                    "pars_graded_si_3",
                    "pars_graded_si_4",
                    "pars_graded_si_5",
                    "pars_graded_si_6",
                    "pars_graded_si_7",
                    "pars_graded_si_8",
                    "pars_graded_si_9",
                    "pars_graded_si_10",
                    "pars_gpcmIRT_si_2",
                    "pars_gpcmIRT_si_3",
                    "pars_gpcmIRT_si_4",
                    "pars_gpcmIRT_si_5",
                    "pars_gpcmIRT_si_6",
                    "pars_gpcmIRT_si_7",
                    "pars_gpcmIRT_si_8",
                    "pars_gpcmIRT_si_9",
                    "pars_gpcmIRT_si_10",
                    "pars_nominal_si_2",
                    "pars_nominal_si_3",
                    "pars_nominal_si_4",
                    "pars_nominal_si_5",
                    "pars_nominal_si_6",
                    "pars_nominal_si_7",
                    "pars_nominal_si_8",
                    "pars_nominal_si_9",
                    "pars_nominal_si_10",
                    "eq_direction",
                    "eq_anchor_mode",
                    "eq_anchors",
                    "eq_form",
                    "eq_m_sl",
                    "eq_m_hb",
                    "eq_m_mm",
                    "eq_m_ms",
                    "eq_m_mg",
                    "eq_sym_sl",
                    "eq_sym_hb",
                    "eq_name1",
                    "eq_name2",
                    "coef_ci",
                    "coef_se",
                    "ci_level",
                    "se_type")))
            self$add(jmvcore::Output$new(
                options=options,
                name="eq_theta",
                title="Equated ability estimates",
                varTitle="Equated ability",
                varDescription="Ability estimates (EAP) on the scale of the target form",
                measureType="continuous",
                clearWith=list(
                    "items",
                    "itemtype",
                    "restrict_grsm",
                    "restrict_rsm",
                    "restrict_pcm",
                    "restrict_gum",
                    "restrict_hcm",
                    "estimator",
                    "iter",
                    "tol",
                    "optimizer",
                    "accelerate",
                    "maxquad",
                    "dentype",
                    "latent_pars",
                    "latent_mean",
                    "latent_var",
                    "davidian",
                    "known_theta",
                    "use_fixed",
                    "fixed_mode",
                    "use_nested",
                    "key_table",
                    "pars_ncat",
                    "use_theta",
                    "asymptote",
                    "pars_Rasch",
                    "pars_2PL",
                    "pars_3PL",
                    "pars_3PLu",
                    "pars_4PL",
                    "pars_5PL",
                    "pars_ideal",
                    "pars_graded_2",
                    "pars_graded_3",
                    "pars_graded_4",
                    "pars_graded_5",
                    "pars_graded_6",
                    "pars_graded_7",
                    "pars_graded_8",
                    "pars_graded_9",
                    "pars_graded_10",
                    "pars_gpcmIRT_2",
                    "pars_gpcmIRT_3",
                    "pars_gpcmIRT_4",
                    "pars_gpcmIRT_5",
                    "pars_gpcmIRT_6",
                    "pars_gpcmIRT_7",
                    "pars_gpcmIRT_8",
                    "pars_gpcmIRT_9",
                    "pars_gpcmIRT_10",
                    "pars_nominal_2",
                    "pars_nominal_3",
                    "pars_nominal_4",
                    "pars_nominal_5",
                    "pars_nominal_6",
                    "pars_nominal_7",
                    "pars_nominal_8",
                    "pars_nominal_9",
                    "pars_nominal_10",
                    "pars_ggum_2",
                    "pars_ggum_3",
                    "pars_ggum_4",
                    "pars_ggum_5",
                    "pars_ggum_6",
                    "pars_ggum_7",
                    "pars_ggum_8",
                    "pars_ggum_9",
                    "pars_ggum_10",
                    "pars_ghcm_2",
                    "pars_ghcm_3",
                    "pars_ghcm_4",
                    "pars_ghcm_5",
                    "pars_ghcm_6",
                    "pars_ghcm_7",
                    "pars_ghcm_8",
                    "pars_ghcm_9",
                    "pars_ghcm_10",
                    "pars_ULL_2",
                    "pars_ULL_3",
                    "pars_ULL_4",
                    "pars_ULL_5",
                    "pars_ULL_6",
                    "pars_ULL_7",
                    "pars_ULL_8",
                    "pars_ULL_9",
                    "pars_ULL_10",
                    "pars_Rasch_si",
                    "pars_2PL_si",
                    "pars_3PL_si",
                    "pars_3PLu_si",
                    "pars_4PL_si",
                    "pars_5PL_si",
                    "pars_graded_si_2",
                    "pars_graded_si_3",
                    "pars_graded_si_4",
                    "pars_graded_si_5",
                    "pars_graded_si_6",
                    "pars_graded_si_7",
                    "pars_graded_si_8",
                    "pars_graded_si_9",
                    "pars_graded_si_10",
                    "pars_gpcmIRT_si_2",
                    "pars_gpcmIRT_si_3",
                    "pars_gpcmIRT_si_4",
                    "pars_gpcmIRT_si_5",
                    "pars_gpcmIRT_si_6",
                    "pars_gpcmIRT_si_7",
                    "pars_gpcmIRT_si_8",
                    "pars_gpcmIRT_si_9",
                    "pars_gpcmIRT_si_10",
                    "pars_nominal_si_2",
                    "pars_nominal_si_3",
                    "pars_nominal_si_4",
                    "pars_nominal_si_5",
                    "pars_nominal_si_6",
                    "pars_nominal_si_7",
                    "pars_nominal_si_8",
                    "pars_nominal_si_9",
                    "pars_nominal_si_10",
                    "se_type",
                    "eq_direction",
                    "eq_anchor_mode",
                    "eq_anchors",
                    "eq_form",
                    "eq_name1",
                    "eq_name2",
                    "eq_m_sl",
                    "eq_m_hb",
                    "eq_m_mm",
                    "eq_m_ms",
                    "eq_m_mg",
                    "eq_sym_sl",
                    "eq_sym_hb",
                    "coef_ci",
                    "coef_se",
                    "ci_level")))
            self$add(jmvcore::Output$new(
                options=options,
                name="eq_score",
                title="Equated observed scores",
                varTitle="Equated score",
                varDescription="Observed total score on the scale of the target form (observed-score equating)",
                measureType="continuous",
                clearWith=list(
                    "items",
                    "itemtype",
                    "restrict_grsm",
                    "restrict_rsm",
                    "restrict_pcm",
                    "restrict_gum",
                    "restrict_hcm",
                    "estimator",
                    "iter",
                    "tol",
                    "optimizer",
                    "accelerate",
                    "maxquad",
                    "dentype",
                    "latent_pars",
                    "latent_mean",
                    "latent_var",
                    "davidian",
                    "known_theta",
                    "use_fixed",
                    "fixed_mode",
                    "use_nested",
                    "key_table",
                    "pars_ncat",
                    "use_theta",
                    "asymptote",
                    "pars_Rasch",
                    "pars_2PL",
                    "pars_3PL",
                    "pars_3PLu",
                    "pars_4PL",
                    "pars_5PL",
                    "pars_ideal",
                    "pars_graded_2",
                    "pars_graded_3",
                    "pars_graded_4",
                    "pars_graded_5",
                    "pars_graded_6",
                    "pars_graded_7",
                    "pars_graded_8",
                    "pars_graded_9",
                    "pars_graded_10",
                    "pars_gpcmIRT_2",
                    "pars_gpcmIRT_3",
                    "pars_gpcmIRT_4",
                    "pars_gpcmIRT_5",
                    "pars_gpcmIRT_6",
                    "pars_gpcmIRT_7",
                    "pars_gpcmIRT_8",
                    "pars_gpcmIRT_9",
                    "pars_gpcmIRT_10",
                    "pars_nominal_2",
                    "pars_nominal_3",
                    "pars_nominal_4",
                    "pars_nominal_5",
                    "pars_nominal_6",
                    "pars_nominal_7",
                    "pars_nominal_8",
                    "pars_nominal_9",
                    "pars_nominal_10",
                    "pars_ggum_2",
                    "pars_ggum_3",
                    "pars_ggum_4",
                    "pars_ggum_5",
                    "pars_ggum_6",
                    "pars_ggum_7",
                    "pars_ggum_8",
                    "pars_ggum_9",
                    "pars_ggum_10",
                    "pars_ghcm_2",
                    "pars_ghcm_3",
                    "pars_ghcm_4",
                    "pars_ghcm_5",
                    "pars_ghcm_6",
                    "pars_ghcm_7",
                    "pars_ghcm_8",
                    "pars_ghcm_9",
                    "pars_ghcm_10",
                    "pars_ULL_2",
                    "pars_ULL_3",
                    "pars_ULL_4",
                    "pars_ULL_5",
                    "pars_ULL_6",
                    "pars_ULL_7",
                    "pars_ULL_8",
                    "pars_ULL_9",
                    "pars_ULL_10",
                    "pars_Rasch_si",
                    "pars_2PL_si",
                    "pars_3PL_si",
                    "pars_3PLu_si",
                    "pars_4PL_si",
                    "pars_5PL_si",
                    "pars_graded_si_2",
                    "pars_graded_si_3",
                    "pars_graded_si_4",
                    "pars_graded_si_5",
                    "pars_graded_si_6",
                    "pars_graded_si_7",
                    "pars_graded_si_8",
                    "pars_graded_si_9",
                    "pars_graded_si_10",
                    "pars_gpcmIRT_si_2",
                    "pars_gpcmIRT_si_3",
                    "pars_gpcmIRT_si_4",
                    "pars_gpcmIRT_si_5",
                    "pars_gpcmIRT_si_6",
                    "pars_gpcmIRT_si_7",
                    "pars_gpcmIRT_si_8",
                    "pars_gpcmIRT_si_9",
                    "pars_gpcmIRT_si_10",
                    "pars_nominal_si_2",
                    "pars_nominal_si_3",
                    "pars_nominal_si_4",
                    "pars_nominal_si_5",
                    "pars_nominal_si_6",
                    "pars_nominal_si_7",
                    "pars_nominal_si_8",
                    "pars_nominal_si_9",
                    "pars_nominal_si_10",
                    "se_type",
                    "eq_direction",
                    "eq_anchor_mode",
                    "eq_anchors",
                    "eq_form",
                    "eq_name1",
                    "eq_name2",
                    "eq_m_sl",
                    "eq_m_hb",
                    "eq_m_mm",
                    "eq_m_ms",
                    "eq_m_mg",
                    "eq_sym_sl",
                    "eq_sym_hb",
                    "coef_ci",
                    "coef_se",
                    "ci_level")))
            self$add(jmvcore::Output$new(
                options=options,
                name="eq_true",
                title="Equated true scores",
                varTitle="Equated true score",
                varDescription="Total score on the scale of the target form (true-score equating)",
                measureType="continuous",
                clearWith=list(
                    "items",
                    "itemtype",
                    "restrict_grsm",
                    "restrict_rsm",
                    "restrict_pcm",
                    "restrict_gum",
                    "restrict_hcm",
                    "estimator",
                    "iter",
                    "tol",
                    "optimizer",
                    "accelerate",
                    "maxquad",
                    "dentype",
                    "latent_pars",
                    "latent_mean",
                    "latent_var",
                    "davidian",
                    "known_theta",
                    "use_fixed",
                    "fixed_mode",
                    "use_nested",
                    "key_table",
                    "pars_ncat",
                    "use_theta",
                    "asymptote",
                    "pars_Rasch",
                    "pars_2PL",
                    "pars_3PL",
                    "pars_3PLu",
                    "pars_4PL",
                    "pars_5PL",
                    "pars_ideal",
                    "pars_graded_2",
                    "pars_graded_3",
                    "pars_graded_4",
                    "pars_graded_5",
                    "pars_graded_6",
                    "pars_graded_7",
                    "pars_graded_8",
                    "pars_graded_9",
                    "pars_graded_10",
                    "pars_gpcmIRT_2",
                    "pars_gpcmIRT_3",
                    "pars_gpcmIRT_4",
                    "pars_gpcmIRT_5",
                    "pars_gpcmIRT_6",
                    "pars_gpcmIRT_7",
                    "pars_gpcmIRT_8",
                    "pars_gpcmIRT_9",
                    "pars_gpcmIRT_10",
                    "pars_nominal_2",
                    "pars_nominal_3",
                    "pars_nominal_4",
                    "pars_nominal_5",
                    "pars_nominal_6",
                    "pars_nominal_7",
                    "pars_nominal_8",
                    "pars_nominal_9",
                    "pars_nominal_10",
                    "pars_ggum_2",
                    "pars_ggum_3",
                    "pars_ggum_4",
                    "pars_ggum_5",
                    "pars_ggum_6",
                    "pars_ggum_7",
                    "pars_ggum_8",
                    "pars_ggum_9",
                    "pars_ggum_10",
                    "pars_ghcm_2",
                    "pars_ghcm_3",
                    "pars_ghcm_4",
                    "pars_ghcm_5",
                    "pars_ghcm_6",
                    "pars_ghcm_7",
                    "pars_ghcm_8",
                    "pars_ghcm_9",
                    "pars_ghcm_10",
                    "pars_ULL_2",
                    "pars_ULL_3",
                    "pars_ULL_4",
                    "pars_ULL_5",
                    "pars_ULL_6",
                    "pars_ULL_7",
                    "pars_ULL_8",
                    "pars_ULL_9",
                    "pars_ULL_10",
                    "pars_Rasch_si",
                    "pars_2PL_si",
                    "pars_3PL_si",
                    "pars_3PLu_si",
                    "pars_4PL_si",
                    "pars_5PL_si",
                    "pars_graded_si_2",
                    "pars_graded_si_3",
                    "pars_graded_si_4",
                    "pars_graded_si_5",
                    "pars_graded_si_6",
                    "pars_graded_si_7",
                    "pars_graded_si_8",
                    "pars_graded_si_9",
                    "pars_graded_si_10",
                    "pars_gpcmIRT_si_2",
                    "pars_gpcmIRT_si_3",
                    "pars_gpcmIRT_si_4",
                    "pars_gpcmIRT_si_5",
                    "pars_gpcmIRT_si_6",
                    "pars_gpcmIRT_si_7",
                    "pars_gpcmIRT_si_8",
                    "pars_gpcmIRT_si_9",
                    "pars_gpcmIRT_si_10",
                    "pars_nominal_si_2",
                    "pars_nominal_si_3",
                    "pars_nominal_si_4",
                    "pars_nominal_si_5",
                    "pars_nominal_si_6",
                    "pars_nominal_si_7",
                    "pars_nominal_si_8",
                    "pars_nominal_si_9",
                    "pars_nominal_si_10",
                    "se_type",
                    "eq_direction",
                    "eq_anchor_mode",
                    "eq_anchors",
                    "eq_form",
                    "eq_name1",
                    "eq_name2",
                    "eq_m_sl",
                    "eq_m_hb",
                    "eq_m_mm",
                    "eq_m_ms",
                    "eq_m_mg",
                    "eq_sym_sl",
                    "eq_sym_hb",
                    "coef_ci",
                    "coef_se",
                    "ci_level")))
            self$add(R6::R6Class(
                inherit = jmvcore::Group,
                active = list(
                    icc_plot = function() private$.items[["icc_plot"]],
                    ccc_plot = function() private$.items[["ccc_plot"]]),
                private = list(),
                public=list(
                    initialize=function(options) {
                        super$initialize(
                            options=options,
                            name="iccGroup",
                            title="Item Characteristic Curves")
                        self$add(jmvcore::Image$new(
                            options=options,
                            name="icc_plot",
                            title="",
                            clearWith=list(
                                "item_label",
                                "items",
                                "itemtype",
                                "restrict_grsm",
                                "restrict_rsm",
                                "restrict_pcm",
                                "restrict_gum",
                                "restrict_hcm",
                                "estimator",
                                "iter",
                                "tol",
                                "optimizer",
                                "accelerate",
                                "maxquad",
                                "dentype",
                                "latent_pars",
                                "latent_mean",
                                "latent_var",
                                "davidian",
                                "known_theta",
                                "use_fixed",
                                "fixed_mode",
                                "use_nested",
                                "key_table",
                                "pars_ncat",
                                "use_theta",
                                "asymptote",
                                "pars_Rasch",
                                "pars_2PL",
                                "pars_3PL",
                                "pars_3PLu",
                                "pars_4PL",
                                "pars_5PL",
                                "pars_ideal",
                                "pars_graded_2",
                                "pars_graded_3",
                                "pars_graded_4",
                                "pars_graded_5",
                                "pars_graded_6",
                                "pars_graded_7",
                                "pars_graded_8",
                                "pars_graded_9",
                                "pars_graded_10",
                                "pars_gpcmIRT_2",
                                "pars_gpcmIRT_3",
                                "pars_gpcmIRT_4",
                                "pars_gpcmIRT_5",
                                "pars_gpcmIRT_6",
                                "pars_gpcmIRT_7",
                                "pars_gpcmIRT_8",
                                "pars_gpcmIRT_9",
                                "pars_gpcmIRT_10",
                                "pars_nominal_2",
                                "pars_nominal_3",
                                "pars_nominal_4",
                                "pars_nominal_5",
                                "pars_nominal_6",
                                "pars_nominal_7",
                                "pars_nominal_8",
                                "pars_nominal_9",
                                "pars_nominal_10",
                                "pars_ggum_2",
                                "pars_ggum_3",
                                "pars_ggum_4",
                                "pars_ggum_5",
                                "pars_ggum_6",
                                "pars_ggum_7",
                                "pars_ggum_8",
                                "pars_ggum_9",
                                "pars_ggum_10",
                                "pars_ghcm_2",
                                "pars_ghcm_3",
                                "pars_ghcm_4",
                                "pars_ghcm_5",
                                "pars_ghcm_6",
                                "pars_ghcm_7",
                                "pars_ghcm_8",
                                "pars_ghcm_9",
                                "pars_ghcm_10",
                                "pars_ULL_2",
                                "pars_ULL_3",
                                "pars_ULL_4",
                                "pars_ULL_5",
                                "pars_ULL_6",
                                "pars_ULL_7",
                                "pars_ULL_8",
                                "pars_ULL_9",
                                "pars_ULL_10",
                                "parameterization",
                                "pars_Rasch_si",
                                "pars_2PL_si",
                                "pars_3PL_si",
                                "pars_3PLu_si",
                                "pars_4PL_si",
                                "pars_5PL_si",
                                "pars_graded_si_2",
                                "pars_graded_si_3",
                                "pars_graded_si_4",
                                "pars_graded_si_5",
                                "pars_graded_si_6",
                                "pars_graded_si_7",
                                "pars_graded_si_8",
                                "pars_graded_si_9",
                                "pars_graded_si_10",
                                "pars_gpcmIRT_si_2",
                                "pars_gpcmIRT_si_3",
                                "pars_gpcmIRT_si_4",
                                "pars_gpcmIRT_si_5",
                                "pars_gpcmIRT_si_6",
                                "pars_gpcmIRT_si_7",
                                "pars_gpcmIRT_si_8",
                                "pars_gpcmIRT_si_9",
                                "pars_gpcmIRT_si_10",
                                "pars_nominal_si_2",
                                "pars_nominal_si_3",
                                "pars_nominal_si_4",
                                "pars_nominal_si_5",
                                "pars_nominal_si_6",
                                "pars_nominal_si_7",
                                "pars_nominal_si_8",
                                "pars_nominal_si_9",
                                "pars_nominal_si_10",
                                "plot_items",
                                "facet_items",
                                "facet_cats",
                                "coef_ci",
                                "coef_se",
                                "ci_level",
                                "seed",
                                "se_type",
                                "plot_theta_l",
                                "plot_theta_u",
                                "plot_range",
                                "emp_range",
                                "emp_method",
                                "emp_clip",
                                "plot_timer",
                                "eq_direction",
                                "eq_anchor_mode",
                                "eq_anchors",
                                "eq_form",
                                "eq_m_sl",
                                "eq_m_hb",
                                "eq_m_mm",
                                "eq_m_ms",
                                "eq_m_mg",
                                "eq_sym_sl",
                                "eq_sym_hb",
                                "eq_name1",
                                "eq_name2"),
                            width=450,
                            height=450,
                            renderFun=".eq_icc_plot"))
                        self$add(jmvcore::Image$new(
                            options=options,
                            name="ccc_plot",
                            title="",
                            clearWith=list(
                                "item_label",
                                "items",
                                "itemtype",
                                "restrict_grsm",
                                "restrict_rsm",
                                "restrict_pcm",
                                "restrict_gum",
                                "restrict_hcm",
                                "estimator",
                                "iter",
                                "tol",
                                "optimizer",
                                "accelerate",
                                "maxquad",
                                "dentype",
                                "latent_pars",
                                "latent_mean",
                                "latent_var",
                                "davidian",
                                "known_theta",
                                "use_fixed",
                                "fixed_mode",
                                "use_nested",
                                "key_table",
                                "pars_ncat",
                                "use_theta",
                                "asymptote",
                                "pars_Rasch",
                                "pars_2PL",
                                "pars_3PL",
                                "pars_3PLu",
                                "pars_4PL",
                                "pars_5PL",
                                "pars_ideal",
                                "pars_graded_2",
                                "pars_graded_3",
                                "pars_graded_4",
                                "pars_graded_5",
                                "pars_graded_6",
                                "pars_graded_7",
                                "pars_graded_8",
                                "pars_graded_9",
                                "pars_graded_10",
                                "pars_gpcmIRT_2",
                                "pars_gpcmIRT_3",
                                "pars_gpcmIRT_4",
                                "pars_gpcmIRT_5",
                                "pars_gpcmIRT_6",
                                "pars_gpcmIRT_7",
                                "pars_gpcmIRT_8",
                                "pars_gpcmIRT_9",
                                "pars_gpcmIRT_10",
                                "pars_nominal_2",
                                "pars_nominal_3",
                                "pars_nominal_4",
                                "pars_nominal_5",
                                "pars_nominal_6",
                                "pars_nominal_7",
                                "pars_nominal_8",
                                "pars_nominal_9",
                                "pars_nominal_10",
                                "pars_ggum_2",
                                "pars_ggum_3",
                                "pars_ggum_4",
                                "pars_ggum_5",
                                "pars_ggum_6",
                                "pars_ggum_7",
                                "pars_ggum_8",
                                "pars_ggum_9",
                                "pars_ggum_10",
                                "pars_ghcm_2",
                                "pars_ghcm_3",
                                "pars_ghcm_4",
                                "pars_ghcm_5",
                                "pars_ghcm_6",
                                "pars_ghcm_7",
                                "pars_ghcm_8",
                                "pars_ghcm_9",
                                "pars_ghcm_10",
                                "pars_ULL_2",
                                "pars_ULL_3",
                                "pars_ULL_4",
                                "pars_ULL_5",
                                "pars_ULL_6",
                                "pars_ULL_7",
                                "pars_ULL_8",
                                "pars_ULL_9",
                                "pars_ULL_10",
                                "parameterization",
                                "pars_Rasch_si",
                                "pars_2PL_si",
                                "pars_3PL_si",
                                "pars_3PLu_si",
                                "pars_4PL_si",
                                "pars_5PL_si",
                                "pars_graded_si_2",
                                "pars_graded_si_3",
                                "pars_graded_si_4",
                                "pars_graded_si_5",
                                "pars_graded_si_6",
                                "pars_graded_si_7",
                                "pars_graded_si_8",
                                "pars_graded_si_9",
                                "pars_graded_si_10",
                                "pars_gpcmIRT_si_2",
                                "pars_gpcmIRT_si_3",
                                "pars_gpcmIRT_si_4",
                                "pars_gpcmIRT_si_5",
                                "pars_gpcmIRT_si_6",
                                "pars_gpcmIRT_si_7",
                                "pars_gpcmIRT_si_8",
                                "pars_gpcmIRT_si_9",
                                "pars_gpcmIRT_si_10",
                                "pars_nominal_si_2",
                                "pars_nominal_si_3",
                                "pars_nominal_si_4",
                                "pars_nominal_si_5",
                                "pars_nominal_si_6",
                                "pars_nominal_si_7",
                                "pars_nominal_si_8",
                                "pars_nominal_si_9",
                                "pars_nominal_si_10",
                                "plot_items",
                                "facet_items",
                                "facet_cats",
                                "coef_ci",
                                "coef_se",
                                "ci_level",
                                "seed",
                                "se_type",
                                "plot_theta_l",
                                "plot_theta_u",
                                "plot_range",
                                "emp_range",
                                "emp_method",
                                "emp_clip",
                                "plot_timer",
                                "eq_direction",
                                "eq_anchor_mode",
                                "eq_anchors",
                                "eq_form",
                                "eq_m_sl",
                                "eq_m_hb",
                                "eq_m_mm",
                                "eq_m_ms",
                                "eq_m_mg",
                                "eq_sym_sl",
                                "eq_sym_hb",
                                "eq_name1",
                                "eq_name2"),
                            width=450,
                            height=450,
                            renderFun=".eq_ccc_plot"))}))$new(options=options))
            self$add(jmvcore::Image$new(
                options=options,
                name="tcc_plot",
                title="Test Characteristic Curve",
                clearWith=list(
                    "items",
                    "itemtype",
                    "restrict_grsm",
                    "restrict_rsm",
                    "restrict_pcm",
                    "restrict_gum",
                    "restrict_hcm",
                    "estimator",
                    "iter",
                    "tol",
                    "optimizer",
                    "accelerate",
                    "maxquad",
                    "dentype",
                    "latent_pars",
                    "latent_mean",
                    "latent_var",
                    "davidian",
                    "known_theta",
                    "use_fixed",
                    "fixed_mode",
                    "use_nested",
                    "key_table",
                    "pars_ncat",
                    "use_theta",
                    "asymptote",
                    "pars_Rasch",
                    "pars_2PL",
                    "pars_3PL",
                    "pars_3PLu",
                    "pars_4PL",
                    "pars_5PL",
                    "pars_ideal",
                    "pars_graded_2",
                    "pars_graded_3",
                    "pars_graded_4",
                    "pars_graded_5",
                    "pars_graded_6",
                    "pars_graded_7",
                    "pars_graded_8",
                    "pars_graded_9",
                    "pars_graded_10",
                    "pars_gpcmIRT_2",
                    "pars_gpcmIRT_3",
                    "pars_gpcmIRT_4",
                    "pars_gpcmIRT_5",
                    "pars_gpcmIRT_6",
                    "pars_gpcmIRT_7",
                    "pars_gpcmIRT_8",
                    "pars_gpcmIRT_9",
                    "pars_gpcmIRT_10",
                    "pars_nominal_2",
                    "pars_nominal_3",
                    "pars_nominal_4",
                    "pars_nominal_5",
                    "pars_nominal_6",
                    "pars_nominal_7",
                    "pars_nominal_8",
                    "pars_nominal_9",
                    "pars_nominal_10",
                    "pars_ggum_2",
                    "pars_ggum_3",
                    "pars_ggum_4",
                    "pars_ggum_5",
                    "pars_ggum_6",
                    "pars_ggum_7",
                    "pars_ggum_8",
                    "pars_ggum_9",
                    "pars_ggum_10",
                    "pars_ghcm_2",
                    "pars_ghcm_3",
                    "pars_ghcm_4",
                    "pars_ghcm_5",
                    "pars_ghcm_6",
                    "pars_ghcm_7",
                    "pars_ghcm_8",
                    "pars_ghcm_9",
                    "pars_ghcm_10",
                    "pars_ULL_2",
                    "pars_ULL_3",
                    "pars_ULL_4",
                    "pars_ULL_5",
                    "pars_ULL_6",
                    "pars_ULL_7",
                    "pars_ULL_8",
                    "pars_ULL_9",
                    "pars_ULL_10",
                    "parameterization",
                    "pars_Rasch_si",
                    "pars_2PL_si",
                    "pars_3PL_si",
                    "pars_3PLu_si",
                    "pars_4PL_si",
                    "pars_5PL_si",
                    "pars_graded_si_2",
                    "pars_graded_si_3",
                    "pars_graded_si_4",
                    "pars_graded_si_5",
                    "pars_graded_si_6",
                    "pars_graded_si_7",
                    "pars_graded_si_8",
                    "pars_graded_si_9",
                    "pars_graded_si_10",
                    "pars_gpcmIRT_si_2",
                    "pars_gpcmIRT_si_3",
                    "pars_gpcmIRT_si_4",
                    "pars_gpcmIRT_si_5",
                    "pars_gpcmIRT_si_6",
                    "pars_gpcmIRT_si_7",
                    "pars_gpcmIRT_si_8",
                    "pars_gpcmIRT_si_9",
                    "pars_gpcmIRT_si_10",
                    "pars_nominal_si_2",
                    "pars_nominal_si_3",
                    "pars_nominal_si_4",
                    "pars_nominal_si_5",
                    "pars_nominal_si_6",
                    "pars_nominal_si_7",
                    "pars_nominal_si_8",
                    "pars_nominal_si_9",
                    "pars_nominal_si_10",
                    "plot_theta_l",
                    "plot_theta_u",
                    "plot_range",
                    "emp_range",
                    "emp_method",
                    "emp_clip",
                    "coef_ci",
                    "coef_se",
                    "ci_level",
                    "seed",
                    "se_type",
                    "plot_timer",
                    "eq_direction",
                    "eq_anchor_mode",
                    "eq_anchors",
                    "eq_form",
                    "eq_m_sl",
                    "eq_m_hb",
                    "eq_m_mm",
                    "eq_m_ms",
                    "eq_m_mg",
                    "eq_sym_sl",
                    "eq_sym_hb",
                    "eq_name1",
                    "eq_name2"),
                width=450,
                height=450,
                renderFun=".eq_tcc_plot"))
            self$add(jmvcore::Table$new(
                options=options,
                name="eqPars1",
                title="Item Parameters",
                clearWith=list(
                    "parameterization",
                    "nested_compact",
                    "show_ak",
                    "items",
                    "itemtype",
                    "restrict_grsm",
                    "restrict_rsm",
                    "restrict_pcm",
                    "restrict_gum",
                    "restrict_hcm",
                    "estimator",
                    "iter",
                    "tol",
                    "optimizer",
                    "accelerate",
                    "maxquad",
                    "dentype",
                    "latent_pars",
                    "latent_mean",
                    "latent_var",
                    "davidian",
                    "known_theta",
                    "use_fixed",
                    "fixed_mode",
                    "use_nested",
                    "key_table",
                    "pars_ncat",
                    "use_theta",
                    "asymptote",
                    "pars_Rasch",
                    "pars_2PL",
                    "pars_3PL",
                    "pars_3PLu",
                    "pars_4PL",
                    "pars_5PL",
                    "pars_ideal",
                    "pars_graded_2",
                    "pars_graded_3",
                    "pars_graded_4",
                    "pars_graded_5",
                    "pars_graded_6",
                    "pars_graded_7",
                    "pars_graded_8",
                    "pars_graded_9",
                    "pars_graded_10",
                    "pars_gpcmIRT_2",
                    "pars_gpcmIRT_3",
                    "pars_gpcmIRT_4",
                    "pars_gpcmIRT_5",
                    "pars_gpcmIRT_6",
                    "pars_gpcmIRT_7",
                    "pars_gpcmIRT_8",
                    "pars_gpcmIRT_9",
                    "pars_gpcmIRT_10",
                    "pars_nominal_2",
                    "pars_nominal_3",
                    "pars_nominal_4",
                    "pars_nominal_5",
                    "pars_nominal_6",
                    "pars_nominal_7",
                    "pars_nominal_8",
                    "pars_nominal_9",
                    "pars_nominal_10",
                    "pars_ggum_2",
                    "pars_ggum_3",
                    "pars_ggum_4",
                    "pars_ggum_5",
                    "pars_ggum_6",
                    "pars_ggum_7",
                    "pars_ggum_8",
                    "pars_ggum_9",
                    "pars_ggum_10",
                    "pars_ghcm_2",
                    "pars_ghcm_3",
                    "pars_ghcm_4",
                    "pars_ghcm_5",
                    "pars_ghcm_6",
                    "pars_ghcm_7",
                    "pars_ghcm_8",
                    "pars_ghcm_9",
                    "pars_ghcm_10",
                    "pars_ULL_2",
                    "pars_ULL_3",
                    "pars_ULL_4",
                    "pars_ULL_5",
                    "pars_ULL_6",
                    "pars_ULL_7",
                    "pars_ULL_8",
                    "pars_ULL_9",
                    "pars_ULL_10",
                    "pars_Rasch_si",
                    "pars_2PL_si",
                    "pars_3PL_si",
                    "pars_3PLu_si",
                    "pars_4PL_si",
                    "pars_5PL_si",
                    "pars_graded_si_2",
                    "pars_graded_si_3",
                    "pars_graded_si_4",
                    "pars_graded_si_5",
                    "pars_graded_si_6",
                    "pars_graded_si_7",
                    "pars_graded_si_8",
                    "pars_graded_si_9",
                    "pars_graded_si_10",
                    "pars_gpcmIRT_si_2",
                    "pars_gpcmIRT_si_3",
                    "pars_gpcmIRT_si_4",
                    "pars_gpcmIRT_si_5",
                    "pars_gpcmIRT_si_6",
                    "pars_gpcmIRT_si_7",
                    "pars_gpcmIRT_si_8",
                    "pars_gpcmIRT_si_9",
                    "pars_gpcmIRT_si_10",
                    "pars_nominal_si_2",
                    "pars_nominal_si_3",
                    "pars_nominal_si_4",
                    "pars_nominal_si_5",
                    "pars_nominal_si_6",
                    "pars_nominal_si_7",
                    "pars_nominal_si_8",
                    "pars_nominal_si_9",
                    "pars_nominal_si_10",
                    "se_type",
                    "eq_direction",
                    "eq_anchor_mode",
                    "eq_anchors",
                    "eq_form",
                    "eq_name1",
                    "eq_name2"),
                columns=list(
                    list(
                        `name`="item", 
                        `title`="Item", 
                        `type`="text")),
                visible=FALSE))
            self$add(jmvcore::Table$new(
                options=options,
                name="eqPars2",
                title="Item Parameters",
                clearWith=list(
                    "parameterization",
                    "nested_compact",
                    "show_ak",
                    "items",
                    "itemtype",
                    "restrict_grsm",
                    "restrict_rsm",
                    "restrict_pcm",
                    "restrict_gum",
                    "restrict_hcm",
                    "estimator",
                    "iter",
                    "tol",
                    "optimizer",
                    "accelerate",
                    "maxquad",
                    "dentype",
                    "latent_pars",
                    "latent_mean",
                    "latent_var",
                    "davidian",
                    "known_theta",
                    "use_fixed",
                    "fixed_mode",
                    "use_nested",
                    "key_table",
                    "pars_ncat",
                    "use_theta",
                    "asymptote",
                    "pars_Rasch",
                    "pars_2PL",
                    "pars_3PL",
                    "pars_3PLu",
                    "pars_4PL",
                    "pars_5PL",
                    "pars_ideal",
                    "pars_graded_2",
                    "pars_graded_3",
                    "pars_graded_4",
                    "pars_graded_5",
                    "pars_graded_6",
                    "pars_graded_7",
                    "pars_graded_8",
                    "pars_graded_9",
                    "pars_graded_10",
                    "pars_gpcmIRT_2",
                    "pars_gpcmIRT_3",
                    "pars_gpcmIRT_4",
                    "pars_gpcmIRT_5",
                    "pars_gpcmIRT_6",
                    "pars_gpcmIRT_7",
                    "pars_gpcmIRT_8",
                    "pars_gpcmIRT_9",
                    "pars_gpcmIRT_10",
                    "pars_nominal_2",
                    "pars_nominal_3",
                    "pars_nominal_4",
                    "pars_nominal_5",
                    "pars_nominal_6",
                    "pars_nominal_7",
                    "pars_nominal_8",
                    "pars_nominal_9",
                    "pars_nominal_10",
                    "pars_ggum_2",
                    "pars_ggum_3",
                    "pars_ggum_4",
                    "pars_ggum_5",
                    "pars_ggum_6",
                    "pars_ggum_7",
                    "pars_ggum_8",
                    "pars_ggum_9",
                    "pars_ggum_10",
                    "pars_ghcm_2",
                    "pars_ghcm_3",
                    "pars_ghcm_4",
                    "pars_ghcm_5",
                    "pars_ghcm_6",
                    "pars_ghcm_7",
                    "pars_ghcm_8",
                    "pars_ghcm_9",
                    "pars_ghcm_10",
                    "pars_ULL_2",
                    "pars_ULL_3",
                    "pars_ULL_4",
                    "pars_ULL_5",
                    "pars_ULL_6",
                    "pars_ULL_7",
                    "pars_ULL_8",
                    "pars_ULL_9",
                    "pars_ULL_10",
                    "pars_Rasch_si",
                    "pars_2PL_si",
                    "pars_3PL_si",
                    "pars_3PLu_si",
                    "pars_4PL_si",
                    "pars_5PL_si",
                    "pars_graded_si_2",
                    "pars_graded_si_3",
                    "pars_graded_si_4",
                    "pars_graded_si_5",
                    "pars_graded_si_6",
                    "pars_graded_si_7",
                    "pars_graded_si_8",
                    "pars_graded_si_9",
                    "pars_graded_si_10",
                    "pars_gpcmIRT_si_2",
                    "pars_gpcmIRT_si_3",
                    "pars_gpcmIRT_si_4",
                    "pars_gpcmIRT_si_5",
                    "pars_gpcmIRT_si_6",
                    "pars_gpcmIRT_si_7",
                    "pars_gpcmIRT_si_8",
                    "pars_gpcmIRT_si_9",
                    "pars_gpcmIRT_si_10",
                    "pars_nominal_si_2",
                    "pars_nominal_si_3",
                    "pars_nominal_si_4",
                    "pars_nominal_si_5",
                    "pars_nominal_si_6",
                    "pars_nominal_si_7",
                    "pars_nominal_si_8",
                    "pars_nominal_si_9",
                    "pars_nominal_si_10",
                    "se_type",
                    "eq_direction",
                    "eq_anchor_mode",
                    "eq_anchors",
                    "eq_form",
                    "eq_name1",
                    "eq_name2"),
                columns=list(
                    list(
                        `name`="item", 
                        `title`="Item", 
                        `type`="text")),
                visible=FALSE))
            self$add(jmvcore::Table$new(
                options=options,
                name="modelState",
                visible=FALSE,
                columns=list(),
                clearWith=list(
                    "items",
                    "itemtype",
                    "restrict_grsm",
                    "restrict_rsm",
                    "restrict_pcm",
                    "restrict_gum",
                    "restrict_hcm",
                    "estimator",
                    "iter",
                    "tol",
                    "optimizer",
                    "accelerate",
                    "maxquad",
                    "dentype",
                    "latent_pars",
                    "latent_mean",
                    "latent_var",
                    "davidian",
                    "known_theta",
                    "use_fixed",
                    "fixed_mode",
                    "use_nested",
                    "key_table",
                    "pars_ncat",
                    "use_theta",
                    "asymptote",
                    "pars_Rasch",
                    "pars_2PL",
                    "pars_3PL",
                    "pars_3PLu",
                    "pars_4PL",
                    "pars_5PL",
                    "pars_ideal",
                    "pars_graded_2",
                    "pars_graded_3",
                    "pars_graded_4",
                    "pars_graded_5",
                    "pars_graded_6",
                    "pars_graded_7",
                    "pars_graded_8",
                    "pars_graded_9",
                    "pars_graded_10",
                    "pars_gpcmIRT_2",
                    "pars_gpcmIRT_3",
                    "pars_gpcmIRT_4",
                    "pars_gpcmIRT_5",
                    "pars_gpcmIRT_6",
                    "pars_gpcmIRT_7",
                    "pars_gpcmIRT_8",
                    "pars_gpcmIRT_9",
                    "pars_gpcmIRT_10",
                    "pars_nominal_2",
                    "pars_nominal_3",
                    "pars_nominal_4",
                    "pars_nominal_5",
                    "pars_nominal_6",
                    "pars_nominal_7",
                    "pars_nominal_8",
                    "pars_nominal_9",
                    "pars_nominal_10",
                    "pars_ggum_2",
                    "pars_ggum_3",
                    "pars_ggum_4",
                    "pars_ggum_5",
                    "pars_ggum_6",
                    "pars_ggum_7",
                    "pars_ggum_8",
                    "pars_ggum_9",
                    "pars_ggum_10",
                    "pars_ghcm_2",
                    "pars_ghcm_3",
                    "pars_ghcm_4",
                    "pars_ghcm_5",
                    "pars_ghcm_6",
                    "pars_ghcm_7",
                    "pars_ghcm_8",
                    "pars_ghcm_9",
                    "pars_ghcm_10",
                    "pars_ULL_2",
                    "pars_ULL_3",
                    "pars_ULL_4",
                    "pars_ULL_5",
                    "pars_ULL_6",
                    "pars_ULL_7",
                    "pars_ULL_8",
                    "pars_ULL_9",
                    "pars_ULL_10",
                    "pars_Rasch_si",
                    "pars_2PL_si",
                    "pars_3PL_si",
                    "pars_3PLu_si",
                    "pars_4PL_si",
                    "pars_5PL_si",
                    "pars_graded_si_2",
                    "pars_graded_si_3",
                    "pars_graded_si_4",
                    "pars_graded_si_5",
                    "pars_graded_si_6",
                    "pars_graded_si_7",
                    "pars_graded_si_8",
                    "pars_graded_si_9",
                    "pars_graded_si_10",
                    "pars_gpcmIRT_si_2",
                    "pars_gpcmIRT_si_3",
                    "pars_gpcmIRT_si_4",
                    "pars_gpcmIRT_si_5",
                    "pars_gpcmIRT_si_6",
                    "pars_gpcmIRT_si_7",
                    "pars_gpcmIRT_si_8",
                    "pars_gpcmIRT_si_9",
                    "pars_gpcmIRT_si_10",
                    "pars_nominal_si_2",
                    "pars_nominal_si_3",
                    "pars_nominal_si_4",
                    "pars_nominal_si_5",
                    "pars_nominal_si_6",
                    "pars_nominal_si_7",
                    "pars_nominal_si_8",
                    "pars_nominal_si_9",
                    "pars_nominal_si_10")))
            self$add(jmvcore::Table$new(
                options=options,
                name="seModelState",
                visible=FALSE,
                columns=list(),
                clearWith=list(
                    "items",
                    "itemtype",
                    "restrict_grsm",
                    "restrict_rsm",
                    "restrict_pcm",
                    "restrict_gum",
                    "restrict_hcm",
                    "estimator",
                    "iter",
                    "tol",
                    "optimizer",
                    "accelerate",
                    "maxquad",
                    "dentype",
                    "latent_pars",
                    "latent_mean",
                    "latent_var",
                    "davidian",
                    "known_theta",
                    "use_fixed",
                    "fixed_mode",
                    "se_type",
                    "use_nested",
                    "key_table",
                    "pars_ncat",
                    "use_theta",
                    "asymptote",
                    "pars_Rasch",
                    "pars_2PL",
                    "pars_3PL",
                    "pars_3PLu",
                    "pars_4PL",
                    "pars_5PL",
                    "pars_ideal",
                    "pars_graded_2",
                    "pars_graded_3",
                    "pars_graded_4",
                    "pars_graded_5",
                    "pars_graded_6",
                    "pars_graded_7",
                    "pars_graded_8",
                    "pars_graded_9",
                    "pars_graded_10",
                    "pars_gpcmIRT_2",
                    "pars_gpcmIRT_3",
                    "pars_gpcmIRT_4",
                    "pars_gpcmIRT_5",
                    "pars_gpcmIRT_6",
                    "pars_gpcmIRT_7",
                    "pars_gpcmIRT_8",
                    "pars_gpcmIRT_9",
                    "pars_gpcmIRT_10",
                    "pars_nominal_2",
                    "pars_nominal_3",
                    "pars_nominal_4",
                    "pars_nominal_5",
                    "pars_nominal_6",
                    "pars_nominal_7",
                    "pars_nominal_8",
                    "pars_nominal_9",
                    "pars_nominal_10",
                    "pars_ggum_2",
                    "pars_ggum_3",
                    "pars_ggum_4",
                    "pars_ggum_5",
                    "pars_ggum_6",
                    "pars_ggum_7",
                    "pars_ggum_8",
                    "pars_ggum_9",
                    "pars_ggum_10",
                    "pars_ghcm_2",
                    "pars_ghcm_3",
                    "pars_ghcm_4",
                    "pars_ghcm_5",
                    "pars_ghcm_6",
                    "pars_ghcm_7",
                    "pars_ghcm_8",
                    "pars_ghcm_9",
                    "pars_ghcm_10",
                    "pars_ULL_2",
                    "pars_ULL_3",
                    "pars_ULL_4",
                    "pars_ULL_5",
                    "pars_ULL_6",
                    "pars_ULL_7",
                    "pars_ULL_8",
                    "pars_ULL_9",
                    "pars_ULL_10",
                    "pars_Rasch_si",
                    "pars_2PL_si",
                    "pars_3PL_si",
                    "pars_3PLu_si",
                    "pars_4PL_si",
                    "pars_5PL_si",
                    "pars_graded_si_2",
                    "pars_graded_si_3",
                    "pars_graded_si_4",
                    "pars_graded_si_5",
                    "pars_graded_si_6",
                    "pars_graded_si_7",
                    "pars_graded_si_8",
                    "pars_graded_si_9",
                    "pars_graded_si_10",
                    "pars_gpcmIRT_si_2",
                    "pars_gpcmIRT_si_3",
                    "pars_gpcmIRT_si_4",
                    "pars_gpcmIRT_si_5",
                    "pars_gpcmIRT_si_6",
                    "pars_gpcmIRT_si_7",
                    "pars_gpcmIRT_si_8",
                    "pars_gpcmIRT_si_9",
                    "pars_gpcmIRT_si_10",
                    "pars_nominal_si_2",
                    "pars_nominal_si_3",
                    "pars_nominal_si_4",
                    "pars_nominal_si_5",
                    "pars_nominal_si_6",
                    "pars_nominal_si_7",
                    "pars_nominal_si_8",
                    "pars_nominal_si_9",
                    "pars_nominal_si_10")))
            self$add(jmvcore::Table$new(
                options=options,
                name="comparisonState",
                visible=FALSE,
                columns=list(),
                clearWith=list(
                    "items",
                    "itemtype",
                    "restrict_grsm",
                    "restrict_rsm",
                    "restrict_pcm",
                    "restrict_gum",
                    "restrict_hcm",
                    "altitemtype",
                    "altasymptote",
                    "estimator",
                    "iter",
                    "tol",
                    "optimizer",
                    "accelerate",
                    "maxquad",
                    "dentype",
                    "latent_pars",
                    "latent_mean",
                    "latent_var",
                    "davidian",
                    "known_theta",
                    "use_fixed",
                    "fixed_mode",
                    "use_nested",
                    "key_table",
                    "pars_ncat",
                    "use_theta",
                    "asymptote",
                    "pars_Rasch",
                    "pars_2PL",
                    "pars_3PL",
                    "pars_3PLu",
                    "pars_4PL",
                    "pars_5PL",
                    "pars_ideal",
                    "pars_graded_2",
                    "pars_graded_3",
                    "pars_graded_4",
                    "pars_graded_5",
                    "pars_graded_6",
                    "pars_graded_7",
                    "pars_graded_8",
                    "pars_graded_9",
                    "pars_graded_10",
                    "pars_gpcmIRT_2",
                    "pars_gpcmIRT_3",
                    "pars_gpcmIRT_4",
                    "pars_gpcmIRT_5",
                    "pars_gpcmIRT_6",
                    "pars_gpcmIRT_7",
                    "pars_gpcmIRT_8",
                    "pars_gpcmIRT_9",
                    "pars_gpcmIRT_10",
                    "pars_nominal_2",
                    "pars_nominal_3",
                    "pars_nominal_4",
                    "pars_nominal_5",
                    "pars_nominal_6",
                    "pars_nominal_7",
                    "pars_nominal_8",
                    "pars_nominal_9",
                    "pars_nominal_10",
                    "pars_ggum_2",
                    "pars_ggum_3",
                    "pars_ggum_4",
                    "pars_ggum_5",
                    "pars_ggum_6",
                    "pars_ggum_7",
                    "pars_ggum_8",
                    "pars_ggum_9",
                    "pars_ggum_10",
                    "pars_ghcm_2",
                    "pars_ghcm_3",
                    "pars_ghcm_4",
                    "pars_ghcm_5",
                    "pars_ghcm_6",
                    "pars_ghcm_7",
                    "pars_ghcm_8",
                    "pars_ghcm_9",
                    "pars_ghcm_10",
                    "pars_ULL_2",
                    "pars_ULL_3",
                    "pars_ULL_4",
                    "pars_ULL_5",
                    "pars_ULL_6",
                    "pars_ULL_7",
                    "pars_ULL_8",
                    "pars_ULL_9",
                    "pars_ULL_10",
                    "pars_Rasch_si",
                    "pars_2PL_si",
                    "pars_3PL_si",
                    "pars_3PLu_si",
                    "pars_4PL_si",
                    "pars_5PL_si",
                    "pars_graded_si_2",
                    "pars_graded_si_3",
                    "pars_graded_si_4",
                    "pars_graded_si_5",
                    "pars_graded_si_6",
                    "pars_graded_si_7",
                    "pars_graded_si_8",
                    "pars_graded_si_9",
                    "pars_graded_si_10",
                    "pars_gpcmIRT_si_2",
                    "pars_gpcmIRT_si_3",
                    "pars_gpcmIRT_si_4",
                    "pars_gpcmIRT_si_5",
                    "pars_gpcmIRT_si_6",
                    "pars_gpcmIRT_si_7",
                    "pars_gpcmIRT_si_8",
                    "pars_gpcmIRT_si_9",
                    "pars_gpcmIRT_si_10",
                    "pars_nominal_si_2",
                    "pars_nominal_si_3",
                    "pars_nominal_si_4",
                    "pars_nominal_si_5",
                    "pars_nominal_si_6",
                    "pars_nominal_si_7",
                    "pars_nominal_si_8",
                    "pars_nominal_si_9",
                    "pars_nominal_si_10")))
            self$add(jmvcore::Table$new(
                options=options,
                name="eqModelState",
                visible=FALSE,
                columns=list(),
                clearWith=list(
                    "eq_form",
                    "items",
                    "itemtype",
                    "restrict_grsm",
                    "restrict_rsm",
                    "restrict_pcm",
                    "restrict_gum",
                    "restrict_hcm",
                    "estimator",
                    "iter",
                    "tol",
                    "optimizer",
                    "accelerate",
                    "maxquad",
                    "dentype",
                    "latent_pars",
                    "latent_mean",
                    "latent_var",
                    "davidian",
                    "known_theta",
                    "use_fixed",
                    "fixed_mode",
                    "use_nested",
                    "key_table",
                    "pars_ncat",
                    "use_theta",
                    "asymptote",
                    "pars_Rasch",
                    "pars_2PL",
                    "pars_3PL",
                    "pars_3PLu",
                    "pars_4PL",
                    "pars_5PL",
                    "pars_ideal",
                    "pars_graded_2",
                    "pars_graded_3",
                    "pars_graded_4",
                    "pars_graded_5",
                    "pars_graded_6",
                    "pars_graded_7",
                    "pars_graded_8",
                    "pars_graded_9",
                    "pars_graded_10",
                    "pars_gpcmIRT_2",
                    "pars_gpcmIRT_3",
                    "pars_gpcmIRT_4",
                    "pars_gpcmIRT_5",
                    "pars_gpcmIRT_6",
                    "pars_gpcmIRT_7",
                    "pars_gpcmIRT_8",
                    "pars_gpcmIRT_9",
                    "pars_gpcmIRT_10",
                    "pars_nominal_2",
                    "pars_nominal_3",
                    "pars_nominal_4",
                    "pars_nominal_5",
                    "pars_nominal_6",
                    "pars_nominal_7",
                    "pars_nominal_8",
                    "pars_nominal_9",
                    "pars_nominal_10",
                    "pars_ggum_2",
                    "pars_ggum_3",
                    "pars_ggum_4",
                    "pars_ggum_5",
                    "pars_ggum_6",
                    "pars_ggum_7",
                    "pars_ggum_8",
                    "pars_ggum_9",
                    "pars_ggum_10",
                    "pars_ghcm_2",
                    "pars_ghcm_3",
                    "pars_ghcm_4",
                    "pars_ghcm_5",
                    "pars_ghcm_6",
                    "pars_ghcm_7",
                    "pars_ghcm_8",
                    "pars_ghcm_9",
                    "pars_ghcm_10",
                    "pars_ULL_2",
                    "pars_ULL_3",
                    "pars_ULL_4",
                    "pars_ULL_5",
                    "pars_ULL_6",
                    "pars_ULL_7",
                    "pars_ULL_8",
                    "pars_ULL_9",
                    "pars_ULL_10",
                    "pars_Rasch_si",
                    "pars_2PL_si",
                    "pars_3PL_si",
                    "pars_3PLu_si",
                    "pars_4PL_si",
                    "pars_5PL_si",
                    "pars_graded_si_2",
                    "pars_graded_si_3",
                    "pars_graded_si_4",
                    "pars_graded_si_5",
                    "pars_graded_si_6",
                    "pars_graded_si_7",
                    "pars_graded_si_8",
                    "pars_graded_si_9",
                    "pars_graded_si_10",
                    "pars_gpcmIRT_si_2",
                    "pars_gpcmIRT_si_3",
                    "pars_gpcmIRT_si_4",
                    "pars_gpcmIRT_si_5",
                    "pars_gpcmIRT_si_6",
                    "pars_gpcmIRT_si_7",
                    "pars_gpcmIRT_si_8",
                    "pars_gpcmIRT_si_9",
                    "pars_gpcmIRT_si_10",
                    "pars_nominal_si_2",
                    "pars_nominal_si_3",
                    "pars_nominal_si_4",
                    "pars_nominal_si_5",
                    "pars_nominal_si_6",
                    "pars_nominal_si_7",
                    "pars_nominal_si_8",
                    "pars_nominal_si_9",
                    "pars_nominal_si_10")))
            self$add(jmvcore::Table$new(
                options=options,
                name="eqSeState",
                visible=FALSE,
                columns=list(),
                clearWith=list(
                    "eq_form",
                    "items",
                    "itemtype",
                    "restrict_grsm",
                    "restrict_rsm",
                    "restrict_pcm",
                    "restrict_gum",
                    "restrict_hcm",
                    "estimator",
                    "iter",
                    "tol",
                    "optimizer",
                    "accelerate",
                    "maxquad",
                    "dentype",
                    "latent_pars",
                    "latent_mean",
                    "latent_var",
                    "davidian",
                    "known_theta",
                    "use_fixed",
                    "fixed_mode",
                    "se_type",
                    "use_nested",
                    "key_table",
                    "pars_ncat",
                    "use_theta",
                    "asymptote",
                    "pars_Rasch",
                    "pars_2PL",
                    "pars_3PL",
                    "pars_3PLu",
                    "pars_4PL",
                    "pars_5PL",
                    "pars_ideal",
                    "pars_graded_2",
                    "pars_graded_3",
                    "pars_graded_4",
                    "pars_graded_5",
                    "pars_graded_6",
                    "pars_graded_7",
                    "pars_graded_8",
                    "pars_graded_9",
                    "pars_graded_10",
                    "pars_gpcmIRT_2",
                    "pars_gpcmIRT_3",
                    "pars_gpcmIRT_4",
                    "pars_gpcmIRT_5",
                    "pars_gpcmIRT_6",
                    "pars_gpcmIRT_7",
                    "pars_gpcmIRT_8",
                    "pars_gpcmIRT_9",
                    "pars_gpcmIRT_10",
                    "pars_nominal_2",
                    "pars_nominal_3",
                    "pars_nominal_4",
                    "pars_nominal_5",
                    "pars_nominal_6",
                    "pars_nominal_7",
                    "pars_nominal_8",
                    "pars_nominal_9",
                    "pars_nominal_10",
                    "pars_ggum_2",
                    "pars_ggum_3",
                    "pars_ggum_4",
                    "pars_ggum_5",
                    "pars_ggum_6",
                    "pars_ggum_7",
                    "pars_ggum_8",
                    "pars_ggum_9",
                    "pars_ggum_10",
                    "pars_ghcm_2",
                    "pars_ghcm_3",
                    "pars_ghcm_4",
                    "pars_ghcm_5",
                    "pars_ghcm_6",
                    "pars_ghcm_7",
                    "pars_ghcm_8",
                    "pars_ghcm_9",
                    "pars_ghcm_10",
                    "pars_ULL_2",
                    "pars_ULL_3",
                    "pars_ULL_4",
                    "pars_ULL_5",
                    "pars_ULL_6",
                    "pars_ULL_7",
                    "pars_ULL_8",
                    "pars_ULL_9",
                    "pars_ULL_10",
                    "pars_Rasch_si",
                    "pars_2PL_si",
                    "pars_3PL_si",
                    "pars_3PLu_si",
                    "pars_4PL_si",
                    "pars_5PL_si",
                    "pars_graded_si_2",
                    "pars_graded_si_3",
                    "pars_graded_si_4",
                    "pars_graded_si_5",
                    "pars_graded_si_6",
                    "pars_graded_si_7",
                    "pars_graded_si_8",
                    "pars_graded_si_9",
                    "pars_graded_si_10",
                    "pars_gpcmIRT_si_2",
                    "pars_gpcmIRT_si_3",
                    "pars_gpcmIRT_si_4",
                    "pars_gpcmIRT_si_5",
                    "pars_gpcmIRT_si_6",
                    "pars_gpcmIRT_si_7",
                    "pars_gpcmIRT_si_8",
                    "pars_gpcmIRT_si_9",
                    "pars_gpcmIRT_si_10",
                    "pars_nominal_si_2",
                    "pars_nominal_si_3",
                    "pars_nominal_si_4",
                    "pars_nominal_si_5",
                    "pars_nominal_si_6",
                    "pars_nominal_si_7",
                    "pars_nominal_si_8",
                    "pars_nominal_si_9",
                    "pars_nominal_si_10")))}))

IRTEQBase <- if (requireNamespace("jmvcore", quietly=TRUE)) R6::R6Class(
    "IRTEQBase",
    inherit = jmvcore::Analysis,
    public = list(
        initialize = function(options, data=NULL, datasetId="", analysisId="", revision=0) {
            super$initialize(
                package = "jamirt",
                name = "IRTEQ",
                version = c(1,0,0),
                options = options,
                results = IRTEQResults$new(options=options),
                data = data,
                datasetId = datasetId,
                analysisId = analysisId,
                revision = revision,
                pause = NULL,
                completeWhenFilled = FALSE,
                requiresMissings = FALSE,
                weightsSupport = 'none')
        }))

IRTEQ <- function(
    data,
    items,
    itemtype = "Rasch",
    altitemtype = "none",
    altasymptote = "lower",
    comparison = list(),
    delta_based = "G2",
    nn_itemtype = "none",
    nn_asymptote = "lower",
    relfit = list(),
    plot_items = list(),
    plot_items_set = FALSE,
    facet_items = FALSE,
    facet_cats = FALSE,
    item_label = FALSE,
    plot_range = "auto",
    plot_theta_l = -3,
    plot_theta_u = 3,
    fit_items = list(),
    iic = FALSE,
    cic = FALSE,
    icc = FALSE,
    ccc = FALSE,
    tcc = FALSE,
    occ = FALSE,
    scc = FALSE,
    scc_facet = FALSE,
    pid = FALSE,
    tic = FALSE,
    tic_se = FALSE,
    rxx = FALSE,
    theta_dist = FALSE,
    areainfo = FALSE,
    areainfo_l = -6,
    areainfo_u = 6,
    info_loss = FALSE,
    loss_items = list(),
    distractor_info = FALSE,
    fit = list(),
    rmsea_ci = FALSE,
    test_fit_curve = FALSE,
    test_fit_plot = FALSE,
    itemfit = list(),
    item_fit_plot = FALSE,
    cat_fit_plot = FALSE,
    catfit_facet = FALSE,
    fit_adjust = "none",
    ld_chisq = FALSE,
    ld_g2 = FALSE,
    ld_adjust = "none",
    ld_corr = "cramer",
    ld_hide = FALSE,
    ld_hide_value = 0.2,
    estimator = "EM",
    iter = 500,
    tol = 0.0001,
    optimizer = "BFGS",
    accelerate = "Ramsay",
    maxquad = 20000,
    fit_bins = 10,
    pf_stat = "none",
    flag_stat = "none",
    flag_rule = "bootstrap",
    flag_level = 5,
    flag_user = "",
    prf_on = FALSE,
    prf_bands = FALSE,
    guess_adv = FALSE,
    pf_plot = FALSE,
    examinee_id = NULL,
    examinee_value = "1",
    guess_mode = "plot",
    plot_timer = 60,
    coef_ci = FALSE,
    coef_se = FALSE,
    ci_level = 95,
    seed = 172,
    se_type = "Oakes",
    dentype = "Gaussian",
    davidian = 6,
    parameterization = "discdiff",
    restrict_grsm = FALSE,
    restrict_rsm = FALSE,
    restrict_pcm = FALSE,
    restrict_gum = FALSE,
    restrict_hcm = FALSE,
    show_ak = FALSE,
    use_theta = FALSE,
    known_theta = NULL,
    use_fixed = FALSE,
    fixed_mode = "precal",
    use_nested = FALSE,
    key_table = list(),
    latent_pars = "fixed",
    latent_mean = 0,
    latent_var = 1,
    pars_ncat = "2",
    pars_Rasch = list(),
    pars_2PL = list(),
    pars_3PL = list(),
    pars_3PLu = list(),
    pars_4PL = list(),
    pars_5PL = list(),
    pars_ideal = list(),
    pars_graded_2 = list(),
    pars_graded_3 = list(),
    pars_graded_4 = list(),
    pars_graded_5 = list(),
    pars_graded_6 = list(),
    pars_graded_7 = list(),
    pars_graded_8 = list(),
    pars_graded_9 = list(),
    pars_graded_10 = list(),
    pars_gpcmIRT_2 = list(),
    pars_gpcmIRT_3 = list(),
    pars_gpcmIRT_4 = list(),
    pars_gpcmIRT_5 = list(),
    pars_gpcmIRT_6 = list(),
    pars_gpcmIRT_7 = list(),
    pars_gpcmIRT_8 = list(),
    pars_gpcmIRT_9 = list(),
    pars_gpcmIRT_10 = list(),
    pars_nominal_2 = list(),
    pars_nominal_3 = list(),
    pars_nominal_4 = list(),
    pars_nominal_5 = list(),
    pars_nominal_6 = list(),
    pars_nominal_7 = list(),
    pars_nominal_8 = list(),
    pars_nominal_9 = list(),
    pars_nominal_10 = list(),
    pars_ggum_2 = list(),
    pars_ggum_3 = list(),
    pars_ggum_4 = list(),
    pars_ggum_5 = list(),
    pars_ggum_6 = list(),
    pars_ggum_7 = list(),
    pars_ggum_8 = list(),
    pars_ggum_9 = list(),
    pars_ggum_10 = list(),
    pars_ghcm_2 = list(),
    pars_ghcm_3 = list(),
    pars_ghcm_4 = list(),
    pars_ghcm_5 = list(),
    pars_ghcm_6 = list(),
    pars_ghcm_7 = list(),
    pars_ghcm_8 = list(),
    pars_ghcm_9 = list(),
    pars_ghcm_10 = list(),
    pars_ULL_2 = list(),
    pars_ULL_3 = list(),
    pars_ULL_4 = list(),
    pars_ULL_5 = list(),
    pars_ULL_6 = list(),
    pars_ULL_7 = list(),
    pars_ULL_8 = list(),
    pars_ULL_9 = list(),
    pars_ULL_10 = list(),
    pars_Rasch_si = list(),
    pars_2PL_si = list(),
    pars_3PL_si = list(),
    pars_3PLu_si = list(),
    pars_4PL_si = list(),
    pars_5PL_si = list(),
    pars_graded_si_2 = list(),
    pars_graded_si_3 = list(),
    pars_graded_si_4 = list(),
    pars_graded_si_5 = list(),
    pars_graded_si_6 = list(),
    pars_graded_si_7 = list(),
    pars_graded_si_8 = list(),
    pars_graded_si_9 = list(),
    pars_graded_si_10 = list(),
    pars_gpcmIRT_si_2 = list(),
    pars_gpcmIRT_si_3 = list(),
    pars_gpcmIRT_si_4 = list(),
    pars_gpcmIRT_si_5 = list(),
    pars_gpcmIRT_si_6 = list(),
    pars_gpcmIRT_si_7 = list(),
    pars_gpcmIRT_si_8 = list(),
    pars_gpcmIRT_si_9 = list(),
    pars_gpcmIRT_si_10 = list(),
    pars_nominal_si_2 = list(),
    pars_nominal_si_3 = list(),
    pars_nominal_si_4 = list(),
    pars_nominal_si_5 = list(),
    pars_nominal_si_6 = list(),
    pars_nominal_si_7 = list(),
    pars_nominal_si_8 = list(),
    pars_nominal_si_9 = list(),
    pars_nominal_si_10 = list(),
    std_loadings = FALSE,
    emp_range = FALSE,
    emp_method = "eap",
    emp_clip = 0.3,
    thr_equi = FALSE,
    thr_items = list(),
    gen_difficulty = FALSE,
    ideal_location = FALSE,
    nested_compact = FALSE,
    ab_scatter = FALSE,
    wright_map = FALSE,
    guttman = FALSE,
    modal_plot = FALSE,
    asymptote = "lower",
    save_fscores_method = "none",
    fscores_method = "EAP",
    exp_items = list(),
    bl_cutoff_on = FALSE,
    bl_cutoff = 0,
    eq_direction = "first",
    eq_anchor_mode = "common",
    eq_anchors = list(),
    eq_form = NULL,
    eq_m_sl = TRUE,
    eq_m_hb = FALSE,
    eq_m_mm = FALSE,
    eq_m_ms = FALSE,
    eq_m_mg = FALSE,
    eq_sym_sl = FALSE,
    eq_sym_hb = FALSE,
    eq_anchor_tab = FALSE,
    eq_tse = FALSE,
    eq_ose = FALSE,
    eq_plot_info = FALSE,
    eq_plot_drift = FALSE,
    eq_info_items = "all",
    eq_name1 = "",
    eq_name2 = "") {

    if ( ! requireNamespace("jmvcore", quietly=TRUE))
        stop("IRTEQ requires jmvcore to be installed (restart may be required)")

    if ( ! missing(items)) items <- jmvcore::resolveQuo(jmvcore::enquo(items))
    if ( ! missing(plot_items)) plot_items <- jmvcore::resolveQuo(jmvcore::enquo(plot_items))
    if ( ! missing(fit_items)) fit_items <- jmvcore::resolveQuo(jmvcore::enquo(fit_items))
    if ( ! missing(loss_items)) loss_items <- jmvcore::resolveQuo(jmvcore::enquo(loss_items))
    if ( ! missing(examinee_id)) examinee_id <- jmvcore::resolveQuo(jmvcore::enquo(examinee_id))
    if ( ! missing(known_theta)) known_theta <- jmvcore::resolveQuo(jmvcore::enquo(known_theta))
    if ( ! missing(thr_items)) thr_items <- jmvcore::resolveQuo(jmvcore::enquo(thr_items))
    if ( ! missing(exp_items)) exp_items <- jmvcore::resolveQuo(jmvcore::enquo(exp_items))
    if ( ! missing(eq_anchors)) eq_anchors <- jmvcore::resolveQuo(jmvcore::enquo(eq_anchors))
    if ( ! missing(eq_form)) eq_form <- jmvcore::resolveQuo(jmvcore::enquo(eq_form))
    if (missing(data))
        data <- jmvcore::marshalData(
            parent.frame(),
            `if`( ! missing(items), items, NULL),
            `if`( ! missing(plot_items), plot_items, NULL),
            `if`( ! missing(fit_items), fit_items, NULL),
            `if`( ! missing(loss_items), loss_items, NULL),
            `if`( ! missing(examinee_id), examinee_id, NULL),
            `if`( ! missing(known_theta), known_theta, NULL),
            `if`( ! missing(thr_items), thr_items, NULL),
            `if`( ! missing(exp_items), exp_items, NULL),
            `if`( ! missing(eq_anchors), eq_anchors, NULL),
            `if`( ! missing(eq_form), eq_form, NULL))

    for (v in eq_form) if (v %in% names(data)) data[[v]] <- as.factor(data[[v]])

    options <- IRTEQOptions$new(
        items = items,
        itemtype = itemtype,
        altitemtype = altitemtype,
        altasymptote = altasymptote,
        comparison = comparison,
        delta_based = delta_based,
        nn_itemtype = nn_itemtype,
        nn_asymptote = nn_asymptote,
        relfit = relfit,
        plot_items = plot_items,
        plot_items_set = plot_items_set,
        facet_items = facet_items,
        facet_cats = facet_cats,
        item_label = item_label,
        plot_range = plot_range,
        plot_theta_l = plot_theta_l,
        plot_theta_u = plot_theta_u,
        fit_items = fit_items,
        iic = iic,
        cic = cic,
        icc = icc,
        ccc = ccc,
        tcc = tcc,
        occ = occ,
        scc = scc,
        scc_facet = scc_facet,
        pid = pid,
        tic = tic,
        tic_se = tic_se,
        rxx = rxx,
        theta_dist = theta_dist,
        areainfo = areainfo,
        areainfo_l = areainfo_l,
        areainfo_u = areainfo_u,
        info_loss = info_loss,
        loss_items = loss_items,
        distractor_info = distractor_info,
        fit = fit,
        rmsea_ci = rmsea_ci,
        test_fit_curve = test_fit_curve,
        test_fit_plot = test_fit_plot,
        itemfit = itemfit,
        item_fit_plot = item_fit_plot,
        cat_fit_plot = cat_fit_plot,
        catfit_facet = catfit_facet,
        fit_adjust = fit_adjust,
        ld_chisq = ld_chisq,
        ld_g2 = ld_g2,
        ld_adjust = ld_adjust,
        ld_corr = ld_corr,
        ld_hide = ld_hide,
        ld_hide_value = ld_hide_value,
        estimator = estimator,
        iter = iter,
        tol = tol,
        optimizer = optimizer,
        accelerate = accelerate,
        maxquad = maxquad,
        fit_bins = fit_bins,
        pf_stat = pf_stat,
        flag_stat = flag_stat,
        flag_rule = flag_rule,
        flag_level = flag_level,
        flag_user = flag_user,
        prf_on = prf_on,
        prf_bands = prf_bands,
        guess_adv = guess_adv,
        pf_plot = pf_plot,
        examinee_id = examinee_id,
        examinee_value = examinee_value,
        guess_mode = guess_mode,
        plot_timer = plot_timer,
        coef_ci = coef_ci,
        coef_se = coef_se,
        ci_level = ci_level,
        seed = seed,
        se_type = se_type,
        dentype = dentype,
        davidian = davidian,
        parameterization = parameterization,
        restrict_grsm = restrict_grsm,
        restrict_rsm = restrict_rsm,
        restrict_pcm = restrict_pcm,
        restrict_gum = restrict_gum,
        restrict_hcm = restrict_hcm,
        show_ak = show_ak,
        use_theta = use_theta,
        known_theta = known_theta,
        use_fixed = use_fixed,
        fixed_mode = fixed_mode,
        use_nested = use_nested,
        key_table = key_table,
        latent_pars = latent_pars,
        latent_mean = latent_mean,
        latent_var = latent_var,
        pars_ncat = pars_ncat,
        pars_Rasch = pars_Rasch,
        pars_2PL = pars_2PL,
        pars_3PL = pars_3PL,
        pars_3PLu = pars_3PLu,
        pars_4PL = pars_4PL,
        pars_5PL = pars_5PL,
        pars_ideal = pars_ideal,
        pars_graded_2 = pars_graded_2,
        pars_graded_3 = pars_graded_3,
        pars_graded_4 = pars_graded_4,
        pars_graded_5 = pars_graded_5,
        pars_graded_6 = pars_graded_6,
        pars_graded_7 = pars_graded_7,
        pars_graded_8 = pars_graded_8,
        pars_graded_9 = pars_graded_9,
        pars_graded_10 = pars_graded_10,
        pars_gpcmIRT_2 = pars_gpcmIRT_2,
        pars_gpcmIRT_3 = pars_gpcmIRT_3,
        pars_gpcmIRT_4 = pars_gpcmIRT_4,
        pars_gpcmIRT_5 = pars_gpcmIRT_5,
        pars_gpcmIRT_6 = pars_gpcmIRT_6,
        pars_gpcmIRT_7 = pars_gpcmIRT_7,
        pars_gpcmIRT_8 = pars_gpcmIRT_8,
        pars_gpcmIRT_9 = pars_gpcmIRT_9,
        pars_gpcmIRT_10 = pars_gpcmIRT_10,
        pars_nominal_2 = pars_nominal_2,
        pars_nominal_3 = pars_nominal_3,
        pars_nominal_4 = pars_nominal_4,
        pars_nominal_5 = pars_nominal_5,
        pars_nominal_6 = pars_nominal_6,
        pars_nominal_7 = pars_nominal_7,
        pars_nominal_8 = pars_nominal_8,
        pars_nominal_9 = pars_nominal_9,
        pars_nominal_10 = pars_nominal_10,
        pars_ggum_2 = pars_ggum_2,
        pars_ggum_3 = pars_ggum_3,
        pars_ggum_4 = pars_ggum_4,
        pars_ggum_5 = pars_ggum_5,
        pars_ggum_6 = pars_ggum_6,
        pars_ggum_7 = pars_ggum_7,
        pars_ggum_8 = pars_ggum_8,
        pars_ggum_9 = pars_ggum_9,
        pars_ggum_10 = pars_ggum_10,
        pars_ghcm_2 = pars_ghcm_2,
        pars_ghcm_3 = pars_ghcm_3,
        pars_ghcm_4 = pars_ghcm_4,
        pars_ghcm_5 = pars_ghcm_5,
        pars_ghcm_6 = pars_ghcm_6,
        pars_ghcm_7 = pars_ghcm_7,
        pars_ghcm_8 = pars_ghcm_8,
        pars_ghcm_9 = pars_ghcm_9,
        pars_ghcm_10 = pars_ghcm_10,
        pars_ULL_2 = pars_ULL_2,
        pars_ULL_3 = pars_ULL_3,
        pars_ULL_4 = pars_ULL_4,
        pars_ULL_5 = pars_ULL_5,
        pars_ULL_6 = pars_ULL_6,
        pars_ULL_7 = pars_ULL_7,
        pars_ULL_8 = pars_ULL_8,
        pars_ULL_9 = pars_ULL_9,
        pars_ULL_10 = pars_ULL_10,
        pars_Rasch_si = pars_Rasch_si,
        pars_2PL_si = pars_2PL_si,
        pars_3PL_si = pars_3PL_si,
        pars_3PLu_si = pars_3PLu_si,
        pars_4PL_si = pars_4PL_si,
        pars_5PL_si = pars_5PL_si,
        pars_graded_si_2 = pars_graded_si_2,
        pars_graded_si_3 = pars_graded_si_3,
        pars_graded_si_4 = pars_graded_si_4,
        pars_graded_si_5 = pars_graded_si_5,
        pars_graded_si_6 = pars_graded_si_6,
        pars_graded_si_7 = pars_graded_si_7,
        pars_graded_si_8 = pars_graded_si_8,
        pars_graded_si_9 = pars_graded_si_9,
        pars_graded_si_10 = pars_graded_si_10,
        pars_gpcmIRT_si_2 = pars_gpcmIRT_si_2,
        pars_gpcmIRT_si_3 = pars_gpcmIRT_si_3,
        pars_gpcmIRT_si_4 = pars_gpcmIRT_si_4,
        pars_gpcmIRT_si_5 = pars_gpcmIRT_si_5,
        pars_gpcmIRT_si_6 = pars_gpcmIRT_si_6,
        pars_gpcmIRT_si_7 = pars_gpcmIRT_si_7,
        pars_gpcmIRT_si_8 = pars_gpcmIRT_si_8,
        pars_gpcmIRT_si_9 = pars_gpcmIRT_si_9,
        pars_gpcmIRT_si_10 = pars_gpcmIRT_si_10,
        pars_nominal_si_2 = pars_nominal_si_2,
        pars_nominal_si_3 = pars_nominal_si_3,
        pars_nominal_si_4 = pars_nominal_si_4,
        pars_nominal_si_5 = pars_nominal_si_5,
        pars_nominal_si_6 = pars_nominal_si_6,
        pars_nominal_si_7 = pars_nominal_si_7,
        pars_nominal_si_8 = pars_nominal_si_8,
        pars_nominal_si_9 = pars_nominal_si_9,
        pars_nominal_si_10 = pars_nominal_si_10,
        std_loadings = std_loadings,
        emp_range = emp_range,
        emp_method = emp_method,
        emp_clip = emp_clip,
        thr_equi = thr_equi,
        thr_items = thr_items,
        gen_difficulty = gen_difficulty,
        ideal_location = ideal_location,
        nested_compact = nested_compact,
        ab_scatter = ab_scatter,
        wright_map = wright_map,
        guttman = guttman,
        modal_plot = modal_plot,
        asymptote = asymptote,
        save_fscores_method = save_fscores_method,
        fscores_method = fscores_method,
        exp_items = exp_items,
        bl_cutoff_on = bl_cutoff_on,
        bl_cutoff = bl_cutoff,
        eq_direction = eq_direction,
        eq_anchor_mode = eq_anchor_mode,
        eq_anchors = eq_anchors,
        eq_form = eq_form,
        eq_m_sl = eq_m_sl,
        eq_m_hb = eq_m_hb,
        eq_m_mm = eq_m_mm,
        eq_m_ms = eq_m_ms,
        eq_m_mg = eq_m_mg,
        eq_sym_sl = eq_sym_sl,
        eq_sym_hb = eq_sym_hb,
        eq_anchor_tab = eq_anchor_tab,
        eq_tse = eq_tse,
        eq_ose = eq_ose,
        eq_plot_info = eq_plot_info,
        eq_plot_drift = eq_plot_drift,
        eq_info_items = eq_info_items,
        eq_name1 = eq_name1,
        eq_name2 = eq_name2)

    analysis <- IRTEQClass$new(
        options = options,
        data = data)

    analysis$run()

    analysis$results
}

