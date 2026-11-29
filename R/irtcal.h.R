

IRTCALOptions <- if (requireNamespace("jmvcore", quietly=TRUE)) R6::R6Class(
    "IRTCALOptions",
    inherit = jmvcore::Options,
    public = list(
        initialize = function(
            items = NULL,
            itemtype = "Rasch",
            altitemtype = "none",
            altasymptote = "lower",
            comparison = NULL,
            delta_based = "G2",
            nn_itemtype = "none",
            nn_asymptote = "lower",
            relfit = NULL,
            plot_items = NULL,
            plot_items_set = FALSE,
            facet_items = FALSE,
            facet_cats = FALSE,
            item_label = FALSE,
            plot_range = "auto",
            plot_theta_l = -3,
            plot_theta_u = 3,
            fit_items = NULL,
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
            areainfo = NULL,
            areainfo_l = -6,
            areainfo_u = 6,
            info_loss = FALSE,
            loss_items = NULL,
            distractor_info = FALSE,
            fit = NULL,
            rmsea_ci = FALSE,
            test_fit_curve = FALSE,
            test_fit_plot = NULL,
            itemfit = NULL,
            item_fit_plot = NULL,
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
            latent_mean = "0",
            latent_var = "1",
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
            thr_items = NULL,
            gen_difficulty = FALSE,
            ideal_location = FALSE,
            nested_compact = FALSE,
            ab_scatter = FALSE,
            wright_map = FALSE,
            guttman = FALSE,
            guttman_palette = "ylgnbu",
            modal_plot = FALSE,
            asymptote = "lower",
            save_fscores_method = "none",
            fscores_method = "EAP",
            exp_items = NULL,
            bl_cutoff = "",
            cal_ref = "normal",
            cal_mean = 0,
            cal_sd = 1,
            cal_tol = 0.005,
            cal_iter = 4000,
            cal_mode = "n",
            cal_n = 1000,
            cal_n_for = "single",
            cal_range = TRUE,
            cal_rfrom = "-3",
            cal_rto = "3",
            cal_rstep = "0.5",
            cal_levels = FALSE,
            cal_lev1 = "",
            cal_lev2 = "",
            cal_lev3 = "",
            cal_lev4 = "",
            cal_lev5 = "",
            cal_lev6 = "",
            cal_lev7 = "",
            cal_lev8 = "",
            cal_lev9 = "",
            cal_lev10 = "",
            cal_crit_d = TRUE,
            cal_crit_a = FALSE,
            cal_target_a = "",
            cal_target_b = "",
            cal_rule = "se",
            cal_rtarget_a = "",
            cal_rtarget_b = "",
            cal_ms = FALSE,
            cal_stage = "plan",
            cal_ms_mode = "routing",
            cal_ms_route = NULL,
            cal_ms_next = NULL,
            cal_ms_k = 3,
            cal_ms_ranges = list(),
            cal_ms_overlap = "",
            cal_se = FALSE,
            cal_items = FALSE,
            cal_plot_w = TRUE,
            cal_plot_s = FALSE,
            cal_plot_ms = TRUE,
            cal_plot_re = TRUE, ...) {

            super$initialize(
                package="jamirt",
                name="IRTCAL",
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
                options=list(
                    "aic",
                    "bic",
                    "sabic",
                    "hq"),
                hidden=TRUE)
            private$..plot_items <- jmvcore::OptionVariables$new(
                "plot_items",
                plot_items)
            private$..plot_items_set <- jmvcore::OptionBool$new(
                "plot_items_set",
                plot_items_set,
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
                hidden=TRUE)
            private$..distractor_info <- jmvcore::OptionBool$new(
                "distractor_info",
                distractor_info,
                default=FALSE,
                hidden=TRUE)
            private$..fit <- jmvcore::OptionNMXList$new(
                "fit",
                fit,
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
                hidden=TRUE)
            private$..itemfit <- jmvcore::OptionNMXList$new(
                "itemfit",
                itemfit,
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
                default=FALSE,
                hidden=TRUE)
            private$..known_theta <- jmvcore::OptionVariable$new(
                "known_theta",
                known_theta,
                hidden=TRUE)
            private$..use_fixed <- jmvcore::OptionBool$new(
                "use_fixed",
                use_fixed,
                default=FALSE)
            private$..fixed_mode <- jmvcore::OptionList$new(
                "fixed_mode",
                fixed_mode,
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
            private$..latent_mean <- jmvcore::OptionString$new(
                "latent_mean",
                latent_mean,
                default="0")
            private$..latent_var <- jmvcore::OptionString$new(
                "latent_var",
                latent_var,
                default="1")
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
            private$..guttman_palette <- jmvcore::OptionList$new(
                "guttman_palette",
                guttman_palette,
                options=list(
                    "ylgnbu",
                    "ylorrd",
                    "turbo",
                    "rainbow",
                    "jet",
                    "spectral",
                    "rdylgn",
                    "coolwarm",
                    "tealyellowred",
                    "sunset",
                    "blues",
                    "greens",
                    "greys",
                    "viridis",
                    "plasma",
                    "magma",
                    "inferno",
                    "cividis",
                    "rocket",
                    "mako"),
                default="ylgnbu",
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
                hidden=TRUE)
            private$..aberrant_flag <- jmvcore::OptionOutput$new(
                "aberrant_flag")
            private$..bl_cutoff <- jmvcore::OptionString$new(
                "bl_cutoff",
                bl_cutoff,
                default="",
                hidden=TRUE)
            private$..borderline_flag <- jmvcore::OptionOutput$new(
                "borderline_flag")
            private$..person_fit <- jmvcore::OptionOutput$new(
                "person_fit")
            private$..cal_ref <- jmvcore::OptionList$new(
                "cal_ref",
                cal_ref,
                options=list(
                    "normal",
                    "uniform"),
                default="normal")
            private$..cal_mean <- jmvcore::OptionNumber$new(
                "cal_mean",
                cal_mean,
                default=0)
            private$..cal_sd <- jmvcore::OptionNumber$new(
                "cal_sd",
                cal_sd,
                default=1,
                min=0.01)
            private$..cal_tol <- jmvcore::OptionNumber$new(
                "cal_tol",
                cal_tol,
                default=0.005,
                min=1e-9)
            private$..cal_iter <- jmvcore::OptionInteger$new(
                "cal_iter",
                cal_iter,
                default=4000,
                min=10,
                max=100000)
            private$..cal_mode <- jmvcore::OptionList$new(
                "cal_mode",
                cal_mode,
                options=list(
                    "n",
                    "target"),
                default="n")
            private$..cal_n <- jmvcore::OptionInteger$new(
                "cal_n",
                cal_n,
                default=1000,
                min=1)
            private$..cal_n_for <- jmvcore::OptionList$new(
                "cal_n_for",
                cal_n_for,
                options=list(
                    "single",
                    "multi"),
                default="single")
            private$..cal_range <- jmvcore::OptionBool$new(
                "cal_range",
                cal_range,
                default=TRUE)
            private$..cal_rfrom <- jmvcore::OptionString$new(
                "cal_rfrom",
                cal_rfrom,
                default="-3")
            private$..cal_rto <- jmvcore::OptionString$new(
                "cal_rto",
                cal_rto,
                default="3")
            private$..cal_rstep <- jmvcore::OptionString$new(
                "cal_rstep",
                cal_rstep,
                default="0.5")
            private$..cal_levels <- jmvcore::OptionBool$new(
                "cal_levels",
                cal_levels,
                default=FALSE)
            private$..cal_lev1 <- jmvcore::OptionString$new(
                "cal_lev1",
                cal_lev1,
                default="")
            private$..cal_lev2 <- jmvcore::OptionString$new(
                "cal_lev2",
                cal_lev2,
                default="")
            private$..cal_lev3 <- jmvcore::OptionString$new(
                "cal_lev3",
                cal_lev3,
                default="")
            private$..cal_lev4 <- jmvcore::OptionString$new(
                "cal_lev4",
                cal_lev4,
                default="")
            private$..cal_lev5 <- jmvcore::OptionString$new(
                "cal_lev5",
                cal_lev5,
                default="")
            private$..cal_lev6 <- jmvcore::OptionString$new(
                "cal_lev6",
                cal_lev6,
                default="")
            private$..cal_lev7 <- jmvcore::OptionString$new(
                "cal_lev7",
                cal_lev7,
                default="")
            private$..cal_lev8 <- jmvcore::OptionString$new(
                "cal_lev8",
                cal_lev8,
                default="")
            private$..cal_lev9 <- jmvcore::OptionString$new(
                "cal_lev9",
                cal_lev9,
                default="")
            private$..cal_lev10 <- jmvcore::OptionString$new(
                "cal_lev10",
                cal_lev10,
                default="")
            private$..cal_crit_d <- jmvcore::OptionBool$new(
                "cal_crit_d",
                cal_crit_d,
                default=TRUE)
            private$..cal_crit_a <- jmvcore::OptionBool$new(
                "cal_crit_a",
                cal_crit_a,
                default=FALSE)
            private$..cal_target_a <- jmvcore::OptionString$new(
                "cal_target_a",
                cal_target_a,
                default="")
            private$..cal_target_b <- jmvcore::OptionString$new(
                "cal_target_b",
                cal_target_b,
                default="")
            private$..cal_rule <- jmvcore::OptionList$new(
                "cal_rule",
                cal_rule,
                options=list(
                    "se",
                    "rse"),
                default="se")
            private$..cal_rtarget_a <- jmvcore::OptionString$new(
                "cal_rtarget_a",
                cal_rtarget_a,
                default="")
            private$..cal_rtarget_b <- jmvcore::OptionString$new(
                "cal_rtarget_b",
                cal_rtarget_b,
                default="")
            private$..cal_ms <- jmvcore::OptionBool$new(
                "cal_ms",
                cal_ms,
                default=FALSE)
            private$..cal_stage <- jmvcore::OptionList$new(
                "cal_stage",
                cal_stage,
                options=list(
                    "plan",
                    "first"),
                default="plan")
            private$..cal_ms_mode <- jmvcore::OptionList$new(
                "cal_ms_mode",
                cal_ms_mode,
                options=list(
                    "routing",
                    "given"),
                default="routing")
            private$..cal_ms_route <- jmvcore::OptionVariables$new(
                "cal_ms_route",
                cal_ms_route)
            private$..cal_ms_next <- jmvcore::OptionVariables$new(
                "cal_ms_next",
                cal_ms_next)
            private$..cal_ms_k <- jmvcore::OptionInteger$new(
                "cal_ms_k",
                cal_ms_k,
                default=3,
                min=2,
                max=6)
            private$..cal_ms_ranges <- jmvcore::OptionArray$new(
                "cal_ms_ranges",
                cal_ms_ranges,
                default=list(),
                template=jmvcore::OptionGroup$new(
                    "cal_ms_ranges",
                    NULL,
                    elements=list(
                        jmvcore::OptionString$new(
                            "lab",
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
                            NULL))))
            private$..cal_ms_overlap <- jmvcore::OptionString$new(
                "cal_ms_overlap",
                cal_ms_overlap,
                default="")
            private$..cal_se <- jmvcore::OptionBool$new(
                "cal_se",
                cal_se,
                default=FALSE)
            private$..cal_items <- jmvcore::OptionBool$new(
                "cal_items",
                cal_items,
                default=FALSE)
            private$..cal_plot_w <- jmvcore::OptionBool$new(
                "cal_plot_w",
                cal_plot_w,
                default=TRUE)
            private$..cal_plot_s <- jmvcore::OptionBool$new(
                "cal_plot_s",
                cal_plot_s,
                default=FALSE)
            private$..cal_plot_ms <- jmvcore::OptionBool$new(
                "cal_plot_ms",
                cal_plot_ms,
                default=TRUE)
            private$..cal_plot_re <- jmvcore::OptionBool$new(
                "cal_plot_re",
                cal_plot_re,
                default=TRUE)
            private$..cal_group <- jmvcore::OptionOutput$new(
                "cal_group")
            private$..cal_ms_group <- jmvcore::OptionOutput$new(
                "cal_ms_group")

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
            self$.addOption(private$..guttman_palette)
            self$.addOption(private$..modal_plot)
            self$.addOption(private$..asymptote)
            self$.addOption(private$..factor_scores)
            self$.addOption(private$..save_fscores_method)
            self$.addOption(private$..fscores_method)
            self$.addOption(private$..expected_test)
            self$.addOption(private$..expected_item)
            self$.addOption(private$..exp_items)
            self$.addOption(private$..aberrant_flag)
            self$.addOption(private$..bl_cutoff)
            self$.addOption(private$..borderline_flag)
            self$.addOption(private$..person_fit)
            self$.addOption(private$..cal_ref)
            self$.addOption(private$..cal_mean)
            self$.addOption(private$..cal_sd)
            self$.addOption(private$..cal_tol)
            self$.addOption(private$..cal_iter)
            self$.addOption(private$..cal_mode)
            self$.addOption(private$..cal_n)
            self$.addOption(private$..cal_n_for)
            self$.addOption(private$..cal_range)
            self$.addOption(private$..cal_rfrom)
            self$.addOption(private$..cal_rto)
            self$.addOption(private$..cal_rstep)
            self$.addOption(private$..cal_levels)
            self$.addOption(private$..cal_lev1)
            self$.addOption(private$..cal_lev2)
            self$.addOption(private$..cal_lev3)
            self$.addOption(private$..cal_lev4)
            self$.addOption(private$..cal_lev5)
            self$.addOption(private$..cal_lev6)
            self$.addOption(private$..cal_lev7)
            self$.addOption(private$..cal_lev8)
            self$.addOption(private$..cal_lev9)
            self$.addOption(private$..cal_lev10)
            self$.addOption(private$..cal_crit_d)
            self$.addOption(private$..cal_crit_a)
            self$.addOption(private$..cal_target_a)
            self$.addOption(private$..cal_target_b)
            self$.addOption(private$..cal_rule)
            self$.addOption(private$..cal_rtarget_a)
            self$.addOption(private$..cal_rtarget_b)
            self$.addOption(private$..cal_ms)
            self$.addOption(private$..cal_stage)
            self$.addOption(private$..cal_ms_mode)
            self$.addOption(private$..cal_ms_route)
            self$.addOption(private$..cal_ms_next)
            self$.addOption(private$..cal_ms_k)
            self$.addOption(private$..cal_ms_ranges)
            self$.addOption(private$..cal_ms_overlap)
            self$.addOption(private$..cal_se)
            self$.addOption(private$..cal_items)
            self$.addOption(private$..cal_plot_w)
            self$.addOption(private$..cal_plot_s)
            self$.addOption(private$..cal_plot_ms)
            self$.addOption(private$..cal_plot_re)
            self$.addOption(private$..cal_group)
            self$.addOption(private$..cal_ms_group)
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
        guttman_palette = function() private$..guttman_palette$value,
        modal_plot = function() private$..modal_plot$value,
        asymptote = function() private$..asymptote$value,
        factor_scores = function() private$..factor_scores$value,
        save_fscores_method = function() private$..save_fscores_method$value,
        fscores_method = function() private$..fscores_method$value,
        expected_test = function() private$..expected_test$value,
        expected_item = function() private$..expected_item$value,
        exp_items = function() private$..exp_items$value,
        aberrant_flag = function() private$..aberrant_flag$value,
        bl_cutoff = function() private$..bl_cutoff$value,
        borderline_flag = function() private$..borderline_flag$value,
        person_fit = function() private$..person_fit$value,
        cal_ref = function() private$..cal_ref$value,
        cal_mean = function() private$..cal_mean$value,
        cal_sd = function() private$..cal_sd$value,
        cal_tol = function() private$..cal_tol$value,
        cal_iter = function() private$..cal_iter$value,
        cal_mode = function() private$..cal_mode$value,
        cal_n = function() private$..cal_n$value,
        cal_n_for = function() private$..cal_n_for$value,
        cal_range = function() private$..cal_range$value,
        cal_rfrom = function() private$..cal_rfrom$value,
        cal_rto = function() private$..cal_rto$value,
        cal_rstep = function() private$..cal_rstep$value,
        cal_levels = function() private$..cal_levels$value,
        cal_lev1 = function() private$..cal_lev1$value,
        cal_lev2 = function() private$..cal_lev2$value,
        cal_lev3 = function() private$..cal_lev3$value,
        cal_lev4 = function() private$..cal_lev4$value,
        cal_lev5 = function() private$..cal_lev5$value,
        cal_lev6 = function() private$..cal_lev6$value,
        cal_lev7 = function() private$..cal_lev7$value,
        cal_lev8 = function() private$..cal_lev8$value,
        cal_lev9 = function() private$..cal_lev9$value,
        cal_lev10 = function() private$..cal_lev10$value,
        cal_crit_d = function() private$..cal_crit_d$value,
        cal_crit_a = function() private$..cal_crit_a$value,
        cal_target_a = function() private$..cal_target_a$value,
        cal_target_b = function() private$..cal_target_b$value,
        cal_rule = function() private$..cal_rule$value,
        cal_rtarget_a = function() private$..cal_rtarget_a$value,
        cal_rtarget_b = function() private$..cal_rtarget_b$value,
        cal_ms = function() private$..cal_ms$value,
        cal_stage = function() private$..cal_stage$value,
        cal_ms_mode = function() private$..cal_ms_mode$value,
        cal_ms_route = function() private$..cal_ms_route$value,
        cal_ms_next = function() private$..cal_ms_next$value,
        cal_ms_k = function() private$..cal_ms_k$value,
        cal_ms_ranges = function() private$..cal_ms_ranges$value,
        cal_ms_overlap = function() private$..cal_ms_overlap$value,
        cal_se = function() private$..cal_se$value,
        cal_items = function() private$..cal_items$value,
        cal_plot_w = function() private$..cal_plot_w$value,
        cal_plot_s = function() private$..cal_plot_s$value,
        cal_plot_ms = function() private$..cal_plot_ms$value,
        cal_plot_re = function() private$..cal_plot_re$value,
        cal_group = function() private$..cal_group$value,
        cal_ms_group = function() private$..cal_ms_group$value),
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
        ..guttman_palette = NA,
        ..modal_plot = NA,
        ..asymptote = NA,
        ..factor_scores = NA,
        ..save_fscores_method = NA,
        ..fscores_method = NA,
        ..expected_test = NA,
        ..expected_item = NA,
        ..exp_items = NA,
        ..aberrant_flag = NA,
        ..bl_cutoff = NA,
        ..borderline_flag = NA,
        ..person_fit = NA,
        ..cal_ref = NA,
        ..cal_mean = NA,
        ..cal_sd = NA,
        ..cal_tol = NA,
        ..cal_iter = NA,
        ..cal_mode = NA,
        ..cal_n = NA,
        ..cal_n_for = NA,
        ..cal_range = NA,
        ..cal_rfrom = NA,
        ..cal_rto = NA,
        ..cal_rstep = NA,
        ..cal_levels = NA,
        ..cal_lev1 = NA,
        ..cal_lev2 = NA,
        ..cal_lev3 = NA,
        ..cal_lev4 = NA,
        ..cal_lev5 = NA,
        ..cal_lev6 = NA,
        ..cal_lev7 = NA,
        ..cal_lev8 = NA,
        ..cal_lev9 = NA,
        ..cal_lev10 = NA,
        ..cal_crit_d = NA,
        ..cal_crit_a = NA,
        ..cal_target_a = NA,
        ..cal_target_b = NA,
        ..cal_rule = NA,
        ..cal_rtarget_a = NA,
        ..cal_rtarget_b = NA,
        ..cal_ms = NA,
        ..cal_stage = NA,
        ..cal_ms_mode = NA,
        ..cal_ms_route = NA,
        ..cal_ms_next = NA,
        ..cal_ms_k = NA,
        ..cal_ms_ranges = NA,
        ..cal_ms_overlap = NA,
        ..cal_se = NA,
        ..cal_items = NA,
        ..cal_plot_w = NA,
        ..cal_plot_s = NA,
        ..cal_plot_ms = NA,
        ..cal_plot_re = NA,
        ..cal_group = NA,
        ..cal_ms_group = NA)
)

IRTCALResults <- if (requireNamespace("jmvcore", quietly=TRUE)) R6::R6Class(
    "IRTCALResults",
    inherit = jmvcore::Group,
    active = list(
        message = function() private$.items[["message"]],
        calCriteria = function() private$.items[["calCriteria"]],
        calPlan = function() private$.items[["calPlan"]],
        calSize = function() private$.items[["calSize"]],
        calItems = function() private$.items[["calItems"]],
        calSe = function() private$.items[["calSe"]],
        cal_w_plot = function() private$.items[["cal_w_plot"]],
        cal_s_plot = function() private$.items[["cal_s_plot"]],
        calMsRe = function() private$.items[["calMsRe"]],
        calMs = function() private$.items[["calMs"]],
        cal_ms_plot = function() private$.items[["cal_ms_plot"]],
        cal_re_plot = function() private$.items[["cal_re_plot"]],
        cal_group = function() private$.items[["cal_group"]],
        cal_ms_group = function() private$.items[["cal_ms_group"]],
        iccGroup = function() private$.items[["iccGroup"]],
        tcc_plot = function() private$.items[["tcc_plot"]],
        modelState = function() private$.items[["modelState"]],
        seModelState = function() private$.items[["seModelState"]],
        comparisonState = function() private$.items[["comparisonState"]]),
    private = list(),
    public=list(
        initialize=function(options) {
            super$initialize(
                options=options,
                name="",
                title="Calibration Design",
                refs=list(
                    "mirt"))
            self$add(jmvcore::Html$new(
                options=options,
                name="message",
                title="",
                visible=FALSE))
            self$add(jmvcore::Table$new(
                options=options,
                name="calCriteria",
                title="Design Efficiency",
                columns=list(
                    list(
                        `name`="optimal", 
                        `title`="Optimal design \u03BE*", 
                        `type`="text"),
                    list(
                        `name`="cRef", 
                        `title`="Random sample", 
                        `type`="number", 
                        `format`="zto", 
                        `superTitle`="RE(\u03BE) of the candidate design \u03BE"),
                    list(
                        `name`="cD", 
                        `title`="D-optimal", 
                        `type`="number", 
                        `format`="zto", 
                        `superTitle`="RE(\u03BE) of the candidate design \u03BE", 
                        `visible`="(cal_crit_d)"),
                    list(
                        `name`="cA", 
                        `title`="A-optimal", 
                        `type`="number", 
                        `format`="zto", 
                        `superTitle`="RE(\u03BE) of the candidate design \u03BE", 
                        `visible`="(cal_crit_a)")),
                visible="(cal_crit_d || cal_crit_a)",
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
                    "cal_ref",
                    "cal_mean",
                    "cal_sd",
                    "cal_tol",
                    "cal_iter",
                    "cal_range",
                    "cal_rfrom",
                    "cal_rto",
                    "cal_rstep",
                    "cal_levels",
                    "cal_lev1",
                    "cal_lev2",
                    "cal_lev3",
                    "cal_lev4",
                    "cal_lev5",
                    "cal_lev6",
                    "cal_lev7",
                    "cal_lev8",
                    "cal_lev9",
                    "cal_lev10",
                    "cal_crit_d",
                    "cal_crit_a")))
            self$add(jmvcore::Table$new(
                options=options,
                name="calPlan",
                title="Recruitment Plan",
                columns=list(
                    list(
                        `name`="level", 
                        `title`="Ability", 
                        `type`="number", 
                        `format`="zto"),
                    list(
                        `name`="wD", 
                        `title`="D: weight", 
                        `type`="number", 
                        `format`="zto", 
                        `visible`="(cal_crit_d)"),
                    list(
                        `name`="nD", 
                        `title`="D: examinees", 
                        `type`="integer", 
                        `visible`="(cal_crit_d)"),
                    list(
                        `name`="wA", 
                        `title`="A: weight", 
                        `type`="number", 
                        `format`="zto", 
                        `visible`="(cal_crit_a)"),
                    list(
                        `name`="nA", 
                        `title`="A: examinees", 
                        `type`="integer", 
                        `visible`="(cal_crit_a)"),
                    list(
                        `name`="reference", 
                        `title`="Reference weight", 
                        `type`="number", 
                        `format`="zto")),
                visible="(cal_crit_d || cal_crit_a)",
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
                    "cal_ref",
                    "cal_mean",
                    "cal_sd",
                    "cal_tol",
                    "cal_iter",
                    "cal_range",
                    "cal_rfrom",
                    "cal_rto",
                    "cal_rstep",
                    "cal_levels",
                    "cal_lev1",
                    "cal_lev2",
                    "cal_lev3",
                    "cal_lev4",
                    "cal_lev5",
                    "cal_lev6",
                    "cal_lev7",
                    "cal_lev8",
                    "cal_lev9",
                    "cal_lev10",
                    "cal_crit_d",
                    "cal_crit_a",
                    "cal_mode",
                    "cal_n",
                    "cal_n_for",
                    "cal_target_a",
                    "cal_target_b",
                    "cal_rule",
                    "cal_rtarget_a",
                    "cal_rtarget_b")))
            self$add(jmvcore::Table$new(
                options=options,
                name="calSize",
                title="Required Sample Size",
                columns=list(
                    list(
                        `name`="design", 
                        `title`="Design", 
                        `type`="text"),
                    list(
                        `name`="n", 
                        `title`="Examinees needed", 
                        `type`="integer"),
                    list(
                        `name`="responses", 
                        `title`="Item responses", 
                        `type`="integer"),
                    list(
                        `name`="ratio", 
                        `title`="Compared with the reference population", 
                        `type`="number", 
                        `format`="zto"),
                    list(
                        `name`="driver", 
                        `title`="Least precise parameter", 
                        `type`="text")),
                visible="(cal_mode:target && !(cal_ms && cal_stage:first))",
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
                    "cal_ref",
                    "cal_mean",
                    "cal_sd",
                    "cal_tol",
                    "cal_iter",
                    "cal_range",
                    "cal_rfrom",
                    "cal_rto",
                    "cal_rstep",
                    "cal_levels",
                    "cal_lev1",
                    "cal_lev2",
                    "cal_lev3",
                    "cal_lev4",
                    "cal_lev5",
                    "cal_lev6",
                    "cal_lev7",
                    "cal_lev8",
                    "cal_lev9",
                    "cal_lev10",
                    "cal_crit_d",
                    "cal_crit_a",
                    "cal_mode",
                    "cal_n",
                    "cal_n_for",
                    "cal_target_a",
                    "cal_target_b",
                    "cal_rule",
                    "cal_rtarget_a",
                    "cal_rtarget_b",
                    "cal_ms_k",
                    "cal_ms_ranges",
                    "cal_ms_overlap",
                    "cal_ms_mode",
                    "cal_ms_route",
                    "cal_ms_next",
                    "cal_stage")))
            self$add(jmvcore::Table$new(
                options=options,
                name="calItems",
                title="Item Efficiency",
                columns=list(
                    list(
                        `name`="item", 
                        `title`="Item", 
                        `type`="text"),
                    list(
                        `name`="free", 
                        `title`="Free parameters", 
                        `type`="integer"),
                    list(
                        `name`="dRef", 
                        `title`="Random sample", 
                        `type`="number", 
                        `format`="zto", 
                        `superTitle`="RE<sub>D</sub>(\u03BE) of the candidate design \u03BE", 
                        `visible`="(cal_crit_d)"),
                    list(
                        `name`="dD", 
                        `title`="D-optimal", 
                        `type`="number", 
                        `format`="zto", 
                        `superTitle`="RE<sub>D</sub>(\u03BE) of the candidate design \u03BE", 
                        `visible`="(cal_crit_d)"),
                    list(
                        `name`="dA", 
                        `title`="A-optimal", 
                        `type`="number", 
                        `format`="zto", 
                        `superTitle`="RE<sub>D</sub>(\u03BE) of the candidate design \u03BE", 
                        `visible`="(cal_crit_d && cal_crit_a)"),
                    list(
                        `name`="aRef", 
                        `title`="Random sample", 
                        `type`="number", 
                        `format`="zto", 
                        `superTitle`="RE<sub>A</sub>(\u03BE) of the candidate design \u03BE", 
                        `visible`="(cal_crit_a)"),
                    list(
                        `name`="aD", 
                        `title`="D-optimal", 
                        `type`="number", 
                        `format`="zto", 
                        `superTitle`="RE<sub>A</sub>(\u03BE) of the candidate design \u03BE", 
                        `visible`="(cal_crit_d && cal_crit_a)"),
                    list(
                        `name`="aA", 
                        `title`="A-optimal", 
                        `type`="number", 
                        `format`="zto", 
                        `superTitle`="RE<sub>A</sub>(\u03BE) of the candidate design \u03BE", 
                        `visible`="(cal_crit_a)")),
                visible="(cal_items)",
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
                    "cal_ref",
                    "cal_mean",
                    "cal_sd",
                    "cal_tol",
                    "cal_iter",
                    "cal_range",
                    "cal_rfrom",
                    "cal_rto",
                    "cal_rstep",
                    "cal_levels",
                    "cal_lev1",
                    "cal_lev2",
                    "cal_lev3",
                    "cal_lev4",
                    "cal_lev5",
                    "cal_lev6",
                    "cal_lev7",
                    "cal_lev8",
                    "cal_lev9",
                    "cal_lev10",
                    "cal_crit_d",
                    "cal_crit_a")))
            self$add(jmvcore::Table$new(
                options=options,
                name="calSe",
                title="Expected Standard Errors of the Item Parameters",
                columns=list(
                    list(
                        `name`="item", 
                        `title`="Item", 
                        `type`="text"),
                    list(
                        `name`="parameter", 
                        `title`="Parameter", 
                        `type`="text"),
                    list(
                        `name`="seRef", 
                        `title`="Reference population", 
                        `type`="number", 
                        `format`="zto"),
                    list(
                        `name`="seD", 
                        `title`="D-optimal", 
                        `type`="number", 
                        `format`="zto", 
                        `visible`="(cal_crit_d)"),
                    list(
                        `name`="seA", 
                        `title`="A-optimal", 
                        `type`="number", 
                        `format`="zto", 
                        `visible`="(cal_crit_a)"),
                    list(
                        `name`="seMs", 
                        `title`="Multistage", 
                        `type`="number", 
                        `format`="zto", 
                        `visible`="(cal_ms)")),
                visible="(cal_se)",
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
                    "cal_ref",
                    "cal_mean",
                    "cal_sd",
                    "cal_tol",
                    "cal_iter",
                    "cal_range",
                    "cal_rfrom",
                    "cal_rto",
                    "cal_rstep",
                    "cal_levels",
                    "cal_lev1",
                    "cal_lev2",
                    "cal_lev3",
                    "cal_lev4",
                    "cal_lev5",
                    "cal_lev6",
                    "cal_lev7",
                    "cal_lev8",
                    "cal_lev9",
                    "cal_lev10",
                    "cal_crit_d",
                    "cal_crit_a",
                    "cal_mode",
                    "cal_n",
                    "cal_n_for",
                    "cal_target_a",
                    "cal_target_b",
                    "cal_rule",
                    "cal_rtarget_a",
                    "cal_rtarget_b",
                    "cal_ms_k",
                    "cal_ms_ranges",
                    "cal_ms_overlap",
                    "cal_ms_mode",
                    "cal_ms_route",
                    "cal_ms_next",
                    "cal_stage")))
            self$add(jmvcore::Image$new(
                options=options,
                name="cal_w_plot",
                title="Recruitment Weights",
                width=520,
                height=480,
                renderFun=".cal_w_plot",
                visible="(cal_plot_w)",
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
                    "cal_ref",
                    "cal_mean",
                    "cal_sd",
                    "cal_tol",
                    "cal_iter",
                    "cal_range",
                    "cal_rfrom",
                    "cal_rto",
                    "cal_rstep",
                    "cal_levels",
                    "cal_lev1",
                    "cal_lev2",
                    "cal_lev3",
                    "cal_lev4",
                    "cal_lev5",
                    "cal_lev6",
                    "cal_lev7",
                    "cal_lev8",
                    "cal_lev9",
                    "cal_lev10",
                    "cal_crit_d",
                    "cal_crit_a",
                    "cal_mode",
                    "cal_n",
                    "cal_n_for",
                    "cal_target_a",
                    "cal_target_b",
                    "cal_rule",
                    "cal_rtarget_a",
                    "cal_rtarget_b")))
            self$add(jmvcore::Image$new(
                options=options,
                name="cal_s_plot",
                title="Sensitivity",
                width=520,
                height=480,
                renderFun=".cal_s_plot",
                visible="(cal_plot_s)",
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
                    "cal_ref",
                    "cal_mean",
                    "cal_sd",
                    "cal_tol",
                    "cal_iter",
                    "cal_range",
                    "cal_rfrom",
                    "cal_rto",
                    "cal_rstep",
                    "cal_levels",
                    "cal_lev1",
                    "cal_lev2",
                    "cal_lev3",
                    "cal_lev4",
                    "cal_lev5",
                    "cal_lev6",
                    "cal_lev7",
                    "cal_lev8",
                    "cal_lev9",
                    "cal_lev10",
                    "cal_crit_d",
                    "cal_crit_a")))
            self$add(jmvcore::Table$new(
                options=options,
                name="calMsRe",
                title="Relative Efficiency of the Multistage Design",
                columns=list(
                    list(
                        `name`="item", 
                        `title`="Item", 
                        `type`="text"),
                    list(
                        `name`="location", 
                        `title`="Location (b)", 
                        `type`="number", 
                        `format`="zto"),
                    list(
                        `name`="slope", 
                        `title`="Slope (a)", 
                        `type`="number", 
                        `format`="zto"),
                    list(
                        `name`="groups", 
                        `title`="Groups", 
                        `type`="text"),
                    list(
                        `name`="reD", 
                        `title`="RE (D)", 
                        `type`="number", 
                        `format`="zto"),
                    list(
                        `name`="reA", 
                        `title`="RE (A)", 
                        `type`="number", 
                        `format`="zto"),
                    list(
                        `name`="reAa", 
                        `title`="RE (a)", 
                        `type`="number", 
                        `format`="zto"),
                    list(
                        `name`="reB", 
                        `title`="RE (b)", 
                        `type`="number", 
                        `format`="zto")),
                visible="(cal_ms)",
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
                    "cal_ref",
                    "cal_mean",
                    "cal_sd",
                    "cal_tol",
                    "cal_iter",
                    "cal_range",
                    "cal_rfrom",
                    "cal_rto",
                    "cal_rstep",
                    "cal_levels",
                    "cal_lev1",
                    "cal_lev2",
                    "cal_lev3",
                    "cal_lev4",
                    "cal_lev5",
                    "cal_lev6",
                    "cal_lev7",
                    "cal_lev8",
                    "cal_lev9",
                    "cal_lev10",
                    "cal_crit_d",
                    "cal_crit_a",
                    "cal_mode",
                    "cal_n",
                    "cal_n_for",
                    "cal_target_a",
                    "cal_target_b",
                    "cal_rule",
                    "cal_rtarget_a",
                    "cal_rtarget_b",
                    "cal_ms_k",
                    "cal_ms_ranges",
                    "cal_ms_overlap",
                    "cal_ms_mode",
                    "cal_ms_route",
                    "cal_ms_next",
                    "cal_stage")))
            self$add(jmvcore::Table$new(
                options=options,
                name="calMs",
                title="Multistage Design",
                columns=list(
                    list(
                        `name`="group", 
                        `title`="Group", 
                        `type`="text"),
                    list(
                        `name`="score", 
                        `title`="Routing score", 
                        `type`="text", 
                        `visible`="(cal_ms_mode:routing || cal_stage:first)"),
                    list(
                        `name`="range", 
                        `title`="Abilities", 
                        `type`="text"),
                    list(
                        `name`="diff", 
                        `title`="Item difficulties (b)", 
                        `type`="text"),
                    list(
                        `name`="persons", 
                        `title`="Persons", 
                        `type`="integer"),
                    list(
                        `name`="items", 
                        `title`="Items", 
                        `type`="text")),
                visible="(cal_ms)",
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
                    "cal_ref",
                    "cal_mean",
                    "cal_sd",
                    "cal_tol",
                    "cal_iter",
                    "cal_range",
                    "cal_rfrom",
                    "cal_rto",
                    "cal_rstep",
                    "cal_levels",
                    "cal_lev1",
                    "cal_lev2",
                    "cal_lev3",
                    "cal_lev4",
                    "cal_lev5",
                    "cal_lev6",
                    "cal_lev7",
                    "cal_lev8",
                    "cal_lev9",
                    "cal_lev10",
                    "cal_crit_d",
                    "cal_crit_a",
                    "cal_mode",
                    "cal_n",
                    "cal_n_for",
                    "cal_target_a",
                    "cal_target_b",
                    "cal_rule",
                    "cal_rtarget_a",
                    "cal_rtarget_b",
                    "cal_ms_k",
                    "cal_ms_ranges",
                    "cal_ms_overlap",
                    "cal_ms_mode",
                    "cal_ms_route",
                    "cal_ms_next",
                    "cal_stage")))
            self$add(jmvcore::Image$new(
                options=options,
                name="cal_ms_plot",
                title="Multistage Recruitment Design",
                width=620,
                height=420,
                renderFun=".cal_ms_plot",
                visible="(cal_ms && cal_plot_ms)",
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
                    "cal_ref",
                    "cal_mean",
                    "cal_sd",
                    "cal_tol",
                    "cal_iter",
                    "cal_range",
                    "cal_rfrom",
                    "cal_rto",
                    "cal_rstep",
                    "cal_levels",
                    "cal_lev1",
                    "cal_lev2",
                    "cal_lev3",
                    "cal_lev4",
                    "cal_lev5",
                    "cal_lev6",
                    "cal_lev7",
                    "cal_lev8",
                    "cal_lev9",
                    "cal_lev10",
                    "cal_crit_d",
                    "cal_crit_a",
                    "cal_mode",
                    "cal_n",
                    "cal_n_for",
                    "cal_target_a",
                    "cal_target_b",
                    "cal_rule",
                    "cal_rtarget_a",
                    "cal_rtarget_b",
                    "cal_ms_k",
                    "cal_ms_ranges",
                    "cal_ms_overlap",
                    "cal_ms_mode",
                    "cal_ms_route",
                    "cal_ms_next",
                    "cal_stage")))
            self$add(jmvcore::Image$new(
                options=options,
                name="cal_re_plot",
                title="Relative Efficiency",
                width=780,
                height=720,
                renderFun=".cal_re_plot",
                visible="(cal_ms && cal_plot_re)",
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
                    "cal_ref",
                    "cal_mean",
                    "cal_sd",
                    "cal_tol",
                    "cal_iter",
                    "cal_range",
                    "cal_rfrom",
                    "cal_rto",
                    "cal_rstep",
                    "cal_levels",
                    "cal_lev1",
                    "cal_lev2",
                    "cal_lev3",
                    "cal_lev4",
                    "cal_lev5",
                    "cal_lev6",
                    "cal_lev7",
                    "cal_lev8",
                    "cal_lev9",
                    "cal_lev10",
                    "cal_crit_d",
                    "cal_crit_a",
                    "cal_mode",
                    "cal_n",
                    "cal_n_for",
                    "cal_target_a",
                    "cal_target_b",
                    "cal_rule",
                    "cal_rtarget_a",
                    "cal_rtarget_b",
                    "cal_ms_k",
                    "cal_ms_ranges",
                    "cal_ms_overlap",
                    "cal_ms_mode",
                    "cal_ms_route",
                    "cal_ms_next",
                    "cal_stage")))
            self$add(jmvcore::Output$new(
                options=options,
                name="cal_group",
                title="Save level of recruitment plan",
                varTitle="Plan level",
                varDescription="The level of the recruitment plan (the ability of the design nearest to the ability estimate of the examinee)",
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
                    "cal_ref",
                    "cal_mean",
                    "cal_sd",
                    "cal_tol",
                    "cal_iter",
                    "cal_range",
                    "cal_rfrom",
                    "cal_rto",
                    "cal_rstep",
                    "cal_levels",
                    "cal_lev1",
                    "cal_lev2",
                    "cal_lev3",
                    "cal_lev4",
                    "cal_lev5",
                    "cal_lev6",
                    "cal_lev7",
                    "cal_lev8",
                    "cal_lev9",
                    "cal_lev10",
                    "cal_crit_d",
                    "cal_crit_a",
                    "cal_mode",
                    "cal_n",
                    "cal_n_for",
                    "cal_target_a",
                    "cal_target_b",
                    "cal_rule",
                    "cal_rtarget_a",
                    "cal_rtarget_b")))
            self$add(jmvcore::Output$new(
                options=options,
                name="cal_ms_group",
                title="Save group of multistage design",
                varTitle="Design group",
                varDescription="The group of the multistage design that the examinee goes to",
                measureType="ordinal",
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
                    "cal_ref",
                    "cal_mean",
                    "cal_sd",
                    "cal_tol",
                    "cal_iter",
                    "cal_range",
                    "cal_rfrom",
                    "cal_rto",
                    "cal_rstep",
                    "cal_levels",
                    "cal_lev1",
                    "cal_lev2",
                    "cal_lev3",
                    "cal_lev4",
                    "cal_lev5",
                    "cal_lev6",
                    "cal_lev7",
                    "cal_lev8",
                    "cal_lev9",
                    "cal_lev10",
                    "cal_crit_d",
                    "cal_crit_a",
                    "cal_mode",
                    "cal_n",
                    "cal_n_for",
                    "cal_target_a",
                    "cal_target_b",
                    "cal_rule",
                    "cal_rtarget_a",
                    "cal_rtarget_b",
                    "cal_ms_k",
                    "cal_ms_ranges",
                    "cal_ms_overlap",
                    "cal_ms_mode",
                    "cal_ms_route",
                    "cal_ms_next",
                    "cal_stage")))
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
                                "plot_timer"),
                            width=450,
                            height=450,
                            renderFun=".icc_plot"))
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
                                "plot_timer"),
                            width=450,
                            height=450,
                            renderFun=".ccc_plot"))}))$new(options=options))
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
                    "plot_timer"),
                width=450,
                height=450,
                renderFun=".tcc_plot"))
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
                    "pars_nominal_si_10")))}))

IRTCALBase <- if (requireNamespace("jmvcore", quietly=TRUE)) R6::R6Class(
    "IRTCALBase",
    inherit = jmvcore::Analysis,
    public = list(
        initialize = function(options, data=NULL, datasetId="", analysisId="", revision=0) {
            super$initialize(
                package = "jamirt",
                name = "IRTCAL",
                version = c(1,0,0),
                options = options,
                results = IRTCALResults$new(options=options),
                data = data,
                datasetId = datasetId,
                analysisId = analysisId,
                revision = revision,
                pause = NULL,
                completeWhenFilled = FALSE,
                requiresMissings = FALSE,
                weightsSupport = 'none')
        }))

IRTCAL <- function(
    data,
    items,
    itemtype = "Rasch",
    altitemtype = "none",
    altasymptote = "lower",
    comparison,
    delta_based = "G2",
    nn_itemtype = "none",
    nn_asymptote = "lower",
    relfit,
    plot_items,
    plot_items_set = FALSE,
    facet_items = FALSE,
    facet_cats = FALSE,
    item_label = FALSE,
    plot_range = "auto",
    plot_theta_l = -3,
    plot_theta_u = 3,
    fit_items,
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
    areainfo,
    areainfo_l = -6,
    areainfo_u = 6,
    info_loss = FALSE,
    loss_items,
    distractor_info = FALSE,
    fit,
    rmsea_ci = FALSE,
    test_fit_curve = FALSE,
    test_fit_plot,
    itemfit,
    item_fit_plot,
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
    examinee_id,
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
    known_theta,
    use_fixed = FALSE,
    fixed_mode = "precal",
    use_nested = FALSE,
    key_table = list(),
    latent_pars = "fixed",
    latent_mean = "0",
    latent_var = "1",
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
    thr_items,
    gen_difficulty = FALSE,
    ideal_location = FALSE,
    nested_compact = FALSE,
    ab_scatter = FALSE,
    wright_map = FALSE,
    guttman = FALSE,
    guttman_palette = "ylgnbu",
    modal_plot = FALSE,
    asymptote = "lower",
    save_fscores_method = "none",
    fscores_method = "EAP",
    exp_items,
    bl_cutoff = "",
    cal_ref = "normal",
    cal_mean = 0,
    cal_sd = 1,
    cal_tol = 0.005,
    cal_iter = 4000,
    cal_mode = "n",
    cal_n = 1000,
    cal_n_for = "single",
    cal_range = TRUE,
    cal_rfrom = "-3",
    cal_rto = "3",
    cal_rstep = "0.5",
    cal_levels = FALSE,
    cal_lev1 = "",
    cal_lev2 = "",
    cal_lev3 = "",
    cal_lev4 = "",
    cal_lev5 = "",
    cal_lev6 = "",
    cal_lev7 = "",
    cal_lev8 = "",
    cal_lev9 = "",
    cal_lev10 = "",
    cal_crit_d = TRUE,
    cal_crit_a = FALSE,
    cal_target_a = "",
    cal_target_b = "",
    cal_rule = "se",
    cal_rtarget_a = "",
    cal_rtarget_b = "",
    cal_ms = FALSE,
    cal_stage = "plan",
    cal_ms_mode = "routing",
    cal_ms_route,
    cal_ms_next,
    cal_ms_k = 3,
    cal_ms_ranges = list(),
    cal_ms_overlap = "",
    cal_se = FALSE,
    cal_items = FALSE,
    cal_plot_w = TRUE,
    cal_plot_s = FALSE,
    cal_plot_ms = TRUE,
    cal_plot_re = TRUE) {

    if ( ! requireNamespace("jmvcore", quietly=TRUE))
        stop("IRTCAL requires jmvcore to be installed (restart may be required)")

    if ( ! missing(items)) items <- jmvcore::resolveQuo(jmvcore::enquo(items))
    if ( ! missing(plot_items)) plot_items <- jmvcore::resolveQuo(jmvcore::enquo(plot_items))
    if ( ! missing(fit_items)) fit_items <- jmvcore::resolveQuo(jmvcore::enquo(fit_items))
    if ( ! missing(loss_items)) loss_items <- jmvcore::resolveQuo(jmvcore::enquo(loss_items))
    if ( ! missing(examinee_id)) examinee_id <- jmvcore::resolveQuo(jmvcore::enquo(examinee_id))
    if ( ! missing(known_theta)) known_theta <- jmvcore::resolveQuo(jmvcore::enquo(known_theta))
    if ( ! missing(thr_items)) thr_items <- jmvcore::resolveQuo(jmvcore::enquo(thr_items))
    if ( ! missing(exp_items)) exp_items <- jmvcore::resolveQuo(jmvcore::enquo(exp_items))
    if ( ! missing(cal_ms_route)) cal_ms_route <- jmvcore::resolveQuo(jmvcore::enquo(cal_ms_route))
    if ( ! missing(cal_ms_next)) cal_ms_next <- jmvcore::resolveQuo(jmvcore::enquo(cal_ms_next))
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
            `if`( ! missing(cal_ms_route), cal_ms_route, NULL),
            `if`( ! missing(cal_ms_next), cal_ms_next, NULL))


    options <- IRTCALOptions$new(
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
        guttman_palette = guttman_palette,
        modal_plot = modal_plot,
        asymptote = asymptote,
        save_fscores_method = save_fscores_method,
        fscores_method = fscores_method,
        exp_items = exp_items,
        bl_cutoff = bl_cutoff,
        cal_ref = cal_ref,
        cal_mean = cal_mean,
        cal_sd = cal_sd,
        cal_tol = cal_tol,
        cal_iter = cal_iter,
        cal_mode = cal_mode,
        cal_n = cal_n,
        cal_n_for = cal_n_for,
        cal_range = cal_range,
        cal_rfrom = cal_rfrom,
        cal_rto = cal_rto,
        cal_rstep = cal_rstep,
        cal_levels = cal_levels,
        cal_lev1 = cal_lev1,
        cal_lev2 = cal_lev2,
        cal_lev3 = cal_lev3,
        cal_lev4 = cal_lev4,
        cal_lev5 = cal_lev5,
        cal_lev6 = cal_lev6,
        cal_lev7 = cal_lev7,
        cal_lev8 = cal_lev8,
        cal_lev9 = cal_lev9,
        cal_lev10 = cal_lev10,
        cal_crit_d = cal_crit_d,
        cal_crit_a = cal_crit_a,
        cal_target_a = cal_target_a,
        cal_target_b = cal_target_b,
        cal_rule = cal_rule,
        cal_rtarget_a = cal_rtarget_a,
        cal_rtarget_b = cal_rtarget_b,
        cal_ms = cal_ms,
        cal_stage = cal_stage,
        cal_ms_mode = cal_ms_mode,
        cal_ms_route = cal_ms_route,
        cal_ms_next = cal_ms_next,
        cal_ms_k = cal_ms_k,
        cal_ms_ranges = cal_ms_ranges,
        cal_ms_overlap = cal_ms_overlap,
        cal_se = cal_se,
        cal_items = cal_items,
        cal_plot_w = cal_plot_w,
        cal_plot_s = cal_plot_s,
        cal_plot_ms = cal_plot_ms,
        cal_plot_re = cal_plot_re)

    analysis <- IRTCALClass$new(
        options = options,
        data = data)

    analysis$run()

    analysis$results
}

