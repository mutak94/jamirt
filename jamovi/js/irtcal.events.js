const shared = require('./shared');
const { state, helpers, checkTarget, updateFacet, updateThrBoxes, updateLossBoxes, updateFitBoxes, updateExpBoxes, updatePersonFit, updateItemLabel, PARS_MAX_CAT, parsDichotomous, parsPolytomous, isTicked, updateGuessScores, parsTableModel, parsRequestCategories, parsApplyEnable, parsSyncRows, parsLargestCategories, keyEditable, keySyncRows, migrateAsymptotes, updateAltModels, variantActive, latentForced, updateVariants, updateThetaBoxes, updateEmpMethod, dropShared, uniqueItems, otdSyncGrid, otdUpdate } = shared;

const fillSupplier = function(supplier, ui, context) {
    const h = helpers(context);
    supplier.setValue(h.valuesToItems(ui.items.value(), FormatDef.variable));
};

const fillSuppliers = function(ui, context) {
    for (const name of ['plotItemSupplier', 'fitItemSupplier', 'lossItemSupplier', 'thrItemSupplier', 'expItemSupplier', 'eqItemSupplier', 'calRouteSupplier', 'secItemSupplier']) {
        if (ui[name])
            fillSupplier(ui[name], ui, context);
    }
};

const defaultPlotItem = function(ui, context, hadItems) {
    return;
    try {
        const items = ui.items.value();
        const have = Array.isArray(items) && items.length > 0;
        const chosen = ui.plot_items.value();
        const empty = !Array.isArray(chosen) || chosen.length === 0;
        if (!have) {
            ui.plot_items_set.setValue(false);
            return;
        }
        if (empty && (hadItems || !isTicked(ui.plot_items_set))) {
            ui.plot_items.setValue([items[0]]);
            ui.plot_items_set.setValue(true);
        }
    }
    catch (e) {
    }
};

Object.assign(parsDichotomous, {
    'Rasch_si': ['d'],
    '2PL_si': ['a', 'd'],
    '3PL_si': ['a', 'd', 'g'],
    '3PLu_si': ['a', 'd', 'u'],
    '4PL_si': ['a', 'd', 'g', 'u'],
    '5PL_si': ['a', 'd', 'g', 'u', 'logS']
});

const parsNcat = function(ui) {
    const ncat = parseInt(ui.pars_ncat.value());
    if (isNaN(ncat))
        return 2;
    return Math.min(Math.max(ncat, 2), PARS_MAX_CAT);
};

const parsUpdate = function(ui, context, detect, sync) {
    state.parsLastUi = ui;
    try {
        if (sync !== false)
            parsSyncRows(ui);
        parsApplyEnable(ui);
    }
    catch (e) {
    }
    try {
        if (sync !== false)
            keySyncRows(ui);
        keyApplyEnable(ui);
    }
    catch (e) {
    }
    const request = ++state.parsRequestCount;
    parsRequestCategories(ui, context).then(() => {
        if (request !== state.parsRequestCount)
            return;
        try {
            if (detect && parsPolytomous.indexOf(parsTableModel(ui)) !== -1) {
                const largest = parsLargestCategories(ui);
                if (largest !== null && largest !== parsNcat(ui)) {
                    ui.pars_ncat.setValue(String(largest));
                    parsSyncRows(ui);
                }
            }
            parsApplyEnable(ui);
        }
        catch (e) {
        }
        try {
            updateVariants(ui);
        }
        catch (e) {
        }
    });
};

const keyColumnNames = ['key'];

const keyApplyEnable = function(ui) {
    const table = ui.key_table;
    if ( ! table || typeof table.applyToItems !== 'function')
        return;
    const on = keyEditable(ui);
    try {
        table.applyToItems(0, (item, index, column) => {
            if ( ! item || typeof item.setPropertyValue !== 'function' || column === undefined || column < 1)
                return;
            try {
                item.setPropertyValue('enable', on && column <= state.keyShown);
            }
            catch (e) {
            }
        });
    }
    catch (e) {
    }
};

const updateLatentLock = function(ui) {
    try {
        if ( ! latentForced(ui) && variantActive(ui) !== 'hcm' && ! isTicked(ui.use_fixed) && isTicked(ui.latent_pars_free))
            ui.latent_pars_fixed.setValue(true);
    }
    catch (e) {
    }
};

const events = {

    onUpdate_calRouteSupplier: function(ui) {
        fillSupplier(ui.calRouteSupplier, ui, this);
    },

    onChange_calRouteSupplier: function(ui) {
        checkTarget(ui.calRouteSupplier, ui.cal_ms_route, this);
        checkTarget(ui.calRouteSupplier, ui.cal_ms_next, this);
    },

    onChange_cal_ms_route: function(ui) {
        uniqueItems(ui.cal_ms_route);
        dropShared(ui.cal_ms_next, ui.cal_ms_route);
    },

    onChange_cal_ms_next: function(ui) {
        uniqueItems(ui.cal_ms_next);
        dropShared(ui.cal_ms_route, ui.cal_ms_next);
    },

    onChange_cal_ms: function(ui) {
        otdSyncGrid(ui);
    },

    onChange_cal_ms_k: function(ui) {
        otdSyncGrid(ui);
    },

    onChange_items: function(ui) {
        let hadItems = false;
        try {
            const before = ui.plot_items.value();
            hadItems = Array.isArray(before) && before.length > 0;
        }
        catch (e) {
        }
        try { fillSuppliers(ui, this); } catch (e) { }
        try { defaultPlotItem(ui, this, hadItems); } catch (e) { }
        try { parsUpdate(ui, this, true); } catch (e) { }
    },

    onChange_coef_ci: function(ui) {
        if (isTicked(ui.coef_ci) && ui.coef_se && isTicked(ui.coef_se))
            ui.coef_se.setValue(false);
    },

    onChange_coef_se: function(ui) {
        if (isTicked(ui.coef_se) && ui.coef_ci && isTicked(ui.coef_ci))
            ui.coef_ci.setValue(false);
    },

    onChange_facet_items: function(ui) {
        try { updateFacet(ui); } catch (e) { }
    },

    onChange_itemtype: function(ui) {
        try { updateFacet(ui); } catch (e) { }
        try { updateVariants(ui); } catch (e) { }
        try { updateAltModels(ui); } catch (e) { }
        try { parsUpdate(ui, this, true); } catch (e) { }
        try { updatePersonFit(ui); } catch (e) { }
        try { updateLatentLock(ui); } catch (e) { }
        try { updateEmpMethod(ui); } catch (e) { }
    },

    onChange_nn_itemtype: function(ui) {
        try { keySyncRows(ui); } catch (e) { }
        try { keyApplyEnable(ui); } catch (e) { }
    },

    onChange_parameterization: function(ui) {
        try { parsUpdate(ui, this, true); } catch (e) { }
    },

    onChange_restrict_grsm: function(ui) {
        try { updateVariants(ui); } catch (e) { }
        try { updatePersonFit(ui); } catch (e) { }
    },

    onChange_restrict_rsm: function(ui) {
        if (isTicked(ui.restrict_rsm) && isTicked(ui.restrict_pcm))
            ui.restrict_pcm.setValue(false);
        try { updateVariants(ui); } catch (e) { }
        try { updatePersonFit(ui); } catch (e) { }
    },

    onChange_restrict_pcm: function(ui) {
        if (isTicked(ui.restrict_pcm) && isTicked(ui.restrict_rsm))
            ui.restrict_rsm.setValue(false);
        try { updateVariants(ui); } catch (e) { }
        try { updatePersonFit(ui); } catch (e) { }
    },

    onChange_restrict_gum: function(ui) {
        try { updateVariants(ui); } catch (e) { }
        try { updatePersonFit(ui); } catch (e) { }
    },

    onChange_restrict_hcm: function(ui) {
        try { updateVariants(ui); } catch (e) { }
        try { updatePersonFit(ui); } catch (e) { }
    },

    onChange_pars_ncat: function(ui) {
        try { parsUpdate(ui, this, false); } catch (e) { }
    },

    onChange_asymptote: function(ui) {
        try { updateAltModels(ui); } catch (e) { }
        try { parsUpdate(ui, this, false); } catch (e) { }
        try { updatePersonFit(ui); } catch (e) { }
    },

    onChange_use_fixed: function(ui) {
        if (isTicked(ui.use_fixed) && isTicked(ui.use_theta))
            ui.use_theta.setValue(false);
        if (isTicked(ui.use_fixed) && isTicked(ui.use_nested))
            ui.use_nested.setValue(false);
        try { parsUpdate(ui, this, false); } catch (e) { }
        try { updatePersonFit(ui); } catch (e) { }
        try { updateFitBoxes(ui); } catch (e) { }
    },

    onChange_fixed_mode: function(ui) {
        try { updatePersonFit(ui); } catch (e) { }
        try { updateFitBoxes(ui); } catch (e) { }
    },

    onChange_use_nested: function(ui) {
        if (isTicked(ui.use_nested) && isTicked(ui.use_fixed))
            ui.use_fixed.setValue(false);
        try { parsUpdate(ui, this, false); } catch (e) { }
        try { updatePersonFit(ui); } catch (e) { }
        try { updateFacet(ui); } catch (e) { }
    },

    onChange_use_theta: function(ui) {
        if (isTicked(ui.use_theta) && isTicked(ui.use_fixed)) {
            ui.use_fixed.setValue(false);
            parsUpdate(ui, this, false);
        }
        try { updateThetaBoxes(ui); } catch (e) { }
        try { updateLatentLock(ui); } catch (e) { }
    },

    onUpdate_view: function(ui) {
        try { } catch (e) { }
        try { updateItemLabel(ui); } catch (e) { }
        try { otdUpdate(ui); } catch (e) { }
        try { migrateAsymptotes(ui); } catch (e) { }
        try { updateVariants(ui); } catch (e) { }
        try { updateAltModels(ui); } catch (e) { }
        try { updateThetaBoxes(ui); } catch (e) { }
        try { parsUpdate(ui, this, false, false); } catch (e) { }
        try { updatePersonFit(ui); } catch (e) { }
        try { updateGuessScores(ui); } catch (e) { }
        try { updateFitBoxes(ui); } catch (e) { }
        try { updateEmpMethod(ui); } catch (e) { }
    },

    onRemoteDataChanged: function(ui, data) {
        if (data && data.dataType !== undefined && data.dataType !== 'columns')
            return;
        try { parsUpdate(ui, this, true); } catch (e) { }
    },

    onUpdate_plotItemSupplier: function(ui) {
        try { fillSupplier(ui.plotItemSupplier, ui, this); } catch (e) { }
        try { updateFacet(ui); } catch (e) { }
    },

    onChange_plotItemSupplier: function(ui) {
        let had = false;
        try {
            const before = ui.plot_items.value();
            had = Array.isArray(before) && before.length > 0;
        }
        catch (e) {
        }
        try { checkTarget(ui.plotItemSupplier, ui.plot_items, this); } catch (e) { }
        try { defaultPlotItem(ui, this, had); } catch (e) { }
        try { updateFacet(ui); } catch (e) { }
    },

    onChange_info_loss: function(ui) {
        try { updateLossBoxes(ui); } catch (e) { }
    },

    onChange_thr_equi: function(ui) {
        try { updateThrBoxes(ui); } catch (e) { }
    },

    onChange_plot_items: function(ui) {
        try { updateFacet(ui); } catch (e) { }
        try { updateItemLabel(ui); } catch (e) { }
    },

    onChange_expected_item: function(ui) {
        try { updateExpBoxes(ui); } catch (e) { }
    },

    onChange_factor_scores: function(ui) {
        try { updatePersonFit(ui); } catch (e) { }
    },

    onChange_aberrant_flag: function(ui) {
        try { updatePersonFit(ui); } catch (e) { }
    },

    onChange_person_fit: function(ui) {
        try { updatePersonFit(ui); } catch (e) { }
    },

    onChange_pf_stat: function(ui) {
        try { updatePersonFit(ui); } catch (e) { }
    },

    onChange_flag_rule: function(ui) {
        try { updatePersonFit(ui); } catch (e) { }
    },

    onChange_guess_adv: function(ui) {
        try { updateGuessScores(ui); } catch (e) { }
    },

    onChange_guess_mode: function(ui) {
        try { updateGuessScores(ui); } catch (e) { }
    }
};

Object.assign(shared.hooks, { parsNcat, keyColumnNames, updateLatentLock });

module.exports = events;
