const shared = require('./shared');
const { state, helpers, checkTarget, updateFacet, updateThrBoxes, updateLossBoxes, updateFitBoxes, updateExpBoxes, updatePersonFit, updateItemLabel, PARS_MAX_CAT, parsDichotomous, parsPolytomous, isTicked, updateGuessScores, parsTableModel, parsRequestCategories, parsApplyEnable, parsSyncRows, parsLargestCategories, keyEditable, keySyncRows, migrateAsymptotes, updateAltModels, variantActive, latentForced, updateVariants, updateThetaBoxes, updateEmpMethod } = shared;

const fillSupplier = function(supplier, ui, context) {
    const h = helpers(context);
    supplier.setValue(h.valuesToItems(ui.items.value(), FormatDef.variable));
};

const fillSuppliers = function(ui, context) {
    fillSupplier(ui.plotItemSupplier, ui, context);
    fillSupplier(ui.fitItemSupplier, ui, context);
    fillSupplier(ui.lossItemSupplier, ui, context);
    if (ui.thrItemSupplier)
        fillSupplier(ui.thrItemSupplier, ui, context);
    fillSupplier(ui.expItemSupplier, ui, context);
};

const defaultPlotItem = function(ui, context, hadItems) {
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

    onChange_items: function(ui) {
        let hadItems = false;
        try {
            const before = ui.plot_items.value();
            hadItems = Array.isArray(before) && before.length > 0;
        }
        catch (e) {
        }
        fillSuppliers(ui, this);
        defaultPlotItem(ui, this, hadItems);
        parsUpdate(ui, this, true);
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
        updateFacet(ui);
    },

    onChange_itemtype: function(ui) {
        updateFacet(ui);
        updateVariants(ui);
        updateAltModels(ui);
        parsUpdate(ui, this, true);
        updatePersonFit(ui);
        updateLatentLock(ui);
        updateEmpMethod(ui);
    },

    onChange_nn_itemtype: function(ui) {
        keySyncRows(ui);
        keyApplyEnable(ui);
    },

    onChange_parameterization: function(ui) {
        parsUpdate(ui, this, true);
    },

    onChange_restrict_grsm: function(ui) {
        updateVariants(ui);
        updatePersonFit(ui);
    },

    onChange_restrict_rsm: function(ui) {
        if (isTicked(ui.restrict_rsm) && isTicked(ui.restrict_pcm))
            ui.restrict_pcm.setValue(false);
        updateVariants(ui);
        updatePersonFit(ui);
    },

    onChange_restrict_pcm: function(ui) {
        if (isTicked(ui.restrict_pcm) && isTicked(ui.restrict_rsm))
            ui.restrict_rsm.setValue(false);
        updateVariants(ui);
        updatePersonFit(ui);
    },

    onChange_restrict_gum: function(ui) {
        updateVariants(ui);
        updatePersonFit(ui);
    },

    onChange_restrict_hcm: function(ui) {
        updateVariants(ui);
        updatePersonFit(ui);
    },

    onChange_pars_ncat: function(ui) {
        parsUpdate(ui, this, false);
    },

    onChange_asymptote: function(ui) {
        updateAltModels(ui);
        parsUpdate(ui, this, false);
        updatePersonFit(ui);
    },

    onChange_use_fixed: function(ui) {
        if (isTicked(ui.use_fixed) && isTicked(ui.use_theta))
            ui.use_theta.setValue(false);
        if (isTicked(ui.use_fixed) && isTicked(ui.use_nested))
            ui.use_nested.setValue(false);
        parsUpdate(ui, this, false);
        updatePersonFit(ui);
        updateFitBoxes(ui);
    },

    onChange_fixed_mode: function(ui) {
        updatePersonFit(ui);
        updateFitBoxes(ui);
    },

    onChange_use_nested: function(ui) {
        if (isTicked(ui.use_nested) && isTicked(ui.use_fixed))
            ui.use_fixed.setValue(false);
        parsUpdate(ui, this, false);
        updatePersonFit(ui);
        updateFacet(ui);
    },

    onChange_use_theta: function(ui) {
        if (isTicked(ui.use_theta) && isTicked(ui.use_fixed)) {
            ui.use_fixed.setValue(false);
            parsUpdate(ui, this, false);
        }
        updateThetaBoxes(ui);
        updateLatentLock(ui);
    },

    onUpdate_view: function(ui) {
        updateItemLabel(ui);
        migrateAsymptotes(ui);
        updateVariants(ui);
        updateAltModels(ui);
        updateThetaBoxes(ui);
        parsUpdate(ui, this, false, false);
        updatePersonFit(ui);
        updateGuessScores(ui);
        updateFitBoxes(ui);
        updateEmpMethod(ui);
    },

    onRemoteDataChanged: function(ui, data) {
        if (data && data.dataType !== undefined && data.dataType !== 'columns')
            return;
        parsUpdate(ui, this, true);
    },

    onUpdate_plotItemSupplier: function(ui) {
        fillSupplier(ui.plotItemSupplier, ui, this);
        updateFacet(ui);
    },

    onUpdate_fitItemSupplier: function(ui) {
        fillSupplier(ui.fitItemSupplier, ui, this);
        updateFitBoxes(ui);
    },

    onChange_plotItemSupplier: function(ui) {
        let had = false;
        try {
            const before = ui.plot_items.value();
            had = Array.isArray(before) && before.length > 0;
        }
        catch (e) {
        }
        checkTarget(ui.plotItemSupplier, ui.plot_items, this);
        defaultPlotItem(ui, this, had);
        updateFacet(ui);
    },

    onChange_fitItemSupplier: function(ui) {
        checkTarget(ui.fitItemSupplier, ui.fit_items, this);
    },

    onUpdate_lossItemSupplier: function(ui) {
        fillSupplier(ui.lossItemSupplier, ui, this);
        updateLossBoxes(ui);
    },

    onChange_info_loss: function(ui) {
        updateLossBoxes(ui);
    },

    onUpdate_thrItemSupplier: function(ui) {
        fillSupplier(ui.thrItemSupplier, ui, this);
        updateThrBoxes(ui);
    },

    onChange_thr_equi: function(ui) {
        updateThrBoxes(ui);
    },

    onChange_thrItemSupplier: function(ui) {
        checkTarget(ui.thrItemSupplier, ui.thr_items, this);
    },

    onChange_lossItemSupplier: function(ui) {
        checkTarget(ui.lossItemSupplier, ui.loss_items, this);
    },

    onChange_plot_items: function(ui) {
        updateFacet(ui);
        updateItemLabel(ui);
    },

    onUpdate_expItemSupplier: function(ui) {
        fillSupplier(ui.expItemSupplier, ui, this);
        updateExpBoxes(ui);
    },

    onChange_expItemSupplier: function(ui) {
        checkTarget(ui.expItemSupplier, ui.exp_items, this);
    },

    onChange_expected_item: function(ui) {
        updateExpBoxes(ui);
    },

    onChange_factor_scores: function(ui) {
        updatePersonFit(ui);
    },

    onChange_aberrant_flag: function(ui) {
        updatePersonFit(ui);
    },

    onChange_person_fit: function(ui) {
        updatePersonFit(ui);
    },

    onChange_pf_stat: function(ui) {
        updatePersonFit(ui);
    },

    onChange_flag_rule: function(ui) {
        updatePersonFit(ui);
    },

    onChange_guess_adv: function(ui) {
        updateGuessScores(ui);
    },

    onChange_guess_mode: function(ui) {
        updateGuessScores(ui);
    }
};

Object.assign(shared.hooks, { parsNcat, keyColumnNames, updateLatentLock });

module.exports = events;
