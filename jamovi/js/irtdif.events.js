const shared = require('./shared');
const { state, helpers, checkTarget, updateFacet, updateThrBoxes, updateLossBoxes, updateFitBoxes, updateExpBoxes, updatePersonFit, updateItemLabel, PARS_MAX_CAT, parsDichotomous, controlValue, isTicked, updateGuessScores, parsRequestCategories, parsApplyEnable, parsSyncRows, parsLargestCategories, keyEditable, keySyncRows, migrateAsymptotes, updateAltModels, updateVariants, updateThetaBoxes, updateEmpMethod, uniqueItems, updateDifBoxes, separateDifItems, keyRecount, keySetPerGroupEnable } = shared;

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
    fillSupplier(ui.difItemSupplier, ui, context);
    fillSupplier(ui.difPlotSupplier, ui, context);
    fillSupplier(ui.dtfItemSupplier, ui, context);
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
    const ncat = parseInt(ui.dif_ncat.value());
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
            if (detect) {
                const largest = parsLargestCategories(ui);
                if (largest !== null && largest !== parsNcat(ui)) {
                    ui.dif_ncat.setValue(String(largest));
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

const keyColumnNames = ['key', 'key2', 'key3', 'key4', 'key5', 'key6', 'key7', 'key8'];

const keyApplyEnable = function(ui) {
    const table = ui.key_table;
    if ( ! table || typeof table.applyToItems !== 'function')
        return;
    const on = keyEditable(ui);
    keyRecount(ui);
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
    keySetPerGroupEnable(ui, on);
};

const updateLatentLock = function(ui) {
    try {
        if (false)
            ui.latent_pars_fixed.setValue(true);
    }
    catch (e) {
    }
};

const keySetGroups = function(ui, labels) {
    state.keyLabels = labels;
    keyRecount(ui);
    keyApplyEnable(ui);
};

const groupSelectRows = function(ui) {
    const rows = controlValue(ui.group_select);
    return Array.isArray(rows) ? rows : [];
};

const groupSelectSync = function(ui, labels) {
    const many = labels.length > 2;
    try {
        if (ui.group_many && isTicked(ui.group_many) !== many)
            ui.group_many.setValue(many);
    }
    catch (e) {
    }
    const current = groupSelectRows(ui);
    const rows = many ? labels.map(label => {
        const old = current.find(row => row && row.level === label);
        return { level: label, include: old ? old.include !== false : true };
    }) : [];
    const same = rows.length === current.length && rows.every((row, i) => current[i] && current[i].level === row.level && (current[i].include !== false) === row.include);
    try {
        if ( ! same && ui.group_select && typeof ui.group_select.setValue === 'function')
            ui.group_select.setValue(rows);
    }
    catch (e) {
    }
    return rows;
};

const groupSelectedCount = function(rows, total) {
    return rows.length > 0 ? rows.filter(row => row && row.include !== false).length : total;
};

const updateGroupCount = function(ui, context) {
    try {
        let name = controlValue(ui.group);
        if (Array.isArray(name))
            name = name[0];
        const request = ++state.difGroupRequest;
        const set = function(two) {
            if (request !== state.difGroupRequest)
                return;
            if (ui.dif_two && isTicked(ui.dif_two) !== two)
                ui.dif_two.setValue(two);
            updateDifBoxes(ui);
        };
        if (typeof name !== 'string' || name === '' || context === null || context === undefined || typeof context.requestData !== 'function') {
            groupSelectSync(ui, []);
            set(true);
            keySetGroups(ui, []);
            return;
        }
        Promise.resolve(context.requestData('column', { columnName: name, properties: ['levels'] }))
            .then(data => {
                let count = 0;
                let labels = [];
                if (data && Array.isArray(data.levels)) {
                    const levels = data.levels.filter(level => !(level && (level.treatAsMissing || level.filtered)));
                    count = levels.length;
                    labels = levels.map(level => String(level && level.label !== undefined ? level.label : ''));
                }
                if (request !== state.difGroupRequest)
                    return;
                const rows = groupSelectSync(ui, labels);
                set(groupSelectedCount(rows, count) <= 2);
                keySetGroups(ui, labels);
            })
            .catch(() => { groupSelectSync(ui, []); set(true); keySetGroups(ui, []); });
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

    onChange_dif_ncat: function(ui) {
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
        updateDifBoxes(ui);
        updateGroupCount(ui, this);
    },

    onChange_key_per_group: function(ui) {
        keyApplyEnable(ui);
    },

    onChange_group: function(ui) {
        updateGroupCount(ui, this);
    },

    onChange_group_select: function(ui) {
        const rows = groupSelectRows(ui);
        if (rows.length === 0)
            return;
        const two = groupSelectedCount(rows, rows.length) <= 2;
        try {
            if (ui.dif_two && isTicked(ui.dif_two) !== two)
                ui.dif_two.setValue(two);
        }
        catch (e) {
        }
        updateDifBoxes(ui);
    },

    onUpdate_difItemSupplier: function(ui) {
        fillSupplier(ui.difItemSupplier, ui, this);
    },

    onChange_difItemSupplier: function(ui) {
        checkTarget(ui.difItemSupplier, ui.dif_anchors, this);
        checkTarget(ui.difItemSupplier, ui.dif_items, this);
    },

    onChange_dif_anchors: function(ui) {
        uniqueItems(ui.dif_anchors);
        separateDifItems(ui, ui.dif_anchors, ui.dif_items);
    },

    onChange_dif_items: function(ui) {
        uniqueItems(ui.dif_items);
        separateDifItems(ui, ui.dif_items, ui.dif_anchors);
    },

    onChange_dif_seq: function(ui) {
        separateDifItems(ui, ui.dif_anchors, ui.dif_items);
    },

    onUpdate_difPlotSupplier: function(ui) {
        fillSupplier(ui.difPlotSupplier, ui, this);
        updateDifBoxes(ui);
    },

    onChange_difPlotSupplier: function(ui) {
        checkTarget(ui.difPlotSupplier, ui.dif_plot_items, this);
    },

    onChange_dif_plot_items: function(ui) {
        uniqueItems(ui.dif_plot_items);
    },

    onChange_dif_plot: function(ui) {
        updateDifBoxes(ui);
    },

    onUpdate_dtfItemSupplier: function(ui) {
        fillSupplier(ui.dtfItemSupplier, ui, this);
        updateDifBoxes(ui);
    },

    onChange_dtfItemSupplier: function(ui) {
        checkTarget(ui.dtfItemSupplier, ui.dtf_anchors, this);
    },

    onChange_dtf_anchors: function(ui) {
        uniqueItems(ui.dtf_anchors);
    },

    onRemoteDataChanged: function(ui, data) {
        if (data && data.dataType !== undefined && data.dataType !== 'columns')
            return;
        parsUpdate(ui, this, true);
        updateGroupCount(ui, this);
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
