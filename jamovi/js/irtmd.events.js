const shared = require('./shared');
const { state, helpers, checkTarget, updateFacet, updateThrBoxes, updateLossBoxes, updateFitBoxes, updateExpBoxes, updatePersonFit, updateItemLabel, PARS_MAX_CAT, parsDichotomous, parsPolytomous, controlValue, isTicked, updateGuessScores, parsTableModel, parsRows, parsRequestCategories, parsApplyEnable, parsSyncRows, parsLargestCategories, keyEditable, keySyncRows, migrateAsymptotes, updateAltModels, variantActive, latentForced, updateVariants, updateThetaBoxes, updateEmpMethod } = shared;

const fillSupplier = function(supplier, ui, context) {
    if ( ! supplier)
        return;
    const h = helpers(context);
    let values = ui.items.value() || [];
    try {
        if (ui.approach_confirmatory && controlValue(ui.approach_confirmatory) === true) {
            values = [];
            for (const dim of mdDims(ui)) {
                for (const name of (Array.isArray(dim.vars) ? dim.vars : []))
                    if (values.indexOf(name) === -1)
                        values.push(name);
            }
        }
    }
    catch (e) {
    }
    supplier.setValue(h.valuesToItems(values, FormatDef.variable));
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

const MD_DIMS = 10;

const mdConfirmatory = function(ui) {
    return controlValue(ui.approach_confirmatory) === true;
};

const mdDims = function(ui) {
    const value = ui.dims ? controlValue(ui.dims) : null;
    return Array.isArray(value) ? value.filter(dim => dim && typeof dim === 'object') : [];
};

const mdActive = function(ui) {
    const out = [];
    mdDims(ui).forEach(function(dim, i) {
        if (Array.isArray(dim.vars) && dim.vars.length > 0)
            out.push(i + 1);
    });
    return out;
};

const mdName = function(ui, k) {
    const dim = mdDims(ui)[k - 1];
    const value = dim ? dim.label : undefined;
    return (typeof value === 'string' && value.trim() !== '') ? value.trim() : 'Dimension ' + k;
};

const mdLabelDims = function(ui) {
    if ( ! ui.dims || typeof ui.dims.applyToItems !== 'function')
        return;
    ui.dims.applyToItems(0, function(item, index) {
        const box = item.controls[0];
        const value = box.value();
        if ( ! value || value.trim() === '')
            box.setValue('Dimension ' + (index + 1));
    });
};

const mdNames = function(ui) {
    if (mdConfirmatory(ui))
        return mdActive(ui).map(k => mdName(ui, k));
    const n = parseInt(controlValue(ui.ndim));
    const out = [];
    for (let k = 1; k <= (isNaN(n) ? 0 : Math.min(n, MD_DIMS)); k++)
        out.push('Dimension ' + k);
    return out;
};

const mdSyncCorTable = function(ui, name) {
    const table = ui[name];
    if ( ! table || typeof table.setValue !== 'function')
        return;
    let names = mdNames(ui);
    if (names.length < 2)
        names = mdConfirmatory(ui) ? [mdName(ui, 1), mdName(ui, 2)] : ['Dimension 1', 'Dimension 2'];
    const D = names.length;
    const current = parsRows(table);
    const byKey = {};
    for (const row of current)
        if (row && typeof row.key === 'string')
            byKey[row.key] = row.value;
    const rows = [];
    for (let i = 2; i <= D; i++) {
        for (let j = 1; j < i; j++) {
            const key = i + '_' + j;
            const old = byKey[key];
            rows.push({ key: key, pair: names[i - 1] + ' \u2013 ' + names[j - 1], value: typeof old === 'string' ? old : (name === 'cor_values' ? '0' : '') });
        }
    }
    const same = rows.length === current.length && rows.every((row, i) => current[i] && current[i].key === row.key && current[i].pair === row.pair && (current[i].value || '') === row.value);
    if ( ! same)
        table.setValue(rows);
};

const mdSyncCor = function(ui) {
    mdSyncCorTable(ui, 'cor_values');
    if (ui.cmp_cor_values)
        mdSyncCorTable(ui, 'cmp_cor_values');
};

const mdSyncSaves = function(ui) {
    try {
        const names = mdNames(ui);
        for (let k = 1; k <= MD_DIMS; k++) {
            const control = ui['save_dim' + k];
            if ( ! control || typeof control.setPropertyValue !== 'function')
                continue;
            const used = k <= names.length;
            try {
                control.setPropertyValue('label', used ? names[k - 1] : 'Dimension ' + k);
            }
            catch (e) {
            }
        }
    }
    catch (e) {
    }
};

const mdSyncCutoffs = function(ui, names) {
    const table = ui.bl_dims;
    if ( ! table || typeof table.setValue !== 'function')
        return;
    const current = parsRows(table);
    const rows = names.map((name, i) => ({ dim: name, use: !!(current[i] && current[i].use), cutoff: (current[i] && typeof current[i].cutoff === 'number') ? current[i].cutoff : 0 }));
    const same = rows.length === current.length && rows.every((row, i) => current[i] && current[i].dim === row.dim && !!current[i].use === row.use && current[i].cutoff === row.cutoff);
    if ( ! same)
        table.setValue(rows);
};

const mdSyncPlotDims = function(ui) {
    try {
        const names = mdNames(ui);
        const D = names.length;
        const set = function(name, value) { const c = ui[name]; if (c && controlValue(c) !== value) c.setValue(value); };
        set('md_more2', D > 2);
        set('md_dim23', D === 2 || D === 3);
        for (let k = 1; k <= MD_DIMS; k++)
            set('md_use' + k, k <= D);
        mdSyncCutoffs(ui, names);
        const table = ui.pd_dims;
        if ( ! table || typeof table.setValue !== 'function')
            return;
        const current = parsRows(table);
        const rows = names.map(function(name, i) {
            const old = current[i] || {};
            const role = (typeof old.role === 'string' && old.role !== '') ? old.role : (i < 2 ? 'axis' : 'fixed');
            const value = (typeof old.value === 'number') ? old.value : 0;
            return { dim: name, role: role, value: value };
        });
        const same = rows.length === current.length && rows.every((row, i) => current[i] && current[i].dim === row.dim && current[i].role === row.role && current[i].value === row.value);
        if ( ! same)
            table.setValue(rows);
    }
    catch (e) {
    }
};

const mdCell = function(value) {
    const text = String(value === undefined || value === null ? '' : value).trim().replace(',', '.');
    const number = text === '' ? NaN : Number(text);
    return isFinite(number) ? number : NaN;
};

const mdLower = function(ui, name, D) {
    const table = ui[name];
    const rows = table ? parsRows(table) : [];
    const byKey = {};
    for (const row of rows)
        if (row && typeof row.key === 'string')
            byKey[row.key] = row.value;
    const out = [];
    for (let i = 1; i < D; i++)
        for (let j = 1; j <= i; j++)
            out.push(mdCell(byKey[(i + 1) + '_' + j]));
    return out;
};

const mdCmpNested = function(ui) {
    if ( ! mdConfirmatory(ui) || ! ui.cmp_cor_values)
        return false;
    const D = mdNames(ui).length;
    if (D < 2)
        return false;
    const alt = mdLower(ui, 'cmp_cor_values', D);
    if ( ! alt.some(x => ! isNaN(x)))
        return false;
    const base = controlValue(ui.cor_mode_fixed) === true ? mdLower(ui, 'cor_values', D) : alt.map(() => NaN);
    const fixedBase = base.map(x => ! isNaN(x));
    const fixedAlt = alt.map(x => ! isNaN(x));
    const same = (x, y) => Math.abs(x - y) < 1e-12;
    const equal = fixedBase.every((f, i) => f === fixedAlt[i]) && base.every((x, i) => ! fixedBase[i] || same(x, alt[i]));
    if (equal)
        return false;
    const baseInAlt = fixedBase.every((f, i) => ! f || fixedAlt[i]) && base.every((x, i) => ! fixedBase[i] || same(x, alt[i]));
    const altInBase = fixedAlt.every((f, i) => ! f || fixedBase[i]) && alt.every((x, i) => ! fixedAlt[i] || same(x, base[i]));
    return baseInAlt || altInBase;
};

const mdCmpSync = function(ui) {
    try {
        const nested = mdCmpNested(ui);
        if (ui.cmp_nested && controlValue(ui.cmp_nested) !== nested)
            ui.cmp_nested.setValue(nested);
    }
    catch (e) {
    }
};

const mdSyncCenter = function(ui) {
    if ( ! ui.view_center || typeof ui.view_center.setPropertyValue !== 'function')
        return;
    const names = mdNames(ui);
    const options = [
        { name: 'none', title: 'None' },
        { name: 'dim1', title: names[0] || 'Dimension 1' },
        { name: 'dim2', title: names[1] || 'Dimension 2' }
    ];
    const current = ui.view_center.getPropertyValue('options') || [];
    const same = current.length === options.length && options.every((o, i) => current[i] && current[i].name === o.name && current[i].title === o.title);
    if ( ! same)
        ui.view_center.setPropertyValue('options', options);
};

const mdUpdate = function(ui) {
    mdSyncCenter(ui);
    mdSyncCor(ui);
    mdSyncSaves(ui);
    mdSyncPlotDims(ui);
    mdCmpSync(ui);
};

const events = {

    onEvent_dimsChanged: function(ui) {
        mdLabelDims(ui);
        fillSuppliers(ui, this);
        mdUpdate(ui);
    },

    onChange_dims: function(ui) {
        fillSuppliers(ui, this);
        mdSyncCor(ui);
        mdSyncSaves(ui); mdSyncPlotDims(ui);
        mdCmpSync(ui);
    },

    onChange_view_reset: function(ui) {
        if (controlValue(ui.view_reset) !== true)
            return;
        ui.view_az.setValue(-37.5);
        ui.view_el.setValue(30);
        ui.view_reset.setValue(false);
    },

    onChange_view_center: function(ui) {
        const value = controlValue(ui.view_center);
        if (value !== 'dim1' && value !== 'dim2')
            return;
        ui.view_az.setValue(value === 'dim1' ? 0 : 90);
        ui.view_el.setValue(0);
        ui.view_center.setValue('none');
    },

    onChange_cmp: function(ui) {
        mdCmpSync(ui);
    },

    onChange_approach: function(ui) {
        fillSuppliers(ui, this);
        mdSyncCor(ui);
        mdSyncSaves(ui); mdSyncPlotDims(ui);
        mdCmpSync(ui);
    },

    onChange_ndim: function(ui) {
        mdSyncCor(ui);
        mdSyncSaves(ui); mdSyncPlotDims(ui);
    },

    onChange_cor_mode: function(ui) {
        mdSyncCor(ui);
        mdCmpSync(ui);
    },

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
        mdUpdate(ui);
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
