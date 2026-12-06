const shared = require('./shared');
const { state, helpers, checkTarget, updateFacet, updateThrBoxes, updateLossBoxes, updateFitBoxes, updateExpBoxes, updatePersonFit, updateItemLabel, PARS_MAX_CAT, parsDichotomous, parsPolytomous, controlValue, isTicked, updateGuessScores, parsTableModel, parsItems, parsRequestCategories, parsApplyEnable, parsSyncRows, parsLargestCategories, keyEditable, keySyncRows, migrateAsymptotes, updateAltModels, variantActive, latentForced, updateVariants, updateThetaBoxes, updateEmpMethod, updateDifBoxes, keyRecount, keySetPerGroupEnable } = shared;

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
        if (sync !== false) {
            keySyncRows(ui);
            desSyncRows(ui);
        }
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
        if ( ! latentForced(ui) && variantActive(ui) !== 'hcm' && ! isTicked(ui.use_fixed) && isTicked(ui.latent_pars_free))
            ui.latent_pars_fixed.setValue(true);
    }
    catch (e) {
    }
};

const keySetGroups = function(ui, labels) {
    state.keyLabels = labels;
    keyRecount(ui);
    keyApplyEnable(ui);
    desSyncRows(ui);
    desSyncModel(ui);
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
                set(count <= 2);
                if (request === state.difGroupRequest)
                    keySetGroups(ui, labels);
            })
            .catch(() => { set(true); keySetGroups(ui, []); });
    }
    catch (e) {
    }
};

const DES_MAX = 8;

const desText = function(value) {
    return (typeof value === 'string') ? value : (typeof value === 'number' ? String(value) : '');
};

const DES_TYPES = ['nominal', 'ordinal', 'scale'];

const desVars = function(ui) {
    const value = ui.des_vars ? controlValue(ui.des_vars) : null;
    return Array.isArray(value) ? value.filter(v => v && typeof v === 'object') : [];
};

const desTypeOf = function(ui, k) {
    const v = desVars(ui)[k - 1];
    const value = v ? v.type : undefined;
    return (typeof value === 'string' && DES_TYPES.indexOf(value) !== -1) ? value : 'auto';
};

const desName = function(ui, k) {
    const v = desVars(ui)[k - 1];
    return (v && typeof v.name === 'string') ? v.name.trim() : '';
};

let desCtx = null;

let desKnown = null;

let desPrev = null;

const desPerGroup = function(ui) {
    return !! (ui.des_per_group && controlValue(ui.des_per_group) === true) && Array.isArray(state.keyLabels) && state.keyLabels.length >= 2;
};

const desShownVars = function(ui) {
    return desVars(ui).length;
};

const desSyncRows = function(ui) {
    const list = ui.des_vars;
    if ( ! list || typeof list.setValue !== 'function')
        return;
    const current = desVars(ui);
    const groups = desPerGroup(ui) ? state.keyLabels.slice(0, DES_MAX) : [''];
    const items = parsItems(ui);
    let changed = false;
    const next = current.map(function(v, index) {
        const old = Array.isArray(v.values) ? v.values.filter(row => row && typeof row === 'object') : [];
        const find = function(item, group) {
            return old.find(row => row.item === item && (row.group || '') === group) || old.find(row => row.item === item) || {};
        };
        const values = [];
        for (const item of items)
            for (const group of groups)
                values.push({ item: item, group: group, value: desText(find(item, group).value) });
        const same = values.length === old.length && values.every((row, i) => old[i].item === row.item && (old[i].group || '') === row.group && desText(old[i].value) === row.value);
        const name = (typeof v.name === 'string' && v.name.trim() !== '') ? v.name : 'Variable ' + (index + 1);
        const type = (typeof v.type === 'string' && v.type !== '') ? v.type : 'auto';
        if ( ! same || name !== v.name || type !== v.type)
            changed = true;
        return { name: name, type: type, values: values };
    });
    if (changed)
        list.setValue(next);
};

let desPersonKey = null;

const desPersonSupply = function(ui, variables) {
    const supplier = ui.desPersonSupplier;
    const h = desUtil();
    if ( ! supplier || ! h || typeof h.valuesToItems !== 'function')
        return;
    const group = desGroupName(ui);
    const names = group === '' ? [] : [group].concat(variables);
    const key = names.join('\u0001');
    if (desPersonKey === key)
        return;
    desPersonKey = key;
    supplier.setValue(h.valuesToItems(names, FormatDef.variable));
};

let desTypes = null;

const desTypeChanged = function(ui) {
    const vars = desVars(ui);
    const now = vars.map((v, i) => ({ name: desLabel(ui, i + 1), type: desTypeOf(ui, i + 1) }));
    const before = desTypes;
    desTypes = now;
    if (before === null)
        return;
    for (const v of now) {
        const was = before.find(b => b.name === v.name);
        if ((v.type === 'nominal' || v.type === 'ordinal') && ( ! was || was.type !== v.type))
            desDropSlope(ui, v.name);
    }
};

const desUtil = function() {
    return (typeof utils !== 'undefined') ? utils : desCtx;
};

const desLabel = function(ui, k) {
    return desName(ui, k) || ('Variable ' + k);
};

const desGroupName = function(ui) {
    let name = ui.group ? controlValue(ui.group) : undefined;
    if (Array.isArray(name))
        name = name[0];
    return (typeof name === 'string') ? name : '';
};

const desTermList = function(control) {
    const value = control ? controlValue(control) : null;
    if ( ! Array.isArray(value))
        return null;
    return value.map(t => Array.isArray(t) ? t.map(String) : [String(t)]);
};

const desSameTerms = function(a, b) {
    return a.length === b.length && a.every((t, i) => t.length === b[i].length && t.every((x, j) => x === b[i][j]));
};

const desTermKey = function(t) {
    return t.slice().sort().join('\u0001');
};

const desHasTerm = function(list, t) {
    const key = desTermKey(t);
    return list.some(u => desTermKey(u) === key);
};

const desSortTerms = function(list) {
    return list.map((t, i) => ({ t: t, i: i })).sort((x, y) => x.t.length - y.t.length || x.i - y.i).map(x => x.t);
};

const desDropSlope = function(ui, name) {
    const slopes = desTermList(ui.des_slopes);
    if ( ! slopes)
        return;
    const left = slopes.filter(t => t.indexOf(name) < 0);
    if (left.length !== slopes.length)
        ui.des_slopes.setValue(left);
};

const desSyncModel = function(ui) {
    try {
        const supplier = ui.desSupplier;
        const terms = ui.des_terms;
        const slopes = ui.des_slopes;
        const h = desUtil();
        if ( ! supplier || ! terms || ! slopes || ! h || typeof h.valuesToItems !== 'function')
            return;
        const group = desGroupName(ui);
        const nv = desShownVars(ui);
        const slots = [];
        for (let k = 1; k <= nv; k++)
            slots.push(desLabel(ui, k));
        const names = [];
        for (const name of slots) {
            if (name !== '' && names.indexOf(name) < 0)
                names.push(name);
        }
        const map = Object.create(null);
        const added = [];
        const known = desKnown;
        desKnown = { group: group, slots: slots };
        if (known && known.slots.length === slots.length) {
            for (let i = 0; i < slots.length; i++) {
                const was = known.slots[i];
                const now = slots[i];
                if (was === now)
                    continue;
                if (was !== '')
                    map[was] = now !== '' ? now : null;
                else if (now !== '')
                    added.push(now);
            }
        }
        else if (known) {
            for (const was of known.slots)
                if (was !== '' && slots.indexOf(was) < 0)
                    map[was] = null;
            for (const now of slots)
                if (now !== '' && known.slots.indexOf(now) < 0)
                    added.push(now);
        }
        const remap = function(list) {
            const out = [];
            const seen = Object.create(null);
            for (const t of list) {
                const u = [];
                let gone = false;
                for (const x of t) {
                    const y = (x in map) ? map[x] : x;
                    if (y === null) {
                        gone = true;
                        break;
                    }
                    if (u.indexOf(y) < 0)
                        u.push(y);
                }
                const key = desTermKey(u);
                if (gone || u.length === 0 || seen[key])
                    continue;
                seen[key] = true;
                out.push(u);
            }
            return out;
        };
        const current = desTermList(terms);
        const slopesNow = desTermList(slopes);
        for (const key of Object.keys(map))
            desRenames[key] = map[key];
        const changed = Object.keys(map).length > 0 || added.length > 0;
        let fixed = current === null ? [] : remap(current);
        if ( ! changed && current !== null && desPrev !== null) {
            const gone = desPrev.filter(t => ! desHasTerm(current, t));
            if (gone.length)
                fixed = fixed.filter(t => ! gone.some(r => r.every(x => t.indexOf(x) >= 0)));
        }
        fixed = fixed.filter(t => t.every(x => names.indexOf(x) >= 0));
        fixed = desSortTerms(fixed);
        const variables = slots.filter(name => name !== '');
        let random = slopesNow === null ? [] : remap(slopesNow);
        if (known)
            random = random.filter(t => t.length === 1 && variables.indexOf(t[0]) >= 0);
        desPrev = fixed;
        const key = names.join('\u0001');
        const items = supplier.value();
        if (desSupplierKey !== key || ! Array.isArray(items) || items.length !== names.length) {
            desSupplierKey = key;
            supplier.setValue(h.valuesToItems(names, FormatDef.variable));
        }
        if (current === null || ! desSameTerms(fixed, current))
            terms.setValue(fixed);
        if (slopesNow === null || ! desSameTerms(random, slopesNow))
            slopes.setValue(random);
        desSyncPerson(ui, map);
        desSetFlags(ui);
    }
    catch (e) {
    }
};

let desSupplierKey = null;

let desRenames = Object.create(null);

const desSetFlags = function(ui) {
    try {
        const set = function(name, value) {
            const control = ui[name];
            if (control && controlValue(control) !== value)
                control.setValue(value);
        };
        const count = function(name) {
            const list = desTermList(ui[name]);
            return list === null ? 0 : list.length;
        };
        const rint = ui.des_rint && controlValue(ui.des_rint) === true;
        set('des_grouped', desGroupName(ui) !== '');
        set('des_mixed', !! (rint || count('des_slopes') > 0 || count('des_prand') > 0));
    }
    catch (e) {
    }
};

let desPKnown = null;

let desPPrev = null;

const desSyncPerson = function(ui, map) {
    try {
        const fixed = ui.des_pterms;
        const random = ui.des_prand;
        if ( ! fixed || ! random)
            return;
        const group = desGroupName(ui);
        const known = desPKnown;
        desPKnown = group;
        const nv = desShownVars(ui);
        const variables = [];
        for (let k = 1; k <= nv; k++) {
            const name = desLabel(ui, k);
            if (name !== '' && name !== group && variables.indexOf(name) < 0)
                variables.push(name);
        }
        const renamed = known !== null && known !== group;
        const renames = Object.assign(Object.create(null), desRenames, map || {});
        desRenames = Object.create(null);
        const settle = function(control) {
            const list = desTermList(control);
            if (list === null)
                return null;
            if (group === '')
                return [];
            const out = [];
            const seen = Object.create(null);
            for (const t of list) {
                const u = [];
                let gone = false;
                for (const x of t) {
                    let y = x;
                    if (renamed && x === known)
                        y = group;
                    else if (x in renames)
                        y = renames[x];
                    if (y === null) {
                        gone = true;
                        break;
                    }
                    if (u.indexOf(y) < 0)
                        u.push(y);
                }
                const key = desTermKey(u);
                if (gone || u.indexOf(group) < 0 || ! u.every(x => x === group || variables.indexOf(x) >= 0) || seen[key])
                    continue;
                seen[key] = true;
                out.push(u);
            }
            return out;
        };
        const fixedNow = desTermList(fixed);
        const randomNow = desTermList(random);
        let fixedNew = settle(fixed);
        let randomNew = settle(random);
        if (fixedNew !== null && fixedNow !== null && desPPrev !== null && ! renamed && Object.keys(renames).length === 0) {
            const gone = desPPrev.filter(t => ! desHasTerm(fixedNow, t));
            if (gone.length)
                fixedNew = fixedNew.filter(t => ! gone.some(r => r.every(x => t.indexOf(x) >= 0)));
        }
        if (fixedNew !== null)
            fixedNew = desSortTerms(fixedNew);
        if (randomNew !== null)
            randomNew = randomNew.filter(t => t.length === 1).slice(0, 1);
        desPPrev = fixedNew;
        if (fixedNow === null || (fixedNew !== null && ! desSameTerms(fixedNew, fixedNow)))
            fixed.setValue(fixedNew === null ? [] : fixedNew);
        if (randomNow === null || (randomNew !== null && ! desSameTerms(randomNew, randomNow)))
            random.setValue(randomNew === null ? [] : randomNew);
        desSetFlags(ui);
        desPersonSupply(ui, variables);
    }
    catch (e) {
    }
};

const events = {

    onUpdate_desSupplier: function(ui) {
        desCtx = this;
        desSyncModel(ui);
    },

    onChange_des_terms: function(ui) {
        desCtx = this;
        desSyncModel(ui);
    },

    onChange_des_slopes: function(ui) {
        desCtx = this;
        desSyncModel(ui);
    },

    onChange_des_pterms: function(ui) {
        desCtx = this;
        desSyncPerson(ui);
    },

    onChange_des_prand: function(ui) {
        desCtx = this;
        desSyncPerson(ui);
    },

    onChange_des_per_group: function(ui) {
        desCtx = this;
        desSyncRows(ui);
    },

    onUpdate_desPersonSupplier: function(ui) {
        desCtx = this;
        desPersonKey = null;
        desSyncPerson(ui);
    },

    onChange_des_vars: function(ui) {
        desCtx = this;
        desSyncRows(ui);
        desTypeChanged(ui);
        desSyncModel(ui);
    },

    onEvent_desVarsChanged: function(ui) {
        desCtx = this;
        desSyncRows(ui);
        desSyncModel(ui);
    },

    onChange_des_rint: function(ui) {
        desCtx = this;
        desSetFlags(ui);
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
        try { migrateAsymptotes(ui); } catch (e) { }
        try { updateVariants(ui); } catch (e) { }
        try { updateAltModels(ui); } catch (e) { }
        try { updateThetaBoxes(ui); } catch (e) { }
        try { parsUpdate(ui, this, false, false); } catch (e) { }
        try { updatePersonFit(ui); } catch (e) { }
        try { updateGuessScores(ui); } catch (e) { }
        try { updateFitBoxes(ui); } catch (e) { }
        try { updateEmpMethod(ui); } catch (e) { }
        try { updateGroupCount(ui, this); } catch (e) { }
    },

    onChange_key_per_group: function(ui) {
        try { keyApplyEnable(ui); } catch (e) { }
    },

    onChange_group: function(ui) {
        try { updateGroupCount(ui, this); } catch (e) { }
    },

    onRemoteDataChanged: function(ui, data) {
        if (data && data.dataType !== undefined && data.dataType !== 'columns')
            return;
        try { parsUpdate(ui, this, true); } catch (e) { }
        try { updateGroupCount(ui, this); } catch (e) { }
    },

    onUpdate_fitItemSupplier: function(ui) {
        try { fillSupplier(ui.fitItemSupplier, ui, this); } catch (e) { }
        try { updateFitBoxes(ui); } catch (e) { }
    },

    onChange_fitItemSupplier: function(ui) {
        try { checkTarget(ui.fitItemSupplier, ui.fit_items, this); } catch (e) { }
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
