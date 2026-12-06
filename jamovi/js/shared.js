const hooks = {};

const state = {};

const helpers = function(context) {
    return (typeof utils !== 'undefined') ? utils : context;
};

const checkTarget = function(supplier, target, context) {
    const h = helpers(context);
    const valid = h.itemsToValues(supplier.value());
    h.checkValue(target, true, valid, FormatDef.variable);
};

const updateFacet = function(ui) {
    const chosen = ui.plot_items.value();
    const enable = Array.isArray(chosen) && chosen.length > 1;
    const box = ui.facet_items;
    if (typeof box.setEnabled === 'function')
        box.setEnabled(enable);
    else
        box.setPropertyValue('enable', enable);
    const cats = ui.facet_cats;
    if (cats) {
        let poly = false;
        try {
            const type = ui.itemtype.value();
            poly = ['graded', 'gpcmIRT', 'nominal', 'ggum', 'ghcm', 'ULL'].indexOf(type) >= 0 ||
                   (isTicked(ui.use_nested) && ['2PL', '3PL', '4PL'].indexOf(type) >= 0);
        }
        catch (e) {
        }
        const on = poly;
        if (typeof cats.setEnabled === 'function')
            cats.setEnabled(on);
        else
            cats.setPropertyValue('enable', on);
    }
};

const switchBoxes = function(holder, target, enable) {
    for (const control of [holder, target]) {
        try {
            if (control && typeof control.setPropertyValue === 'function')
                control.setPropertyValue('enable', enable);
        }
        catch (e) {
        }
    }
};

const updateThrBoxes = function(ui) {
    try {
        if (ui.thrItemSupplier)
            switchBoxes(ui.thrItemSupplier, ui.thr_items, ui.thr_equi.value() === true && ui.thr_equi.getPropertyValue('enable') !== false);
    }
    catch (e) {
    }
};

const updateLossBoxes = function(ui) {
    try {
        switchBoxes(ui.lossItemSupplier, ui.loss_items, ui.info_loss.value() === true);
    }
    catch (e) {
    }
};

const updateFitBoxes = function(ui) {
    try {
        switchBoxes(ui.fitItemSupplier, ui.fit_items, !calibratedOn(ui));
    }
    catch (e) {
    }
};

const isSaving = function(control) {
    try {
        const value = control.value();
        return value !== null && typeof value === 'object' ? value.value === true : value === true;
    }
    catch (e) {
        return false;
    }
};

const updateExpBoxes = function(ui) {
    switchBoxes(ui.expItemSupplier, ui.exp_items, isSaving(ui.expected_item));
};

const PF_STATS = ['lz', 'lzstar', 'G', 'Gnormed', 'NCI', 'Csato', 'Cstar', 'U3', 'ZU3'];

const PF_POLYTOMOUS_STATS = ['lz', 'G', 'Gnormed', 'U3'];

const PF_CALIBRATED_STATS = ['lz', 'lzstar'];

const PF_CALIBRATED_POLYTOMOUS_STATS = ['lz'];

const calibratedOn = function(ui) {
    try {
        return isTicked(ui.use_fixed) && isTicked(ui.fixed_mode_calibrated);
    }
    catch (e) {
        return false;
    }
};

const pfAvailable = function(ui) {
    try {
        const model = parsModel(ui);
        if (keyNestedOn(ui) || variantActive(ui) !== null)
            return [];
        if (model === 'Rasch' || model === '2PL' || model === '3PL')
            return (calibratedOn(ui) ? PF_CALIBRATED_STATS : PF_STATS).slice();
        if (model === 'graded' || model === 'gpcmIRT')
            return (calibratedOn(ui) ? PF_CALIBRATED_POLYTOMOUS_STATS : PF_POLYTOMOUS_STATS).slice();
    }
    catch (e) {
    }
    return [];
};

const setControlEnabled = function(control, enable) {
    try {
        if (!control)
            return;
        if (typeof control.setEnabled === 'function')
            control.setEnabled(enable);
        else
            control.setPropertyValue('enable', enable);
    }
    catch (e) {
    }
};

const pfFullOptions = {};

const pfFilterOptions = function(control, key, available) {
    if ( ! control || typeof control.getPropertyValue !== 'function')
        return;
    try {
        if ( ! pfFullOptions[key]) {
            const all = control.getPropertyValue('options');
            if ( ! Array.isArray(all) || all.length === 0)
                return;
            pfFullOptions[key] = all.map(o => (typeof o === 'string') ? { name: o, title: o } : o);
        }
        const current = controlValue(control);
        const options = pfFullOptions[key].filter(o => o.name === 'none' || available.indexOf(o.name) !== -1 || o.name === current);
        const shown = control.getPropertyValue('options') || [];
        const same = shown.length === options.length && options.every((o, i) => shown[i] && shown[i].name === o.name);
        if ( ! same)
            control.setPropertyValue('options', options);
    }
    catch (e) {
    }
};

const updatePersonFit = function(ui) {
    try {
        const available = pfAvailable(ui);
        pfFilterOptions(ui.pf_stat, 'pf_stat', available);
        pfFilterOptions(ui.flag_stat, 'flag_stat', available);
        const flag = isSaving(ui.aberrant_flag);
        setControlEnabled(ui.pf_stat, available.length > 0);
        setControlEnabled(ui.flag_stat, flag && available.length > 0);

        const chosen = available.length > 0 && ui.pf_stat && ui.pf_stat.value() !== 'none';
        setControlEnabled(ui.person_fit, chosen);
        setControlEnabled(ui.pf_plot, chosen);

        setControlEnabled(ui.save_fscores_method, isSaving(ui.factor_scores));

        const flagEnable = flag && available.length > 0;
        const rule = ui.flag_rule_user && isTicked(ui.flag_rule_user) ? 'user' : 'bootstrap';
        setControlEnabled(ui.flag_rule_bootstrap, flagEnable);
        setControlEnabled(ui.flag_rule_user, flagEnable);
        setControlEnabled(ui.flag_level, flagEnable && rule === 'bootstrap');
        setControlEnabled(ui.flag_user, flagEnable && rule === 'user');
    }
    catch (e) {
    }
};

const updateItemLabel = function(ui) {
    try {
        const control = ui.item_label;
        if ( ! control)
            return;
        const items = ui.plot_items ? ui.plot_items.value() : null;
        const several = Array.isArray(items) && items.length > 1;
        if (several && controlValue(control) !== true)
            control.setValue(true);
        setControlEnabled(control, ! several);
    }
    catch (e) {
    }
};

const PARS_MAX_CAT = 10;

const parsDichotomous = {
    'Rasch': ['b'],
    '2PL': ['a', 'b'],
    '3PL': ['a', 'b', 'c'],
    '3PLu': ['a', 'b', 'd'],
    '4PL': ['a', 'b', 'c', 'd'],
    '5PL': ['a', 'b', 'c', 'd', 'e'],
    'ideal': ['alpha', 'd']
};

const parsPolytomous = ['graded', 'gpcmIRT', 'nominal', 'ggum', 'ghcm', 'ULL',
                        'graded_si', 'gpcmIRT_si', 'nominal_si'];

const PARS_SI_MODELS = ['Rasch', '2PL', '3PL', '3PLu', '4PL', '5PL', 'graded', 'gpcmIRT', 'nominal'];

const controlValue = function(control) {
    try {
        return control.value();
    }
    catch (e) {
        return undefined;
    }
};

const isTicked = function(control) {
    return controlValue(control) === true;
};

const updateGuessScores = function(ui) {
    return;
    try {
        const control = ui.guess_scores;
        if (!control)
            return;
        const want = isTicked(ui.guess_adv) && isTicked(ui.guess_mode_save);
        const value = control.value();
        const have = value !== null && typeof value === 'object' ? value.value === true : value === true;
        if (have !== want)
            control.setValue({ value: want, vars: value !== null && typeof value === 'object' && Array.isArray(value.vars) ? value.vars : [] });
    }
    catch (e) {
    }
};

const parsModel = function(ui) {
    const type = ui.itemtype.value();
    if (type === '3PL' && isTicked(ui.asymptote_upper))
        return '3PLu';
    return type;
};

const parsTableModel = function(ui) {
    const model = parsModel(ui);
    if (isTicked(ui.parameterization_slopeint) && PARS_SI_MODELS.indexOf(model) !== -1)
        return model + '_si';
    return model;
};

const parsKeys = function(model, ncat) {
    if (parsDichotomous[model] !== undefined)
        return parsDichotomous[model];
    const keys = [];
    if (model === 'graded_si' || model === 'gpcmIRT_si') {
        keys.push('a');
        for (let k = 1; k < ncat; k++)
            keys.push('d' + k);
    }
    else if (model === 'nominal_si') {
        keys.push('a');
        for (let k = 1; k <= ncat - 2; k++)
            keys.push('ak' + k);
        for (let k = 1; k < ncat; k++)
            keys.push('d' + k);
    }
    else if (model === 'graded' || model === 'gpcmIRT' || model === 'ULL') {
        keys.push('a');
        for (let k = 1; k < ncat; k++)
            keys.push('b' + k);
    }
    else if (model === 'nominal') {
        for (let k = 1; k <= ncat; k++)
            keys.push('a' + k);
        for (let k = 1; k <= ncat; k++)
            keys.push('c' + k);
    }
    else if (model === 'ggum') {
        keys.push('alpha', 'delta');
        for (let k = 1; k < ncat; k++)
            keys.push('t' + k);
    }
    else if (model === 'ghcm') {
        keys.push('a', 'b');
        for (let k = 1; k < ncat; k++)
            keys.push('rho' + k);
    }
    return keys;
};

const parsNeeds = function(model, key) {
    const match = /^([a-z]+)([0-9]+)$/.exec(key);
    if (match === null || parsDichotomous[model] !== undefined)
        return 0;
    const index = parseInt(match[2]);
    if (model === 'nominal')
        return index;
    return index + 1;
};

const parsTableName = function(model, ncat) {
    if (parsDichotomous[model] !== undefined)
        return 'pars_' + model;
    return 'pars_' + model + '_' + ncat;
};

const parsModelTables = function(model) {
    if (parsDichotomous[model] !== undefined)
        return ['pars_' + model];
    const names = [];
    for (let k = 2; k <= PARS_MAX_CAT; k++)
        names.push('pars_' + model + '_' + k);
    return names;
};

const parsItems = function(ui) {
    const items = ui.items.value();
    return Array.isArray(items) ? items.filter(item => typeof item === 'string') : [];
};

const parsRows = function(control) {
    try {
        const value = control.value();
        return Array.isArray(value) ? value : [];
    }
    catch (e) {
        return [];
    }
};

const parsCategories = { };

const parsRequestCategories = function(ui, context) {
    const items = parsItems(ui);
    if (context === null || context === undefined || typeof context.requestData !== 'function')
        return Promise.resolve(null);
    const requests = items.map(item => {
        return Promise.resolve(context.requestData('column', { columnName: item, properties: ['levels'] }))
            .then(data => {
                let ncat = null;
                if (data && data.columnFound !== false && Array.isArray(data.levels) && data.levels.length > 0) {
                    ncat = data.levels.filter(level => ! (level && (level.treatAsMissing || level.filtered))).length;
                    if (ncat === 0)
                        ncat = null;
                }
                parsCategories[item] = ncat;
                return ncat;
            })
            .catch(() => {
                parsCategories[item] = null;
                return null;
            });
    });
    return Promise.all(requests);
};

const parsApplyEnable = function(ui) {
    let enable = false;
    try {
        enable = ui.use_fixed.value() === true;
    }
    catch (e) {
    }
    const model = parsTableModel(ui);
    for (const name of parsModelTables(model)) {
        const table = ui[name];
        if ( ! table || typeof table.applyToItems !== 'function')
            continue;
        const ncat = parsDichotomous[model] !== undefined ? 2 : parseInt(name.substring(name.lastIndexOf('_') + 1));
        const keys = parsKeys(model, ncat);
        const rows = parsRows(table);
        try {
            table.applyToItems(0, (item, index, column) => {
                if ( ! item || typeof item.setPropertyValue !== 'function' || column === undefined || column < 1)
                    return;
                const key = keys[column - 1];
                const row = rows[index];
                let on = enable;
                if (on && row && key !== undefined) {
                    const have = parsCategories[row.item];
                    if (typeof have === 'number' && parsNeeds(model, key) > have)
                        on = false;
                }
                try {
                    item.setPropertyValue('enable', on);
                }
                catch (e) {
                }
            });
        }
        catch (e) {
        }
    }
};

const parsSyncRows = function(ui) {
    const model = parsTableModel(ui);
    if (parsDichotomous[model] === undefined && parsPolytomous.indexOf(model) === -1)
        return;
    const ncat = hooks.parsNcat(ui);
    const name = parsTableName(model, ncat);
    const table = ui[name];
    if ( ! table)
        return;
    const keys = parsKeys(model, ncat);
    const current = parsRows(table);
    const others = parsModelTables(model).filter(other => other !== name && ui[other]);
    const otherRows = others.map(other => parsRows(ui[other]));

    const find = function(rows, item) {
        for (const row of rows) {
            if (row && row.item === item)
                return row;
        }
        return null;
    };

    const rows = parsItems(ui).map(item => {
        let source = find(current, item);
        if (source === null) {
            for (const list of otherRows) {
                source = find(list, item);
                if (source !== null)
                    break;
            }
        }
        const row = { item: item };
        for (const key of keys) {
            const value = source ? source[key] : undefined;
            row[key] = (typeof value === 'string') ? value : (typeof value === 'number' ? String(value) : '');
        }
        return row;
    });

    const same = rows.length === current.length && rows.every((row, i) => {
        const old = current[i];
        return old && old.item === row.item && keys.every(key => old[key] === row[key]);
    });
    if ( ! same)
        table.setValue(rows);

    others.forEach((other, i) => {
        if (otherRows[i].length > 0)
            ui[other].setValue([]);
    });
};

const parsLargestCategories = function(ui) {
    let largest = null;
    for (const item of parsItems(ui)) {
        const ncat = parsCategories[item];
        if (typeof ncat === 'number' && (largest === null || ncat > largest))
            largest = ncat;
    }
    if (largest === null)
        return null;
    return Math.min(Math.max(largest, 2), PARS_MAX_CAT);
};

state.parsRequestCount = 0;

state.parsLastUi = null;

const keyModels = ['2PL', '3PL', '4PL'];

state.keyShown = 1;

state.keyHeadings = [];

const keyNestedOn = function(ui) {
    try {
        return isTicked(ui.use_nested) && keyModels.indexOf(ui.itemtype.value()) !== -1;
    }
    catch (e) {
        return false;
    }
};

const nnNested = ['2PLNRM', '3PLNRM', '4PLNRM', '3PLuNRM'];

const nnNestedOn = function(ui) {
    try {
        return nnNested.indexOf(ui.nn_itemtype.value()) !== -1;
    }
    catch (e) {
        return false;
    }
};

const keyDichotomous = ['Rasch', '2PL', '3PL', '4PL', '5PL', 'ideal'];

const keyScoringOn = function(ui) {
    try {
        return keyDichotomous.indexOf(ui.itemtype.value()) !== -1;
    }
    catch (e) {
        return false;
    }
};

const keyEditable = function(ui) {
    return keyNestedOn(ui) || nnNestedOn(ui) || keyScoringOn(ui);
};

const keySyncRows = function(ui) {
    const table = ui.key_table;
    if ( ! table || typeof table.setValue !== 'function')
        return;
    const current = parsRows(table);
    const rows = parsItems(ui).map(item => {
        const result = { item: item };
        for (const name of hooks.keyColumnNames)
            result[name] = '';
        for (const row of current) {
            if (row && row.item === item) {
                for (const name of hooks.keyColumnNames)
                    result[name] = (typeof row[name] === 'string') ? row[name] : (typeof row[name] === 'number' ? String(row[name]) : '');
                break;
            }
        }
        return result;
    });
    const same = rows.length === current.length && rows.every((row, i) => {
        const old = current[i];
        return old && old.item === row.item && hooks.keyColumnNames.every(name => old[name] === row[name]);
    });
    if ( ! same)
        table.setValue(rows);
};

const migrateAsymptotes = function(ui) {
    try {
        for (const [model, asymptote] of [[ui.altitemtype, ui.altasymptote], [ui.nn_itemtype, ui.nn_asymptote]]) {
            if (model && asymptote && controlValue(model) === '3PL' && controlValue(asymptote) === 'upper') {
                model.setValue('3PLu');
                asymptote.setValue('lower');
            }
        }
    }
    catch (e) {
    }
};

const altRank = { Rasch: 1, '2PL': 2, '3PL': 3, '4PL': 4, '5PL': 5 };

const altTitles = {
    none: 'None',
    Rasch: '1-Parameter Logistic Model',
    '2PL': '2-Parameter Logistic Model',
    '3PL': '3-Parameter Logistic Model',
    '4PL': '4-Parameter Logistic Model',
    '3PLu': '3-Parameter Logistic Model (Upper Asymptote)',
    grsm: 'Modified Graded Response Model',
    rsm: 'Rating Scale Model',
    pcm: 'Partial Credit Model',
    gum: 'Graded Unfolding Model',
    hcm: 'Hyperbolic Cosine Model'
};

const altChoices = [['Rasch', 1], ['2PL', 2], ['3PL', 3], ['4PL', 4], ['3PLu', 3]];

const altVersions = {
    graded: ['grsm'],
    gpcmIRT: ['rsm', 'pcm'],
    ggum: ['gum'],
    ghcm: ['hcm'],
    pcm: ['rsm']
};

const altAllowed = function(ui) {
    const model = controlValue(ui.itemtype);
    const allowed = ['none'];
    const variant = variantActive(ui);
    const rank = altRank[model];
    if (rank !== undefined) {
        for (const [name, level] of altChoices) {
            if (level < rank)
                allowed.push(name);
        }
        return allowed;
    }
    const current = (variant !== null) ? variant : model;
    const largest = parsLargestCategories(ui);
    for (const name of (altVersions[current] || [])) {
        if (name === 'pcm' && largest !== null && largest < 3)
            continue;
        allowed.push(name);
    }
    return allowed;
};

const updateAltModels = function(ui) {
    try {
        const control = ui.altitemtype;
        if ( ! control || typeof control.setPropertyValue !== 'function')
            return;
        const allowed = altAllowed(ui);
        const value = controlValue(control);
        const keep = (allowed.indexOf(value) !== -1) ? value : 'none';
        const select = control.input || (control.$input && control.$input[0]);
        if (typeof control.updateOptionsList === 'function') {
            const shown = (control.getPropertyValue('options') || []).map(option => (typeof option === 'string') ? option : option.name);
            if (shown.length !== allowed.length || shown.some((name, i) => name !== allowed[i]))
                control.setPropertyValue('options', allowed.map(name => ({ name: name, title: altTitles[name] })));
        }
        else if (select && select.options) {
            const names = (control.getPropertyValue('options') || []).map(option => (typeof option === 'string') ? option : option.name);
            Array.prototype.slice.call(select.options).forEach((element, i) => {
                const hide = names[i] !== undefined && allowed.indexOf(names[i]) === -1;
                element.hidden = hide;
                element.disabled = hide;
            });
        }
        if (controlValue(control) !== keep)
            control.setValue(keep);
    }
    catch (e) {
    }
};

const VARIANTS = [
    { box: 'restrict_grsm', name: 'grsm', model: 'graded' },
    { box: 'restrict_rsm', name: 'rsm', model: 'gpcmIRT' },
    { box: 'restrict_pcm', name: 'pcm', model: 'gpcmIRT', polytomous: true },
    { box: 'restrict_gum', name: 'gum', model: 'ggum' },
    { box: 'restrict_hcm', name: 'hcm', model: 'ghcm' }
];

const variantActive = function(ui) {
    try {
        const model = controlValue(ui.itemtype);
        for (const variant of VARIANTS) {
            if (variant.model === model && isTicked(ui[variant.box]))
                return variant.name;
        }
    }
    catch (e) {
    }
    return null;
};

const latentForced = function(ui) {
    try {
        if (isTicked(ui.use_theta))
            return false;
        const variant = variantActive(ui);
        return controlValue(ui.itemtype) === 'Rasch' ||
            variant === 'rsm' || variant === 'pcm' || variant === 'gum';
    }
    catch (e) {
        return false;
    }
};

const updateVariants = function(ui) {
    try {
        const model = controlValue(ui.itemtype);
        const largest = parsLargestCategories(ui);
        for (const variant of VARIANTS) {
            const control = ui[variant.box];
            if ( ! control)
                continue;
            let enable = (model === variant.model);
            if (enable && variant.polytomous && largest !== null && largest < 3)
                enable = false;
            setControlEnabled(control, enable);
            if ( ! enable && isTicked(control))
                control.setValue(false);
        }
        const active = variantActive(ui);
        if (active !== null) {
            if (isTicked(ui.use_fixed))
                ui.use_fixed.setValue(false);
            if (active !== 'pcm' && isTicked(ui.use_theta))
                ui.use_theta.setValue(false);
        }
        updateAltModels(ui);
        hooks.updateLatentLock(ui);
    }
    catch (e) {
    }
};

const updateThetaBoxes = function(ui) {
    try {
        switchBoxes(ui.thetaSupplier, ui.known_theta, isTicked(ui.use_theta));
    }
    catch (e) {
    }
};

const updateEmpMethod = function(ui) {
    try {
        const model = controlValue(ui.itemtype);
        if (['nominal', 'ideal', 'ggum', 'ghcm'].indexOf(model) !== -1 && isTicked(ui.emp_method_total))
            ui.emp_method_eap.setValue(true);
    }
    catch (e) {
    }
};

state.ID_VALUES = [];

const dropShared = function(box, other) {
    try {
        const mine = box.value(), theirs = other.value();
        if (!Array.isArray(mine) || !Array.isArray(theirs) || !theirs.length)
            return;
        const keep = mine.filter(item => theirs.indexOf(item) < 0);
        if (keep.length !== mine.length)
            box.setValue(keep);
    }
    catch (e) {
    }
};

const uniqueItems = function(control) {
    try {
        const value = control.value();
        if (!Array.isArray(value))
            return;
        const unique = value.filter((item, i) => value.indexOf(item) === i);
        if (unique.length !== value.length)
            control.setValue(unique);
    }
    catch (e) {
    }
};

const otdText = function(control) {
    try {
        const value = control.value();
        return (value === undefined || value === null) ? '' : String(value).trim();
    }
    catch (e) {
        return '';
    }
};

const otdScore = function(ui) {
    try {
        return controlValue(ui.ota_scale_score) === true;
    }
    catch (e) {
        return false;
    }
};

const otdMinimax = function(ui) {
    return controlValue(ui.ota_method) === 'minimax';
};

const otdSetLabel = function(label, text) {
    try {
        if (label && typeof label.getPropertyValue === 'function' && label.getPropertyValue('label') !== text)
            label.setPropertyValue('label', text);
    }
    catch (e) {
    }
};

const otdSyncGrid = function(ui) {
    otdSetLabel(ui.ota_lab_peak, otdMinimax(ui) ? 'Absolute information at the peak' : 'Relative information at the peak');
    otdSyncRanges(ui);
};

const otdSyncRanges = function(ui) {
    const table = ui.cal_ms_ranges;
    if ( ! table || typeof table.setValue !== 'function')
        return;
    try {
        let count = parseInt(otdText(ui.cal_ms_k));
        if (isNaN(count) || count < 2)
            count = 2;
        const current = parsRows(table);
        const rows = [];
        for (let i = 0; i < count; i++) {
            const old = current[i] || {};
            rows.push({ lab: 'Group ' + (i + 1), low: typeof old.low === 'string' ? old.low : '', high: typeof old.high === 'string' ? old.high : '' });
        }
        const same = rows.length === current.length && rows.every((row, i) => current[i] && current[i].lab === row.lab && (current[i].low || '') === row.low && (current[i].high || '') === row.high);
        if ( ! same)
            table.setValue(rows);
    }
    catch (e) {
    }
};

const otdSetRange = function(ui) {
    try {
        let from = -3, to = 3, step = 0.5;
        if (otdScore(ui)) {
            const length = parseInt(otdText(ui.ota_length));
            if (isNaN(length) || length < 1)
                return;
            from = 0;
            to = length;
            step = Math.max(1, Math.round(length / 10));
        }
        ui.ota_rfrom.setValue(from);
        ui.ota_rto.setValue(to);
        ui.ota_rstep.setValue(step);
    }
    catch (e) {
    }
};

const otdUpdate = function(ui) {
    otdSyncGrid(ui);
};

const updateDifBoxes = function(ui) {
    try {
        const two = isTicked(ui.dif_two);
        switchBoxes(ui.difPlotSupplier, ui.dif_plot_items, two && isTicked(ui.dif_plot));
        switchBoxes(ui.dtfItemSupplier, ui.dtf_anchors, two);
    }
    catch (e) {
    }
};

const separateDifItems = function(ui, control, other) {
    try {
        if (isTicked(ui.dif_seq))
            return;
        const value = control.value();
        const kept = other.value();
        if (!Array.isArray(value) || !Array.isArray(kept))
            return;
        const rest = value.filter(item => kept.indexOf(item) === -1);
        if (rest.length !== value.length)
            control.setValue(rest);
    }
    catch (e) {
    }
};

state.difGroupRequest = 0;

state.keyLabels = [];

state.keyPerGroupOn = false;

const keyRecount = function(ui) {
    state.keyPerGroupOn = isTicked(ui.key_per_group);
    if (state.keyPerGroupOn) {
        state.keyHeadings = state.keyLabels.slice(0, hooks.keyColumnNames.length);
        state.keyShown = Math.max(1, Math.min(state.keyLabels.length, hooks.keyColumnNames.length));
    }
    else {
        state.keyHeadings = ['Correct answer'];
        state.keyShown = 1;
    }
};

const keySetPerGroupEnable = function(ui, on) {
    try {
        if (ui.key_per_group && typeof ui.key_per_group.setPropertyValue === 'function')
            ui.key_per_group.setPropertyValue('enable', on);
    }
    catch (e) {
    }
};

module.exports = { state, hooks, helpers, checkTarget, updateFacet, switchBoxes, updateThrBoxes, updateLossBoxes, updateFitBoxes, isSaving, updateExpBoxes, PF_STATS, PF_POLYTOMOUS_STATS, PF_CALIBRATED_STATS, PF_CALIBRATED_POLYTOMOUS_STATS, calibratedOn, pfAvailable, setControlEnabled, updatePersonFit, updateItemLabel, PARS_MAX_CAT, parsDichotomous, parsPolytomous, PARS_SI_MODELS, controlValue, isTicked, updateGuessScores, parsModel, parsTableModel, parsKeys, parsNeeds, parsTableName, parsModelTables, parsItems, parsRows, parsCategories, parsRequestCategories, parsApplyEnable, parsSyncRows, parsLargestCategories, keyModels, keyNestedOn, nnNested, nnNestedOn, keyDichotomous, keyScoringOn, keyEditable, keySyncRows, migrateAsymptotes, altRank, altTitles, altChoices, altVersions, altAllowed, updateAltModels, VARIANTS, variantActive, latentForced, updateVariants, updateThetaBoxes, updateEmpMethod, dropShared, uniqueItems, otdText, otdScore, otdMinimax, otdSetLabel, otdSyncGrid, otdSyncRanges, otdSetRange, otdUpdate, updateDifBoxes, separateDifItems, keyRecount, keySetPerGroupEnable };
