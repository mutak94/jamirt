
const helpers = function(context) {
    return (typeof utils !== 'undefined') ? utils : context;
};

const fillSupplier = function(supplier, ui, context) {
    if ( ! supplier)
        return;
    const h = helpers(context);
    let values = ui.items.value() || [];
    try {
        if (ui.approach_confirmatory && controlValue(ui.approach_confirmatory) === true) {
            values = [];
            for (let k = 1; k <= 10; k++) {
                const box = ui['dim' + k];
                const v = box ? (box.value() || []) : [];
                for (const name of v)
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

const checkTarget = function(supplier, target, context) {
    const h = helpers(context);
    const valid = h.itemsToValues(supplier.value());
    h.checkValue(target, true, valid, FormatDef.variable);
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
    try {
        const element = holder && (holder.el || (holder.$el && holder.$el[0]));
        if (element && element.classList)
            element.classList.toggle('disabled-list', !enable);
        else if (target && typeof target.setEnabledState === 'function')
            target.setEnabledState(enable);
    }
    catch (e) {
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

const PF_LIST = ['none'].concat(PF_STATS);

const PF_LABELS = {
    none:    'None',
    lz:      'l<sub>z</sub>',
    lzstar:  'l<sub>z</sub><sup>*</sup>',
    G:       'Guttman errors',
    Gnormed: 'Normed Guttman errors',
    NCI:     'NCI',
    Csato:   'C',
    Cstar:   'C<sup>*</sup>',
    U3:      'U<sub>3</sub>',
    ZU3:     'ZU<sub>3</sub>'
};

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

const pfSelect = function(ui, field) {
    const control = ui[field];
    return control && (control.input || (control.$input && control.$input[0])) || null;
};

const LIST_SELECTED = '#d6e4f5';
const LIST_HOVER = '#ecf2fa';

const pfDropdown = function(ui, field) {
    try {
        const select = pfSelect(ui, field);
        if (!select || !select.options || !select.parentElement)
            return null;
        if (select.jamirtDropdown)
            return select.jamirtDropdown;
        if (select.options.length !== PF_LIST.length)
            return null;

        const doc = select.ownerDocument;
        const style = doc.defaultView.getComputedStyle(select);
        const root = doc.createElement('div');
        root.className = 'jamirt-dropdown';
        root.style.cssText = 'position:relative;display:inline-block;max-width:100%;box-sizing:border-box;';

        const button = doc.createElement('div');
        button.className = 'jamirt-dropdown-button';
        button.setAttribute('role', 'combobox');
        button.setAttribute('aria-haspopup', 'listbox');
        button.setAttribute('aria-expanded', 'false');
        button.tabIndex = 0;
        const copied = ['fontFamily', 'fontSize', 'lineHeight'];
        let css = 'display:flex;align-items:center;justify-content:space-between;cursor:pointer;box-sizing:border-box;' +
            'min-width:' + Math.max(parseFloat(style.width) || 0, 180) + 'px;padding:2px 6px;' +
            'border:1px solid #999;border-radius:2px;background:#fff;color:#000;';
        for (const name of copied)
            if (style[name]) css += name.replace(/[A-Z]/g, c => '-' + c.toLowerCase()) + ':' + style[name] + ';';
        button.style.cssText = css;
        const text = doc.createElement('span');
        text.className = 'jamirt-dropdown-text';
        const arrow = doc.createElement('span');
        arrow.textContent = '▾';
        arrow.style.cssText = 'margin-left:8px;font-size:80%;';
        button.appendChild(text);
        button.appendChild(arrow);

        const list = doc.createElement('div');
        list.className = 'jamirt-dropdown-list';
        list.setAttribute('role', 'listbox');
        list.style.cssText = 'display:none;position:absolute;left:0;top:100%;z-index:1000;min-width:100%;box-sizing:border-box;' +
            'background:#fff;color:#333;border:1px solid #999;box-shadow:0 2px 6px rgba(0,0,0,0.25);';
        const items = {};
        for (const name of PF_LIST) {
            const item = doc.createElement('div');
            item.className = 'jamirt-dropdown-item';
            item.setAttribute('role', 'option');
            item.setAttribute('data-value', name);
            item.style.cssText = 'padding:3px 8px;white-space:nowrap;cursor:pointer;';
            item.innerHTML = PF_LABELS[name];
            list.appendChild(item);
            items[name] = item;
        }
        root.appendChild(button);
        root.appendChild(list);

        const state = { enabled: true, available: PF_LIST.slice(), open: false };
        const dropdown = { root, button, list, items, state, select };

        dropdown.close = function() {
            state.open = false;
            list.style.display = 'none';
            button.setAttribute('aria-expanded', 'false');
        };
        dropdown.show = function() {
            if (!state.enabled)
                return;
            state.open = true;
            list.style.display = 'block';
            button.setAttribute('aria-expanded', 'true');
        };
        dropdown.choose = function(name) {
            if (!state.enabled || state.available.indexOf(name) === -1)
                return;
            dropdown.close();
            const index = PF_LIST.indexOf(name);
            if (select.selectedIndex !== index) {
                select.selectedIndex = index;
                select.dispatchEvent(new doc.defaultView.Event('change', { bubbles: true }));
            }
            dropdown.refresh();
        };
        dropdown.step = function(direction) {
            const names = state.available;
            if (!names.length)
                return;
            const at = names.indexOf(PF_LIST[select.selectedIndex]);
            const next = names[Math.min(names.length - 1, Math.max(0, at + direction))];
            dropdown.choose(next);
        };
        dropdown.refresh = function() {
            const chosen = PF_LIST[select.selectedIndex];
            text.innerHTML = PF_LABELS[chosen] || '';
            for (const name of PF_LIST) {
                const item = items[name];
                const available = state.available.indexOf(name) !== -1;
                item.style.color = available ? '' : '#aaa';
                item.style.cursor = available ? 'pointer' : 'default';
                item.setAttribute('aria-disabled', available ? 'false' : 'true');
                item.style.background = name === chosen ? LIST_SELECTED : '';
            }
            button.style.color = state.enabled ? '#000' : '#999';
            button.style.background = state.enabled ? '#fff' : '#f0f0f0';
            button.style.borderColor = state.enabled ? '#999' : '#ccc';
            button.style.cursor = state.enabled ? 'pointer' : 'default';
            button.setAttribute('aria-disabled', state.enabled ? 'false' : 'true');
            button.tabIndex = state.enabled ? 0 : -1;
        };

        button.addEventListener('click', function(event) {
            event.stopPropagation();
            if (state.open) dropdown.close(); else dropdown.show();
        });
        button.addEventListener('keydown', function(event) {
            if (!state.enabled)
                return;
            if (event.key === 'ArrowDown') { dropdown.step(1); event.preventDefault(); }
            else if (event.key === 'ArrowUp') { dropdown.step(-1); event.preventDefault(); }
            else if (event.key === 'Enter' || event.key === ' ') { state.open ? dropdown.close() : dropdown.show(); event.preventDefault(); }
            else if (event.key === 'Escape') { dropdown.close(); }
        });
        list.addEventListener('click', function(event) {
            event.stopPropagation();
            let target = event.target;
            while (target && target !== list && !target.getAttribute('data-value'))
                target = target.parentElement;
            if (target && target !== list)
                dropdown.choose(target.getAttribute('data-value'));
        });
        list.addEventListener('mouseover', function(event) {
            let target = event.target;
            while (target && target !== list && !target.getAttribute('data-value'))
                target = target.parentElement;
            const chosen = PF_LIST[select.selectedIndex];
            for (const name of PF_LIST)
                items[name].style.background = name === chosen ? LIST_SELECTED : '';
            if (target && target !== list && target.getAttribute('data-value') !== chosen &&
                state.available.indexOf(target.getAttribute('data-value')) !== -1)
                target.style.background = LIST_HOVER;
        });
        doc.addEventListener('click', function() {
            if (state.open)
                dropdown.close();
        });

        select.parentElement.insertBefore(root, select);
        select.style.display = 'none';
        select.jamirtDropdown = dropdown;
        return dropdown;
    }
    catch (e) {
        return null;
    }
};

const updatePersonFit = function(ui, reset) {
    try {
        const available = pfAvailable(ui);
        const flag = isSaving(ui.aberrant_flag);
        const lists = [['pf_stat', true], ['flag_stat', flag]];

        for (const [field, saving] of lists) {
            const control = ui[field];
            if (!control)
                continue;
            const enable = saving && available.length > 0;

            const select = pfSelect(ui, field);
            if (reset && available.length > 0 && control.value() !== 'none' && available.indexOf(control.value()) === -1)
                control.setValue('none');

            if (select && select.options)
                for (let i = 0; i < select.options.length; i++)
                    select.options[i].disabled = PF_LIST[i] !== 'none' && available.indexOf(PF_LIST[i]) === -1;
            setControlEnabled(control, enable);

            const dropdown = pfDropdown(ui, field);
            if (dropdown) {
                dropdown.state.available = ['none'].concat(available);
                dropdown.state.enabled = enable;
                if (!enable)
                    dropdown.close();
                dropdown.refresh();
            }
        }

        const chosen = available.length > 0 && ui.pf_stat && ui.pf_stat.value() !== 'none';
        setControlEnabled(ui.person_fit, chosen);
        setControlEnabled(ui.pf_plot, chosen);
        if ( ! chosen) {
            if (ui.pf_plot && isTicked(ui.pf_plot))
                ui.pf_plot.setValue(false);
            if (ui.person_fit && isSaving(ui.person_fit)) {
                const value = ui.person_fit.value();
                ui.person_fit.setValue({ value: false, vars: value !== null && typeof value === 'object' && Array.isArray(value.vars) ? value.vars : [] });
            }
        }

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

const MODEL_LOCKED = new Set(["ab_scatter", "aberrant_flag", "aic", "areainfo", "bic", "cat_fit_plot", "ccc", "cic", "coef_ci", "coef_se", "distractor_info", "dsf_test", "emp_range", "es_cats", "es_rmsd", "expected_item", "expected_test", "fit_C2", "fit_G2", "fit_M2", "fit_M2star", "gen_difficulty", "guess_adv", "guess_scores", "guttman", "hq", "icc", "ideal_location", "item_fit_plot", "itemfit_G2", "itemfit_PV_Q1", "itemfit_S_X2", "itemfit_X2", "itemfit_Zh", "itemfit_infit", "itemfit_z_infit", "ld_chisq", "ld_g2", "ld_hide", "modal_plot", "nested_compact", "occ", "pd_fix1", "pd_fix10", "pd_fix2", "pd_fix3", "pd_fix4", "pd_fix5", "pd_fix6", "pd_fix7", "pd_fix8", "pd_fix9", "pd_inc1", "pd_inc10", "pd_inc2", "pd_inc3", "pd_inc4", "pd_inc5", "pd_inc6", "pd_inc7", "pd_inc8", "pd_inc9", "pd_var1", "pd_var10", "pd_var2", "pd_var3", "pd_var4", "pd_var5", "pd_var6", "pd_var7", "pd_var8", "pd_var9", "person_fit", "pf_plot", "pid", "prf_on", "rel_aic", "rel_bic", "rel_hq", "rel_sabic", "restrict_grsm", "restrict_gum", "restrict_rsm", "rmsea_ci", "sabic", "scc", "scc_facet", "show_ak", "std_load_plot", "std_loadings", "tcc", "test_fit_curve", "test_fit_plot", "theta_dist", "thr_equi", "use_fixed", "use_nested", "use_theta", "wright_map"]);

const clearDisabled = function(ui) {
    const run = function() {
        try {
            for (const name in ui) {
                if ( ! MODEL_LOCKED.has(name))
                    continue;
                const control = ui[name];
                if ( ! control || typeof control.getPropertyValue !== 'function' || typeof control.value !== 'function')
                    continue;
                let enabled;
                try { enabled = control.getPropertyValue('enable'); } catch (e) { continue; }
                if (enabled !== false)
                    continue;
                const value = control.value();
                if (value === true)
                    control.setValue(false);
                else if (value !== null && typeof value === 'object' && value.value === true && 'vars' in value)
                    control.setValue({ value: false, vars: Array.isArray(value.vars) ? value.vars : [] });
            }
        }
        catch (e) {
        }
        updateThrBoxes(ui);
    };
    setTimeout(run, 0);
    setTimeout(run, 300);
};


const PALETTE_GROUPS = [
    { label: 'Polychromatic', palettes: ['ylgnbu', 'ylorrd', 'turbo', 'rainbow', 'jet', 'spectral', 'rdylgn', 'coolwarm', 'tealyellowred', 'sunset'] },
    { label: 'Monochromatic', palettes: ['blues', 'greens', 'greys'] },
    { label: 'Perceptually uniform', palettes: ['viridis', 'plasma', 'magma', 'inferno', 'cividis', 'rocket', 'mako'] }
];
const PALETTE_NAMES = [].concat.apply([], PALETTE_GROUPS.map(group => group.palettes));

const PALETTE_TITLES = {
    ylgnbu: 'Yellow-green-blue',
    viridis: 'Viridis',
    plasma: 'Plasma',
    magma: 'Magma',
    inferno: 'Inferno',
    cividis: 'Cividis',
    rocket: 'Rocket',
    mako: 'Mako',
    blues: 'Blues',
    greens: 'Greens',
    ylorrd: 'Orange-red',
    greys: 'Greys',
    turbo: 'Turbo',
    rainbow: 'Rainbow',
    jet: 'Jet',
    spectral: 'Spectral',
    rdylgn: 'Red-yellow-green',
    coolwarm: 'Cool-warm',
    tealyellowred: 'Teal-yellow-red',
    sunset: 'Sunset'
};

const PALETTE_COLOURS = {
    ylgnbu: ['#FFFFD9', '#EDF8B1', '#C7E9B4', '#7FCDBB', '#41B6C4', '#1D91C0', '#225EA8', '#253494', '#081D58'],
    viridis: ['#FDE725', '#AADC32', '#5DC863', '#27AD81', '#21908C', '#2C728E', '#3B528B', '#472D7B', '#440154'],
    plasma: ['#F0F921', '#FDC328', '#F89441', '#E56B5D', '#CC4678', '#A92395', '#7E03A8', '#4C02A1', '#0D0887'],
    magma: ['#FCFDBF', '#FEC287', '#FB8861', '#E65164', '#B63679', '#822681', '#51127C', '#1D1147', '#000004'],
    inferno: ['#FCFFA4', '#F9CB35', '#F98E09', '#E45A31', '#BC3754', '#8A226A', '#57106E', '#210C4A', '#000004'],
    cividis: ['#FFEA46', '#E0CB5E', '#BCAF6F', '#9B9477', '#7C7B78', '#61646F', '#414D6B', '#05366E', '#00204D'],
    rocket: ['#FAEBDD', '#F6BB97', '#F4875E', '#EC4B3E', '#CB1B4F', '#961C5B', '#611F53', '#30173A', '#03051A'],
    mako: ['#E0F7E1', '#A0DDC2', '#48C2B4', '#00A5B3', '#007FA8', '#375788', '#423460', '#311A35', '#070707'],
    blues: ['#DEEBF7', '#C9DCF0', '#A8CEE4', '#7FB8DA', '#579FCD', '#3785BF', '#1C68AE', '#084C95', '#07306B'],
    greens: ['#E5F4DF', '#CAEAC3', '#AADDA4', '#85CB83', '#5BB769', '#369E53', '#1B833E', '#006729', '#00441A'],
    ylorrd: ['#FFFFCC', '#FFEDA0', '#FED976', '#FEB24C', '#FD8D3C', '#FC4E2A', '#E31A1C', '#BD0026', '#800026'],
    greys: ['#ECECEC', '#DBDBDB', '#C3C3C3', '#A4A4A4', '#848484', '#666666', '#464646', '#212121', '#000000'],
    turbo: ['#30123B', '#466BE3', '#28BCEB', '#32F298', '#A4FC3C', '#EECF3A', '#FB7E21', '#D02F05', '#7A0403'],
    rainbow: ['#8000FF', '#4062FA', '#00B5EB', '#40ECD4', '#80FFB4', '#C0EB8D', '#FFB360', '#FF5F30', '#FF0000'],
    jet: ['#000080', '#0000FF', '#0080FF', '#16FFE1', '#7DFF7A', '#E4FF13', '#FF9400', '#FF1E00', '#800000'],
    spectral: ['#5E4FA2', '#3F97B7', '#89D0A4', '#D8EF9B', '#FFFEBE', '#FED27F', '#F88C51', '#DC484C', '#9E0142'],
    rdylgn: ['#A50026', '#DE402E', '#F98E52', '#FED481', '#FEFFBE', '#CBE982', '#84CA66', '#2AA054', '#006837'],
    coolwarm: ['#3B4CC0', '#6282EA', '#8DB0FE', '#B9D0F9', '#DDDCDC', '#F5C4AC', '#F4987A', '#DD5F4B', '#B40426'],
    tealyellowred: ['#3B99B1', '#45ADA3', '#7CBA96', '#ADC491', '#EACB2B', '#E9AE1D', '#E78F0A', '#EA6900', '#F5191C'],
    sunset: ['#F3E79A', '#F8CD86', '#F9B282', '#F6978A', '#ED7C97', '#D868A3', '#BC5AA9', '#9A51A7', '#704D9E']
};

const PALETTE_WIDTH = 126;
const paletteTiles = function(name) {
    const colours = PALETTE_COLOURS[name] || [];
    let html = '<span class="jamirt-tiles" style="display:inline-flex;vertical-align:middle;box-sizing:content-box;width:' + PALETTE_WIDTH +
        'px;border:1px solid #888;line-height:0;">';
    for (const colour of colours)
        html += '<span style="display:block;flex:1 1 0;min-width:0;height:16px;background:' + colour + ';"></span>';
    return html + '</span>';
};

const paletteSelect = function(ui, name) {
    const control = ui[name || 'guttman_palette'];
    return control && (control.input || (control.$input && control.$input[0])) || null;
};

const paletteDropdown = function(ui, name) {
    try {
        const select = paletteSelect(ui, name);
        if (!select || !select.options || !select.parentElement)
            return null;
        if (select.jamirtPalette)
            return select.jamirtPalette;
        if (select.options.length !== PALETTE_NAMES.length)
            return null;

        const doc = select.ownerDocument;
        const win = doc.defaultView;
        const root = doc.createElement('div');
        root.className = 'jamirt-palette';
        root.style.cssText = 'position:relative;display:inline-block;max-width:100%;box-sizing:border-box;';

        const button = doc.createElement('div');
        button.className = 'jamirt-palette-button';
        button.setAttribute('role', 'combobox');
        button.setAttribute('aria-haspopup', 'listbox');
        button.setAttribute('aria-expanded', 'false');
        button.tabIndex = 0;
        button.style.cssText = 'display:flex;align-items:center;justify-content:space-between;cursor:pointer;box-sizing:border-box;' +
            'padding:3px 6px;border:1px solid #999;border-radius:2px;background:#fff;color:#000;';
        const text = doc.createElement('span');
        const arrow = doc.createElement('span');
        arrow.textContent = '\u25be';
        arrow.style.cssText = 'margin-left:10px;font-size:80%;';
        button.appendChild(text);
        button.appendChild(arrow);

        const list = doc.createElement('div');
        list.className = 'jamirt-palette-list';
        list.setAttribute('role', 'listbox');
        list.style.cssText = 'display:none;position:absolute;left:0;top:100%;z-index:1000;box-sizing:border-box;' +
            'background:#fff;border:1px solid #999;box-shadow:0 2px 6px rgba(0,0,0,0.25);padding:2px 0;';
        const items = {};
        for (const group of PALETTE_GROUPS) {
            const heading = doc.createElement('div');
            heading.className = 'jamirt-palette-heading';
            heading.setAttribute('role', 'presentation');
            heading.textContent = group.label;
            heading.style.cssText = 'padding:5px 8px 2px;font-weight:bold;font-size:90%;line-height:normal;color:#444;cursor:default;';
            list.appendChild(heading);
            for (const name of group.palettes) {
                const item = doc.createElement('div');
                item.className = 'jamirt-palette-item';
                item.setAttribute('role', 'option');
                item.setAttribute('data-value', name);
                item.setAttribute('title', PALETTE_TITLES[name]);
                item.setAttribute('aria-label', PALETTE_TITLES[name]);
                item.style.cssText = 'padding:3px 8px 3px 16px;cursor:pointer;line-height:0;';
                item.innerHTML = paletteTiles(name);
                list.appendChild(item);
                items[name] = item;
            }
        }
        root.appendChild(button);
        root.appendChild(list);

        const state = { enabled: !select.disabled, open: false };
        const dropdown = { root, button, list, items, state, select };

        dropdown.close = function() {
            state.open = false;
            list.style.display = 'none';
            button.setAttribute('aria-expanded', 'false');
        };
        dropdown.show = function() {
            if (!state.enabled)
                return;
            state.open = true;
            list.style.display = 'block';
            button.setAttribute('aria-expanded', 'true');
        };
        dropdown.choose = function(name) {
            if (!state.enabled)
                return;
            dropdown.close();
            const index = PALETTE_NAMES.indexOf(name);
            if (index !== -1 && select.selectedIndex !== index) {
                select.selectedIndex = index;
                select.dispatchEvent(new win.Event('change', { bubbles: true }));
            }
            dropdown.refresh();
        };
        dropdown.step = function(direction) {
            const at = Math.max(select.selectedIndex, 0);
            dropdown.choose(PALETTE_NAMES[Math.min(PALETTE_NAMES.length - 1, Math.max(0, at + direction))]);
        };
        dropdown.refresh = function() {
            const chosen = PALETTE_NAMES[select.selectedIndex];
            text.innerHTML = paletteTiles(chosen);
            button.setAttribute('title', PALETTE_TITLES[chosen] || '');
            button.setAttribute('aria-label', 'Color palette: ' + (PALETTE_TITLES[chosen] || ''));
            state.enabled = !select.disabled;
            if (!state.enabled)
                dropdown.close();
            for (const name of PALETTE_NAMES) {
                items[name].style.background = name === chosen ? LIST_SELECTED : '';
            }
            button.style.opacity = state.enabled ? '1' : '0.45';
            button.style.background = state.enabled ? '#fff' : '#f0f0f0';
            button.style.borderColor = state.enabled ? '#999' : '#ccc';
            button.style.cursor = state.enabled ? 'pointer' : 'default';
            button.setAttribute('aria-disabled', state.enabled ? 'false' : 'true');
            button.tabIndex = state.enabled ? 0 : -1;
        };

        button.addEventListener('click', function(event) {
            event.stopPropagation();
            if (state.open) dropdown.close(); else dropdown.show();
        });
        button.addEventListener('keydown', function(event) {
            if (!state.enabled)
                return;
            if (event.key === 'ArrowDown') { dropdown.step(1); event.preventDefault(); }
            else if (event.key === 'ArrowUp') { dropdown.step(-1); event.preventDefault(); }
            else if (event.key === 'Enter' || event.key === ' ') { state.open ? dropdown.close() : dropdown.show(); event.preventDefault(); }
            else if (event.key === 'Escape') { dropdown.close(); }
        });
        const itemOf = function(event) {
            let target = event.target;
            while (target && target !== list && !target.getAttribute('data-value'))
                target = target.parentElement;
            return target && target !== list ? target : null;
        };
        list.addEventListener('click', function(event) {
            event.stopPropagation();
            const target = itemOf(event);
            if (target)
                dropdown.choose(target.getAttribute('data-value'));
        });
        list.addEventListener('mouseover', function(event) {
            const chosen = PALETTE_NAMES[select.selectedIndex];
            for (const name of PALETTE_NAMES)
                items[name].style.background = name === chosen ? LIST_SELECTED : '';
            const target = itemOf(event);
            if (target && target.getAttribute('data-value') !== chosen)
                target.style.background = LIST_HOVER;
        });
        doc.addEventListener('click', function() {
            if (state.open)
                dropdown.close();
        });
        if (typeof win.MutationObserver === 'function')
            new win.MutationObserver(function() { dropdown.refresh(); })
                .observe(select, { attributes: true, attributeFilter: ['disabled'] });

        select.parentElement.insertBefore(root, select);
        select.style.display = 'none';
        select.jamirtPalette = dropdown;
        dropdown.refresh();
        return dropdown;
    }
    catch (e) {
        return null;
    }
};

const updatePalette = function(ui, name) {
    try {
        addModelHeadings(ui[name || 'guttman_palette'], PALETTE_GROUPS.map(group => ({ label: group.label, models: group.palettes })));
        const dropdown = paletteDropdown(ui, name);
        if (dropdown)
            dropdown.refresh();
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

Object.assign(parsDichotomous, {
    'Rasch_si': ['d'],
    '2PL_si': ['a', 'd'],
    '3PL_si': ['a', 'd', 'g'],
    '3PLu_si': ['a', 'd', 'u'],
    '4PL_si': ['a', 'd', 'g', 'u'],
    '5PL_si': ['a', 'd', 'g', 'u', 'logS']
});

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

const parsNcat = function(ui) {
    const ncat = parseInt(ui.pars_ncat.value());
    if (isNaN(ncat))
        return 2;
    return Math.min(Math.max(ncat, 2), PARS_MAX_CAT);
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

const parsScrollable = function(table) {
    try {
        const element = table.el || (table.$el && table.$el[0]);
        if (element && element.style && element.style.overflowX !== 'auto')
            element.style.overflowX = 'auto';
    }
    catch (e) {
    }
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
        parsScrollable(table);
        parsInstallPaste(table, name);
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
    const ncat = parsNcat(ui);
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

let parsRequestCount = 0;

const parsUpdate = function(ui, context, detect, sync) {
    parsLastUi = ui;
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
    const request = ++parsRequestCount;
    parsRequestCategories(ui, context).then(() => {
        if (request !== parsRequestCount)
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


const parsNumberLike = /^[-+\u2212]?(\d+([.,]\d*)?|[.,]\d+)([eE][-+]?\d+)?$/;

const looksNumeric = function(text) {
    return parsNumberLike.test(String(text).trim());
};

const parsClipboardCells = function(text) {
    const lines = String(text).replace(/\r\n?/g, '\n').split('\n');
    while (lines.length > 0 && lines[lines.length - 1] === '')
        lines.pop();
    return lines.map(line => line.split('\t').map(cell => cell.trim().replace(/^"(.*)"$/, '$1')));
};

const parsPastedRows = function(cells, rows, keys, position, editable, isValue) {
    if (typeof isValue !== 'function')
        isValue = looksNumeric;
    const items = rows.map(row => String(row.item));
    const lower = items.map(item => item.toLowerCase());
    const itemIndex = function(label) {
        const exact = items.indexOf(label);
        return exact !== -1 ? exact : lower.indexOf(String(label).toLowerCase());
    };

    let body = cells;
    if (body.length > 1 && body[0].every(cell => ! isValue(cell)) && itemIndex(body[0][0]) === -1)
        body = body.slice(1);

    const labelled = body.length > 0 &&
        body.every(row => row.length > 1 && row[0] !== '' && ! isValue(row[0]));
    const named = labelled && body.some(row => itemIndex(row[0]) !== -1);
    const start = labelled && named ? 0 : Math.max(position.column - 1, 0);

    const result = rows.map(row => Object.assign({}, row));
    let placed = 0;
    body.forEach((row, i) => {
        const target = named ? itemIndex(row[0]) : position.row + i;
        const values = labelled ? row.slice(1) : row;
        if (target < 0 || target >= result.length)
            return;
        values.forEach((value, j) => {
            const key = keys[start + j];
            if (key === undefined || ! editable(result[target], key))
                return;
            result[target][key] = value;
            placed++;
        });
    });
    return placed > 0 ? result : null;
};

const parsCellOf = function(table, element) {
    let found = null;
    table.applyToItems(0, (item, index, column) => {
        if (found !== null || ! item)
            return;
        const input = item.input || (item.$input && item.$input[0]);
        if (input === element)
            found = { row: index, column: column };
    });
    return found;
};

let parsLastUi = null;

const parsPaste = function(event, name) {
    const ui = parsLastUi;
    if ( ! ui || ! event.clipboardData)
        return;
    let text;
    try {
        text = event.clipboardData.getData('text/plain');
    }
    catch (e) {
        return;
    }
    if (typeof text !== 'string' || ! /[\t\r\n]/.test(text.replace(/[\r\n]+$/, '')))
        return;

    try {
        const model = parsTableModel(ui);
        const ncat = parsNcat(ui);
        const table = ui[name];
        if ( ! table || name !== parsTableName(model, ncat) || ! isTicked(ui.use_fixed))
            return;
        const position = parsCellOf(table, event.target);
        if (position === null || position.column < 1)
            return;

        event.preventDefault();
        event.stopPropagation();

        const keys = parsKeys(model, ncat);
        const editable = function(row, key) {
            const have = parsCategories[row.item];
            return ! (typeof have === 'number' && parsNeeds(model, key) > have);
        };
        const rows = parsPastedRows(parsClipboardCells(text), parsRows(table), keys, position, editable);
        if (rows !== null) {
            table.setValue(rows);
            parsApplyEnable(ui);
        }
    }
    catch (e) {
    }
};

const parsInstallPaste = function(table, name) {
    try {
        const element = table.el || (table.$el && table.$el[0]);
        if ( ! element || typeof element.addEventListener !== 'function' || table.parsPasteInstalled === true)
            return;
        element.addEventListener('paste', event => parsPaste(event, name), true);
        table.parsPasteInstalled = true;
    }
    catch (e) {
    }
};


const keyModels = ['2PL', '3PL', '4PL'];

const keyColumnNames = ['key'];
let keyShown = 1;
let keyHeadings = [];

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

const keyLooksLikeAnswer = function(text) {
    return /^[A-Za-z]$/.test(String(text).trim()) || looksNumeric(text);
};

const keySyncRows = function(ui) {
    const table = ui.key_table;
    if ( ! table || typeof table.setValue !== 'function')
        return;
    const current = parsRows(table);
    const rows = parsItems(ui).map(item => {
        const result = { item: item };
        for (const name of keyColumnNames)
            result[name] = '';
        for (const row of current) {
            if (row && row.item === item) {
                for (const name of keyColumnNames)
                    result[name] = (typeof row[name] === 'string') ? row[name] : (typeof row[name] === 'number' ? String(row[name]) : '');
                break;
            }
        }
        return result;
    });
    const same = rows.length === current.length && rows.every((row, i) => {
        const old = current[i];
        return old && old.item === row.item && keyColumnNames.every(name => old[name] === row[name]);
    });
    if ( ! same)
        table.setValue(rows);
};

const keyArrangeColumns = function(table) {
    try {
        if (keyColumnNames.length < 2)
            return;
        const element = table.el || (table.$el && table.$el[0]);
        if (element && typeof element.querySelectorAll === 'function') {
            for (const header of element.querySelectorAll('.silky-option-list-header')) {
                const index = parseInt(header.getAttribute('data-index'));
                if (isNaN(index) || index < 1 || index > keyColumnNames.length)
                    continue;
                if (index <= keyShown && typeof keyHeadings[index - 1] === 'string' && keyHeadings[index - 1] !== '') {
                    header.textContent = keyHeadings[index - 1];
                    header.setAttribute('title', keyHeadings[index - 1]);
                    header.style.overflow = 'hidden';
                    header.style.textOverflow = 'ellipsis';
                }
            }
        }
        const grid = table.el;
        if ( ! grid || typeof grid.getRow !== 'function' || typeof grid.setStretchFactor !== 'function')
            return;
        for (let row = 0; ; row++) {
            const cells = grid.getRow(row);
            if ( ! cells)
                break;
            for (let column = 1; column < cells.length; column++) {
                const cell = cells[column];
                if ( ! cell || typeof cell.setVisibility !== 'function')
                    continue;
                const shown = column <= keyShown;
                if (cell.visible() !== shown)
                    cell.setVisibility(shown, true);
                if (cell.$el && cell.$el.css)
                    cell.$el.css('display', shown ? '' : 'none');
            }
        }
        for (let column = 1; column <= keyColumnNames.length; column++)
            grid.setStretchFactor(column, column <= keyShown ? 1 : 0, true);
    }
    catch (e) {
    }
};

const keyApplyEnable = function(ui) {
    const table = ui.key_table;
    if ( ! table || typeof table.applyToItems !== 'function')
        return;
    parsScrollable(table);
    keyInstallPaste(table);
    const on = keyEditable(ui);
    try {
        table.applyToItems(0, (item, index, column) => {
            if ( ! item || typeof item.setPropertyValue !== 'function' || column === undefined || column < 1)
                return;
            try {
                item.setPropertyValue('enable', on && column <= keyShown);
            }
            catch (e) {
            }
        });
    }
    catch (e) {
    }
    keyArrangeColumns(table);
};

const keyPaste = function(event) {
    const ui = parsLastUi;
    if ( ! ui || ! event.clipboardData)
        return;
    let text;
    try {
        text = event.clipboardData.getData('text/plain');
    }
    catch (e) {
        return;
    }
    if (typeof text !== 'string' || ! /[\t\r\n]/.test(text.replace(/[\r\n]+$/, '')))
        return;

    try {
        const table = ui.key_table;
        if ( ! table || ! keyEditable(ui))
            return;
        const position = parsCellOf(table, event.target);
        if (position === null || position.column < 1)
            return;

        event.preventDefault();
        event.stopPropagation();

        const rows = parsPastedRows(parsClipboardCells(text), parsRows(table), keyColumnNames.slice(0, keyShown), position,
                                    () => true, keyLooksLikeAnswer);
        if (rows !== null) {
            table.setValue(rows);
            keyApplyEnable(ui);
        }
    }
    catch (e) {
    }
};

const keyInstallPaste = function(table) {
    try {
        const element = table.el || (table.$el && table.$el[0]);
        if ( ! element || typeof element.addEventListener !== 'function' || table.keyPasteInstalled === true)
            return;
        element.addEventListener('paste', keyPaste, true);
        table.keyPasteInstalled = true;
    }
    catch (e) {
    }
};


const infoNeeded = {};

const infoGrid = function(ui, name) {
    try {
        const box = ui[name];
        return (box && (box.el || (box.$el && box.$el[0]))) || null;
    }
    catch (e) {
        return null;
    }
};

const infoCells = function(grid) {
    const cells = Array.from(grid.children).filter(cell => cell.style && cell.style.gridArea !== '');
    return cells.length === 2 ? cells : null;
};

const infoStack = function(cells, stacked) {
    cells.forEach((cell, i) => {
        if (stacked) {
            if (cell.dataset.jamirtArea === undefined)
                cell.dataset.jamirtArea = cell.style.gridArea;
            cell.style.gridArea = (i + 1) + ' / 1 / span 1 / -1';
            if (i === 1) {
                cell.style.paddingLeft = '0px';
                cell.style.paddingTop = '10px';
                if (cell.firstElementChild)
                    cell.firstElementChild.style.marginLeft = '0px';
            }
        }
        else if (cell.dataset.jamirtArea !== undefined) {
            cell.style.gridArea = cell.dataset.jamirtArea;
            delete cell.dataset.jamirtArea;
            if (i === 1) {
                cell.style.paddingLeft = '';
                cell.style.paddingTop = '';
                if (cell.firstElementChild)
                    cell.firstElementChild.style.marginLeft = '';
            }
        }
    });
};

const infoLayout = function(ui, name) {
    const grid = infoGrid(ui, name);
    if ( ! grid || ! grid.parentElement)
        return;
    if (infoNeeded[name] === undefined)
        infoNeeded[name] = { width: 0 };
    const cells = infoCells(grid);
    const available = grid.parentElement.clientWidth;
    if (cells === null || ! (available > 0))
        return;
    if (cells[0].dataset.jamirtArea === undefined) {
        const width = grid.getBoundingClientRect().width;
        if (width > available + 1) {
            infoNeeded[name].width = width;
            infoStack(cells, true);
        }
    }
    else if (available >= infoNeeded[name].width) {
        infoStack(cells, false);
    }
};

const infoWatch = function(ui, name) {
    try {
        const grid = infoGrid(ui, name);
        if ( ! grid || grid.jamirtWatched === true)
            return;
        grid.jamirtWatched = true;
        const run = () => {
            try {
                infoLayout(ui, name);
            }
            catch (e) {
            }
        };
        if (typeof ResizeObserver === 'function' && grid.parentElement)
            new ResizeObserver(run).observe(grid.parentElement);
        window.addEventListener('resize', run);
        run();
    }
    catch (e) {
    }
};

const infoWatchAll = function(ui) {
    infoWatch(ui, 'infoColumns');
    infoWatch(ui, 'analysisColumns');
};


const radioGroupStarts = ['parameterization_slopeint', 'asymptote_lower', 'dentype_Gaussian', 'fixed_mode_precal', 'flag_rule_bootstrap'];

const tightenRadioGroups = function(ui) {
    for (const name of radioGroupStarts) {
        try {
            const control = ui[name];
            const element = control && (control.el || (control.$el && control.$el[0]));
            const group = element && element.closest ? element.closest('.titled-group') : null;
            if (!group || group.jamirtTight === true || group.classList.contains('jmv-collapse-view') || !group.querySelector('.silky-control-label-empty'))
                continue;
            group.jamirtTight = true;
            group.style.rowGap = '0px';
            group.style.marginTop = '0px';
        }
        catch (e) {
        }
    }
};

const optionsRoot = function(ui) {
    for (const name of ['fixed_mode_precal', 'asymptote_lower', 'dentype_Gaussian', 'emp_range', 'coef_ci', 'itemtype', 'items']) {
        const control = ui[name];
        const element = control && (control.el || (control.$el && control.$el[0]));
        if (element && element.closest) {
            const root = element.closest('.silky-options-content');
            if (root)
                return root;
        }
    }
    return null;
};


const NUMBER_BOXES = { fit_bins: '100', emp_clip: '0.25' };

const fitNumberBoxes = function(ui) {
    for (const name of Object.keys(NUMBER_BOXES)) {
        try {
            const control = ui[name];
            const element = control && (control.el || (control.$el && control.$el[0]));
            const input = (control && (control.input || (control.$input && control.$input[0]))) ||
                          (element && (element.tagName === 'INPUT' ? element : element.querySelector('input')));
            if (!input || !input.ownerDocument)
                continue;
            const doc = input.ownerDocument;
            const style = doc.defaultView.getComputedStyle(input);
            const context = doc.createElement('canvas').getContext('2d');
            context.font = [style.fontStyle, style.fontWeight, style.fontSize, style.fontFamily].join(' ');
            const space = ['paddingLeft', 'paddingRight', 'borderLeftWidth', 'borderRightWidth'].reduce(
                (sum, key) => sum + (parseFloat(style[key]) || 0), 0);
            input.style.width = Math.ceil(context.measureText(NUMBER_BOXES[name]).width + space + 4) + 'px';
        }
        catch (e) {
        }
    }
};

const commaNumber = /^[\s\-+−\d.,eE]*$/;

const allowCommaDecimals = function(ui) {
    try {
        const root = optionsRoot(ui);
        if (!root || root.__jamirtCommaDecimals)
            return;
        root.__jamirtCommaDecimals = true;
        root.addEventListener('input', function(event) {
            try {
                const input = event.target;
                if (!input || input.tagName !== 'INPUT' || typeof input.value !== 'string')
                    return;
                if (input.type && ['text', 'search', 'number', ''].indexOf(input.type) === -1)
                    return;
                const text = input.value;
                if (text.indexOf(',') === -1 || !commaNumber.test(text))
                    return;
                let start = null;
                let end = null;
                try {
                    start = input.selectionStart;
                    end = input.selectionEnd;
                }
                catch (e) {
                }
                input.value = text.replace(/,/g, '.');
                if (start !== null && end !== null) {
                    try {
                        input.setSelectionRange(start, end);
                    }
                    catch (e) {
                    }
                }
            }
            catch (e) {
            }
        }, true);
    }
    catch (e) {
    }
};


const tightenSections = function(ui) {
    try {
        const root = optionsRoot(ui);
        if (!root)
            return;
        const element = root;
        const doc = (element && element.ownerDocument) || document;
        if (doc.getElementById('jamirt-spacing') === null) {
            const style = doc.createElement('style');
            style.id = 'jamirt-spacing';
            style.textContent = '.jmv-collapse-view.titled-group.top-title:not(.view-colapsed) { row-gap: 9px; }';
            (doc.head || doc.body).appendChild(style);
        }
        for (const group of root.querySelectorAll('.titled-group')) {
            if (group.jamirtTight === true || group.classList.contains('jmv-collapse-view'))
                continue;
            const label = group.querySelector(':scope > .first-row .silky-control-label-empty, :scope > .layout-cell .silky-control-label-empty');
            if (label && label.offsetHeight === 0) {
                group.jamirtTight = true;
                group.style.rowGap = '0px';
            }
        }
    }
    catch (e) {
    }
};


const alignGroupBox = function(ui) {
    try {
        const control = ui.group;
        const element = control && (control.el || (control.$el && control.$el[0]));
        if (!element || !element.querySelector)
            return;
        const list = element.classList.contains('single-item') ? element : element.querySelector('.single-item');
        const row = list && list.closest('.silky-layout-container');
        if (!list || !row)
            return;
        const height = row.getBoundingClientRect().height;
        if (height > 0 && height < 80 && height > list.getBoundingClientRect().height + 0.5)
            list.style.height = height + 'px';
    }
    catch (e) {
    }
};


const centreTableHeaders = function(root) {
    try {
        for (const cell of root.querySelectorAll('.silky-option-list-header-cell')) {
            if (cell.style && cell.style.justifyContent === 'center') {
                for (const header of cell.querySelectorAll('.silky-option-list-header')) {
                    if (header.style.textAlign !== 'center')
                        header.style.textAlign = 'center';
                }
            }
        }
    }
    catch (e) {
    }
};

const watchTableHeaders = function(ui) {
    try {
        const root = optionsRoot(ui);
        if (!root)
            return;
        centreTableHeaders(root);
        if (root.jamirtHeaders === true || typeof MutationObserver === 'undefined')
            return;
        root.jamirtHeaders = true;
        let pending = null;
        new MutationObserver(function() {
            if (pending === null)
                pending = setTimeout(function() { pending = null; centreTableHeaders(root); }, 30);
        }).observe(root, { childList: true, subtree: true });
    }
    catch (e) {
    }
};


const modelGroups = [
    { label: 'Dichotomous', models: ['Rasch', '2PL', '3PL', '4PL', '3PLu', '5PL', 'ideal'] },
    { label: 'Polytomous', models: ['graded', 'gpcmIRT', 'nominal', 'ggum', 'ghcm', 'ULL', '2PLNRM', '3PLNRM', '4PLNRM', '3PLuNRM'] }
];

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

const addModelHeadings = function(control, groups) {
    try {
        if ( ! control || typeof control.getPropertyValue !== 'function')
            return;
        const select = control.input || (control.$input && control.$input[0]);
        if ( ! select || ! select.options || select.querySelector('optgroup'))
            return;
        const names = (control.getPropertyValue('options') || []).map(option => (typeof option === 'string') ? option : option.name);
        const elements = Array.prototype.slice.call(select.options);
        if (names.length !== elements.length)
            return;
        const selected = select.selectedIndex;
        const doc = select.ownerDocument;
        for (const group of (groups || modelGroups)) {
            const first = names.findIndex(name => group.models.indexOf(name) !== -1);
            if (first === -1)
                continue;
            const optgroup = doc.createElement('optgroup');
            optgroup.label = group.label;
            select.insertBefore(optgroup, elements[first]);
            for (let i = first; i < names.length && group.models.indexOf(names[i]) !== -1; i++)
                optgroup.appendChild(elements[i]);
        }
        select.selectedIndex = selected;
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

const updateLatentLock = function(ui) {
    try {
        if ( ! latentForced(ui) && variantActive(ui) !== 'hcm' && ! isTicked(ui.use_fixed) && isTicked(ui.latent_pars_free))
            ui.latent_pars_fixed.setValue(true);
    }
    catch (e) {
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
            openBox(ui.restrict_box);
        }
        updateAltModels(ui);
        updateLatentLock(ui);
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


const openBox = function(box) {
    try {
        if ( ! box)
            return;
        if (typeof box.expand === 'function') {
            box.expand();
            return;
        }
        const element = box.el || (box.$el && box.$el[0]);
        if (element && element.classList && element.classList.contains('view-colapsed')) {
            const button = element.querySelector('.silky-options-collapse-button');
            if (button)
                button.click();
        }
    }
    catch (e) {
    }
};

const openTickedBoxes = function(ui) {
    if (variantActive(ui) !== null)
        openBox(ui.restrict_box);
    if (isTicked(ui.use_fixed))
        openBox(ui.pars_box);
    if (isTicked(ui.use_theta))
        openBox(ui.theta_box);
    if (isTicked(ui.use_nested) || nnNestedOn(ui))
        openBox(ui.key_box);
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

const ID_LIST = 'data-jamirt-ids';
const ID_MAX = 20000;
let ID_VALUES = [];

const idVariable = function(control) {
    let value = null;
    try {
        value = control.value();
    }
    catch (e) {
        return null;
    }
    if (Array.isArray(value))
        value = value.length > 0 ? value[0] : null;
    if (value && typeof value === 'object')
        value = value.name || value.columnName || null;
    return (typeof value === 'string' && value !== '') ? value : null;
};

const idSetValues = function(labels) {
    ID_VALUES = labels.slice(0, ID_MAX);
    idSuggest.hide();
};

const idSuggest = {
    box: null, input: null, items: [], at: -1,
    ensure: function() {
        if (this.box)
            return this.box;
        const box = document.createElement('div');
        box.className = 'jamirt-id-suggest';
        box.style.cssText = 'display:none;position:fixed;z-index:100000;box-sizing:border-box;max-height:220px;overflow-y:auto;background:#fff;color:#000;' +
            'border:1px solid #999;box-shadow:0 2px 6px rgba(0,0,0,0.25);font-size:90%;line-height:1.3;';
        box.addEventListener('mousedown', function(event) { event.preventDefault(); });
        document.body.appendChild(box);
        this.box = box;
        return box;
    },
    hide: function() {
        if (this.box)
            this.box.style.display = 'none';
        this.input = null;
        this.at = -1;
    },
    show: function(input) {
        const box = this.ensure();
        this.input = input;
        const typed = (input.value || '').toLowerCase();
        const shown = [];
        for (const label of ID_VALUES) {
            if (typed === '' || label.toLowerCase().indexOf(typed) !== -1)
                shown.push(label);
        }
        this.items = shown;
        this.at = -1;
        while (box.firstChild)
            box.removeChild(box.firstChild);
        if ( ! shown.length) {
            box.style.display = 'none';
            return;
        }
        const self = this;
        shown.forEach(function(label, k) {
            const row = document.createElement('div');
            row.className = 'jamirt-id-suggest-item';
            row.textContent = label;
            row.style.cssText = 'padding:2px 8px;cursor:pointer;white-space:nowrap;';
            row.addEventListener('mouseover', function() { self.mark(k); });
            row.addEventListener('mousedown', function(event) { event.preventDefault(); self.choose(k); });
            box.appendChild(row);
        });
        const rect = input.getBoundingClientRect();
        box.style.left = rect.left + 'px';
        box.style.top = rect.bottom + 'px';
        box.style.minWidth = Math.max(rect.width, 90) + 'px';
        box.style.display = 'block';
    },
    mark: function(k) {
        const rows = this.box ? this.box.children : [];
        for (let r = 0; r < rows.length; r++)
            rows[r].style.background = r === k ? '#cfe3f7' : '';
        this.at = k;
        if (k >= 0 && rows[k] && typeof rows[k].scrollIntoView === 'function')
            rows[k].scrollIntoView({ block: 'nearest' });
    },
    choose: function(k) {
        const input = this.input;
        if ( ! input || k < 0 || k >= this.items.length)
            return;
        input.value = this.items[k];
        input.dispatchEvent(new Event('input', { bubbles: true }));
        input.dispatchEvent(new Event('change', { bubbles: true }));
        this.hide();
    }
};

const idAttach = function(input) {
    if (input.__jamirtId)
        return;
    input.__jamirtId = true;
    input.setAttribute(ID_LIST, '1');
    input.setAttribute('autocomplete', 'off');
    input.addEventListener('focus', function() { if (ID_VALUES.length) idSuggest.show(input); });
    input.addEventListener('click', function() { if (ID_VALUES.length && idSuggest.input !== input) idSuggest.show(input); });
    input.addEventListener('input', function() { if (ID_VALUES.length) idSuggest.show(input); });
    input.addEventListener('blur', function() { setTimeout(function() { if (idSuggest.input === input) idSuggest.hide(); }, 120); });
    input.addEventListener('keydown', function(event) {
        if (idSuggest.input !== input)
            return;
        if (event.key === 'ArrowDown') { idSuggest.mark(Math.min(idSuggest.items.length - 1, idSuggest.at + 1)); event.preventDefault(); }
        else if (event.key === 'ArrowUp') { idSuggest.mark(Math.max(0, idSuggest.at - 1)); event.preventDefault(); }
        else if (event.key === 'Enter' && idSuggest.at >= 0) { idSuggest.choose(idSuggest.at); event.preventDefault(); }
        else if (event.key === 'Escape') { idSuggest.hide(); }
    });
};

const idWatch = function(control) {
    let element = control && (control.el || control._el || (control.$el && control.$el[0]));
    if ( ! element && control && control.$input && control.$input[0])
        element = control.$input[0];
    if ( ! element || typeof element.querySelectorAll !== 'function')
        return;
    const mark = function() {
        const found = Array.from(element.querySelectorAll('input'));
        if (element.tagName === 'INPUT')
            found.push(element);
        if (control.$input && control.$input[0] && found.indexOf(control.$input[0]) < 0)
            found.push(control.$input[0]);
        for (const input of found) {
            const type = input.getAttribute('type');
            if (type === null || type === 'text')
                idAttach(input);
        }
    };
    mark();
    if ( ! control.__jamirtIdWatch && typeof MutationObserver === 'function') {
        control.__jamirtIdWatch = new MutationObserver(mark);
        control.__jamirtIdWatch.observe(element, { childList: true, subtree: true });
    }
};

const idPicker = function(ui, context, idName, boxes) {
    for (const box of boxes)
        idWatch(ui[box]);
    const name = ui[idName] ? idVariable(ui[idName]) : null;
    if (name === null || context === null || context === undefined || typeof context.requestData !== 'function') {
        idSetValues([]);
        return;
    }
    return Promise.resolve(context.requestData('column', { columnName: name, properties: ['levels'] }))
        .then(data => {
            const labels = [];
            if (data && data.columnFound !== false && Array.isArray(data.levels)) {
                for (const level of data.levels) {
                    if (level && ! (level.treatAsMissing || level.filtered) && level.label !== undefined && level.label !== null)
                        labels.push(String(level.label));
                }
            }
            idSetValues(labels);
        })
        .catch(() => idSetValues([]));
};

const EX_POP = { box: null, out: null, key: null };

const exElement = function(control) {
    let element = control && (control.el || control._el || (control.$el && control.$el[0]) || (control._$el && control._$el[0])) || null;
    if ( ! element && control && control.$input && control.$input[0])
        element = control.$input[0];
    if ( ! element) {
        const label = Array.from(document.querySelectorAll('.silky-control-label, label, span, div'))
            .find(e => e.children.length === 0 && e.textContent.trim() === 'Examinee to plot');
        let node = label;
        for (let i = 0; node && i < 4; i++, node = node.parentElement) {
            const found = node.querySelector('input[type=text], input:not([type])');
            if (found) { element = found; break; }
        }
    }
    return element;
};

const exClosePopup = function() {
    if (EX_POP.box && EX_POP.box.parentNode)
        EX_POP.box.parentNode.removeChild(EX_POP.box);
    if (EX_POP.out)
        document.removeEventListener('mousedown', EX_POP.out, true);
    if (EX_POP.key)
        document.removeEventListener('keydown', EX_POP.key, true);
    EX_POP.box = EX_POP.out = EX_POP.key = null;
};

const exOpenPopup = function(ui, anchor) {
    exClosePopup();
    const box = document.createElement('div');
    box.className = 'jamirt-examinee';
    box.style.cssText = 'position:fixed;z-index:100001;width:230px;display:flex;flex-direction:column;box-sizing:border-box;background:#fff;color:#000;' +
        'border:1px solid #999;border-radius:3px;box-shadow:0 3px 10px rgba(0,0,0,0.3);padding:8px;font-size:90%;';
    const head = document.createElement('div');
    head.textContent = 'Examinee to plot';
    head.style.cssText = 'font-weight:bold;margin-bottom:6px;';
    const search = document.createElement('input');
    search.type = 'text';
    search.className = 'jamirt-examinee-search';
    search.setAttribute('autocomplete', 'off');
    search.style.cssText = 'box-sizing:border-box;width:100%;margin-bottom:6px;';
    const list = document.createElement('div');
    list.className = 'jamirt-examinee-list';
    list.style.cssText = 'overflow-y:auto;max-height:240px;border:1px solid #ddd;';
    box.appendChild(head);
    box.appendChild(search);
    box.appendChild(list);
    document.body.appendChild(box);
    let current = '';
    try { current = String(ui.examinee_value.value() || ''); } catch (e) {}
    const choose = function(label) {
        try { ui.examinee_value.setValue(label); } catch (e) {}
        exClosePopup();
    };
    const draw = function() {
        const typed = search.value.toLowerCase();
        while (list.firstChild)
            list.removeChild(list.firstChild);
        if (ID_VALUES.length === 0) {
            const note = document.createElement('div');
            note.className = 'jamirt-examinee-note';
            note.textContent = 'Type the ID and press Enter.';
            note.style.cssText = 'padding:4px 6px;color:#555;white-space:normal;';
            list.appendChild(note);
        }
        for (const label of ID_VALUES) {
            if (typed !== '' && label.toLowerCase().indexOf(typed) === -1)
                continue;
            const row = document.createElement('div');
            row.className = 'jamirt-examinee-row';
            row.textContent = label;
            row.style.cssText = 'padding:1px 6px;cursor:pointer;white-space:nowrap;' + (label === current ? 'background:#cfe3f7;' : '');
            row.addEventListener('mouseenter', function() { row.style.background = '#e4eef8'; });
            row.addEventListener('mouseleave', function() { row.style.background = label === current ? '#cfe3f7' : ''; });
            row.addEventListener('mousedown', function(event) { event.preventDefault(); choose(label); });
            list.appendChild(row);
        }
    };
    search.addEventListener('input', draw);
    search.addEventListener('keydown', function(event) {
        const typed = search.value.trim();
        if (event.key === 'Enter' && typed !== '') {
            choose(typed);
            event.preventDefault();
        }
    });
    draw();
    const rect = anchor.getBoundingClientRect();
    box.style.left = Math.max(4, Math.min(rect.left, window.innerWidth - 230 - 8)) + 'px';
    box.style.top = (rect.bottom + 4) + 'px';
    EX_POP.box = box;
    EX_POP.out = function(event) {
        if (box.contains(event.target) || anchor.contains(event.target))
            return;
        exClosePopup();
    };
    EX_POP.key = function(event) { if (event.key === 'Escape') exClosePopup(); };
    document.addEventListener('mousedown', EX_POP.out, true);
    document.addEventListener('keydown', EX_POP.key, true);
    search.focus();
};

const exDecorate = function(ui, context) {
    const control = ui.examinee_value;
    const element = exElement(control);
    if ( ! element || typeof element.querySelector !== 'function')
        return null;
    let input = element.tagName === 'INPUT' ? element : element.querySelector('input');
    if ( ! input && control.$input && control.$input[0])
        input = control.$input[0];
    if ( ! input || ! input.parentNode)
        return null;
    const holder = input.parentNode;
    let button = holder.querySelector('.jamirt-examinee-button');
    if ( ! button) {
        button = document.createElement('button');
        button.type = 'button';
        button.className = 'jamirt-examinee-button';
        button.setAttribute('title', 'Choose the examinee');
        button.setAttribute('aria-label', 'Choose the examinee');
        button.style.cssText = 'display:inline-flex;align-items:center;justify-content:center;vertical-align:middle;margin:0 0 0 6px;padding:1px 6px;' +
            'border:1px solid #B0B0B0;border-radius:0;background:#D8D8D8;color:#333;cursor:pointer;font-size:11px;line-height:16px;box-shadow:none;';
        button.textContent = '\u25BE';
        button.addEventListener('mouseenter', function() { button.style.background = '#C9C9C9'; });
        button.addEventListener('mouseleave', function() { button.style.background = '#D8D8D8'; });
        button.addEventListener('click', function(event) {
            event.stopPropagation();
            if (EX_POP.box) { exClosePopup(); return; }
            Promise.resolve(ID_VALUES.length === 0 ? idPicker(ui, context, 'examinee_id', []) : null).then(function() { exOpenPopup(ui, button); });
        });
        holder.insertBefore(button, input.nextSibling);
    }
    const chosen = ui.examinee_id ? idVariable(ui.examinee_id) : null;
    button.style.display = chosen === null ? 'none' : 'inline-flex';
    return button;
};

const ALIGN = { observer: null };

const alignItemLabel = function() {
    try {
        const find = function(text) {
            return Array.from(document.querySelectorAll('label, span, div'))
                .find(e => e.children.length === 0 && e.textContent.trim() === text && e.offsetParent !== null);
        };
        const label = find('Display item name on plots');
        const target = find('Items for plots');
        if ( ! label || ! target)
            return;
        const moved = label.closest('label') || label;
        const input = moved.querySelector('input');
        moved.style.transform = '';
        const now = (input || moved).getBoundingClientRect().left;
        const delta = target.getBoundingClientRect().left - now;
        if (delta > 1)
            moved.style.transform = 'translateX(' + delta + 'px)';
    }
    catch (e) {
    }
};

const alignWatch = function() {
    alignItemLabel();
    if (ALIGN.observer || typeof ResizeObserver !== 'function')
        return;
    ALIGN.observer = new ResizeObserver(function() { alignItemLabel(); });
    ALIGN.observer.observe(document.body);
    const label = Array.from(document.querySelectorAll('label, span, div')).find(e => e.children.length === 0 && e.textContent.trim() === 'Items for plots');
    if (label)
        ALIGN.observer.observe(label);
};



const MD_DIMS = 10;

const mdRotationGroups = [
    { label: 'Orthogonal', models: ['varimax', 'quartimax'] },
    { label: 'Oblique', models: ['oblimin', 'promax', 'quartimin', 'simplimax'] }
];

const mdConfirmatory = function(ui) {
    return controlValue(ui.approach_confirmatory) === true;
};

const mdBox = function(ui, k) {
    const control = ui['dim' + k];
    const value = control ? parsRows(control) : [];
    return value;
};

const mdActive = function(ui) {
    const out = [];
    for (let k = 1; k <= MD_DIMS; k++)
        if (mdBox(ui, k).length > 0)
            out.push(k);
    return out;
};

const mdName = function(ui, k) {
    const control = ui['dim_name' + k];
    const value = control ? controlValue(control) : undefined;
    return (typeof value === 'string' && value.trim() !== '') ? value.trim() : 'Dimension ' + k;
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


const MD_BOX_HEIGHT = 200;
const MD_MIN_BOXES = 2;

const mdElement = function(cell) {
    return cell ? (cell.tagName ? cell : (cell.el || (cell.$el && cell.$el[0]))) : null;
};

const mdCells = function(grid, k) {
    const top = grid.getRow(2 * k) || [];
    const bottom = grid.getRow(2 * k + 1) || [];
    return { label: top[2], arrow: bottom[1], list: bottom[2] };
};

const mdSupplierGrid = function(ui) {
    const element = ui.dim1 && (ui.dim1.el || (ui.dim1.$el && ui.dim1.$el[0]));
    return element && element.closest ? element.closest('jmv-suppliergrid') : null;
};

const mdSuperbox = function(ui) {
    const grid = mdSupplierGrid(ui);
    if ( ! grid || typeof grid.getRow !== 'function')
        return null;
    if (grid._jamirtBox)
        return grid._jamirtBox;
    const box = grid.ownerDocument.createElement('div');
    box.className = 'jamirt-superbox';
    box.style.cssText = 'grid-row:2;grid-column:2 / span 2;display:grid;grid-template-columns:54px minmax(0,1fr);grid-auto-rows:auto;' +
        'align-content:start;align-self:start;height:' + MD_BOX_HEIGHT + 'px;overflow-y:auto;overflow-x:hidden;box-sizing:border-box;' +
        'border:1px solid #b0b0b0;border-radius:3px;background:#f3f3f3;padding:6px 6px 2px 6px;';
    for (let k = 1; k <= MD_DIMS; k++) {
        const cells = mdCells(grid, k);
        const place = function(cell, row, column) {
            const element = mdElement(cell);
            if ( ! element)
                return;
            element.style.gridRow = String(row);
            element.style.gridColumn = String(column);
            box.appendChild(element);
        };
        place(cells.label, 2 * k - 1, 2);
        place(cells.arrow, 2 * k, 1);
        place(cells.list, 2 * k, 2);
    }
    grid.appendChild(box);
    grid._jamirtBox = box;
    return box;
};

const mdHeading = function(ui, grid, confirmatory, n) {
    const label = grid.querySelector('.silky-target-list-header');
    if ( ! label)
        return;
    let text = label.querySelector('.jamirt-heading-text');
    let button = label.querySelector('.jamirt-add-dim');
    if ( ! text) {
        const doc = label.ownerDocument;
        text = doc.createElement('span');
        text.className = 'jamirt-heading-text';
        text.textContent = label.textContent;
        label.textContent = '';
        label.style.display = 'flex';
        label.style.height = '16px';
        label.style.alignItems = 'center';
        label.style.justifyContent = 'space-between';
        label.appendChild(text);
        button = doc.createElement('button');
        button.type = 'button';
        button.className = 'jamirt-add-dim';
        button.textContent = '+';
        button.setAttribute('title', 'Add dimension');
        button.setAttribute('aria-label', 'Add dimension');
        button.style.cssText = 'width:22px;height:16px;line-height:12px;padding:0;margin:0;font:bold 13px sans-serif;color:#333;' +
            'border:1px solid #9a9a9a;border-radius:3px;background:#f2f2f2;cursor:pointer;';
        button.addEventListener('mouseenter', function() { button.style.background = '#dcdcdc'; });
        button.addEventListener('mouseleave', function() { button.style.background = '#f2f2f2'; });
        button.addEventListener('click', function(event) {
            event.preventDefault();
            const box = mdSuperbox(ui);
            if ( ! box)
                return;
            box._n = Math.min(MD_DIMS, Math.max(MD_MIN_BOXES, box._n || MD_MIN_BOXES) + 1);
            mdSyncOpen(ui);
            box.scrollTop = box.scrollHeight;
        });
        label.appendChild(button);
    }
    text.textContent = confirmatory ? 'Dimensions' : 'Items';
    button.style.display = (confirmatory && n < MD_DIMS) ? '' : 'none';
};

const mdSyncOpen = function(ui) {
    try {
        const grid = mdSupplierGrid(ui);
        if ( ! grid || typeof grid.getRow !== 'function')
            return;
        const confirmatory = mdConfirmatory(ui);
        const box = mdSuperbox(ui);
        if ( ! box)
            return;
        let n = Math.max(MD_MIN_BOXES, box._n || MD_MIN_BOXES);
        for (let k = MD_DIMS; k >= 1; k--) {
            if (mdBox(ui, k).length > 0) {
                n = Math.max(n, k);
                break;
            }
        }
        box._n = n;
        const show = function(cell, visible) {
            if ( ! cell || typeof cell.setVisibility !== 'function')
                return;
            if (cell.visible() !== visible)
                cell.setVisibility(visible, true);
            const element = mdElement(cell);
            if (element)
                element.style.display = visible ? '' : 'none';
        };
        box.style.display = confirmatory ? 'grid' : 'none';
        const items = mdCells(grid, 0);
        show(items.label, true);
        show(items.arrow, ! confirmatory);
        show(items.list, ! confirmatory);
        const itemsList = mdElement(items.list);
        if (itemsList)
            itemsList.style.height = MD_BOX_HEIGHT + 'px';
        for (let k = 1; k <= MD_DIMS; k++) {
            const cells = mdCells(grid, k);
            const visible = confirmatory && k <= n;
            show(cells.label, visible);
            show(cells.arrow, visible);
            show(cells.list, visible);
        }
        mdHeading(ui, grid, confirmatory, n);
        const supplier = grid.querySelector('.silky-variable-supplier');
        if (supplier)
            supplier.style.maxHeight = MD_BOX_HEIGHT + 'px';
    }
    catch (e) {
    }
};

const mdArrangeCor = function(table, headings, enabled) {
    try {
        const shown = headings.length;
        const element = table.el || (table.$el && table.$el[0]);
        if (element && typeof element.querySelectorAll === 'function') {
            for (const header of element.querySelectorAll('.silky-option-list-header')) {
                const index = parseInt(header.getAttribute('data-index'));
                if (isNaN(index) || index < 1 || index > MD_DIMS - 1)
                    continue;
                if (index <= shown) {
                    header.textContent = headings[index - 1];
                    header.setAttribute('title', headings[index - 1]);
                    header.style.overflow = 'hidden';
                    header.style.textOverflow = 'ellipsis';
                    header.style.fontWeight = 'normal';
                }
            }
        }
        const grid = table.el;
        if ( ! grid || typeof grid.getRow !== 'function' || typeof grid.setStretchFactor !== 'function')
            return;
        for (let row = 0; ; row++) {
            const cells = grid.getRow(row);
            if ( ! cells)
                break;
            for (let column = 1; column < cells.length; column++) {
                const cell = cells[column];
                if ( ! cell || typeof cell.setVisibility !== 'function')
                    continue;
                const visible = column <= shown;
                if (cell.visible() !== visible)
                    cell.setVisibility(visible, true);
                if (cell.$el && cell.$el.css)
                    cell.$el.css('display', visible ? '' : 'none');
            }
        }
        for (let column = 1; column <= MD_DIMS - 1; column++)
            grid.setStretchFactor(column, column <= shown ? 1 : 0, true);
        if (typeof table.applyToItems === 'function') {
            table.applyToItems(0, (item, index, column) => {
                if ( ! item || typeof item.setPropertyValue !== 'function' || column === undefined || column < 1)
                    return;
                try {
                    item.setPropertyValue('enable', enabled && column <= index + 1);
                }
                catch (e) {
                }
            });
        }
    }
    catch (e) {
    }
};

const mdSyncCorTable = function(ui, name, enabled) {
    const table = ui[name];
    if ( ! table || typeof table.setValue !== 'function')
        return;
    let names = mdNames(ui);
    if (names.length < 2)
        names = mdConfirmatory(ui) ? [mdName(ui, 1), mdName(ui, 2)] : ['Dimension 1', 'Dimension 2'];
    const D = names.length;
    const current = parsRows(table);
    const rows = [];
    for (let i = 1; i < D; i++) {
        const old = current[i - 1] || {};
        const row = { dim: names[i] };
        for (let j = 1; j < MD_DIMS; j++)
            row['c' + j] = (j <= i && typeof old['c' + j] === 'string') ? old['c' + j] : (j <= i && name === 'cor_values' ? '0' : '');
        rows.push(row);
    }
    const same = rows.length === current.length && rows.every((row, i) => {
        const old = current[i];
        if ( ! old || old.dim !== row.dim)
            return false;
        for (let j = 1; j < MD_DIMS; j++)
            if ((old['c' + j] || '') !== row['c' + j])
                return false;
        return true;
    });
    if ( ! same)
        table.setValue(rows);
    parsScrollable(table);
    mdArrangeCor(table, names.slice(0, Math.max(0, D - 1)), enabled);
};

const mdSyncCor = function(ui) {
    mdSyncCorTable(ui, 'cor_values', controlValue(ui.cor_mode_fixed) === true && mdConfirmatory(ui));
    if (ui.cmp_cor_values)
        mdSyncCorTable(ui, 'cmp_cor_values', mdConfirmatory(ui));
};

const mdTitles = function(ui) {
    try {
        const grid = mdSupplierGrid(ui);
        if ( ! grid)
            return;
        const labels = grid.querySelectorAll('.silky-target-list-header');
        for (let k = 1; k <= MD_DIMS; k++) {
            const label = labels[k];
            if ( ! label || label.getAttribute('data-jamirt-title') === 'on')
                continue;
            label.setAttribute('data-jamirt-title', 'on');
            const input = label.ownerDocument.createElement('input');
            input.type = 'text';
            input.value = mdName(ui, k);
            input.className = 'jamirt-dim-title';
            input.style.cssText = 'border:1px solid #a8a8a8;background:#fff;font:inherit;color:inherit;width:100%;box-sizing:border-box;' +
                'padding:1px 5px;margin:0 0 2px 0;border-radius:3px;';
            input.setAttribute('title', 'Click to rename the dimension');
            input.addEventListener('mouseenter', function() { if (input !== input.ownerDocument.activeElement) input.style.borderColor = '#666'; });
            input.addEventListener('mouseleave', function() { if (input !== input.ownerDocument.activeElement) input.style.borderColor = '#a8a8a8'; });
            input.addEventListener('focus', function() { input.style.borderColor = '#2f6fd0'; input.style.boxShadow = '0 0 0 1px #2f6fd0'; });
            input.addEventListener('blur', function() {
                input.style.borderColor = '#a8a8a8';
                input.style.boxShadow = 'none';
                const control = ui['dim_name' + k];
                if (control && controlValue(control) !== input.value)
                    control.setValue(input.value);
                mdSyncCor(ui);
            });
            input.addEventListener('keydown', function(event) { if (event.key === 'Enter') input.blur(); });
            label.textContent = '';
            label.appendChild(input);
        }
    }
    catch (e) {
    }
};


const MD_SLIDERS = [['view_az', -37.5, -180, 180], ['view_el', 30, -90, 90]];

const mdAngle = function(control, fallback) {
    const value = Number(String(controlValue(control)).replace(',', '.'));
    return isFinite(value) ? value : fallback;
};

const mdSliders = function(ui) {
    let done = true;
    try {
        MD_SLIDERS.forEach(function(entry, i) {
            const control = ui[entry[0]];
            if ( ! control)
                return;
            const label = control.$label && control.$label[0];
            const input = control.$input && control.$input[0];
            const labelCell = label && label.closest ? label.closest('jmv-layoutcell') : null;
            const inputCell = input && input.closest ? input.closest('jmv-layoutcell') : null;
            if ( ! labelCell || ! inputCell) {
                done = false;
                return;
            }
            let slider = labelCell.querySelector('input.jamirt-slider');
            if ( ! slider) {
                slider = labelCell.ownerDocument.createElement('input');
                slider.type = 'range';
                slider.min = String(entry[2]);
                slider.max = String(entry[3]);
                slider.step = '0.5';
                slider.className = 'jamirt-slider';
                slider.setAttribute('aria-label', label.textContent);
                slider.style.cssText = 'display:block;width:100%;min-width:200px;margin:2px 0 6px 0;padding:0;cursor:pointer;';
                slider.addEventListener('input', function() {
                    const box = control.$input && control.$input[0];
                    if (box)
                        box.value = slider.value;
                });
                slider.addEventListener('change', function() {
                    const value = Number(slider.value);
                    if (mdAngle(control, entry[1]) !== value)
                        control.setValue(value);
                });
                labelCell.style.flexDirection = 'column';
                labelCell.style.alignItems = 'flex-start';
                labelCell.style.gridColumn = '1 / span 2';
                labelCell.appendChild(slider);
            }
            if ( ! labelCell.contains(input)) {
                const holder = input.closest('.silky-option-text-input') || input.parentElement;
                labelCell.appendChild(holder && holder !== inputCell && inputCell.contains(holder) ? holder : input);
                inputCell.style.display = 'none';
                input.style.width = '64px';
                input.style.minWidth = '64px';
            }
            const value = mdAngle(control, entry[1]);
            if (Number(slider.value) !== value)
                slider.value = String(Math.max(entry[2], Math.min(entry[3], value)));
        });
    }
    catch (e) {
    }
    if (done) {
        mdResetButton(ui);
        mdCenterSync(ui);
    }
    return done;
};

const mdResetButton = function(ui) {
    try {
        const control = ui.view_el;
        const label = control && control.$label && control.$label[0];
        const cell = label && label.closest ? label.closest('jmv-layoutcell') : null;
        if ( ! cell || cell.querySelector('.jamirt-rot-reset'))
            return;
        const button = cell.ownerDocument.createElement('button');
        button.type = 'button';
        button.className = 'jamirt-rot-reset';
        button.textContent = 'Return to default';
        button.setAttribute('title', 'Put the viewing angle back to its default values');
        button.style.cssText = 'margin:6px 0 2px 0;padding:2px 10px;font:inherit;color:#333;border:1px solid #9a9a9a;border-radius:3px;' +
            'background:#f2f2f2;cursor:pointer;align-self:flex-start;';
        button.addEventListener('mouseenter', function() { button.style.background = '#dcdcdc'; });
        button.addEventListener('mouseleave', function() { button.style.background = '#f2f2f2'; });
        button.addEventListener('click', function(event) {
            event.preventDefault();
            MD_SLIDERS.forEach(function(entry) {
                const box = ui[entry[0]];
                if (box && mdAngle(box, entry[1]) !== entry[1])
                    box.setValue(entry[1]);
            });
            mdSliders(ui);
        });
        const row = cell.ownerDocument.createElement('div');
        row.className = 'jamirt-rot-row';
        row.style.cssText = 'display:grid;grid-template-columns:auto minmax(0,1fr);column-gap:6px;row-gap:2px;align-items:center;' +
            'width:100%;margin:6px 0 2px 0;';
        button.style.margin = '0';
        button.style.padding = '2px 6px';
        const centerLabel = cell.ownerDocument.createElement('label');
        centerLabel.textContent = 'Center on dimension:';
        centerLabel.style.cssText = 'grid-column:2;grid-row:1;min-width:0;';
        const select = cell.ownerDocument.createElement('select');
        select.className = 'jamirt-rot-center';
        select.setAttribute('aria-label', 'Center on dimension');
        select.style.cssText = 'font:inherit;width:100%;max-width:160px;grid-column:2;grid-row:2;align-self:center;';
        button.style.gridColumn = '1';
        button.style.gridRow = '2';
        button.style.alignSelf = 'center';
        row.appendChild(centerLabel);
        row.appendChild(button);
        row.appendChild(select);
        select.addEventListener('change', function() {
            const k = parseInt(select.value);
            if (isNaN(k))
                return;
            const target = MD_CENTER(k);
            select.dataset.pending = JSON.stringify({ target: target, time: Date.now() });
            MD_SLIDERS.forEach(function(entry, i) {
                const box = ui[entry[0]];
                if (box && mdAngle(box, entry[1]) !== target[i])
                    box.setValue(target[i]);
            });
            mdSliders(ui);
        });
        cell.appendChild(row);
        mdCenterSync(ui);
    }
    catch (e) {
    }
};

const MD_CENTER = function(k) { return k === 1 ? [0, 0] : [90, 0]; };

const mdCenterSync = function(ui) {
    try {
        const control = ui.view_el;
        const label = control && control.$label && control.$label[0];
        const cell = label && label.closest ? label.closest('jmv-layoutcell') : null;
        const select = cell && cell.querySelector('select.jamirt-rot-center');
        if ( ! select)
            return;
        const names = mdNames(ui);
        const wanted = [''].concat(names);
        const have = Array.from(select.options).map(o => o.textContent);
        if (have.join('\n') !== wanted.join('\n')) {
            const keep = select.value;
            select.innerHTML = '';
            wanted.forEach(function(name, i) {
                const option = select.ownerDocument.createElement('option');
                option.value = i === 0 ? '' : String(i);
                option.textContent = name;
                select.appendChild(option);
            });
            select.value = parseInt(keep) <= names.length ? keep : '';
        }
        const k = parseInt(select.value);
        if ( ! isNaN(k)) {
            const target = MD_CENTER(k);
            const now = MD_SLIDERS.map(entry => mdAngle(ui[entry[0]], entry[1]));
            const at = ! now.some((v, i) => v !== target[i]);
            let pending = null;
            try { pending = select.dataset.pending ? JSON.parse(select.dataset.pending) : null; } catch (e) { pending = null; }
            const waiting = pending && Date.now() - pending.time < 5000 && pending.target.join() === target.join();
            if (at)
                delete select.dataset.pending;
            else if ( ! waiting) {
                delete select.dataset.pending;
                select.value = '';
            }
        }
    }
    catch (e) {
    }
};

const mdControlCell = function(control) {
    if ( ! control)
        return null;
    let element = control.el || control._el || (control.$el && control.$el[0]) || null;
    if ( ! element && control.$input && control.$input[0])
        element = control.$input[0];
    if ( ! element && control.$label && control.$label[0])
        element = control.$label[0];
    if ( ! element || ! element.closest)
        return null;
    return element.closest('jmv-layoutcell') || element;
};

const mdSyncSaves = function(ui) {
    try {
        const names = mdNames(ui);
        for (let k = 1; k <= MD_DIMS; k++) {
            const control = ui['save_dim' + k];
            if ( ! control)
                continue;
            const visible = k <= names.length;
            try {
                if (visible && typeof control.setPropertyValue === 'function')
                    control.setPropertyValue('label', names[k - 1]);
            }
            catch (e) {
            }
            const cell = mdControlCell(control);
            if (cell && cell.style)
                cell.style.display = visible ? '' : 'none';
        }
    }
    catch (e) {
    }
};

const PD_ORDER = [];
const mdSyncPlotDims = function(ui) {
    try {
        const names = mdNames(ui);
        const D = names.length;
        const set = function(name, value) { const c = ui[name]; if (c && controlValue(c) !== value) c.setValue(value); };
        set('md_more2', D > 2);
        set('md_dim23', D === 2 || D === 3);
        for (let k = 1; k <= MD_DIMS; k++) {
            ['pd_inc', 'pd_fix', 'pd_var', 'pd_fixv', 'bl_cutoff'].forEach(function(role) {
                const control = ui[role + k];
                if ( ! control)
                    return;
                const visible = k <= D;
                if (visible && role !== 'pd_fixv') {
                    try { control.setPropertyValue('label', names[k - 1] + (role === 'bl_cutoff' ? ':' : '')); } catch (e) { }
                }
                const cell = mdControlCell(control);
                if (cell && cell.style)
                    cell.style.display = visible ? '' : 'none';
                const label = control.$label && control.$label[0];
                const labelCell = label && label.closest ? label.closest('jmv-layoutcell') : null;
                if (labelCell && labelCell !== cell)
                    labelCell.style.display = visible ? '' : 'none';
            });
        }
    }
    catch (e) {
    }
};

const mdPdInclude = function(ui) {
    try {
        const ticked = [];
        for (let k = 1; k <= MD_DIMS; k++)
            if (ui['pd_inc' + k] && controlValue(ui['pd_inc' + k]) === true)
                ticked.push(k);
        for (let i = PD_ORDER.length - 1; i >= 0; i--)
            if (ticked.indexOf(PD_ORDER[i]) < 0)
                PD_ORDER.splice(i, 1);
        ticked.forEach(function(k) { if (PD_ORDER.indexOf(k) < 0) PD_ORDER.push(k); });
        while (PD_ORDER.length > 2) {
            const k = PD_ORDER.shift();
            ui['pd_inc' + k].setValue(false);
        }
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
    const out = [];
    for (let i = 1; i < D; i++) {
        const row = rows[i - 1] || {};
        for (let j = 1; j <= i; j++)
            out.push(mdCell(row['c' + j]));
    }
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

const mdUpdate = function(ui) {
    mdSyncOpen(ui);
    mdSyncCor(ui);
    mdTitles(ui);
    mdSliders(ui);
    mdSyncSaves(ui); mdSyncPlotDims(ui);
    mdCmpSync(ui);
    setTimeout(function() { mdSyncOpen(ui); mdSyncCor(ui); mdTitles(ui); mdSliders(ui); mdSyncSaves(ui); mdSyncPlotDims(ui); mdCmpSync(ui); }, 400);
    let tries = 0;
    const timer = setInterval(function() {
        tries++;
        const done = mdSliders(ui);
        mdSyncSaves(ui); mdSyncPlotDims(ui);
        if (done || tries > 1200)
            clearInterval(timer);
    }, 500);
};

const events = {

    onChange_dims: function(ui) {
        fillSuppliers(ui, this);
        mdSyncOpen(ui);
        mdSyncCor(ui);
        mdTitles(ui);
        mdSyncSaves(ui); mdSyncPlotDims(ui);
        mdCmpSync(ui);
    },

    onChange_rot: function(ui) {
        mdSliders(ui);
    },

    onChange_pd: function(ui) {
        mdPdInclude(ui);
    },

    onChange_cmp: function(ui) {
        mdCmpSync(ui);
    },

    onChange_approach: function(ui) {
        fillSuppliers(ui, this);
        mdSyncOpen(ui);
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

    onChange_rotation: function(ui) {
    },

    onChange_md_base: function(ui) {
        clearDisabled(ui);
    },


    onChange_examinee_id: function(ui) {
        const context = this;
        const button = exDecorate(ui, context);
        const chosen = ui.examinee_id ? idVariable(ui.examinee_id) : null;
        Promise.resolve(idPicker(ui, context, 'examinee_id', [])).then(function() {
            if (chosen !== null && button)
                exOpenPopup(ui, button);
        });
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
        infoWatchAll(ui);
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
        clearDisabled(ui);
        updateFacet(ui);
        updateVariants(ui);
        updateAltModels(ui);
        parsUpdate(ui, this, true);
        updatePersonFit(ui, true);
        updateLatentLock(ui);
        updateEmpMethod(ui);
    },

    onChange_nn_itemtype: function(ui) {
        keySyncRows(ui);
        keyApplyEnable(ui);
        if (nnNestedOn(ui))
            openBox(ui.key_box);
    },

    onChange_parameterization: function(ui) {
        parsUpdate(ui, this, true);
    },

    onChange_restrict_grsm: function(ui) {
        updateVariants(ui);
        updatePersonFit(ui, true);
    },

    onChange_restrict_rsm: function(ui) {
        clearDisabled(ui);
        if (isTicked(ui.restrict_rsm) && isTicked(ui.restrict_pcm))
            ui.restrict_pcm.setValue(false);
        updateVariants(ui);
        updatePersonFit(ui, true);
    },

    onChange_restrict_pcm: function(ui) {
        clearDisabled(ui);
        if (isTicked(ui.restrict_pcm) && isTicked(ui.restrict_rsm))
            ui.restrict_rsm.setValue(false);
        updateVariants(ui);
        updatePersonFit(ui, true);
    },

    onChange_restrict_gum: function(ui) {
        updateVariants(ui);
        updatePersonFit(ui, true);
    },

    onChange_restrict_hcm: function(ui) {
        updateVariants(ui);
        updatePersonFit(ui, true);
    },

    onChange_pars_ncat: function(ui) {
        parsUpdate(ui, this, false);
    },

    onChange_asymptote: function(ui) {
        clearDisabled(ui);
        updateAltModels(ui);
        parsUpdate(ui, this, false);
        updatePersonFit(ui, true);
    },

    onChange_use_fixed: function(ui) {
        clearDisabled(ui);
        if (isTicked(ui.use_fixed) && isTicked(ui.use_theta))
            ui.use_theta.setValue(false);
        if (isTicked(ui.use_fixed) && isTicked(ui.use_nested))
            ui.use_nested.setValue(false);
        parsUpdate(ui, this, false);
        updatePersonFit(ui, true);
        updateFitBoxes(ui);
    },

    onChange_fixed_mode: function(ui) {
        clearDisabled(ui);
        updatePersonFit(ui, true);
        updateFitBoxes(ui);
    },

    onChange_use_nested: function(ui) {
        clearDisabled(ui);
        if (isTicked(ui.use_nested) && isTicked(ui.use_fixed))
            ui.use_fixed.setValue(false);
        parsUpdate(ui, this, false);
        updatePersonFit(ui, true);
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
        exDecorate(ui, this);
        updateItemLabel(ui);
        alignWatch();
        addModelHeadings(ui.itemtype);
        addModelHeadings(ui.nn_itemtype);
        addModelHeadings(ui.rotation, mdRotationGroups);
        mdUpdate(ui);
        migrateAsymptotes(ui);
        updateVariants(ui);
        updateAltModels(ui);
        openTickedBoxes(ui);
        updateThetaBoxes(ui);
        parsUpdate(ui, this, false, false);
        updatePersonFit(ui, false);
        updateGuessScores(ui);
        updatePalette(ui);
        updateFitBoxes(ui);
        updateEmpMethod(ui);
        tightenRadioGroups(ui);
        tightenSections(ui);
        alignGroupBox(ui);
        fitNumberBoxes(ui);
        allowCommaDecimals(ui);
        setTimeout(function() { tightenSections(ui); alignGroupBox(ui); fitNumberBoxes(ui); allowCommaDecimals(ui); }, 400);
        watchTableHeaders(ui);
        infoWatchAll(ui);
    },

    onChange_guttman_palette: function(ui) {
        updatePalette(ui);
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
        updatePersonFit(ui, false);
    },

    onChange_aberrant_flag: function(ui) {
        updatePersonFit(ui, false);
    },

    onChange_person_fit: function(ui) {
        updatePersonFit(ui, false);
    },

    onChange_pf_stat: function(ui) {
        updatePersonFit(ui, false);
    },

    onChange_flag_rule: function(ui) {
        updatePersonFit(ui, false);
    },

    onChange_guess_adv: function(ui) {
        updateGuessScores(ui);
    },

    onChange_guess_mode: function(ui) {
        updateGuessScores(ui);
    }
};

module.exports = events;
