
const helpers = function(context) {
    return (typeof utils !== 'undefined') ? utils : context;
};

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
        if (sync !== false) {
            keySyncRows(ui);
            desSyncRows(ui);
        }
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

const keyColumnNames = ['key', 'key2', 'key3', 'key4', 'key5', 'key6', 'key7', 'key8'];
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

const keyArrangeColumns = function(table, on) {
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
        keyPlaceSpanner(table, on !== false);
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
    keyRecount(ui);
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
    keyArrangeColumns(table, on);
    keySetPerGroupEnable(ui, on);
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

const KEY_SPAN_TEXT = 'Correct answer for group:';
const keySpanRoom = 22;
const keyPlaceSpanner = function(table, on) {
    try {
        const grid = table.el;
        if ( ! grid || typeof grid.querySelectorAll !== 'function')
            return;
        if ( ! keyPerGroupOn) {
            for (const old of grid.querySelectorAll('.jamirt-key-span'))
                old.remove();
            for (const header of grid.querySelectorAll('.silky-option-list-header')) {
                if (header.parentElement)
                    header.parentElement.style.paddingTop = '';
            }
            for (const input of grid.querySelectorAll('input.silky-option-text-input')) {
                input.style.width = '3.4em';
                input.style.minWidth = '0';
            }
            return;
        }
        const found = [];
        for (const header of grid.querySelectorAll('.silky-option-list-header')) {
            const index = parseInt(header.getAttribute('data-index'));
            const cell = header.parentElement;
            if ( ! cell || isNaN(index))
                continue;
            cell.style.paddingTop = keySpanRoom + 'px';
            found.push({ index: index, cell: cell });
        }
        for (const input of grid.querySelectorAll('input.silky-option-text-input')) {
            input.style.width = '3.4em';
            input.style.minWidth = '0';
        }
        for (const old of grid.querySelectorAll('.jamirt-key-span'))
            old.remove();
        const shown = found.filter(f => f.index >= 1 && f.index <= keyShown && f.cell.getBoundingClientRect().width > 0)
            .sort((a, b) => a.index - b.index);
        if (shown.length === 0)
            return;
        const box = grid.getBoundingClientRect();
        const first = shown[0].cell.getBoundingClientRect();
        const last = shown[shown.length - 1].cell.getBoundingClientRect();
        const span = document.createElement('div');
        span.className = 'jamirt-key-span';
        span.textContent = KEY_SPAN_TEXT;
        span.style.cssText = 'position:absolute;top:2px;box-sizing:border-box;z-index:12;height:' + (keySpanRoom - 4) + 'px;line-height:' + (keySpanRoom - 4) +
            'px;text-align:center;white-space:nowrap;overflow:hidden;text-overflow:ellipsis;pointer-events:none;border-bottom:1px solid currentColor;' +
            'left:' + Math.round(first.left - box.left + grid.scrollLeft) + 'px;width:' + Math.max(0, Math.round(last.right - first.left)) +
            'px;opacity:' + (on ? '1' : '0.5');
        grid.appendChild(span);
        if ( ! grid.__jamirtKeyObserver && typeof ResizeObserver === 'function') {
            grid.__jamirtKeyObserver = new ResizeObserver(() => {
                if (grid.__jamirtKeyBusy)
                    return;
                grid.__jamirtKeyBusy = true;
                setTimeout(() => { grid.__jamirtKeyBusy = false; keyPlaceSpanner(table, grid.__jamirtKeyOn); }, 30);
            });
            grid.__jamirtKeyObserver.observe(grid);
        }
        grid.__jamirtKeyOn = on;
    }
    catch (e) {
    }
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

let difGroupRequest = 0;

let keyLabels = [];
let keyPerGroupOn = false;

const keyRecount = function(ui) {
    keyPerGroupOn = isTicked(ui.key_per_group);
    if (keyPerGroupOn) {
        keyHeadings = keyLabels.slice(0, keyColumnNames.length);
        keyShown = Math.max(1, Math.min(keyLabels.length, keyColumnNames.length));
    }
    else {
        keyHeadings = ['Correct answer'];
        keyShown = 1;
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

const keySetGroups = function(ui, labels) {
    keyLabels = labels;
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
        const request = ++difGroupRequest;
        const set = function(two) {
            if (request !== difGroupRequest)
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
                if (request === difGroupRequest)
                    keySetGroups(ui, labels);
            })
            .catch(() => { set(true); keySetGroups(ui, []); });
    }
    catch (e) {
    }
};


const DES_VARS = 3;
const DES_MAX = 8;
const DES_ROOM = 26;
const DES_PLUS = 92;
const desKey = function(k, g) {
    return 'v' + k + '_' + g;
};
const DES_KEYS = (function() {
    const keys = [];
    for (let k = 1; k <= DES_VARS; k++)
        for (let g = 1; g <= DES_MAX; g++)
            keys.push(desKey(k, g));
    return keys;
})();

const desText = function(value) {
    return (typeof value === 'string') ? value : (typeof value === 'number' ? String(value) : '');
};

let desPerGroupOn = false;
const desGroupCount = function() {
    return (desPerGroupOn && Array.isArray(keyLabels) && keyLabels.length >= 2) ? Math.min(keyLabels.length, DES_MAX) : 1;
};
const desReadPerGroup = function(ui) {
    const control = ui.des_per_group;
    desPerGroupOn = !! (control && controlValue(control) === true);
};
const DES_SUB = 18;
const desRoom = function() {
    return DES_ROOM + (desGroupCount() > 1 ? DES_SUB : 0);
};

const DES_TYPES = ['nominal', 'ordinal', 'scale'];
const DES_TYPE_LABEL = { nominal: 'Nominal', ordinal: 'Ordinal', scale: 'Continuous' };
const DES_TYPE_COLOR = { nominal: '#226ddd', ordinal: '#4482e2', scale: '#cd8500' };

const DES_ICONS = {"nominal": "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"16\" height=\"16\" viewBox=\"0 0 40 40\" style=\"display:block\"><g stroke-width=\"1.8\"><path d=\"m19.635 31.565c1.6531-2.6323 1.9052-6.0208 0.44402-8.9458-0.10083-0.20255-0.20697-0.40422-0.32461-0.60058-0.13091-0.22201-0.2742-0.43341-0.42102-0.6395-1.8804-2.6367-4.9567-4.005-8.0348-3.806-1.3957 0.09111-2.7915 0.50151-4.0767 1.2657-4.3385 2.5836-5.7625 8.194-3.1789 12.532 2.5827 4.3402 8.194 5.7625 12.532 3.1807 1.2869-0.76598 2.3147-1.8 3.0604-2.9861z\" stroke=\"#226ddd\" fill=\"#a9c6f2\"/><path d=\"m35.876 31.565c1.6531-2.6323 1.9052-6.0208 0.44402-8.9458-0.10083-0.20255-0.20697-0.40422-0.32461-0.60058-0.13091-0.22201-0.2742-0.43341-0.42102-0.6395-1.8804-2.6367-4.9567-4.005-8.0348-3.806-1.3957 0.09111-2.7915 0.50151-4.0767 1.2657-4.3385 2.5836-5.7625 8.194-3.1789 12.532 2.5827 4.3402 8.194 5.7625 12.532 3.1807 1.287-0.76598 2.3147-1.8 3.0604-2.9861z\" stroke=\"#226ddd\" fill=\"#6b9de8\"/><path d=\"m27.837 17.75c1.653-2.632 1.905-6.02 0.444-8.9455-0.101-0.2026-0.207-0.4042-0.324-0.6006-0.131-0.222-0.275-0.4334-0.421-0.6395-1.881-2.6367-4.957-4.005-8.035-3.806-1.396 0.0911-2.792 0.5015-4.077 1.2657-4.338 2.5837-5.7624 8.1939-3.179 12.532 2.5827 4.3402 8.194 5.7625 12.532 3.1807 1.2869-0.76598 2.3147-1.8 3.0604-2.9861z\" stroke=\"#bf7c00\" fill=\"#f1bf63\"/></g></svg>", "ordinal": "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"16\" height=\"16\" viewBox=\"0 0 40 40\" style=\"display:block\"><g transform=\"translate(-1.6044)\" stroke=\"#4482e2\" stroke-linecap=\"round\" fill=\"#7ba8eb\"><rect height=\"12.304\" width=\"8.0705\" y=\"23.085\" x=\"6.7261\"/><rect height=\"21.109\" width=\"8.0653\" y=\"14.217\" x=\"17.574\"/><rect height=\"29.728\" width=\"8.063\" y=\"5.3983\" x=\"28.416\"/></g></svg>", "scale": "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"16\" height=\"16\" viewBox=\"0 0 40 40\" style=\"display:block\"><rect ry=\"0\" transform=\"matrix(-.73384 -.67933 -.67933 .73384 0 0)\" height=\"33.77\" width=\"17.637\" stroke=\"#e39300\" y=\"-15.608\" x=\"-37.254\" stroke-width=\"1.9688\" fill=\"#f1bf63\"/><g fill-rule=\"evenodd\" stroke=\"#cd8500\" stroke-width=\"1.5\" fill=\"#f1bf63\"><path d=\"m7.3293 22.304 4.1117 4.052\"/><path d=\"m12.085 17.199 4.441 4.411\"/><path d=\"m16.78 11.695 4.8305 4.8305\"/><path d=\"m22.034 6.4219 4.322 4.1711\"/></g></svg>", "id": "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"16\" height=\"16\" viewBox=\"0 0 40 40\" style=\"display:block\"><path d=\"m16.071 33.528c6.4577-6.4687 12.929-12.935 19.394-19.4l-10.27-10.27-19.397 19.397-0.00141 0.0014 0.00138 0.0014-1e-7 10.27c3.424 0.0013 6.8488-4e-3 10.272 0z\" fill=\"#7ba8eb\" stroke=\"#4482e2\" stroke-linecap=\"round\" stroke-linejoin=\"round\"/></svg>"};
const desTypeIcon = function(type) {
    return DES_ICONS[type] || DES_ICONS.nominal;
};

const desTypeOf = function(ui, k) {
    const control = ui['des_type' + k];
    const value = control ? controlValue(control) : undefined;
    return (typeof value === 'string' && DES_TYPES.indexOf(value) !== -1) ? value : 'auto';
};

const desInferType = function(ui, k) {
    const table = ui.des_table;
    const rows = table ? parsRows(table) : [];
    for (const row of rows) {
        if ( ! row)
            continue;
        for (let g = 1; g <= DES_MAX; g++) {
            const value = desText(row[desKey(k, g)]).trim();
            if (value !== '' && ! isFinite(Number(value.replace(',', '.'))))
                return 'nominal';
        }
    }
    return 'scale';
};

const desEffectiveType = function(ui, k) {
    const type = desTypeOf(ui, k);
    return type === 'auto' ? desInferType(ui, k) : type;
};

const desValueCount = function(ui) {
    const table = ui.des_table;
    const rows = table ? parsRows(table) : [];
    let top = 0;
    for (const row of rows) {
        if ( ! row)
            continue;
        for (let k = 1; k <= DES_VARS; k++)
            for (let g = 1; g <= DES_MAX; g++)
                if (desText(row[desKey(k, g)]).trim() !== '')
                    top = Math.max(top, k);
    }
    return top;
};

const desShownVars = function(ui) {
    const control = ui.des_nvars;
    const value = control ? controlValue(control) : undefined;
    let n = (typeof value === 'number' && isFinite(value)) ? Math.round(value) : 1;
    n = Math.min(DES_VARS, Math.max(1, n));
    return Math.max(n, desValueCount(ui));
};

const desSetVars = function(ui, n) {
    const control = ui.des_nvars;
    if (control && controlValue(control) !== n)
        control.setValue(n);
};

const desAddVariable = function(ui) {
    const n = desShownVars(ui);
    if (n >= DES_VARS)
        return;
    const name = ui['des_name' + (n + 1)];
    if (name && desName(ui, n + 1) === '')
        name.setValue('Variable ' + (n + 1));
    desSetVars(ui, n + 1);
    desArrange(ui);
};

const desRemoveVariable = function(ui) {
    const n = desShownVars(ui);
    if (n <= 1)
        return;
    const table = ui.des_table;
    if (table) {
        const rows = parsRows(table).map(row => {
            const result = Object.assign({}, row);
            for (let g = 1; g <= DES_MAX; g++)
                result[desKey(n, g)] = '';
            return result;
        });
        table.setValue(rows);
    }
    const name = ui['des_name' + n];
    if (name)
        name.setValue('Variable ' + n);
    const type = ui['des_type' + n];
    if (type)
        type.setValue('auto');
    desSetVars(ui, n - 1);
    desArrange(ui);
};

const desChooseType = function(ui, k, type) {
    const control = ui['des_type' + k];
    if (control && controlValue(control) !== type)
        control.setValue(type);
    if (type === 'nominal' || type === 'ordinal')
        desDropSlope(ui, desLabel(ui, k));
    desArrange(ui);
};

const desCloseMenus = function(doc) {
    for (const old of Array.from(doc.querySelectorAll('.jamirt-des-menu')))
        old.remove();
};

const desTypeMenu = function(ui, k, anchor) {
    const doc = anchor.ownerDocument;
    const open = doc.querySelector('.jamirt-des-menu');
    desCloseMenus(doc);
    if (open && open.getAttribute('data-k') === String(k))
        return;
    const rect = anchor.getBoundingClientRect();
    const menu = doc.createElement('div');
    menu.className = 'jamirt-des-menu';
    menu.setAttribute('data-k', String(k));
    menu.style.cssText = 'position:fixed;z-index:100000;background:#fff;border:1px solid #9a9a9a;border-radius:3px;box-shadow:0 2px 8px rgba(0,0,0,.25);' +
        'padding:3px 0;font-size:13px;color:#222;min-width:170px;left:' + Math.round(rect.left) + 'px;top:' + Math.round(rect.bottom + 2) + 'px;';
    const current = desTypeOf(ui, k);
    const entries = [['nominal', 'Nominal'], ['ordinal', 'Ordinal'], ['scale', 'Continuous'], ['auto', 'Automatic (from the values)']];
    for (const entry of entries) {
        const value = entry[0];
        const row = doc.createElement('div');
        row.className = 'jamirt-des-menu-item';
        row.setAttribute('data-type', value);
        row.style.cssText = 'display:flex;align-items:center;gap:7px;padding:3px 10px 3px 7px;cursor:pointer;white-space:nowrap;' +
            (value === 'auto' ? 'border-top:1px solid #ddd;margin-top:3px;padding-top:6px;' : '');
        const icon = doc.createElement('span');
        icon.style.cssText = 'display:inline-block;width:16px;height:16px;';
        icon.innerHTML = desTypeIcon(value === 'auto' ? desInferType(ui, k) : value);
        const label = doc.createElement('span');
        label.style.cssText = 'flex:1;';
        label.textContent = entry[1];
        const mark = doc.createElement('span');
        mark.style.cssText = 'width:12px;text-align:right;';
        mark.textContent = value === current ? '\u2713' : '';
        row.appendChild(icon); row.appendChild(label); row.appendChild(mark);
        row.addEventListener('mouseenter', function() { row.style.background = '#e6eefb'; });
        row.addEventListener('mouseleave', function() { row.style.background = ''; });
        row.addEventListener('mousedown', function(event) { event.preventDefault(); event.stopPropagation(); });
        row.addEventListener('click', function(event) {
            event.preventDefault();
            event.stopPropagation();
            desCloseMenus(doc);
            desChooseType(ui, k, value);
        });
        menu.appendChild(row);
    }
    doc.body.appendChild(menu);
    setTimeout(function() {
        const away = function(event) {
            if ( ! menu.contains(event.target)) {
                desCloseMenus(doc);
                doc.removeEventListener('mousedown', away, true);
            }
        };
        doc.addEventListener('mousedown', away, true);
    }, 0);
};

const desName = function(ui, k) {
    const control = ui['des_name' + k];
    const value = control ? controlValue(control) : undefined;
    return (typeof value === 'string') ? value.trim() : '';
};

const desSyncRows = function(ui) {
    const table = ui.des_table;
    if ( ! table || typeof table.setValue !== 'function')
        return;
    const current = parsRows(table);
    const rows = parsItems(ui).map(item => {
        const result = { item: item };
        for (const key of DES_KEYS)
            result[key] = '';
        for (const row of current) {
            if (row && row.item === item) {
                for (const key of DES_KEYS)
                    result[key] = desText(row[key]);
                break;
            }
        }
        return result;
    });
    const same = rows.length === current.length && rows.every((row, i) => {
        const old = current[i];
        return old && old.item === row.item && DES_KEYS.every(key => desText(old[key]) === row[key]);
    });
    if ( ! same)
        table.setValue(rows);
    desArrange(ui);
};

const desControlCell = function(control) {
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

let desCtx = null;
let desKnown = null;
let desPrev = null;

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
        for (let k = 1; k <= DES_VARS; k++)
            slots.push(k <= nv ? desLabel(ui, k) : '');
        const names = [];
        for (const name of slots) {
            if (name !== '' && names.indexOf(name) < 0)
                names.push(name);
        }
        const map = Object.create(null);
        const added = [];
        const known = desKnown;
        desKnown = { group: group, slots: slots };
        if (known) {
            for (let i = 0; i < DES_VARS; i++) {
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
        desMenu(ui, variables);
    }
    catch (e) {
    }
};


let desMenuKey = null;
let desMenuTries = 0;
let desMenuUi = null;

const desElOf = function(item) {
    return item ? (item.el || (item.$el && item.$el[0]) || null) : null;
};

const desFindToolbar = function(control) {
    let c = control;
    for (let i = 0; i < 10 && c; i++) {
        if (c.toolbar && Array.isArray(c.toolbar.items))
            return c.toolbar;
        c = c._parentControl;
    }
    return null;
};

const desMenu = function(ui, variables) {
    try {
        desMenuUi = ui;
        const toolbar = desFindToolbar(ui.des_pterms);
        const group = desGroupName(ui);
        const key = group + '\u0001' + variables.join('\u0001');
        if ( ! toolbar) {
            if (desMenuTries++ < 6)
                setTimeout(function() { desMenu(ui, variables); }, 500);
            return;
        }
        let box = null;
        for (const g of toolbar.items) {
            if (g && Array.isArray(g.items)) {
                for (const b of g.items) {
                    if (b && b.name === 'transferActions')
                        box = { group: g, button: b };
                }
            }
        }
        if ( ! box || ! box.button._menuGroup)
            return;
        const Button = box.group.items[0].constructor;
        const Group = box.group.constructor;
        const menu = box.button._menuGroup;
        const state = box.button.__jamirtDes || (box.button.__jamirtDes = { own: [] });
        if (state.key === key)
            return;
        if ( ! state.hidden) {
            state.hidden = true;
            for (const it of menu.items.slice()) {
                const el = desElOf(it);
                if (el)
                    el.style.display = 'none';
            }
        }
        for (const it of state.own) {
            const el = desElOf(it);
            if (el && el.parentNode)
                el.parentNode.removeChild(el);
            const at = menu.items.indexOf(it);
            if (at >= 0)
                menu.items.splice(at, 1);
            const at2 = Array.isArray(box.button.items) ? box.button.items.indexOf(it) : -1;
            if (at2 >= 0)
                box.button.items.splice(at2, 1);
        }
        state.own = [];
        state.key = key;
        const add = function(item) {
            box.button.addItem(item);
            if (item.setParent)
                item.setParent(toolbar, box.button);
            if (Array.isArray(box.button.items))
                box.button.items.push(item);
            state.own.push(item);
        };
        add(new Button({ title: 'Main effect', name: 'maineffects', hasIcon: false, resultFormat: FormatDef.term }));
        add(new Group({ title: 'Person-level interactions', name: 'desPersonInteractions', orientation: 'vertical', items: [
            new Button({ title: 'Interaction', name: 'interaction', hasIcon: false, resultFormat: FormatDef.term }),
            new Button({ title: 'All 2 way', name: 'all2way', hasIcon: false, resultFormat: FormatDef.term })
        ] }));
        if (group !== '' && variables.length > 0) {
            const items = variables.map(function(v) {
                const b = new Button({ title: group + ' × ' + v, name: 'maineffects', hasIcon: false, resultFormat: FormatDef.term });
                b.params.desTerm = [group, v];
                return b;
            });
            if (variables.length > 1) {
                const all = new Button({ title: 'All', name: 'maineffects', hasIcon: false, resultFormat: FormatDef.term });
                all.params.desTerms = variables.map(v => [group, v]);
                items.unshift(all);
            }
            add(new Group({ title: 'Person-item level interactions', name: 'desPersonItemInteractions', orientation: 'vertical', items: items }));
        }
        if ( ! toolbar.__jamirtDesListener) {
            toolbar.__jamirtDesListener = true;
            toolbar.on('buttonClicked', function(item) {
                try {
                    const p = item && item.params;
                    if ( ! p || ! (p.desTerm || p.desTerms))
                        return;
                    const u = desMenuUi;
                    const g = desGroupName(u);
                    if (g === '')
                        return;
                    const now = desTermList(u.des_pterms) || [];
                    const next = now.slice();
                    const put = function(t) { if ( ! desHasTerm(next, t)) next.push(t); };
                    put([g]);
                    for (const t of (p.desTerms || [p.desTerm]))
                        put(t);
                    u.des_pterms.setValue(desSortTerms(next));
                }
                catch (e) {
                }
            });
        }
    }
    catch (e) {
    }
};

const desStyleModel = function(ui) {
    try {
        const doc = (ui.des_table && ui.des_table.el) ? ui.des_table.el.ownerDocument : document;
        if ( ! doc.getElementById('jamirt-des-style')) {
            const style = doc.createElement('style');
            style.id = 'jamirt-des-style';
            style.textContent = '.jamirt-des-model .unavaliable_variable .silky-list-item-value { text-decoration: none !important; color: inherit !important; }';
            (doc.head || doc.documentElement).appendChild(style);
        }
        for (const pair of [['desSupplier', 'des_terms'], ['groupSupplier', 'des_pterms']]) {
            const a = desControlCell(ui[pair[0]]);
            const b = desControlCell(ui[pair[1]]);
            if ( ! a || ! b || a.__jamirtDesTagged)
                continue;
            let node = a;
            while (node && ! node.contains(b))
                node = node.parentElement;
            if (node && node.classList) {
                node.classList.add('jamirt-des-model');
                a.__jamirtDesTagged = true;
            }
        }
    }
    catch (e) {
    }
};

const desMakeNameBox = function(ui, k) {
    const span = document.createElement('div');
    span.className = 'jamirt-des-span';
    span.style.cssText = 'position:absolute;top:2px;box-sizing:border-box;z-index:12;height:' + (DES_ROOM - 4) + 'px;padding:0 3px;display:flex;align-items:center;gap:3px;';
    const icon = document.createElement('button');
    icon.type = 'button';
    icon.className = 'jamirt-des-type';
    icon.style.cssText = 'flex:0 0 auto;width:24px;height:100%;box-sizing:border-box;padding:0;margin:0;border:1px solid #a8a8a8;border-radius:3px;background:#fff;' +
        'cursor:pointer;display:flex;align-items:center;justify-content:center;';
    icon.addEventListener('mouseenter', function() { icon.style.borderColor = '#666'; });
    icon.addEventListener('mouseleave', function() { icon.style.borderColor = '#a8a8a8'; });
    for (const type of ['mousedown', 'dblclick', 'keyup', 'keypress', 'keydown'])
        icon.addEventListener(type, function(event) { event.stopPropagation(); });
    icon.addEventListener('click', function(event) {
        event.preventDefault();
        event.stopPropagation();
        desTypeMenu(ui, k, icon);
    });
    const input = document.createElement('input');
    input.type = 'text';
    input.value = desName(ui, k);
    input.className = 'jamirt-des-name';
    input.setAttribute('placeholder', 'Variable ' + k);
    input.setAttribute('title', 'Click to rename the variable');
    input.style.cssText = 'flex:1 1 auto;min-width:0;border:1px solid #a8a8a8;background:#fff;font:inherit;color:inherit;height:100%;box-sizing:border-box;' +
        'padding:0 5px;margin:0;border-radius:3px;text-align:center;';
    input.addEventListener('mouseenter', function() { if (input !== input.ownerDocument.activeElement) input.style.borderColor = '#666'; });
    input.addEventListener('mouseleave', function() { if (input !== input.ownerDocument.activeElement) input.style.borderColor = '#a8a8a8'; });
    input.addEventListener('focus', function() { input.style.borderColor = '#2f6fd0'; input.style.boxShadow = '0 0 0 1px #2f6fd0'; });
    for (const type of ['mousedown', 'click', 'dblclick', 'keyup', 'keypress'])
        input.addEventListener(type, function(event) { event.stopPropagation(); });
    input.addEventListener('keydown', function(event) {
        event.stopPropagation();
        if (event.key === 'Enter')
            input.blur();
    });
    input.addEventListener('blur', function() {
        input.style.borderColor = '#a8a8a8';
        input.style.boxShadow = 'none';
        const control = ui['des_name' + k];
        const value = input.value.trim();
        if (control && controlValue(control) !== value)
            control.setValue(value);
        desSyncModel(ui);
    });
    const remove = document.createElement('button');
    remove.type = 'button';
    remove.className = 'jamirt-des-remove';
    remove.textContent = '\u00d7';
    remove.setAttribute('title', 'Remove this variable');
    remove.style.cssText = 'flex:0 0 auto;width:20px;height:100%;box-sizing:border-box;padding:0;margin:0;border:1px solid #a8a8a8;border-radius:3px;background:#fff;' +
        'cursor:pointer;font:inherit;font-size:15px;line-height:1;color:#555;';
    for (const type of ['mousedown', 'dblclick', 'keyup', 'keypress', 'keydown'])
        remove.addEventListener(type, function(event) { event.stopPropagation(); });
    remove.addEventListener('click', function(event) {
        event.preventDefault();
        event.stopPropagation();
        desRemoveVariable(ui);
    });
    span.appendChild(icon); span.appendChild(input); span.appendChild(remove);
    return span;
};

const desRefreshBox = function(ui, k, span) {
    const type = desEffectiveType(ui, k);
    const explicit = desTypeOf(ui, k);
    const icon = span.querySelector('.jamirt-des-type');
    const key = type + '/' + explicit;
    if (icon && span.__jamirtType !== key) {
        span.__jamirtType = key;
        icon.innerHTML = desTypeIcon(type);
        icon.setAttribute('data-type', type);
        icon.setAttribute('title', 'Type: ' + DES_TYPE_LABEL[type].toLowerCase() + (explicit === 'auto' ? ' (from the values). ' : '. ') + 'Click to change.');
    }
    const remove = span.querySelector('.jamirt-des-remove');
    if (remove) {
        const display = (k > 1 && k === desShownVars(ui)) ? '' : 'none';
        if (remove.style.display !== display)
            remove.style.display = display;
    }
};

const desMakeAddButton = function(ui) {
    const button = document.createElement('button');
    button.type = 'button';
    button.className = 'jamirt-des-add';
    button.textContent = '+ Variable';
    button.setAttribute('title', 'Add a design variable');
    button.style.cssText = 'position:absolute;left:auto;top:2px;z-index:12;white-space:nowrap;box-sizing:border-box;height:' + (DES_ROOM - 4) + 'px;padding:0 9px;margin:0;' +
        'border:1px solid #a8a8a8;border-radius:3px;background:#fff;cursor:pointer;font:inherit;color:#2f6fd0;';
    button.addEventListener('mouseenter', function() { button.style.borderColor = '#2f6fd0'; });
    button.addEventListener('mouseleave', function() { button.style.borderColor = '#a8a8a8'; });
    for (const type of ['mousedown', 'dblclick', 'keyup', 'keypress', 'keydown'])
        button.addEventListener(type, function(event) { event.stopPropagation(); });
    button.addEventListener('click', function(event) {
        event.preventDefault();
        event.stopPropagation();
        desAddVariable(ui);
    });
    return button;
};

const desPlace = function(ui) {
    try {
        const table = ui.des_table;
        const grid = table && table.el;
        if ( ! grid || typeof grid.querySelectorAll !== 'function')
            return;
        desReadPerGroup(ui);
        desStyleModel(ui);
        const groups = desGroupCount();
        const room = desRoom();
        const heads = {};
        for (const header of grid.querySelectorAll('.silky-option-list-header')) {
            const index = parseInt(header.getAttribute('data-index'));
            if (index === 0) {
                const first = header.parentElement;
                if (first && first.style.paddingTop !== room + 'px')
                    first.style.paddingTop = room + 'px';
                continue;
            }
            if (isNaN(index) || index < 1 || index > DES_VARS * DES_MAX)
                continue;
            const g = (index - 1) % DES_MAX + 1;
            const text = (groups > 1 && g <= groups && Math.floor((index - 1) / DES_MAX) + 1 <= desShownVars(ui)) ? String(keyLabels[g - 1]) : '';
            if (header.textContent !== text)
                header.textContent = text;
            if (header.getAttribute('title') !== text)
                header.setAttribute('title', text);
            header.style.overflow = 'hidden';
            header.style.textOverflow = 'ellipsis';
            const cell = header.parentElement;
            if (cell && cell.style.paddingTop !== room + 'px')
                cell.style.paddingTop = room + 'px';
            heads[index] = cell;
        }
        const template = grid.style.gridTemplateColumns;
        if (typeof template === 'string' && /minmax\(max-content,\s*max-content\)/.test(template))
            grid.style.gridTemplateColumns = template.replace(/minmax\(max-content,\s*max-content\)/g, '0px');
        const box = grid.getBoundingClientRect();
        if ( ! grid.__jamirtDesSpans)
            grid.__jamirtDesSpans = {};
        for (let k = 1; k <= DES_VARS; k++) {
            if ( ! grid.__jamirtDesSpans[k])
                grid.__jamirtDesSpans[k] = desMakeNameBox(ui, k);
            const span = grid.__jamirtDesSpans[k];
            const first = heads[(k - 1) * DES_MAX + 1];
            const last = heads[(k - 1) * DES_MAX + groups];
            const a = first ? first.getBoundingClientRect() : null;
            const z = last ? last.getBoundingClientRect() : null;
            const shown = a !== null && z !== null && a.width > 0 && z.width > 0;
            if (span.parentElement !== grid)
                grid.appendChild(span);
            const display = (shown && k <= desShownVars(ui)) ? 'flex' : 'none';
            if (span.style.display !== display)
                span.style.display = display;
            if (shown && k <= desShownVars(ui)) {
                desRefreshBox(ui, k, span);
                const left = Math.round(a.left - box.left + grid.scrollLeft) + 'px';
                const width = Math.max(0, Math.round(z.right - a.left)) + 'px';
                if (span.style.left !== left)
                    span.style.left = left;
                if (span.style.width !== width)
                    span.style.width = width;
            }
            const input = span.firstChild;
            if (input && input !== input.ownerDocument.activeElement && input.value !== desName(ui, k))
                input.value = desName(ui, k);
            if ( ! grid.__jamirtDesHeads)
                grid.__jamirtDesHeads = {};
            if ( ! grid.__jamirtDesHeads[k]) {
                const head = document.createElement('div');
                head.className = 'jamirt-des-group';
                head.style.cssText = 'position:absolute;box-sizing:border-box;z-index:11;height:' + DES_SUB + 'px;line-height:' + (DES_SUB - 2) + 'px;text-align:center;' +
                    'font-size:12px;color:#555;border-bottom:1px solid #999;margin:0 3px;overflow:hidden;white-space:nowrap;text-overflow:ellipsis;';
                grid.__jamirtDesHeads[k] = head;
            }
            const head = grid.__jamirtDesHeads[k];
            if (head.parentElement !== grid)
                grid.appendChild(head);
            const showHead = shown && k <= desShownVars(ui) && groups > 1;
            const headDisplay = showHead ? 'block' : 'none';
            if (head.style.display !== headDisplay)
                head.style.display = headDisplay;
            if (showHead) {
                const text = desGroupName(ui);
                if (head.textContent !== text) {
                    head.textContent = text;
                    head.setAttribute('title', text);
                }
                const hl = Math.round(a.left - box.left + grid.scrollLeft) + 'px';
                const hw = Math.max(0, Math.round(z.right - a.left) - 6) + 'px';
                const ht = DES_ROOM + 'px';
                if (head.style.left !== hl) head.style.left = hl;
                if (head.style.width !== hw) head.style.width = hw;
                if (head.style.top !== ht) head.style.top = ht;
            }
        }
        if ( ! grid.__jamirtDesAdd)
            grid.__jamirtDesAdd = desMakeAddButton(ui);
        if (grid.__jamirtDesAdd.parentElement !== grid)
            grid.appendChild(grid.__jamirtDesAdd);
        {
            if (grid.style.paddingRight !== DES_PLUS + 'px')
                grid.style.paddingRight = DES_PLUS + 'px';
            const lastCell = heads[(desShownVars(ui) - 1) * DES_MAX + Math.max(1, groups)];
            const edge = lastCell ? lastCell.getBoundingClientRect() : null;
            if (edge && edge.width > 0) {
                const left = Math.round(edge.right - box.left + grid.scrollLeft + 8) + 'px';
                if (grid.__jamirtDesAdd.style.left !== left)
                    grid.__jamirtDesAdd.style.left = left;
            }
        }
        const full = desShownVars(ui) >= DES_VARS;
        const add = grid.__jamirtDesAdd;
        if (add.disabled !== full) {
            add.disabled = full;
            add.style.opacity = full ? '0.45' : '';
            add.style.cursor = full ? 'default' : 'pointer';
        }
        if ( ! grid.__jamirtDesObserved) {
            grid.__jamirtDesObserved = true;
            grid.addEventListener('change', function() { setTimeout(function() { desPlace(ui); desSyncModel(ui); }, 60); }, true);
            const again = function() {
                if (grid.__jamirtDesBusy)
                    return;
                grid.__jamirtDesBusy = true;
                setTimeout(function() { grid.__jamirtDesBusy = false; desPlace(ui); }, 40);
            };
            if (typeof ResizeObserver === 'function')
                new ResizeObserver(again).observe(grid);
            if (typeof MutationObserver === 'function') {
                new MutationObserver(again).observe(grid, { childList: true, subtree: true });
                new MutationObserver(again).observe(grid, { attributes: true, attributeFilter: ['style'] });
            }
        }
    }
    catch (e) {
    }
};

const desColumnKey = function(column) {
    const k = Math.floor((column - 1) / DES_MAX) + 1;
    const g = (column - 1) % DES_MAX + 1;
    return (k >= 1 && k <= DES_VARS) ? desKey(k, g) : null;
};

const desPastedRows = function(cells, rows, position, nv) {
    const groups = desGroupCount();
    const shown = [];
    for (let k = 1; k <= Math.min(DES_VARS, nv || DES_VARS); k++)
        for (let g = 1; g <= groups; g++)
            shown.push(desKey(k, g));
    const items = rows.map(row => String(row.item).toLowerCase());
    const itemIndex = function(label) {
        return items.indexOf(String(label).trim().toLowerCase());
    };
    let body = cells.filter(line => line.length > 0);
    if (body.length === 0)
        return null;
    const named = body.filter(line => line.length > 1 && itemIndex(line[0]) !== -1).length;
    const labelled = named > 0 && named >= Math.floor(body.length / 2);
    if (labelled && itemIndex(body[0][0]) === -1)
        body = body.slice(1);
    let first = 0;
    if ( ! labelled) {
        first = shown.indexOf(desColumnKey(position.column));
        if (first === -1)
            return null;
    }
    const result = rows.map(row => Object.assign({}, row));
    let placed = 0;
    body.forEach((line, i) => {
        const target = labelled ? itemIndex(line[0]) : position.row + i;
        const values = labelled ? line.slice(1) : line;
        if (target < 0 || target >= result.length)
            return;
        values.forEach((value, j) => {
            const key = shown[first + j];
            if (key === undefined)
                return;
            result[target][key] = String(value).trim();
            placed++;
        });
    });
    return placed > 0 ? result : null;
};

const desPaste = function(event) {
    const ui = desPaste.ui;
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
        const table = ui.des_table;
        if ( ! table)
            return;
        const position = parsCellOf(table, event.target);
        if (position === null || position.column < 1)
            return;
        event.preventDefault();
        event.stopPropagation();
        desReadPerGroup(ui);
        const rows = desPastedRows(parsClipboardCells(text), parsRows(table), position, desShownVars(ui));
        if (rows !== null) {
            table.setValue(rows);
            desArrange(ui);
        }
    }
    catch (e) {
    }
};

const desInstallPaste = function(ui) {
    try {
        const table = ui.des_table;
        const element = table && (table.el || (table.$el && table.$el[0]));
        desPaste.ui = ui;
        if ( ! element || typeof element.addEventListener !== 'function' || table.desPasteInstalled === true)
            return;
        element.addEventListener('paste', desPaste, true);
        table.desPasteInstalled = true;
    }
    catch (e) {
    }
};

const desArrange = function(ui) {
    desReadPerGroup(ui);
    try {
        const table = ui.des_table;
        const grid = table && table.el;
        if (grid && typeof grid.getRow === 'function' && typeof grid.setStretchFactor === 'function') {
            const groups = desGroupCount();
            const nv = desShownVars(ui);
            for (let row = 0; ; row++) {
                const cells = grid.getRow(row);
                if ( ! cells)
                    break;
                for (let column = 1; column <= DES_VARS * DES_MAX && column < cells.length; column++) {
                    const cell = cells[column];
                    if ( ! cell || typeof cell.setVisibility !== 'function')
                        continue;
                    const shown = (column - 1) % DES_MAX + 1 <= groups && Math.floor((column - 1) / DES_MAX) + 1 <= nv;
                    if (cell.visible() !== shown)
                        cell.setVisibility(shown, true);
                    if (cell.$el && cell.$el.css)
                        cell.$el.css('display', shown ? '' : 'none');
                }
            }
            for (let column = 1; column <= DES_VARS * DES_MAX; column++)
                grid.setStretchFactor(column, ((column - 1) % DES_MAX + 1 <= groups && Math.floor((column - 1) / DES_MAX) + 1 <= nv) ? 1 : '0px', true);
        }
    }
    catch (e) {
    }
    desInstallPaste(ui);
    desPlace(ui);
    desSyncModel(ui);
    setTimeout(function() { desPlace(ui); desSyncModel(ui); }, 400);
};

const events = {

    onChange_examinee_id: function(ui) {
        const context = this;
        const button = exDecorate(ui, context);
        const chosen = ui.examinee_id ? idVariable(ui.examinee_id) : null;
        Promise.resolve(idPicker(ui, context, 'examinee_id', [])).then(function() {
            if (chosen !== null && button)
                exOpenPopup(ui, button);
        });
    },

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
        desArrange(ui);
    },

    onChange_des_rint: function(ui) {
        desCtx = this;
        desSetFlags(ui);
    },

    onChange_desModel: function(ui) {
        desCtx = this;
        desSyncModel(ui);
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
        try { infoWatchAll(ui); } catch (e) { }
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
        try { clearDisabled(ui); } catch (e) { }
        try { updateFacet(ui); } catch (e) { }
        try { updateVariants(ui); } catch (e) { }
        try { updateAltModels(ui); } catch (e) { }
        try { parsUpdate(ui, this, true); } catch (e) { }
        try { updatePersonFit(ui, true); } catch (e) { }
        try { updateLatentLock(ui); } catch (e) { }
        try { updateEmpMethod(ui); } catch (e) { }
    },

    onChange_nn_itemtype: function(ui) {
        try { keySyncRows(ui); } catch (e) { }
        try { keyApplyEnable(ui); } catch (e) { }
        if (nnNestedOn(ui))
            openBox(ui.key_box);
    },

    onChange_parameterization: function(ui) {
        try { parsUpdate(ui, this, true); } catch (e) { }
    },

    onChange_restrict_grsm: function(ui) {
        try { updateVariants(ui); } catch (e) { }
        try { updatePersonFit(ui, true); } catch (e) { }
    },

    onChange_restrict_rsm: function(ui) {
        try { clearDisabled(ui); } catch (e) { }
        if (isTicked(ui.restrict_rsm) && isTicked(ui.restrict_pcm))
            ui.restrict_pcm.setValue(false);
        try { updateVariants(ui); } catch (e) { }
        try { updatePersonFit(ui, true); } catch (e) { }
    },

    onChange_restrict_pcm: function(ui) {
        try { clearDisabled(ui); } catch (e) { }
        if (isTicked(ui.restrict_pcm) && isTicked(ui.restrict_rsm))
            ui.restrict_rsm.setValue(false);
        try { updateVariants(ui); } catch (e) { }
        try { updatePersonFit(ui, true); } catch (e) { }
    },

    onChange_restrict_gum: function(ui) {
        try { updateVariants(ui); } catch (e) { }
        try { updatePersonFit(ui, true); } catch (e) { }
    },

    onChange_restrict_hcm: function(ui) {
        try { updateVariants(ui); } catch (e) { }
        try { updatePersonFit(ui, true); } catch (e) { }
    },

    onChange_pars_ncat: function(ui) {
        try { parsUpdate(ui, this, false); } catch (e) { }
    },

    onChange_asymptote: function(ui) {
        try { clearDisabled(ui); } catch (e) { }
        try { updateAltModels(ui); } catch (e) { }
        try { parsUpdate(ui, this, false); } catch (e) { }
        try { updatePersonFit(ui, true); } catch (e) { }
    },

    onChange_use_fixed: function(ui) {
        try { clearDisabled(ui); } catch (e) { }
        if (isTicked(ui.use_fixed) && isTicked(ui.use_theta))
            ui.use_theta.setValue(false);
        if (isTicked(ui.use_fixed) && isTicked(ui.use_nested))
            ui.use_nested.setValue(false);
        try { parsUpdate(ui, this, false); } catch (e) { }
        try { updatePersonFit(ui, true); } catch (e) { }
        try { updateFitBoxes(ui); } catch (e) { }
    },

    onChange_fixed_mode: function(ui) {
        try { clearDisabled(ui); } catch (e) { }
        try { updatePersonFit(ui, true); } catch (e) { }
        try { updateFitBoxes(ui); } catch (e) { }
    },

    onChange_use_nested: function(ui) {
        try { clearDisabled(ui); } catch (e) { }
        if (isTicked(ui.use_nested) && isTicked(ui.use_fixed))
            ui.use_fixed.setValue(false);
        try { parsUpdate(ui, this, false); } catch (e) { }
        try { updatePersonFit(ui, true); } catch (e) { }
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
        try { exDecorate(ui, this); } catch (e) { }
        try { updateItemLabel(ui); } catch (e) { }
        try { alignWatch(); } catch (e) { }
        try { addModelHeadings(ui.itemtype); } catch (e) { }
        try { addModelHeadings(ui.nn_itemtype); } catch (e) { }
        try { migrateAsymptotes(ui); } catch (e) { }
        try { updateVariants(ui); } catch (e) { }
        try { updateAltModels(ui); } catch (e) { }
        try { openTickedBoxes(ui); } catch (e) { }
        try { updateThetaBoxes(ui); } catch (e) { }
        try { parsUpdate(ui, this, false, false); } catch (e) { }
        try { updatePersonFit(ui, false); } catch (e) { }
        try { updateGuessScores(ui); } catch (e) { }
        try { updatePalette(ui); } catch (e) { }
        try { updateFitBoxes(ui); } catch (e) { }
        try { updateEmpMethod(ui); } catch (e) { }
        try { tightenRadioGroups(ui); } catch (e) { }
        try { tightenSections(ui); } catch (e) { }
        try { alignGroupBox(ui); } catch (e) { }
        try { fitNumberBoxes(ui); } catch (e) { }
        try { allowCommaDecimals(ui); } catch (e) { }
        try { setTimeout(function() { tightenSections(ui); alignGroupBox(ui); fitNumberBoxes(ui); allowCommaDecimals(ui); }, 400); } catch (e) { }
        try { watchTableHeaders(ui); } catch (e) { }
        try { infoWatchAll(ui); } catch (e) { }
        try { updateGroupCount(ui, this); } catch (e) { }
    },

    onChange_key_per_group: function(ui) {
        try { keyApplyEnable(ui); } catch (e) { }
    },

    onChange_group: function(ui) {
        try { updateGroupCount(ui, this); } catch (e) { }
    },

    onUpdate_difItemSupplier: function(ui) {
        try { fillSupplier(ui.difItemSupplier, ui, this); } catch (e) { }
    },

    onChange_difItemSupplier: function(ui) {
        try { checkTarget(ui.difItemSupplier, ui.dif_anchors, this); } catch (e) { }
        try { checkTarget(ui.difItemSupplier, ui.dif_items, this); } catch (e) { }
    },

    onChange_dif_anchors: function(ui) {
        try { uniqueItems(ui.dif_anchors); } catch (e) { }
        try { separateDifItems(ui, ui.dif_anchors, ui.dif_items); } catch (e) { }
    },

    onChange_dif_items: function(ui) {
        try { uniqueItems(ui.dif_items); } catch (e) { }
        try { separateDifItems(ui, ui.dif_items, ui.dif_anchors); } catch (e) { }
    },

    onChange_dif_seq: function(ui) {
        try { separateDifItems(ui, ui.dif_anchors, ui.dif_items); } catch (e) { }
    },

    onUpdate_difPlotSupplier: function(ui) {
        try { fillSupplier(ui.difPlotSupplier, ui, this); } catch (e) { }
        try { updateDifBoxes(ui); } catch (e) { }
    },

    onChange_difPlotSupplier: function(ui) {
        try { checkTarget(ui.difPlotSupplier, ui.dif_plot_items, this); } catch (e) { }
    },

    onChange_dif_plot_items: function(ui) {
        try { uniqueItems(ui.dif_plot_items); } catch (e) { }
    },

    onChange_dif_plot: function(ui) {
        try { updateDifBoxes(ui); } catch (e) { }
    },

    onUpdate_dtfItemSupplier: function(ui) {
        try { fillSupplier(ui.dtfItemSupplier, ui, this); } catch (e) { }
        try { updateDifBoxes(ui); } catch (e) { }
    },

    onChange_dtfItemSupplier: function(ui) {
        try { checkTarget(ui.dtfItemSupplier, ui.dtf_anchors, this); } catch (e) { }
    },

    onChange_dtf_anchors: function(ui) {
        try { uniqueItems(ui.dtf_anchors); } catch (e) { }
    },
    onChange_guttman_palette: function(ui) {
        try { updatePalette(ui); } catch (e) { }
    },

    onRemoteDataChanged: function(ui, data) {
        if (data && data.dataType !== undefined && data.dataType !== 'columns')
            return;
        try { parsUpdate(ui, this, true); } catch (e) { }
        try { updateGroupCount(ui, this); } catch (e) { }
    },

    onUpdate_plotItemSupplier: function(ui) {
        try { fillSupplier(ui.plotItemSupplier, ui, this); } catch (e) { }
        try { updateFacet(ui); } catch (e) { }
    },

    onUpdate_fitItemSupplier: function(ui) {
        try { fillSupplier(ui.fitItemSupplier, ui, this); } catch (e) { }
        try { updateFitBoxes(ui); } catch (e) { }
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

    onChange_fitItemSupplier: function(ui) {
        try { checkTarget(ui.fitItemSupplier, ui.fit_items, this); } catch (e) { }
    },

    onUpdate_lossItemSupplier: function(ui) {
        try { fillSupplier(ui.lossItemSupplier, ui, this); } catch (e) { }
        try { updateLossBoxes(ui); } catch (e) { }
    },

    onChange_info_loss: function(ui) {
        try { updateLossBoxes(ui); } catch (e) { }
    },

    onUpdate_thrItemSupplier: function(ui) {
        try { fillSupplier(ui.thrItemSupplier, ui, this); } catch (e) { }
        try { updateThrBoxes(ui); } catch (e) { }
    },

    onChange_thr_equi: function(ui) {
        try { updateThrBoxes(ui); } catch (e) { }
    },

    onChange_thrItemSupplier: function(ui) {
        try { checkTarget(ui.thrItemSupplier, ui.thr_items, this); } catch (e) { }
    },

    onChange_lossItemSupplier: function(ui) {
        try { checkTarget(ui.lossItemSupplier, ui.loss_items, this); } catch (e) { }
    },

    onChange_plot_items: function(ui) {
        try { updateFacet(ui); } catch (e) { }
        try { updateItemLabel(ui); } catch (e) { }
    },

    onUpdate_expItemSupplier: function(ui) {
        try { fillSupplier(ui.expItemSupplier, ui, this); } catch (e) { }
        try { updateExpBoxes(ui); } catch (e) { }
    },

    onChange_expItemSupplier: function(ui) {
        try { checkTarget(ui.expItemSupplier, ui.exp_items, this); } catch (e) { }
    },

    onChange_expected_item: function(ui) {
        try { updateExpBoxes(ui); } catch (e) { }
    },

    onChange_factor_scores: function(ui) {
        try { updatePersonFit(ui, false); } catch (e) { }
    },

    onChange_aberrant_flag: function(ui) {
        try { updatePersonFit(ui, false); } catch (e) { }
    },

    onChange_person_fit: function(ui) {
        try { updatePersonFit(ui, false); } catch (e) { }
    },

    onChange_pf_stat: function(ui) {
        try { updatePersonFit(ui, false); } catch (e) { }
    },

    onChange_flag_rule: function(ui) {
        try { updatePersonFit(ui, false); } catch (e) { }
    },

    onChange_guess_adv: function(ui) {
        try { updateGuessScores(ui); } catch (e) { }
    },

    onChange_guess_mode: function(ui) {
        try { updateGuessScores(ui); } catch (e) { }
    }
};

module.exports = events;
