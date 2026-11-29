'use strict';

// jUPWR: in the "Several variables" mode the category selector lists the
// categories of the FIRST column: a Level option points at a single variable,
// while there are several columns here (usually with the same categories).

const syncEvent = function(ui) {
    let vars = ui.vars.value();
    let first = (Array.isArray(vars) && vars.length > 0) ? vars[0] : null;
    ui.wideEvent.setPropertyValue('variable', first);
};

module.exports = {
    view_updated: syncEvent,
    vars_changed: syncEvent
};
