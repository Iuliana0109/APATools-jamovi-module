'use strict';

module.exports = {

    updateVisibility: function(ui) {
        const method = ui.method.value();
        console.log('updateVisibility called, method =', method);

        console.log('autoBox exists?', !!ui.autoBox);
        console.log('sceBox exists?', !!ui.sceBox);
        console.log('manualBox exists?', !!ui.manualBox);

        ui.autoBox.$el.hide();
        ui.sceBox.$el.hide();
        ui.manualBox.$el.hide();

        if (method === 'auto')
            ui.autoBox.$el.show();
        else if (method === 'sce')
            ui.sceBox.$el.show();
        else if (method === 'manual')
            ui.manualBox.$el.show();
    },

    view_loaded: function(ui, event) {
        console.log('view_loaded fired');
        this.updateVisibility(ui);
    },

    view_updated: function(ui, event) {
        console.log('view_updated fired');
        this.updateVisibility(ui);
    },

    method_changed: function(ui, event) {
        console.log('method_changed fired');
        this.updateVisibility(ui);
    }
};