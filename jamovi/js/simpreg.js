'use strict';

module.exports = {

    updateVisibility: function(ui) {
        const predType = ui.predType.value();
        const preMethod = ui.preMethod.value();

        ui.catBox.$el.hide();
        ui.contBox.$el.hide();
        ui.preAutoBox.$el.hide();
        ui.preManualBox.$el.hide();

        if (predType === 'categorical')
            ui.catBox.$el.show();
        else if (predType === 'continuous')
            ui.contBox.$el.show();

        if (preMethod === 'auto')
            ui.preAutoBox.$el.show();
        else if (preMethod === 'manual')
            ui.preManualBox.$el.show();
    },

    view_loaded: function(ui, event) {
        this.updateVisibility(ui);
    },

    view_updated: function(ui, event) {
        this.updateVisibility(ui);
    },

    predType_changed: function(ui, event) {
        this.updateVisibility(ui);
    },

    preMethod_changed: function(ui, event) {
        this.updateVisibility(ui);
    }
};