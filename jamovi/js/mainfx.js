'use strict';

module.exports = {

    togglePre: function(ui, methodName, autoBoxName, manualBoxName) {
        const method = ui[methodName].value();
        ui[autoBoxName].$el.hide();
        ui[manualBoxName].$el.hide();

        if (method === 'auto')
            ui[autoBoxName].$el.show();
        else if (method === 'manual')
            ui[manualBoxName].$el.show();
    },

    updateVisibility: function(ui) {
        const subtype = ui.subtype.value();

        ui.mixedBox.$el.hide();
        ui.twoContBox.$el.hide();
        ui.twoCatBox.$el.hide();

        if (subtype === 'mixed')
            ui.mixedBox.$el.show();
        else if (subtype === 'twoContinuous')
            ui.twoContBox.$el.show();
        else if (subtype === 'twoCategorical')
            ui.twoCatBox.$el.show();

        this.togglePre(ui, 'mCatPreMethod', 'mCatPreAutoBox', 'mCatPreManualBox');
        this.togglePre(ui, 'mContPreMethod', 'mContPreAutoBox', 'mContPreManualBox');
        this.togglePre(ui, 'tcPreMethod1', 'tcPreAutoBox1', 'tcPreManualBox1');
        this.togglePre(ui, 'tcPreMethod2', 'tcPreAutoBox2', 'tcPreManualBox2');
        this.togglePre(ui, 'ccPreMethodA', 'ccPreAutoBoxA', 'ccPreManualBoxA');
        this.togglePre(ui, 'ccPreMethodB', 'ccPreAutoBoxB', 'ccPreManualBoxB');
    },

    view_loaded: function(ui, event) {
        this.updateVisibility(ui);
    },

    view_updated: function(ui, event) {
        this.updateVisibility(ui);
    },

    subtype_changed: function(ui, event) {
        this.updateVisibility(ui);
    },

    mCatPreMethod_changed: function(ui, event) {
        this.updateVisibility(ui);
    },

    mContPreMethod_changed: function(ui, event) {
        this.updateVisibility(ui);
    },

    tcPreMethod1_changed: function(ui, event) {
        this.updateVisibility(ui);
    },

    tcPreMethod2_changed: function(ui, event) {
        this.updateVisibility(ui);
    },

    ccPreMethodA_changed: function(ui, event) {
        this.updateVisibility(ui);
    },

    ccPreMethodB_changed: function(ui, event) {
        this.updateVisibility(ui);
    }
};