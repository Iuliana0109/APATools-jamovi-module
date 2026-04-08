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

        ui.mixedSlopesBox.$el.hide();
        if (subtype === 'mixed' && ui.addMixedSlopes.value() === true)
            ui.mixedSlopesBox.$el.show();

        ui.twoContSlopesBox.$el.hide();
        if (subtype === 'twoContinuous' && ui.addTwoContSlopes.value() === true)
            ui.twoContSlopesBox.$el.show();

        this.togglePre(ui, 'mCatPreMethod', 'mCatPreAutoBox', 'mCatPreManualBox');
        this.togglePre(ui, 'mContPreMethod', 'mContPreAutoBox', 'mContPreManualBox');
        this.togglePre(ui, 'mIntPreMethod', 'mIntPreAutoBox', 'mIntPreManualBox');
        this.togglePre(ui, 'msPreMethod1', 'msPreAutoBox1', 'msPreManualBox1');
        this.togglePre(ui, 'msPreMethod2', 'msPreAutoBox2', 'msPreManualBox2');

        this.togglePre(ui, 'tcPreMethod1', 'tcPreAutoBox1', 'tcPreManualBox1');
        this.togglePre(ui, 'tcPreMethod2', 'tcPreAutoBox2', 'tcPreManualBox2');
        this.togglePre(ui, 'tcPreMethodInt', 'tcPreAutoBoxInt', 'tcPreManualBoxInt');
        this.togglePre(ui, 'tcsPreMethod1', 'tcsPreAutoBox1', 'tcsPreManualBox1');
        this.togglePre(ui, 'tcsPreMethod2', 'tcsPreAutoBox2', 'tcsPreManualBox2');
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

    addMixedSlopes_changed: function(ui, event) {
        this.updateVisibility(ui);
    },

    addTwoContSlopes_changed: function(ui, event) {
        this.updateVisibility(ui);
    },

    mCatPreMethod_changed: function(ui, event) {
        this.updateVisibility(ui);
    },

    mContPreMethod_changed: function(ui, event) {
        this.updateVisibility(ui);
    },

    mIntPreMethod_changed: function(ui, event) {
        this.updateVisibility(ui);
    },

    msPreMethod1_changed: function(ui, event) {
        this.updateVisibility(ui);
    },

    msPreMethod2_changed: function(ui, event) {
        this.updateVisibility(ui);
    },

    tcPreMethod1_changed: function(ui, event) {
        this.updateVisibility(ui);
    },

    tcPreMethod2_changed: function(ui, event) {
        this.updateVisibility(ui);
    },

    tcPreMethodInt_changed: function(ui, event) {
        this.updateVisibility(ui);
    },

    tcsPreMethod1_changed: function(ui, event) {
        this.updateVisibility(ui);
    },

    tcsPreMethod2_changed: function(ui, event) {
        this.updateVisibility(ui);
    }
};