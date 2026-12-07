function getfield(_comp_, _fields_) {
    var fields = [];

    for (const key in _fields_) {
        var field = _fields_[key];
        if (field == "Value") {
            fields.push(_comp_.val);
        } else if (field == "Footprint") {
            fields.push(_comp_.footprint);
        } else {
            if (field in _comp_.extra_fields)
                fields.push(_comp_.extra_fields[field]);
            else
                fields.push('');
        }
    }

    return fields;
}

function getgroup(_comp_, _fields_) {
    var fields = [];

    for (const key in _fields_) {
        var field = _fields_[key];
        if (field == "Value") {
            fields.push(_comp_.val);
        } else if (field == "Footprint") {
            fields.push(_comp_.footprint);
        } else {
            if (field in _comp_.extra_fields)
                fields.push(_comp_.extra_fields[field]);
            else
                fields.push('');
        }
    }

    return fields;
}

function fromaltium(_data_, _config_, _altiumconfig_) {
    //TODO: no nets
    // var _nets = {};
    // nets.push("No Net");
    // _nets["No Net"] = "No Net";

    //TODO: NoBOM<>Skipped looks like it DNP
    // DNP components (item.dnp) are pushed to bom.skipped below.

    var group_fields = _altiumconfig_.group_fields;
    var show_fields = _config_.fields;

    var bom = {};
    bom.B = [];
    bom.F = [];
    bom.both = [];
    bom.fields = {};
    bom.skipped = [];
    // Components that are not to be mounted (DNP) in the current variant.
    // Grouped the same way as the fitted ones, but kept apart so the BOM
    // table can list them in a separate section at the bottom.
    bom.dnp = { F: [], B: [], both: [] };

    var index = 0;

    var fitted = { F: {}, B: {}, both: {} };
    var dnp = { F: {}, B: {}, both: {} };

    function addToGroup(groups, groupKey, item, index) {
        if (!(groupKey in groups)) {
            groups[groupKey] = [];
        }
        groups[groupKey].push([item.ref, index]);
    }

    for (const key in _data_.components) {
        var item = _data_.components[key];
        var groupKey = JSON.stringify(getgroup(item, group_fields));
        var target = item.dnp ? dnp : fitted;

        if (item.layer == "F" || item.layer == "B") {
            addToGroup(target[item.layer], groupKey, item, index);
        }
        addToGroup(target.both, groupKey, item, index);

        if (item.dnp) {
            bom.skipped.push(index);
        }

        bom.fields[index] = getfield(item, show_fields);

        index++;
    }

    for (const layer of ["F", "B", "both"]) {
        for (const key in fitted[layer]) {
            bom[layer].push(fitted[layer][key]);
        }
        for (const key in dnp[layer]) {
            bom.dnp[layer].push(dnp[layer][key]);
        }
    }

    var result = {};

    result.bom = bom;

    result.drawings = _data_.pcbdata.drawings;
    result.edges = _data_.pcbdata.edges;
    result.edges_bbox = _data_.pcbdata.edges_bbox;
    // Filled board shape (outline + cutouts), may be missing in older output
    result.board_shape = _data_.pcbdata.board_shape;
    result.font_data = _data_.pcbdata.font_data;
    result.footprints = _data_.pcbdata.footprints;
    result.metadata = _data_.pcbdata.metadata;
    result.nets = _data_.pcbdata.nets;
    result.tracks = _data_.pcbdata.tracks;
    result.zones = _data_.pcbdata.zones;

    result.ibom_version = "v2.10.0";

    return result;
}

var pcbdata = fromaltium(altiumbom, config, altiumconfig);