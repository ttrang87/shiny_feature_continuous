(function ($) {
  let updatingPicker = false;
  const originalOptions = new WeakMap();

  function parseColumns(value) {
    const columns = value.trim().replace(/^c\s*\(/, "").replace(/\)\s*$/, "")
      .split(/[,;\t\r\n]+/)
      .map(column => column.trim().replace(/^[`'"]|[`'"]$/g, ""))
      .filter(Boolean);
    return [...new Set(columns)];
  }

  function orderPickerOptions(picker, selected) {
    const current = Array.from(picker.options);
    const byName = new Map(current.map(option => [option.value, option]));
    let original = originalOptions.get(picker);
    if (!original || original.length !== current.length ||
        original.some(option => byName.get(option.value) !== option)) {
      original = current;
      originalOptions.set(picker, original);
    }

    const checked = new Set(selected);
    const ordered = [
      ...selected.map(column => byName.get(column)),
      ...original.filter(option => !checked.has(option.value))
    ];
    if (ordered.every((option, i) => current[i] === option)) return false;
    picker.append(...ordered);
    return true;
  }

  $(document).on("rendered.bs.select", "#predictors", function () {
    this.parentElement.querySelector("button[data-id='predictors']")?.removeAttribute("title");
  });

  $(document).on("input", "#predictor_text", function () {
    const picker = document.getElementById("predictors");
    const available = new Set(Array.from(picker.options, option => option.value));
    const selected = parseColumns(this.value).filter(column => available.has(column));
    const current = $(picker).val() || [];
    const changed = selected.length !== current.length ||
        selected.some(column => !current.includes(column));

    updatingPicker = true;
    try {
      if (orderPickerOptions(picker, selected)) {
        $(picker).val(selected).selectpicker("refresh");
      } else if (changed) {
        $(picker).selectpicker("val", selected);
      } else {
        return;
      }
      Shiny.setInputValue(picker.id, $(picker).val());
    } finally {
      updatingPicker = false;
    }
  });

  $(document).on("changed.bs.select", "#predictors", function (event, index, checked, previous) {
    // Bootstrap includes the prior selection for clicks and select-all actions.
    if (updatingPicker) return;

    const picker = this;
    const editor = document.getElementById("predictor_text");
    const selected = $(picker).val() || [];
    const existing = parseColumns(editor.value);
    const columns = existing.filter(column => selected.includes(column));
    columns.push(...selected.filter(column => !columns.includes(column)));
    if (previous !== undefined) {
      editor.value = columns.join("\n");
      Shiny.setInputValue(editor.id, editor.value);
    }
    queueMicrotask(() => {
      const current = $(picker).val() || [];
      if (columns.length === current.length && columns.every(column => current.includes(column)) &&
          orderPickerOptions(picker, columns)) {
        $(picker).selectpicker("refresh");
      }
    });
  });
})(jQuery);
