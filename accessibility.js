(() => {
  const storageKey = 'sherga.accessibility';
  const settings = [
    ['largeText', 'Larger text'],
    ['highContrast', 'Higher contrast'],
    ['reduceMotion', 'Reduce motion'],
  ];
  const root = document.documentElement;
  const main = document.getElementById('main-content');
  let saved = {};

  try {
    saved = JSON.parse(localStorage.getItem(storageKey)) || {};
    if (saved.reduceMotion === undefined && localStorage.getItem('reduced-effects') === 'true') {
      saved.reduceMotion = true;
      localStorage.setItem(storageKey, JSON.stringify(saved));
    }
    localStorage.removeItem('reduced-effects');
  } catch {
    // Preferences still work for the current page when storage is unavailable.
  }

  const disclosure = document.createElement('details');
  disclosure.className = 'accessibility-settings';
  const summary = document.createElement('summary');
  summary.textContent = 'Accessibility settings';
  const fieldset = document.createElement('fieldset');
  const legend = document.createElement('legend');
  legend.textContent = 'Display preferences';
  fieldset.append(legend);

  const inputs = settings.map(([key, name]) => {
    const label = document.createElement('label');
    const input = document.createElement('input');
    input.type = 'checkbox';
    input.name = key;
    input.checked = saved[key] === true;
    label.append(input, name);
    fieldset.append(label);
    return input;
  });

  const reset = document.createElement('button');
  reset.type = 'button';
  reset.textContent = 'Reset preferences';
  const status = document.createElement('span');
  status.className = 'sr-only';
  status.setAttribute('role', 'status');
  fieldset.append(reset, status);
  disclosure.append(summary, fieldset);
  document.querySelector('.skip-link').after(disclosure);

  disclosure.addEventListener('keydown', (event) => {
    if (event.key === 'Escape' && disclosure.open) {
      disclosure.open = false;
      summary.focus();
      event.stopPropagation();
    }
  });

  document.addEventListener('focusin', (event) => {
    if (disclosure.contains(event.target)) return;
    disclosure.open = false;
    disclosure.classList.remove('accessibility-settings-start');
    const focused = event.target.getBoundingClientRect();
    const floating = disclosure.getBoundingClientRect();
    if (focused.width > 0 && focused.height > 0 &&
        focused.width < window.innerWidth * 0.7 &&
        focused.right > floating.left && focused.left < floating.right &&
        focused.bottom > floating.top && focused.top < floating.bottom) {
      disclosure.classList.add('accessibility-settings-start');
    }
  });

  document.addEventListener('click', (event) => {
    if (!disclosure.open || disclosure.contains(event.target)) return;
    const focusWasInside = disclosure.contains(document.activeElement);
    disclosure.open = false;
    if (focusWasInside) summary.focus({ preventScroll: true });
  });

  function applyPreferences() {
    for (const input of inputs) {
      if (input.checked) root.dataset[input.name] = '';
      else delete root.dataset[input.name];
    }
    root.classList.toggle('reduce-effects', root.hasAttribute('data-reduce-motion'));
  }

  fieldset.addEventListener('change', () => {
    status.textContent = '';
    applyPreferences();
    const preferences = Object.fromEntries(inputs.map(({ name, checked }) => [name, checked]));
    try {
      localStorage.setItem(storageKey, JSON.stringify(preferences));
    } catch {
      // Storage access is optional.
    }
  });

  reset.addEventListener('click', () => {
    for (const input of inputs) input.checked = false;
    applyPreferences();
    try {
      localStorage.removeItem(storageKey);
    } catch {
      // Storage access is optional.
    }
    status.textContent = 'Display preferences reset.';
  });

  applyPreferences();

  if (document.body.classList.contains('case-study')) {
    const scrollAreas = [...main.querySelectorAll('pre')];
    for (const table of main.querySelectorAll('table')) {
      const wrapper = document.createElement('div');
      wrapper.className = 'table-scroll';
      table.before(wrapper);
      wrapper.append(table);
      scrollAreas.push(wrapper);
    }

    const observer = new ResizeObserver(() => {
      for (const area of scrollAreas) {
        if (area.scrollWidth > area.clientWidth + 1) area.tabIndex = 0;
        else area.removeAttribute('tabindex');
      }
    });
    for (const area of scrollAreas) observer.observe(area);
  }
})();
