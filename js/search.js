/* ============================================================
   MindSpark Chess & Scrabble Club — search.js
   Client-side search across all pages of the site.

   How it works (no server needed):
   1. The first time a visitor searches, this script quietly
      downloads each page listed in PAGES below.
   2. It strips out the HTML tags and keeps the visible text,
      plus each page's title and menu name.
   3. Your words are matched against that text. The best
      matching pages are shown in a popup with a snippet,
      and clicking a result takes you to that page.
   ============================================================ */

(function () {
  'use strict';

  // Every searchable page: file name → name shown in the results.
  var PAGES = [
    { file: 'index.html',           name: 'Home' },
    { file: 'about.html',           name: 'About' },
    { file: 'programmes.html',      name: 'Programmes' },
    { file: 'events.html',          name: 'Events' },
    { file: 'impact-gallery.html',  name: 'Impact & Gallery' },
    { file: 'mentorship.html',      name: 'Mentorship' },
    { file: 'welfare.html',         name: 'Welfare' },
    { file: 'get-involved.html',    name: 'Get Involved' },
    { file: 'contact.html',         name: 'Contact' }
  ];

  var index = null;   // built lazily on first search
  var building = null; // promise while the index is being built

  /* ----------------------------------------------------------
     Build the index: fetch each page and keep its plain text
     ---------------------------------------------------------- */
  function buildIndex() {
    if (index) return Promise.resolve(index);
    if (building) return building;

    building = Promise.all(PAGES.map(function (page) {
      return fetch(page.file)
        .then(function (res) { return res.text(); })
        .then(function (html) {
          var doc = new DOMParser().parseFromString(html, 'text/html');

          // Skip anything that is not visible content
          doc.querySelectorAll('script, style, noscript').forEach(function (el) {
            el.remove();
          });

          var title = (doc.querySelector('title') || {}).textContent || page.name;
          // Only the <main> block, so menu/footer text is not searched twice
          var main = doc.querySelector('main') || doc.body;
          var text = (main.textContent || '').replace(/\s+/g, ' ').trim();

          return { file: page.file, name: page.name, title: title, text: text };
        })
        .catch(function () {
          // If one page cannot be fetched, search the rest anyway
          return { file: page.file, name: page.name, title: page.name, text: '' };
        });
    }))
      .then(function (pages) {
        index = pages;
        return pages;
      });

    return building;
  }

  /* ----------------------------------------------------------
     Scoring: how well does a page match the query?
     ---------------------------------------------------------- */
  function searchPages(pages, query) {
    var terms = query.toLowerCase().split(/\s+/).filter(Boolean);
    if (!terms.length) return [];

    var results = [];

    pages.forEach(function (page) {
      var haystack = (page.text + ' ' + page.title).toLowerCase();
      var score = 0;
      var firstPos = -1;

      terms.forEach(function (term) {
        var count = 0;
        var pos = haystack.indexOf(term);
        while (pos !== -1) {
          count++;
          if (firstPos === -1) firstPos = pos;
          pos = haystack.indexOf(term, pos + term.length);
        }
        if (count === 0) score = -1; // every word must appear somewhere
        if (score >= 0) score += count;
      });

      // Word(s) in the page title count extra — a title match is
      // usually what the visitor is looking for.
      var titleLower = page.title.toLowerCase();
      terms.forEach(function (term) {
        if (titleLower.indexOf(term) !== -1) score += 5;
      });

      if (score > 0) {
        results.push({ page: page, score: score, pos: firstPos });
      }
    });

    results.sort(function (a, b) { return b.score - a.score; });
    return results.slice(0, 8); // show at most 8 results
  }

  /* ----------------------------------------------------------
     Snippet: a short piece of the page around the first match
     ---------------------------------------------------------- */
  function makeSnippet(page, pos, query) {
    var text = page.text;
    if (pos < 0) return text.slice(0, 140) + '…';

    var start = Math.max(0, pos - 60);
    var snippet = text.slice(start, start + 180).trim();
    if (start > 0) snippet = '…' + snippet;
    if (start + 180 < text.length) snippet += '…';

    // Wrap the searched words in <mark> so they stand out
    var terms = query.toLowerCase().split(/\s+/).filter(Boolean)
      .sort(function (a, b) { return b.length - a.length; }); // longest first
    terms.forEach(function (term) {
      var safe = term.replace(/[.*+?^${}()|[\]\\]/g, '\\$&'); // escape regex characters
      snippet = snippet.replace(new RegExp(safe, 'gi'), function (m) {
        return '<mark>' + m + '</mark>';
      });
    });
    return snippet;
  }

  /* ----------------------------------------------------------
     The search popup (created once, hidden until opened)
     ---------------------------------------------------------- */
  var overlay, dialog, input, resultsBox, status;

  function buildPopup() {
    overlay = document.createElement('div');
    overlay.className = 'search-overlay';
    overlay.hidden = true;
    overlay.innerHTML =
      '<div class="search-dialog" role="dialog" aria-modal="true" aria-label="Search this website">' +
      '  <div class="search-dialog__bar">' +
      '    <svg class="search-dialog__icon" viewBox="0 0 24 24" width="20" height="20" aria-hidden="true"><circle cx="11" cy="11" r="7" fill="none" stroke="currentColor" stroke-width="2"/><path d="M20 20l-4-4" stroke="currentColor" stroke-width="2" stroke-linecap="round"/></svg>' +
      '    <input type="search" class="search-dialog__input" placeholder="Search the website…" aria-label="Search this website">' +
      '    <button type="button" class="search-dialog__close" aria-label="Close search">&times;</button>' +
      '  </div>' +
      '  <p class="search-dialog__status" hidden></p>' +
      '  <ul class="search-dialog__results"></ul>' +
      '</div>';
    document.body.appendChild(overlay);

    dialog = overlay.querySelector('.search-dialog');
    input = overlay.querySelector('.search-dialog__input');
    resultsBox = overlay.querySelector('.search-dialog__results');
    status = overlay.querySelector('.search-dialog__status');

    overlay.addEventListener('click', function (e) {
      if (e.target === overlay) close();
    });
    overlay.querySelector('.search-dialog__close').addEventListener('click', close);
    document.addEventListener('keydown', function (e) {
      if (e.key === 'Escape' && !overlay.hidden) close();
    });

    var debounceTimer = null;
    input.addEventListener('input', function () {
      clearTimeout(debounceTimer);
      debounceTimer = setTimeout(runSearch, 200); // wait until typing pauses
    });
    input.addEventListener('keydown', function (e) {
      if (e.key === 'Enter') runSearch();
    });
  }

  function open() {
    if (!overlay) buildPopup();
    overlay.hidden = false;
    document.body.classList.add('search-open'); // stops the page behind from scrolling
    input.value = '';
    resultsBox.innerHTML = '';
    status.hidden = true;
    input.focus();
  }

  function close() {
    overlay.hidden = true;
    document.body.classList.remove('search-open');
  }

  /* ----------------------------------------------------------
     Run the search and render the results
     ---------------------------------------------------------- */
  function runSearch() {
    var query = input.value.trim();

    if (query.length < 2) {
      resultsBox.innerHTML = '';
      status.hidden = false;
      status.textContent = 'Type at least two letters to search.';
      return;
    }

    status.hidden = false;
    status.textContent = 'Searching…';
    resultsBox.innerHTML = '';

    buildIndex().then(function (pages) {
      var results = searchPages(pages, query);

      if (!results.length) {
        status.textContent = 'No results for “' + query + '”. Try another word?';
        return;
      }

      status.textContent = results.length +
        (results.length === 1 ? ' page matches' : ' pages match') + ' “' + query + '”';

      results.forEach(function (r) {
        var li = document.createElement('li');
        li.className = 'search-result';
        li.innerHTML =
          '<a class="search-result__link" href="' + r.page.file + '">' +
          '  <span class="search-result__page">' + r.page.name + '</span>' +
          '  <span class="search-result__title">' + r.page.title + '</span>' +
          '  <span class="search-result__snippet">' + makeSnippet(r.page, r.pos, query) + '</span>' +
          '</a>';
        li.querySelector('a').addEventListener('click', close);
        resultsBox.appendChild(li);
      });
    }).catch(function () {
      status.textContent = 'Sorry — search could not load the pages. ' +
        'This can happen if the site is opened as a local file instead of a web address.';
    });
  }

  /* ----------------------------------------------------------
     Wire up the search button in the menu bar
     ---------------------------------------------------------- */
  document.addEventListener('DOMContentLoaded', function () {
    var button = document.querySelector('.search-toggle');
    if (button) button.addEventListener('click', open);

    // Press "/" anywhere to open search, like on many websites
    document.addEventListener('keydown', function (e) {
      if (e.key === '/' && !overlay && !/^(INPUT|TEXTAREA)$/.test(document.activeElement.tagName)) {
        e.preventDefault();
        open();
      }
    });
  });
})();
