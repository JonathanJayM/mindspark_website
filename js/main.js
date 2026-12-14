/* ============================================================
   MindSpark Chess & Scrabble Club — main.js
   Vanilla JS only. Each block waits for the elements it needs,
   so it is safe to load on every page.
   ============================================================ */

document.addEventListener('DOMContentLoaded', () => {

  /* ----------------------------------------------------------
     1. Mobile navigation (hamburger menu)
     ---------------------------------------------------------- */
  const navToggle = document.querySelector('.nav-toggle');
  const mainNav = document.querySelector('.main-nav');

  if (navToggle && mainNav) {
    navToggle.addEventListener('click', () => {
      const isOpen = mainNav.classList.toggle('open');
      navToggle.classList.toggle('open', isOpen);
      navToggle.setAttribute('aria-expanded', isOpen ? 'true' : 'false');
    });

    // Close the menu when a link is chosen
    mainNav.querySelectorAll('a').forEach(link => {
      link.addEventListener('click', () => {
        mainNav.classList.remove('open');
        navToggle.classList.remove('open');
        navToggle.setAttribute('aria-expanded', 'false');
      });
    });
  }

  /* ----------------------------------------------------------
     2. Highlight active page in the navigation
     ---------------------------------------------------------- */
  const currentPage = location.pathname.split('/').pop() || 'index.html';
  document.querySelectorAll('.main-nav a[href]').forEach(link => {
    const href = link.getAttribute('href');
    if (href === currentPage) link.classList.add('active');
  });

  /* ----------------------------------------------------------
     3. Animated impact counters
        Counts from 0 to data-target when scrolled into view.
     ---------------------------------------------------------- */
  const counters = document.querySelectorAll('[data-count]');

  if (counters.length) {
    const animate = el => {
      const target = parseInt(el.dataset.count, 10) || 0;
      const suffix = el.dataset.suffix || '';
      const duration = 1400;
      const start = performance.now();

      const step = now => {
        const progress = Math.min((now - start) / duration, 1);
        // ease-out so it slows down near the end
        const eased = 1 - Math.pow(1 - progress, 3);
        el.textContent = Math.round(target * eased).toLocaleString() + suffix;
        if (progress < 1) requestAnimationFrame(step);
      };
      requestAnimationFrame(step);
    };

    const seen = new WeakSet();
    const observer = new IntersectionObserver(entries => {
      entries.forEach(entry => {
        if (entry.isIntersecting && !seen.has(entry.target)) {
          seen.add(entry.target);
          animate(entry.target);
          observer.unobserve(entry.target);
        }
      });
    }, { threshold: 0.4 });

    counters.forEach(c => observer.observe(c));
  }

  /* ----------------------------------------------------------
     4. Category filtering (gallery + news)
        Buttons carry data-filter="all|chess|scrabble|..."
        Items carry matching data-category.
     ---------------------------------------------------------- */
  document.querySelectorAll('.filter-bar').forEach(bar => {
    const buttons = bar.querySelectorAll('.filter-btn');
    const grid = document.querySelector(bar.dataset.target || '');

    if (!grid) return;
    const items = grid.querySelectorAll('[data-category]');

    buttons.forEach(btn => {
      btn.addEventListener('click', () => {
        buttons.forEach(b => b.classList.remove('active'));
        btn.classList.add('active');
        const filter = btn.dataset.filter;

        items.forEach(item => {
          const match = filter === 'all' || item.dataset.category === filter;
          item.classList.toggle('hide', !match);
        });
      });
    });
  });

  /* ----------------------------------------------------------
     5. Lightbox for the photo gallery
        Click a figure in .gallery-grid to open a large view.
     ---------------------------------------------------------- */
  const gallery = document.querySelector('.gallery-grid');
  const lightbox = document.querySelector('.lightbox');

  if (gallery && lightbox) {
    const lbImg = lightbox.querySelector('img');
    const lbCaption = lightbox.querySelector('.lightbox__caption');
    // Only image tiles join the lightbox — video tiles play in place with their own controls
    const items = Array.from(gallery.querySelectorAll('.gallery-item'))
      .filter(fig => fig.querySelector('img'));
    let current = 0;

    const openAt = index => {
      current = index;
      const fig = items[index];
      const img = fig.querySelector('img');
      const cap = fig.querySelector('figcaption');
      lbImg.src = img.src;
      lbImg.alt = img.alt;
      lbCaption.textContent = cap ? cap.textContent.trim() : '';
      lightbox.classList.add('open');
      document.body.style.overflow = 'hidden';
    };

    const close = () => {
      lightbox.classList.remove('open');
      document.body.style.overflow = '';
    };

    const move = step => {
      // Only navigate among currently visible items
      const visible = items.filter(i => !i.classList.contains('hide'));
      const pos = visible.indexOf(items[current]);
      const next = visible[(pos + step + visible.length) % visible.length];
      openAt(items.indexOf(next));
    };

    items.forEach((fig, i) => {
      fig.addEventListener('click', () => openAt(i));
      fig.setAttribute('tabindex', '0');
      fig.addEventListener('keydown', e => {
        if (e.key === 'Enter' || e.key === ' ') { e.preventDefault(); openAt(i); }
      });
    });

    lightbox.querySelector('.lightbox__close').addEventListener('click', close);
    lightbox.querySelector('.lightbox__nav--prev').addEventListener('click', () => move(-1));
    lightbox.querySelector('.lightbox__nav--next').addEventListener('click', () => move(1));
    lightbox.addEventListener('click', e => { if (e.target === lightbox) close(); });
    document.addEventListener('keydown', e => {
      if (!lightbox.classList.contains('open')) return;
      if (e.key === 'Escape') close();
      if (e.key === 'ArrowLeft') move(-1);
      if (e.key === 'ArrowRight') move(1);
    });
  }

  /* ----------------------------------------------------------
     6. Accordions (safeguarding, FAQs)
        Clicking the button opens its item and closes siblings.
     ---------------------------------------------------------- */
  document.querySelectorAll('.accordion').forEach(acc => {
    acc.querySelectorAll('.accordion__btn').forEach(btn => {
      btn.addEventListener('click', () => {
        const item = btn.parentElement;
        const isOpen = item.classList.contains('open');

        acc.querySelectorAll('.accordion__item').forEach(i => i.classList.remove('open'));
        if (!isOpen) item.classList.add('open');
      });
    });
  });

  /* ----------------------------------------------------------
     7. News modal (expandable article views)
        Buttons with data-article target a .modal with that id.
     ---------------------------------------------------------- */
  const modal = document.querySelector('.modal');

  if (modal) {
    const openModal = id => {
      // Show the overlay, then display only the requested article panel.
      modal.classList.add('open');
      modal.querySelectorAll('.modal__panel').forEach(p => {
        p.classList.toggle('open', p.id === id);
      });
      document.body.style.overflow = 'hidden';
    };
    const closeModal = () => {
      modal.classList.remove('open');
      document.body.style.overflow = '';
    };

    document.querySelectorAll('[data-article]').forEach(btn => {
      btn.addEventListener('click', () => openModal(btn.dataset.article));
    });
    modal.querySelectorAll('.modal__close').forEach(b => b.addEventListener('click', closeModal));
    modal.addEventListener('click', e => { if (e.target === modal) closeModal(); });
    document.addEventListener('keydown', e => {
      if (e.key === 'Escape' && modal.classList.contains('open')) closeModal();
    });
  }

  /* ----------------------------------------------------------
     8. Scroll-to-top button
     ---------------------------------------------------------- */
  const scrollTop = document.querySelector('.scroll-top');

  if (scrollTop) {
    window.addEventListener('scroll', () => {
      scrollTop.classList.toggle('show', window.scrollY > 500);
    }, { passive: true });

    scrollTop.addEventListener('click', () => {
      window.scrollTo({ top: 0, behavior: 'smooth' });
    });
  }

  /* ----------------------------------------------------------
     9. Contact-form submission via FormSubmit
        Forms carry data-formsubmit and post to formsubmit.co,
        which emails the submissions to the club address.
     ---------------------------------------------------------- */
  document.querySelectorAll('form[data-formsubmit]').forEach(form => {
    form.addEventListener('submit', async e => {
      e.preventDefault();

      const btn = form.querySelector('button[type="submit"]');
      const ok = form.querySelector('[data-success]');
      const bad = form.querySelector('[data-error]');
      if (btn) btn.disabled = true;
      if (ok) ok.hidden = true;
      if (bad) bad.hidden = true;

      // Honeypot: bots fill the hidden _honey field. Pretend it worked,
      // but send nothing.
      if (form.querySelector('[name="_honey"]').value !== '') {
        if (ok) { ok.hidden = false; ok.scrollIntoView({ behavior: 'smooth', block: 'center' }); }
        form.reset();
        if (btn) btn.disabled = false;
        return;
      }

      try {
        const res = await fetch(form.action, {
          method: 'POST',
          body: new FormData(form),
          headers: { 'Accept': 'application/json' }
        });
        if (!res.ok) throw new Error('Submission failed');
        if (ok) { ok.hidden = false; ok.scrollIntoView({ behavior: 'smooth', block: 'center' }); }
        form.reset();
      } catch (err) {
        if (bad) { bad.hidden = false; bad.scrollIntoView({ behavior: 'smooth', block: 'center' }); }
      } finally {
        if (btn) btn.disabled = false;
      }
    });
  });
});
