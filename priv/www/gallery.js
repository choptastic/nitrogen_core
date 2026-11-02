/*
 * #gallery{} — the only script the element needs.
 *
 * Everything else is server-rendered markup: the stage, the arrows, the
 * thumbnail strip and Nitrogen's own #lightbox{} are already in the document.
 * This file swaps which image is showing, and opens/closes the lightbox.
 */
(function () {
    'use strict';

    var GALLERY = '[data-gallery]';
    var IMAGE = '[data-gallery-image]';
    var THUMB = '[data-gallery-thumb]';
    var PREV = '[data-gallery-prev]';
    var NEXT = '[data-gallery-next]';
    var LIGHTBOX = '[data-gallery-lightbox]';
    var LIGHTBOX_IMAGE = '[data-gallery-lightbox-image]';
    var CLOSE = '[data-gallery-close]';

    function thumbs(root) {
        return Array.prototype.slice.call(root.querySelectorAll(THUMB));
    }

    function current(root) {
        var all = thumbs(root);
        for (var i = 0; i < all.length; i++) {
            if (all[i].classList.contains('gallery_thumb_active')) return i;
        }
        return 0;
    }

    function show(root, index) {
        var all = thumbs(root);
        if (!all.length) return;

        var next = Math.max(0, Math.min(all.length - 1, index));
        var src = all[next].getAttribute('data-src');
        var big = root.querySelector(IMAGE);
        var bigLightbox = root.querySelector(LIGHTBOX_IMAGE);

        if (big) big.setAttribute('src', src);
        if (bigLightbox) bigLightbox.setAttribute('src', src);

        all.forEach(function (thumb, i) {
            thumb.classList.toggle('gallery_thumb_active', i === next);
            thumb.setAttribute('aria-current', i === next ? 'true' : 'false');
        });
        root.setAttribute('data-gallery-index', String(next));
    }

    function lightbox(root) {
        return root.querySelector(LIGHTBOX);
    }

    function open(root) {
        var box = lightbox(root);
        if (!box) return;
        box.style.display = '';
        var close = box.querySelector(CLOSE);
        if (close) close.focus();
    }

    function close(root) {
        var box = lightbox(root);
        if (!box) return;
        box.style.display = 'none';
        var big = root.querySelector(IMAGE);
        if (big) big.focus();
    }

    function bind(root) {
        if (root.getAttribute('data-gallery-bound')) return;
        root.setAttribute('data-gallery-bound', 'true');

        root.addEventListener('click', function (event) {
            var target = event.target.closest ? event.target.closest(
                [THUMB, PREV, NEXT, CLOSE, LIGHTBOX, IMAGE].join(',')) : null;
            if (!target || !root.contains(target)) return;

            if (target.matches(THUMB)) {
                show(root, thumbs(root).indexOf(target));
            } else if (target.matches(PREV)) {
                show(root, current(root) - 1);
            } else if (target.matches(NEXT)) {
                show(root, current(root) + 1);
            } else if (target.matches(CLOSE)) {
                close(root);
            } else if (target.matches(IMAGE)) {
                open(root);
            } else if (target.matches(LIGHTBOX)) {
                /* only the backdrop itself, not the image inside it */
                if (event.target === target) close(root);
            }
        });

        root.addEventListener('keydown', function (event) {
            if (event.key === 'ArrowLeft') {
                show(root, current(root) - 1);
            } else if (event.key === 'ArrowRight') {
                show(root, current(root) + 1);
            } else if (event.key === 'Escape') {
                close(root);
            }
        });
    }

    function init() {
        Array.prototype.slice.call(document.querySelectorAll(GALLERY)).forEach(bind);
    }

    /* the element wires Nitrogen.$gallery_init() through dependency_js; the
       DOMContentLoaded hook covers galleries that appear after a postback */
    Nitrogen.$gallery_init = init;

    if (document.readyState === 'loading') {
        document.addEventListener('DOMContentLoaded', init);
    } else {
        init();
    }
})();
