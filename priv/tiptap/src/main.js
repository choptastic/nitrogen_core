/*
 * #tiptap{} — the DOM side of the element.
 *
 * The element renders a mount point (with a toolbar skeleton) plus a hidden
 * input that carries the editor's value. The editor is headless: Tiptap gives
 * us the document model, ProseMirror the editing surface, and this file the
 * small toolbar and the glue that keeps the hidden input in sync.
 *
 *   [data-tiptap]                    the mount point rendered by the element
 *   [data-tiptap-target="FieldId"]   id of the hidden input that posts the value
 *   [data-tiptap-format="markdown"]  "markdown" or "html"
 *
 * Rebuilt with priv/tiptap/build.sh; do not edit priv/www/tiptap.js by hand.
 */
import { Editor } from '@tiptap/core'
import StarterKit from '@tiptap/starter-kit'
import { Markdown } from '@tiptap/markdown'
import { Placeholder } from '@tiptap/extensions'

const MOUNT = '[data-tiptap]'
const SURFACE = '.tiptap_surface'
const TOOLBAR = '.tiptap_toolbar'

/* Every editor we created, keyed by its Nitrogen id. The registry lives on
   window.Nitrogen because Nitrogen may evaluate a dependency script more than
   once (once per wired element); each copy must see the same editors. */
const NS = (window.Nitrogen = window.Nitrogen || {})
const editors = (NS.$tiptap_registry = NS.$tiptap_registry || {})

const COMMANDS = {
    bold: (chain) => chain.toggleBold(),
    italic: (chain) => chain.toggleItalic(),
    underline: (chain) => chain.toggleUnderline(),
    strike: (chain) => chain.toggleStrike(),
    code: (chain) => chain.toggleCode(),
    heading2: (chain) => chain.toggleHeading({ level: 2 }),
    heading3: (chain) => chain.toggleHeading({ level: 3 }),
    bullet_list: (chain) => chain.toggleBulletList(),
    ordered_list: (chain) => chain.toggleOrderedList(),
    blockquote: (chain) => chain.toggleBlockquote(),
    code_block: (chain) => chain.toggleCodeBlock(),
    horizontal_rule: (chain) => chain.setHorizontalRule(),
    undo: (chain) => chain.undo(),
    redo: (chain) => chain.redo()
}

/* Whether a toolbar button should look pressed. */
const IS_ACTIVE = {
    bold: (e) => e.isActive('bold'),
    italic: (e) => e.isActive('italic'),
    underline: (e) => e.isActive('underline'),
    strike: (e) => e.isActive('strike'),
    code: (e) => e.isActive('code'),
    heading2: (e) => e.isActive('heading', { level: 2 }),
    heading3: (e) => e.isActive('heading', { level: 3 }),
    bullet_list: (e) => e.isActive('bulletList'),
    ordered_list: (e) => e.isActive('orderedList'),
    blockquote: (e) => e.isActive('blockquote'),
    code_block: (e) => e.isActive('codeBlock')
}

function hidden_for(id) {
    return document.querySelector('.wfid_' + id)
}

function sync(editor, hidden, format) {
    if (!hidden) return
    hidden.value = format === 'html' ? editor.getHTML() : editor.getMarkdown()
}

function paint_toolbar(mount, editor) {
    if (!mount.querySelector(TOOLBAR)) return
    const buttons = mount.querySelectorAll(TOOLBAR + ' [data-command]')
    Array.prototype.forEach.call(buttons, function (button) {
        const name = button.getAttribute('data-command')
        const active = IS_ACTIVE[name]
        button.classList.toggle('tiptap_button_active', !!(active && active(editor)))
        button.setAttribute('aria-pressed', active && active(editor) ? 'true' : 'false')
    })
}

function bind_toolbar(mount, editor) {
    const toolbar = mount.querySelector(TOOLBAR)
    if (!toolbar) return
    toolbar.addEventListener('click', function (event) {
        const button = event.target.closest('[data-command]')
        if (!button) return
        event.preventDefault()
        const name = button.getAttribute('data-command')
        const command = COMMANDS[name]
        if (command) command(editor.chain().focus()).run()
        paint_toolbar(mount, editor)
    })
}

function add_link(editor) {
    const previous = editor.getAttributes('link').href || ''
    const href = window.prompt('Link URL', previous)
    if (href === null) return
    const chain = editor.chain().focus().extendMarkRange('link')
    if (href === '') chain.unsetLink().run()
    else chain.setLink({ href: href }).run()
}

function build(mount) {
    if (mount.getAttribute('data-tiptap-ready')) return

    const id = mount.getAttribute('data-tiptap-id')
    const target = mount.getAttribute('data-tiptap-target')
    const format = mount.getAttribute('data-tiptap-format') === 'html' ? 'html' : 'markdown'
    const hidden = hidden_for(target)
    const surface = mount.querySelector(SURFACE)
    const placeholder = mount.getAttribute('data-tiptap-placeholder') || ''
    if (!surface || !hidden) return

    mount.setAttribute('data-tiptap-ready', 'true')

    /* The editor's callbacks can fire while it is still being constructed, so
       `editor` is assigned after and every callback checks it first. */
    let editor = null

    editor = new Editor({
        element: surface,
        extensions: [
            StarterKit,
            Markdown,
            Placeholder.configure({ placeholder: placeholder })
        ],
        content: hidden.value || '',
        contentType: format,
        editable: mount.getAttribute('data-tiptap-editable') !== 'false',
        editorProps: {
            attributes: { class: 'tiptap_content', role: 'textbox', 'aria-multiline': 'true' }
        },
        onUpdate: function () {
            if (editor) sync(editor, hidden, format)
        },
        onSelectionUpdate: function () {
            if (editor) paint_toolbar(mount, editor)
        },
        onTransaction: function () {
            if (editor) paint_toolbar(mount, editor)
        }
    })

    /* Register before touching the DOM around it: a broken toolbar must not
       cost the page its editor. */
    editors[id] = editor

    const link = mount.querySelector('[data-command="link"]')
    if (link) {
        link.addEventListener('click', function (event) {
            event.preventDefault()
            add_link(editor)
        })
    }

    bind_toolbar(mount, editor)
    paint_toolbar(mount, editor)

    /* The hidden input is the value that gets posted, so keep it correct even
       if the change event never fired (paste, programmatic set, initial load). */
    sync(editor, hidden, format)
}

function init() {
    Array.prototype.forEach.call(document.querySelectorAll(MOUNT), build)
}

/* The element calls this before every postback, the same way #tinymce does,
   so a postback always carries the current document. */
function sync_all() {
    Array.prototype.forEach.call(document.querySelectorAll(MOUNT), function (mount) {
        const id = mount.getAttribute('data-tiptap-id')
        const editor = editors[id]
        if (!editor) return
        const format = mount.getAttribute('data-tiptap-format') === 'html' ? 'html' : 'markdown'
        sync(editor, hidden_for(mount.getAttribute('data-tiptap-target')), format)
    })
}

window.Nitrogen = window.Nitrogen || {}
window.Nitrogen.$tiptap_init = init
window.Nitrogen.$tiptap_sync_all = sync_all

/* Accessors for page code and for the test suite. */
window.Nitrogen.$tiptap = function (id) {
    return editors[id]
}

window.Nitrogen.$tiptap_ids = function () {
    return Object.keys(editors)
}

window.Nitrogen.$tiptap_get = function (id, format) {
    const editor = editors[id]
    if (!editor) return undefined
    return format === 'html' ? editor.getHTML() : editor.getMarkdown()
}

window.Nitrogen.$tiptap_set = function (id, content, format) {
    const editor = editors[id]
    if (!editor) return false
    editor.commands.setContent(content || '', { contentType: format || 'markdown' })
    sync_all()
    return true
}

if (document.readyState === 'loading') {
    document.addEventListener('DOMContentLoaded', init)
} else {
    init()
}
