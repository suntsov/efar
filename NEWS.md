# eFar NEWS

## Change log

### Version 1.35
* **Performance** File search is significantly faster: wildcard masks are compiled once, found files are sent to the main process in batches, file attributes are taken from the directory listing instead of being read again for every result, and text search reads/decodes each file once with incremental line counting
* **Performance** Fast search reuses a cached directory listing instead of re-reading the directory on every keystroke, and treats the search string literally unless it contains `*`
* **Performance** Subprocess message filtering and result draining no longer exhibit quadratic behavior or block indefinitely
* **New** Search options `efar-search-max-file-size`, `efar-search-max-hits-per-file`, `efar-search-history-max` and `efar-search-ignored-directories`
* **Bugfix** Directory symlink cycles are detected and skipped; regular expression text search uses the correct search function during encoding detection

### Version 1.35
* **Bugfix** Mouse wheel no longer scrolls the whole eFar screen. On X11/GTK and in terminal frames wheel events are reported as `mouse-4`/`mouse-5` and are now handled by eFar itself instead of the global `mwheel-scroll` command
* **Bugfix** eFar buffer always fits its window, so it cannot be scrolled natively and shift all panels. Panel height is now calculated with `window-body-height` instead of `window-height`, which also includes the mode line, header line and window dividers

### Version 1.34
* **Change** When starting eFar with universal argument (**C-u M-x efar**) the directory of current buffer is now opened in active panel instead of left panel
* **Bugfix** Search inside files containing Cyrillic text works correctly now. Query string and search results are passed to background processes in UTF-8 encoding instead of ISO Latin-1, and contents of searched files are decoded automatically among common coding systems (UTF-8, windows-1251, koi8-r, ISO Latin variants)
* **Performance** Searching with plain ASCII queries skips decoding-selection processing

### Version 1.33
* **Bugfix** Do not restart subprocesses each time after background task execution

### Version 1.32
* **New** Working with archives:  
  Displaying content of archive files (.zip, .7z, .tar, .tar.gz, .tar.bz2)  
  Reading content of files inside archives with **F3**
  
### Version 1.31
* **Bugfix** Error when search finished caused by trying to kill already killed subprocess

### Version 1.30
* **New** Enable file operations (copy, move, delete) in file search results

### Version 1.29
* **New** Right-click file selection (https://github.com/suntsov/efar/issues/27)
* **Bugfix** Switch to other panel by TAB in single panel mode (https://github.com/suntsov/efar/issues/26)
* **Bugfix** Make eFar buffer stop keeping undo information

### Version 1.28
* **Bugfix**: fix errors on removal, renaming/copying when helm is activated 
* **Performance**: don't refresh whole eFar when moving cursor

### Version 1.27
* **Bugfix**: fix color theme for directory comparison mode
* **Bugfux**: cursor disappears when scrolling with PgDN to the bottom of long file list

### Version 1.26
* **New**: The way of key binding castomization changed. See [Readme](README.md) for details.  
Default eFar key bindings used in previous versions have been changed according to the [Emacs Key Binding Conventions](https://www.gnu.org/software/emacs/manual/html_node/elisp/Key-Binding-Conventions.html).  
  Actual key bindings you can check by **C-e ? (M-x efar-do-show-help)**  
  In case if you'd like to get back to previous configuration you can load [get-back-keys.el](adds/get-back-keys.el) in your Emacs init file.  

### Version 1.25
* **New**: Color themes  
Press **\<C-t\>** to switch color theme. For now four themes available: blue, black, white and sand.
* **Bugfix**: disable batch replace and rename functions in modes other than files and file search modes

### Version 1.24
* **New**: Search history  
From now on all search requests and results are stored in search history.  
Search history by default opened with **\<C-f7\>**.  
When eFar restarts search history is cleaned up.
* **New**: Blink red in status bar on errors/warning.
* **Bugfix**: files skipped during file search/directory comparison are not shown in the additional information results.
* **Bugfix**: read files in normal mode (not literally) when searching text.

### Version 1.23 (Melpa stable)
* **Bugfix**: [issue #17](https://github.com/suntsov/efar/issues/17).
  
### Version 1.22
* **New**: Directory comparator implemented  
To compare content of two directories open these directories in left and right panels and press **\<M-f6\>**. See Readme for details.
* Fixes for some minor bugs.
* Sub-processing code refactoring and optimization.
  
### Changes in versions prior version 1.22 have not been documented...
