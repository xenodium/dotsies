all: init global yasnippet

init:
	mkdir -p ~/.emacs.d
	cp init.el ~/.emacs.d/init.el
	cp early-init.el ~/.emacs.d/early-init.el
	cp emacs.png ~/.emacs.d/emacs.png
	mkdir -p ~/.emacs.d/local/
	curl https://raw.githubusercontent.com/xenodium/company-async-files/master/company-async-files.el -o ~/.emacs.d/local/company-async-files.el || echo "No internet connection... skipping company-async-files.el install."
	curl https://raw.githubusercontent.com/xenodium/tmtxt-async-tasks/master/tmtxt-async-tasks.el -o ~/.emacs.d/local/tmtxt-async-tasks.el || echo "No internet connection... skipping tmtxt-async-task install."
	curl https://raw.githubusercontent.com/xenodium/tmtxt-dired-async/master/tmtxt-dired-async.el -o ~/.emacs.d/local/tmtxt-dired-async.el || echo "No internet connection... skipping tmtxt-dired-async install."
	curl https://raw.githubusercontent.com/xenodium/org-starless/master/org-starless.el -o ~/.emacs.d/local/org-starless.el || echo "No internet connection... skipping org-starless install."
	mkdir -p ~/local/bin/
	cp emacssocket ~/local/bin/
	cp open_xcode_file_in_emacs.sh ~/local/bin/
	make -C ar
	make -C features
	make -C vendored

yasnippet:
	mkdir -p ~/.emacs.d/yasnippets
	cp -rf yasnippets/* ~/.emacs.d/yasnippets

yasxcode:
	mkdir -p ~/.emacs.d/yasnippets
	cd yasnippets/personal && python ../generate-xcode-yasnippets.py

ycmd_install:
	rm -rf ~/.emacs.d/local/ycmd
	git clone https://github.com/xenodium/ycmd.git ~/.emacs.d/local/ycmd
	cd ~/.emacs.d/local/ycmd && git submodule update --init --recursive
	cd ~/.emacs.d/local/ycmd && ./build.sh --clang-completer
