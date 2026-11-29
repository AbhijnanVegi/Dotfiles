-- Copy / Paste
hl.bind("SUPER + V", hl.dsp.exec_cmd("wl-paste --primary | wl-copy"), { desc = "Copy primary to clipboard" })
hl.bind("SUPER + CTRL + V", hl.dsp.exec_cmd("noctalia msg panel-open clipboard"), { desc = "Clipboard history" })
