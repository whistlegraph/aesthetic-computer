# Aesel command integration for Fish.
#
# Aesel claims `ac` and `easel`. It deliberately does not claim `aesthetic`
# any more: that name belongs to the Aesthetic Computer platform helper, and
# the tool only held it while it was still called Aesthetic Code.
if functions -q ac; and not functions -q ac-repo
    functions --copy ac ac-repo
end

functions --erase ac easel

function ac --description 'Open Aesel in this terminal'
    command $HOME/.local/bin/ac $argv
end

function easel --description 'Open Aesel'
    command $HOME/.local/bin/easel $argv
end

function aesel --description 'Open Aesel in this terminal (aesel app opens the Mac app)'
    command $HOME/.local/bin/aesel $argv
end

# `a` is a shortcut the installer takes only when nothing else answers to it,
# so it is defined only where that link exists and no `a` function does.
if test -e $HOME/.local/bin/a; and not functions -q a
    function a --description 'Open Aesel in this terminal'
        command $HOME/.local/bin/a $argv
    end
end
