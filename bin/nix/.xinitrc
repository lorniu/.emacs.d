# public init

[ -f ~/.Xmodmap ] && xmodmap ~/.Xmodmap &
[ -f ~/.Xresources ] && xrdb -merge ~/.Xresources &

# session

case ${1:-xmonad} in
    org|xorg|openbox)
        xterm -geometry 100x30+60+60 &
        exec openbox-session
        ;;
    fce|xfce)
        exec startxfce4
        ;;
    kde|plasma)
        exec startplasma-x11
        ;;
    term|xterm)
        exec xterm
        ;;
    *)
        exec xmonad
        ;;
esac
