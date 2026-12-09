# public init

[ -f ~/.Xmodmap ] && xmodmap ~/.Xmodmap &
[ -f ~/.Xresources ] && xrdb -merge ~/.Xresources &

# session

case ${1:-xmonad} in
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
