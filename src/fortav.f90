module fortav
    !! Video and sound files: what a file holds (fortav_probe), WAV sound
    !! (fortav_wav), and the system FFmpeg commands for codecs fortav does
    !! not decode itself (fortav_tools).
    use fortav_probe
    use fortav_wav
    use fortav_tools
    implicit none
    public
end module fortav
