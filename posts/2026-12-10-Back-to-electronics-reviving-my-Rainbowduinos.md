---

title: "Back to electronics: reviving my Rainbowduinos"
lastmod: 2026-12-10

---

I have always wanted to learn electronics. I love my job as a software 
developer, but sometimes I miss working with my hands. Electronics scratches 
that itch: you prototype on a breadboard, wire things with dupont cables, use a 
soldering iron... I had tons of fun building my 
[mechanical](/posts/2021-06-25-A-good-enough-mechanical-keyboard.html) 
[keyboards](/posts/2023-03-31-Going-split.html) or [my DIY 
gameboy](/posts/2021-12-21-The-coolest-DIY-project-around.html) for instance.

Every now and then, the itch comes back: "I need to learn electronics now". 
This happened again recently and I found myself looking for ideas and projects, 
until I remembered I had this unfinished project in a shoebox.

![](/images/rainbowduino-shoebox.jpg)

This is from back in 2011. Back then I thought: "Ok, let's learn electronics 
for good. I'll build a screen out of these, it's going to be fun". The box 
contains a set of 
[Rainbowduinos](https://wiki.seeedstudio.com/Rainbowduino_LED_driver_platform-ATmega328/), 
Arduino-compatible boards developed by [Seeed 
Studio](https://seeedstudio.com/), each driving an 8x8 RGB LED matrix, and they 
can be daisy-chained to build bigger displays. Very cool stuff, but I didn't 
have enough time and moved on to other projects.

I don't like leaving things unfinished though, so I kept everything in a 
drawer, knowing I would come back to it at some point.

At the time I was hacking in C++ with the Arduino IDE. A lot has changed since: 
I got really into Haskell, and when Rust took off I jumped on the train for 
[some](/posts/2024-01-30-Advent-of-code-2023.html) 
[of](/posts/2023-06-01-A-perfect-pet-project-to-learn-Rust.html) [my 
projects](/posts/2026-03-10-The-Badger-2350-is-a-cool-e-ink-badge.html).

I first tried the existing firmware, but none of it worked properly with 
multiple daisy-chained Rainbowduinos, which was exactly what I wanted to do.

So I ended up writing [my 
own](https://github.com/jecaro/rainbowduino-rs). The Rust ecosystem already 
has everything needed to target Arduino, and it was a good opportunity to keep 
practicing with this promising language.

Here is a simple demo of the firmware running:

![](/images/rainbowduino-plasma.webp)

To start, I went for the simplest design: the firmware displays a framebuffer 
sent over I2C, and it works pretty well. For now, the frames come from another 
Arduino, but ultimately I'd like to send them straight from a computer.

Here are some ideas I plan to implement:

- Basic clock
- Weather station
- Audio spectrum visualizer
- Random pixel art

This time, I'm really committed to learning electronics. I also got into 
Home Assistant, which gave me a nice backlog of cool electronics projects for 
my house.
