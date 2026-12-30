# Mathlify

A Scala.js library that parses plain-text mathematical expressions into a
typed AST and renders them as structured Laminar HTML elements.


## Use it as a library

Publish a version on your own computer:

```
PUBLISH_VERSION=0.1.0-SNAPSHOT ./mill __.publishLocal
```

The library page of the website has a cookbook. Its code is in `mathlifyLayers/cookbook`, including `makemore.scala`, a script that learns to make up names.

## Note to future Simon:

At commit

https://github.com/Quafadas/Mathlify/commit/8b4a62d67b211d062b1aa81b551d14ecf19e7b95

This shoudl be a one module build for scalaJS, with a test module metals working and ready for AI PRs.

## Before running tests

Run `npm install` to install jsdom