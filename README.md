# collections
Collections are group of objects that are can be iterated in convenient fashion. This is a Modern Fortran Collections Library containing interfaces (Iterable, Collection, List, Set) and implementations (LinkedList, HashSet and TreeSet). 

## Available Collections

### List
`linked_list_class` implements a doubly linked list that satisfies the `collection` interface and offers iterator support for safe traversal.

### Map
`hashtable_class` implements a basic hash-table backed map and `map_interface` defines the operations shared by future map implementations.

### Set
Set semantics build on the collection abstractions; specialized set implementations reuse the iterable/collection contracts defined in this repository.

## Development Guidelines

Refer to `AGENTS.md` for coding standards such as explicit `pure`/`impure` procedure attributes and constructor/destructor conventions.

[![Build Status](https://travis-ci.org/komahanb/collections.svg?branch=master)](https://travis-ci.org/komahanb/collections)
