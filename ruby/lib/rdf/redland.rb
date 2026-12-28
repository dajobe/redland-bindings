require 'rdf/redland/world'
require 'rdf/redland/uri'
require 'rdf/redland/node'
require 'rdf/redland/util'
require 'rdf/redland/stream'
require 'rdf/redland/statement'
require 'rdf/redland/store'
require 'rdf/redland/model'
require 'rdf/redland/parser'
require 'rdf/redland/queryresults'
require 'rdf/redland/query'
require 'rdf/redland/resource'
require 'rdf/redland/serializer'
require 'rdf/redland/constants'

# This module initialises the Redland library and references all
# resources from it.

module Redland
end

if $0 == __FILE__
  
#  world = Redland::World.new()
#  world = nil
  puts "listing instances of World: "
  ObjectSpace.each_object(Redland::World){|obj|
    p obj
  }
  puts "DONE"
  puts "Running the garbage collector"
  GC.start
  puts "Listing remaining instances of World:"
  ObjectSpace.each_object(Redland::World){|obj|
    p obj
  }
  puts "DONE"
end






