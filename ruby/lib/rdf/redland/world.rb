# This is what all the other files need.  They require this file and not
# rdf/redland, which requires them.

# Load the interface to the C shared library
require 'redland'

module Redland

  # Error class specific to this package

  class RedlandError < RuntimeError
  end

  # Incorrect node type

  class NodeTypeError < RedlandError
  end

  # The world object is the single global variable in Redland that
  # all the classes, their factories and implementations reference.
  #
  # In most programs there should be only one Redland world, using
  # multiple models although multiple worlds are possible.

  class World
     #include Singleton
    attr_accessor :world

    # Create new RDF World object (constructor)
    def initialize()
      @world = Redland::librdf_new_world()
      Redland::librdf_world_open(@world)
      ObjectSpace.define_finalizer(self,World.create_finalizer(@world))
    end

    def World.create_finalizer(world)
      proc {|id| "Finalizer on #{id}"
        #log_final.info "closing world"
        # This is commented out because Ruby fails to guarantee this
        # is called after all other redland destructors
        #Redland::librdf_free_world world
      }
    end
  end

  # Initialize Globals
  $world = Redland::World.new()
#  $log_final = Log4r::Logger.new('log_final')
#  outfile = Log4r::FileOutputter.new('final.log',:filename=>"final.log")
#  $log_final.outputters = outfile
#  $log_final.level = Log4r::DEBUG

  # The classes use each other.  So that requiring only one of the files is
  # enough to use all of them, the others are loaded when they are first used.
  {'uri'=>[:Uri],
   'node'=>[:Node,:BNode,:Namespace,:Literal],
   'resource'=>[:Resource],
   'statement'=>[:Statement],
   'stream'=>[:Stream,:NodeIterator],
   'store'=>[:TripleStore,:MemoryStore,:HashStore,:HashOpen,:FileStore],
   'model'=>[:Model,:MergedModel],
   'parser'=>[:Parser,:ContextParser],
   'serializer'=>[:Serializer],
   'query'=>[:Query],
   'queryresults'=>[:QueryResults],
   'util'=>[:Util,:LibrdfHandle,:StorageHandle],
   'constants'=>[:RDFNS,:RDF,:DESCRIPTION,:ID,:ABOUT,:BAG_ID,:PARSE_TYPE,
                 :RESOURCE,:LI,:NODE_ID,:DATATYPE,:SEQ,:BAG,:ALT,:STATEMENT,
                 :PROPERTY,:XMLLiteral,:LIST,:SUBJECT,:PREDICATE,:OBJECT,
                 :TYPE,:VALUE,:FIRST,:REST,:CORE_SYNTAX_TERMS,:SYNTAX_TERMS]
  }.each do |file,names|
    names.each{|name| autoload(name,"rdf/redland/#{file}")}
  end

end
