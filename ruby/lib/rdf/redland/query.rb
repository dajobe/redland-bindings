require 'rdf/redland/world'
require 'rdf/redland/stream'

module Redland

  # This class provides query language support for RDF models either
  # via an adaptor class or direct by persistant storage.

  class Query

    attr_reader :query

    # Constructor - create a new Query object
    # query - the query string
    # language -  the name of the query language
    # uri -  the URI identifying the query language
    # base_uri -  the base URI of the query
    #
    # The URIs can be anything that Uri.new takes.  Raises a RedlandError if
    # librdf does not have the query language.
    def initialize(query,language=nil,uri=nil,base_uri=nil)
      uri = Uri.new(uri) if uri
      base_uri = Uri.new(base_uri) if base_uri
      @language = language
      @uri = uri
      @query = Redland.librdf_new_query($world.world,language,
                                        uri ? uri.uri : nil,query,
                                        base_uri ? base_uri.uri : nil)
      raise RedlandError.new("Query construction failed") if not @query
      ObjectSpace.define_finalizer(self,Query.create_finalizer(@query))
    end

    # Execute a query on a model
    def execute(model)
      results=Redland.librdf_query_execute(@query,model.model)
      if not results
        return nil
      else
        return QueryResults.new(results,model)
      end
    end

    # You shouldn't use this. Used internally for cleanup.
    def Query.create_finalizer(query)
      proc{|id| # "Finalizer on #{id}"
        #$log_final.info "closing query"
        Redland::librdf_free_query(query)
      }
    end
    
  end

end #Redland
