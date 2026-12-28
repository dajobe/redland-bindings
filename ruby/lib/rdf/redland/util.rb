require 'rdf/redland/world'

module Redland

  # Counts the users of a librdf object that other librdf objects are made
  # from, and frees it when the last user has gone.  You shouldn't use this.
  # Used internally for cleanup.
  #
  # librdf streams, iterators and query results use the parser, model or query
  # results they came from until they are freed.  Ruby runs the finalizers of
  # objects that die together in any order, and at exit it runs the finalizers
  # of all objects, even those that are still referenced.  So the finalizers
  # do not free the librdf objects themselves: they release a LibrdfHandle,
  # and a handle does not release its owner until its own object is freed.
  class LibrdfHandle

    # object - the librdf object
    # free - name of the librdf function that frees it
    # owner - LibrdfHandle of the object it was made from, if any
    def initialize(object,free,owner=nil)
      @object = object
      @free = free
      @owner = owner
      @users = 1
      owner.retain if owner
    end

    # Add a user
    def retain
      @users += 1
    end

    # Remove a user.  Frees the object if it was the last one.
    def release
      # Test the result of the assignment, not @users: another finalizer
      # may run and change that in between
      return if (@users -= 1) != 0
      free
      @owner.release if @owner
    end

    private

    # Free the object
    def free
      Redland.send(@free,@object)
    end

  end

  # Counts the users of a librdf storage and holds the one librdf model on
  # it.  You shouldn't use this.  Used internally for cleanup.
  #
  # A librdf storage is opened when a librdf model is made on it and closed
  # when that is freed.  librdf does not count these, so a second model
  # reopens the storage and the first one freed closes it for both.  Closing
  # loses what a memory store holds.  So all the Model objects of a store use
  # one librdf model, which is freed with the storage when the store, its
  # models and everything made from them have gone.
  class StorageHandle < LibrdfHandle

    # storage - the librdf storage
    def initialize(storage)
      super(storage,:librdf_free_storage)
      @model = nil
    end

    # Return the librdf model on the storage, making it the first time
    def model
      @model ||= Redland.librdf_new_model($world.world,@object,"")
    end

    private

    # Free the librdf model and then the storage
    def free
      Redland.librdf_free_model(@model) if @model
      @model = nil
      super
    end

  end

  module Util
    # Return true if node is a literal
    def is_literal?(node)
      return (Redland.librdf_node_is_literal(node) !=0)
    end

    # Return true if node is a resource with a URI
    def is_resource?(node)
      return (Redland.librdf_node_is_resource(node) !=0)
    end

    # Return true if node is a blank node
    def is_blank?(node)
      return (Redland.librdf_node_is_blank(node) !=0)

    end

    # Given an Iterator, returns an array of all Nodes beyond it
    # including this one
    def get_node_array(node_iterator)
      node_array = []
      while not node_iterator.end?
        node_array << node_iterator.current
        node_iterator.next
      end
      return node_array
    end

    # Given an Stream, returns an array of all Statements beyond it
    # including this one
    def get_statement_array(stream)
      statement_array = []
      while not stream.end?
        statement_array << stream.current
        stream.next
      end
      return statement_array
    end

  end
end








