package io.onfhir.db

import java.time.Instant
import akka.http.scaladsl.model.{DateTime, StatusCode, StatusCodes}
import io.onfhir.Onfhir
import io.onfhir.api._
import io.onfhir.api.model.{FHIRSearchResult, FhirCanonicalReference, FhirLiteralReference, FhirReference, Parameter}
import io.onfhir.api.parsers.FHIRResultParameterResolver
import io.onfhir.api.util.FHIRUtil
import io.onfhir.config.{FhirServerConfig, OnfhirConfig, ResourceConf}
import org.mongodb.scala.bson.collection.immutable.Document
import org.mongodb.scala.bson.conversions.Bson
import io.onfhir.db.OnFhirBsonTransformer._
import io.onfhir.event.{IFhirEventBus, ResourceCreated, ResourceDeleted, ResourceUpdated}
import io.onfhir.exception.UnsupportedParameterException
import io.onfhir.util.DateTimeUtil
import org.json4s.JsonAST.JValue
import org.mongodb.scala.bson.{BsonBoolean, BsonString}
import org.mongodb.scala.model.{Aggregates, Filters, Projections}
import org.slf4j.{Logger, LoggerFactory}

import scala.concurrent.{ExecutionContext, Future}

/**
 * FHIR Resource Persistency Manager (Mapping FHIR operations to Mongo queries/commands)
 * //TODO Handle resolution of Logical references for chaining and includes (also reverse)
 */
class ResourceManager(fhirConfig: FhirServerConfig, fhirEventBus: IFhirEventBus = null) {

  private implicit val logger: Logger = LoggerFactory.getLogger("ResourceManager")

  implicit val executionContext: ExecutionContext = Onfhir.actorSystem.dispatchers.lookup("akka.actor.onfhir-blocking-dispatcher")
  val fhirResultParameterResolver = new FHIRResultParameterResolver(fhirConfig)

  /**
   * FHIR Search Operation
   *
   * @param rtype              Resource Type to search
   * @param parameters         Parsed FHIR parameters
   * @param excludeExtraParams If true, the extra params set by Onfhir are excluded from the returned resources
   * @return Num of Total Matched Resources, Matched Resources (with Paging) and Included Resources (based on matched ones)
   */
  def searchResources(rtype: String, parameters: List[Parameter] = List.empty, excludeExtraParams: Boolean = false)(implicit transactionSession: Option[TransactionSession] = None): Future[FHIRSearchResult] = {
    //Extract FHIR result parameters
    val resultParameters = parameters.filter(_.paramCategory == FHIR_PARAMETER_CATEGORIES.RESULT)
    //Check _page and _count
    val (count, pageOrOffset) = fhirResultParameterResolver.resolveCountPageParameters(resultParameters)
    //Check _summary param to identify what to include or exclude
    val summaryIncludesOrExcludes = fhirResultParameterResolver.resolveSummaryParameter(rtype, resultParameters)
    //Check _elements param to include further
    val elementsIncludes = fhirResultParameterResolver.resolveElementsParameter(resultParameters)
    //Decide on final includes and excludes
    val finalIncludesOrExcludes = if (elementsIncludes.nonEmpty) Some(true -> elementsIncludes) else summaryIncludesOrExcludes

    //Find sorting details
    val sortingFields = fhirResultParameterResolver.resolveSortingParameters(rtype, resultParameters)
    //_total parameter, if total number of matched resource is needed or not
    val needTotal = fhirResultParameterResolver.resolveTotalParameter(resultParameters)
    //resultParameters.find(_.name == FHIR_SEARCH_RESULT_PARAMETERS.TOTAL).forall(_.valuePrefixList.head._2 != "none")
    //Find out include and revinclude params
    val includeParams = resultParameters.filter(_.name == FHIR_SEARCH_RESULT_PARAMETERS.INCLUDE)
    val revIncludeParams = resultParameters.filter(_.name == FHIR_SEARCH_RESULT_PARAMETERS.REVINCLUDE)

    //Now others are query parameters
    val queryParams = parameters.filter(_.paramCategory != FHIR_PARAMETER_CATEGORIES.RESULT)

    //If _summary parameter is count, just count the documents
    if (summaryIncludesOrExcludes.exists(s => s._1 && s._2.isEmpty)) {
      countResources(rtype, queryParams)
        .map(total => FHIRSearchResult(total))
    } else { //Otherwise normal search
      //Execute the actual query to find matched resources
      val queryResultsFuture =
        pageOrOffset match {
          case Left(page) =>
            queryResources(rtype, queryParams, count, page, sortingFields, finalIncludesOrExcludes, excludeExtraParams, needTotal)
              .map {
                case (total, results) => (total, results, Nil, Nil)
              }
          case Right(offset) =>
            queryResourcesWithOffsetPagination(rtype, queryParams, count, offset, sortingFields, finalIncludesOrExcludes, excludeExtraParams, needTotal)
        }
      queryResultsFuture
        .flatMap(totalAndMatchedResources =>
          if (totalAndMatchedResources._2.nonEmpty) {
            //Handle _include and _revinclude params
            (includeParams, revIncludeParams) match {
              //No _include or _revinclude
              case (Nil, Nil) => Future.apply(FHIRSearchResult(totalAndMatchedResources._1, totalAndMatchedResources._2, Seq.empty, totalAndMatchedResources._3, totalAndMatchedResources._4))
              //Only _revinclude
              case (Nil, _) =>
                handleRevIncludes(rtype, totalAndMatchedResources._2, revIncludeParams)
                  .map(revIncludedResources => FHIRSearchResult(totalAndMatchedResources._1, totalAndMatchedResources._2, revIncludedResources, totalAndMatchedResources._3, totalAndMatchedResources._4))
              //Only _include
              case (_, Nil) =>
                handleIncludes(rtype, totalAndMatchedResources._2, includeParams)
                  .map(includedResources => FHIRSearchResult(totalAndMatchedResources._1, totalAndMatchedResources._2, includedResources, totalAndMatchedResources._3, totalAndMatchedResources._4))
              //Both
              case (_, _) =>
                for {
                  includedResources <- handleIncludes(rtype, totalAndMatchedResources._2, includeParams)
                  revIncludedResources <- handleRevIncludes(rtype, totalAndMatchedResources._2, revIncludeParams)
                } yield FHIRSearchResult(totalAndMatchedResources._1, totalAndMatchedResources._2, includedResources ++ revIncludedResources, totalAndMatchedResources._3, totalAndMatchedResources._4)
            }
          } //No matched resources
          else {
            Future.apply(FHIRSearchResult(totalAndMatchedResources._1, Nil, Nil))
          }
        )
        //_include/_revinclude resources are read without projection, so clear onFHIR extra fields (_id, __method, __scode) here too
        .map(result =>
          if (excludeExtraParams) result.copy(includes = result.includes.map(FHIRUtil.clearExtraFields)) else result
        )
    }
  }

  /**
   * FHIR system level search over multiple resource types
   *
   * @param parametersForResourceTypes Parsed search parameters for each resource type to search
   * @param excludeExtraParams         If true, the extra params set by Onfhir are excluded from the returned resources
   * @param transactionSession         If part of a transaction, the transaction session
   * @return Num of Total Matched Resources, Matched Resources (with Paging)
   */
  def searchResourcesFromMultipleResourceTypes(parametersForResourceTypes: Map[String, List[Parameter]], excludeExtraParams: Boolean = false)(implicit transactionSession: Option[TransactionSession] = None): Future[(Long, Seq[Resource])] = {
    val resultParameters =
      parametersForResourceTypes
        .map(p => p._1 -> p._2.filter(_.paramCategory == FHIR_PARAMETER_CATEGORIES.RESULT))

    val commonResultParameters =
      resultParameters
        .headOption.map(_._2)
        .getOrElse(List.empty[Parameter])

    //Check _page and _count
    val (count, pageOrOffset) = fhirResultParameterResolver.resolveCountPageParameters(commonResultParameters)
    val page = pageOrOffset match {
      case Left(p) => p
      case Right(_) => throw new NotImplementedError("Offset based pagination is not supported for searching multiple resource types!")
    }

    //_total parameter, if total number of matched resource is needed or not
    val needTotal = fhirResultParameterResolver.resolveTotalParameter(commonResultParameters)

    //For each resource type find out summary and sorting fields
    val summaryFields =
      resultParameters
        .map(rparams =>
          rparams._1 -> fhirResultParameterResolver.resolveSummaryParameter(rparams._1, rparams._2)
        )
    val sortingFields =
      resultParameters
        .map(rparams =>
          rparams._1 -> fhirResultParameterResolver.resolveSortingParameters(rparams._1, rparams._2)
        )

    //Filter query parameters for each resource type
    val queryParameters =
      parametersForResourceTypes
        .view
        .mapValues(_.filterNot(_.paramCategory == FHIR_PARAMETER_CATEGORIES.RESULT))

    //If summary is count
    if (summaryFields.exists(_._2.exists(s => s._1 && s._2.isEmpty))) {
      Future
        .sequence(queryParameters.map(rqp => countResources(rqp._1, rqp._2))) //Count the query for each resource type
        .map(counts => counts.sum -> Nil) //and sum them
    } else {
      val queryMap =
        queryParameters
          .map {
            case (rtype, params) => rtype -> constructQueryNew(rtype, params)
          }
          .toMap

      queryResourcesDirectlyFromMultipleResourceTypes(queryMap, count, page, sortingFields, summaryFields, excludeExtraParams, needTotal)
    }
  }

  /**
   * Search FHIR resources of a specific Resource Type with given query
   *
   * @param rtype                      Resource type
   * @param queryParams                Parsed FHIR parameters
   * @param count                      FHIR _count
   * @param page                       FHIR _page
   * @param sortingFields              Sorting params their sort direction and field paths and target types e.g. date, 1, Seq((effectiveDateTime, DateTime), (effectiveInstant, Instant))
   * @param elementsIncludedOrExcluded Element paths to specifically include or exclude within the resource; first element true -> include, false -> exclude
   * @param excludeExtraFields         If true extra onFhir elements are excluded from the resource
   * @param needTotal                  If false, the total number of matched resources is not returned, instead -1 is returned
   * @return Number of Total resources and the resulting resources (due to paging only a subset can be returned)
   */
  def queryResources(rtype: String,
                     queryParams: List[Parameter] = List.empty,
                     count: Int = -1, page: Int = 1,
                     sortingFields: Seq[(String, Int, Seq[(String, String)])] = Seq.empty,
                     elementsIncludedOrExcluded: Option[(Boolean, Set[String])] = None,
                     excludeExtraFields: Boolean = false,
                     needTotal: Boolean = true
                    )(implicit transactionSession: Option[TransactionSession] = None): Future[(Long, Seq[Resource])] = {

    //Construct the MongoDB query and filtering stages if any
    val (finalQuery, aggFilterStages) = constructQueryNew(rtype, queryParams)
    queryResourcesDirectly(rtype, finalQuery, aggFilterStages, count, page, sortingFields, elementsIncludedOrExcluded, excludeExtraFields, needTotal)
  }

  /**
   *
   * Search FHIR resources of a specific Resource Type with given query
   *
   * @param rtype                      Resource type
   * @param queryParams                Parsed FHIR parameters
   * @param count                      FHIR _count
   * @param offset                     Pagination offsets and true if search after or false if search before
   * @param sortingFields              Sorting params their sort direction and field paths and target types e.g. date, 1, Seq((effectiveDateTime, DateTime), (effectiveInstant, Instant))
   * @param elementsIncludedOrExcluded Element paths to specifically include or exclude within the resource; first element true -> include, false -> exclude
   * @param excludeExtraFields         If true extra onFhir elements are excluded from the resource
   * @param needTotal                  If false, the total number of matched resources is not returned, instead -1 is returned
   * @return Number of Total resources and the resulting resources (due to paging only a subset can be returned)
   * @return
   */
  def queryResourcesWithOffsetPagination(rtype: String,
                                         queryParams: List[Parameter] = List.empty,
                                         count: Int = -1,
                                         offset: (Seq[String], Boolean),
                                         sortingFields: Seq[(String, Int, Seq[(String, String)])] = Seq.empty,
                                         elementsIncludedOrExcluded: Option[(Boolean, Set[String])] = None,
                                         excludeExtraFields: Boolean = false,
                                         needTotal: Boolean = true
                                        )(implicit transactionSession: Option[TransactionSession] = None): Future[(Long, Seq[Resource], Seq[String], Seq[String])] = {
    val (finalQuery, filteringStages) = constructQueryNew(rtype, queryParams)
    //Run the search
    val offsetOpt = if (!offset._1.exists(_ != "")) None else Some(offset)
    queryResourcesDirectlyWithOffsetPagination(rtype, finalQuery, filteringStages, count, offsetOpt, sortingFields, elementsIncludedOrExcluded, excludeExtraFields, needTotal)
  }

  /**
   * Search FHIR resources of a specific Resource Type with given query
   *
   * @param rtype                      Resource type
   * @param query                      Mongo query
   * @param count                      Number of resources to return
   * @param page                       Page to return
   * @param sortingFields              Sorting fields (param name, sorting direction, path and target resource type
   * @param elementsIncludedOrExcluded Elements to include or exclude
   * @param excludeExtraFields         If true, extra fields are cleared
   * @param needTotal                  If total number of results is needed at the response
   * @return
   */
  def queryResourcesDirectly(rtype: String,
                             query: Option[Bson] = None,
                             filteringStages: Seq[Bson] = Nil,
                             count: Int = -1,
                             page: Int = 1,
                             sortingFields: Seq[(String, Int, Seq[(String, String)])] = Seq.empty,
                             elementsIncludedOrExcluded: Option[(Boolean, Set[String])] = None,
                             excludeExtraFields: Boolean = false,
                             needTotal: Boolean = true)(implicit transactionSession: Option[TransactionSession] = None): Future[(Long, Seq[Resource])] = {

    val sortingPaths = constructFinalSortingPaths(sortingFields)

    for {
      total <- if (needTotal) DocumentManager.countDocuments(rtype, query, filteringStages) else Future.apply(-1L) //If they don't need total number, just return -1 for it
      resultResources <-
        DocumentManager
          .searchDocuments(rtype, query, filteringStages, count, page, sortingPaths, elementsIncludedOrExcluded, excludeExtraFields)
          .map(_.map(_.fromBson))
    } yield total -> resultResources
  }

  /**
   *
   * @param rtype                      Resource type
   * @param query                      Mongo query
   * @param count                      Number of resources to return
   * @param offset                     Pagination offsets and true if search after or false if search before
   * @param sortingFields              Sorting fields (param name, sorting direction, path and target resource type
   * @param elementsIncludedOrExcluded Elements to include or exclude
   * @param excludeExtraFields         If true, extra fields are cleared
   * @param needTotal                  If total number of results is needed at the response
   * @return
   */
  def queryResourcesDirectlyWithOffsetPagination(rtype: String,
                                                 query: Option[Bson] = None,
                                                 filteringStages: Seq[Bson] = Nil,
                                                 count: Int = -1,
                                                 offset: Option[(Seq[String], Boolean)],
                                                 sortingFields: Seq[(String, Int, Seq[(String, String)])] = Seq.empty,
                                                 elementsIncludedOrExcluded: Option[(Boolean, Set[String])] = None,
                                                 excludeExtraFields: Boolean = false,
                                                 needTotal: Boolean = true)(implicit transactionSession: Option[TransactionSession] = None): Future[(Long, Seq[Resource], Seq[String], Seq[String])] = {

    val sortingPaths = constructFinalSortingPaths(sortingFields)

    for {
      total <- if (needTotal) DocumentManager.countDocuments(rtype, query, filteringStages) else Future.apply(-1L) //If they don't need total number, just return -1 for it
      resultResources <-
        DocumentManager
          .searchDocumentsWithOffset(rtype, query, filteringStages, count, offset, sortingPaths, elementsIncludedOrExcluded, excludeExtraFields)
          .map {
            case (previousOffset, nextOffset, docs) => (previousOffset, nextOffset, docs.map(_.fromBson))
          }
    } yield (total, resultResources._3, resultResources._1, resultResources._2)
  }

  /**
   * Search FHIR resources from multiple resource types
   *
   * @param queries                    Queries for each resource type i.e. resourceType -> (Main filter, filtering aggregation phases)
   * @param count                      Number of resources to return
   * @param page                       Page to return
   * @param sortingFields              Sorting fields (param name, sorting direction, path and target data type) for each resource type
   * @param elementsIncludedOrExcluded Elements to include or exclude for each resource type
   * @param excludeExtraFields         If true, extra fields are cleared
   * @param needTotal                  If total number of results is needed at the response
   * @param transactionSession         If part of a transaction, the transaction session
   * @return
   */
  def queryResourcesDirectlyFromMultipleResourceTypes(queries: Map[String, (Option[Bson], Seq[Bson])],
                                                      count: Int = -1, page: Int = 1,
                                                      sortingFields: Map[String, Seq[(String, Int, Seq[(String, String)])]],
                                                      elementsIncludedOrExcluded: Map[String, Option[(Boolean, Set[String])]],
                                                      excludeExtraFields: Boolean = false,
                                                      needTotal: Boolean = true
                                                     )(implicit transactionSession: Option[TransactionSession] = None): Future[(Long, Seq[Resource])] = {

    val sortingPaths = sortingFields.map(sf => sf._1 -> constructFinalSortingPaths(sf._2))
    for {
      total <- if (needTotal) DocumentManager.countDocumentsFromMultipleCollections(queries) else Future.apply(-1L) //If they don't need total number, just return -1 for it
      resultResources <-
        DocumentManager
          .searchDocumentsFromMultipleCollection(queries, count, page, sortingPaths, elementsIncludedOrExcluded, excludeExtraFields)
          .map(_.map(_.fromBson))
    } yield total -> resultResources
  }

  /**
   * Execute the given query and return last or first n resources (based on sorting params) for each group determined by groupByParams
   * e.g. Query the last 3 observations for each observation code given in the query of a given patient
   *
   * @param rtype              Resource type to query
   * @param parameters         FHIR Search parameters e.g. ?subject=Patient/...&code=1235-4,35864-7,65668-8
   * @param sortingParams      Sorting FHIR search parameters to sort the results for last or first n selection e.g. date
   * @param groupByParams      FHIR search parameters to indicate the group by expression e.g. code
   * @param lastOrFirstN       Number of last/first results to return for each group;
   *                            - negative value means last e.g -2 --> last 2
   *                            - positive value means first e.g. 3 --> first 3
   * @param excludeExtraFields If true, extra fields are cleared
   * @param transactionSession Session if this is part of a transaction
   * @return Bucket keys and results for each group , all included or revincluded resources
   */
  def searchLastOrFirstNResources(rtype: String,
                                  parameters: List[Parameter] = List.empty,
                                  sortingParams: List[String],
                                  groupByParams: List[String],
                                  lastOrFirstN: Int = -1,
                                  excludeExtraFields: Boolean = false)(implicit transactionSession: Option[TransactionSession] = None): Future[(Seq[(Map[String, JValue], Seq[Resource])], Seq[Resource])] = {

    if (sortingParams.isEmpty || groupByParams.isEmpty)
      throw new RuntimeException(s"Parameters  sortingFields or groupByParams is empty! They are required for this method 'queryLastOrFirstNResources'")

    //Extract FHIR result parameters
    val resultParameters = parameters.filter(_.paramCategory == FHIR_PARAMETER_CATEGORIES.RESULT)
    //Check _summary param to identify what to include or exclude
    val summaryIncludesOrExcludes = fhirResultParameterResolver.resolveSummaryParameter(rtype, resultParameters)
    //Check _elements param to include further
    val elementsIncludes = fhirResultParameterResolver.resolveElementsParameter(resultParameters)
    //Decide on final includes and excludes
    val finalIncludesOrExcludes = if (elementsIncludes.nonEmpty) Some(true -> elementsIncludes) else summaryIncludesOrExcludes

    //Find out include and revinclude params
    val includeParams = resultParameters.filter(_.name == FHIR_SEARCH_RESULT_PARAMETERS.INCLUDE)
    val revIncludeParams = resultParameters.filter(_.name == FHIR_SEARCH_RESULT_PARAMETERS.REVINCLUDE)

    //other result parameters are ignored as they are not relevant

    //Now others are query parameters
    val queryParams = parameters.filter(_.paramCategory != FHIR_PARAMETER_CATEGORIES.RESULT)

    //Run the search
    val (finalQuery, filteringStages) = constructQueryNew(rtype, queryParams)

    //Find out paths for each sorting parameter
    val finalSortingPaths: Seq[(String, Seq[String])] =
      sortingParams
        .map(sp => fhirConfig.findSupportedSearchParameter(rtype, sp) match {
          case None =>
            throw new UnsupportedParameterException(s"Search parameter $sp is not supported for resource type $rtype, or you can not use it for sorting! Check conformance statement of server!")
          case Some(spConf) =>
            spConf.pname ->
              spConf
                .extractElementPathsAndTargetTypes()
                .flatMap { case (path, ttype) =>
                  SORTING_SUBPATHS
                    .getOrElse(ttype, Seq("")) //Get the subpaths for sorting for the target element type
                    .map(subpath => path + subpath)
                }
        })

    //Construct expressions for groupBy params
    val groupByParamConfs =
      groupByParams
        .map(gbyp =>
          fhirConfig.findSupportedSearchParameter(rtype, gbyp) match {
            case None =>
              throw new UnsupportedParameterException(s"Search parameter $gbyp is not supported for resource type $rtype, or you can not use it for grouping! Check conformance statement of server!")
            case Some(gbypConf) => gbypConf
          }
        )

    val groupByExpressions = AggregationHandler.constructGroupByExpression(groupByParamConfs, parameters)

    //Execute the query and find the matched results
    val fResults =
      DocumentManager
        .searchLastOrFirstNByAggregation(rtype, finalQuery, filteringStages, lastOrFirstN, finalSortingPaths, groupByExpressions, finalIncludesOrExcludes)
        .map(results =>
          results.map(r => {
            val keys =
              groupByParams.map(p =>
                p -> r._1.get(p).get.fromBson
              ).toMap
            keys -> r._2.map(_.fromBson)
          })
        )

    fResults.flatMap(matchedResources =>
      //Handle _include and _revinclude params
      (includeParams, revIncludeParams) match {
        //No _include or _revinclude
        case (Nil, Nil) => Future.apply(matchedResources, Seq.empty)
        //Only _revinclude
        case (Nil, _) =>
          handleRevIncludes(rtype, matchedResources.flatMap(_._2), revIncludeParams)
            .map(revIncludedResources => (matchedResources, revIncludedResources))
        //Only _include
        case (_, Nil) =>
          handleIncludes(rtype, matchedResources.flatMap(_._2), includeParams)
            .map(includedResources => (matchedResources, includedResources))
        //Both
        case (_, _) =>
          val allMatchedResources = matchedResources.flatMap(_._2)
          for {
            includedResources <- handleIncludes(rtype, allMatchedResources, includeParams)
            revIncludedResources <- handleRevIncludes(rtype, allMatchedResources, revIncludeParams)
          } yield (matchedResources, includedResources ++ revIncludedResources)
      }
    )
    //Aggregation results and _include/_revinclude resources are read without projection, so clear onFHIR extra fields here
    .map {
      case (matchedResources, includedResources) =>
        if (excludeExtraFields)
          matchedResources.map(m => m._1 -> m._2.map(FHIRUtil.clearExtraFields)) -> includedResources.map(FHIRUtil.clearExtraFields)
        else
          matchedResources -> includedResources
    }
  }

  /**
   * Construct alternative paths according to FHIR type of the target element
   *
   * @param sortingFields Sorting fields (param name, sorting direction, path and target resource type
   * @return
   */
  private def constructFinalSortingPaths(sortingFields: Seq[(String, Int, Seq[(String, String)])]): Seq[(String, Int, Seq[String])] = {
    sortingFields.map { case (pname, sorder, pathsAndTypes) =>
      (
        pname,
        sorder,
        // Indicate alternative subpaths to sort for the field path
        pathsAndTypes.flatMap { case (path, ttype) =>
          SORTING_SUBPATHS
            .getOrElse(ttype, Seq("")) //Get the subpaths for sorting for the target element type
            .map(subpath => path + subpath)
        }
      )
    }
  }

  /**
   * Count the resources that matched the given query
   *
   * @param rtype       Resource type
   * @param queryParams Parsed FHIR query parameter
   * @return
   */
  def countResources(rtype: String,
                     queryParams: List[Parameter] = List.empty)(implicit transactionSession: Option[TransactionSession] = None): Future[Long] = {
    //Construct query
    val (query, filteringStages) = constructQueryNew(rtype, queryParams)
    DocumentManager.countDocuments(rtype, query, filteringStages)
  }

  /**
   * Construct the final Mongo query and aggregation filtering stages from FHIR parameters
   *
   * @param rtype       Resource type
   * @param queryParams Parsed FHIR query parameter
   * @return
   */
  def constructQueryNew(rtype: String, queryParams: List[Parameter] = List.empty): (Option[Bson], Seq[Bson]) = {
    //Handle Special params TODO
    val specialParamQueries: (Seq[Bson], Seq[Bson]) = getQueryAndFilteringPhasesForSpecialParams(rtype, queryParams.filter(_.paramCategory == FHIR_PARAMETER_CATEGORIES.SPECIAL))
    //Handle Chained Params
    val chainedParamQueries: Seq[Bson] =
      queryParams
        .filter(_.paramCategory == FHIR_PARAMETER_CATEGORIES.CHAINED)
        .flatMap(p => getChainParamStages(rtype, p))

    //Handle Reverse Chained Params
    val revchainedParamQueries: Seq[Bson] =
      queryParams
        .filter(_.paramCategory == FHIR_PARAMETER_CATEGORIES.REVCHAINED)
        .flatMap(p => getReverseChainParamStages(rtype, p))

    //Get valid query parameters for the resource type
    val validQueryParams = fhirConfig.getSupportedParameters(rtype)

    val normalQueries =
      queryParams
        .filter(p => p.paramCategory == FHIR_PARAMETER_CATEGORIES.NORMAL || p.paramCategory == FHIR_PARAMETER_CATEGORIES.COMPARTMENT)
        .map(p => {
          p.paramCategory match {
            case FHIR_PARAMETER_CATEGORIES.NORMAL =>
              getResourceQueryBuilder(rtype).constructQueryForNormal(p, validQueryParams.apply(p.name), validQueryParams)
            case FHIR_PARAMETER_CATEGORIES.COMPARTMENT =>
              getResourceQueryBuilder(rtype).constructQueryForCompartment(rtype, p, validQueryParams)
          }
        })
    //Merge all the queries and return
    val finalMainQuery = DocumentManager.andQueries(specialParamQueries._1 ++ normalQueries)
    val filteringStages = revchainedParamQueries ++ chainedParamQueries ++ specialParamQueries._2

    finalMainQuery -> filteringStages
  }
  /*
    /**
     * Construct the final Mongo query from FHIR parameters
     *
     * @param rtype       Resource type
     * @param queryParams Parsed FHIR query parameter
     * @return None if the query fails (no matching resources) otherwise final Mongo query
     */
    def constructQuery(rtype: String, queryParams: List[Parameter] = List.empty)(implicit transactionSession: Option[TransactionSession] = None): Future[Option[Bson]] = {
      //Handle Special params
      val specialParamQueries: Future[Seq[Option[Bson]]] = handleSpecialParams(rtype, queryParams.filter(_.paramCategory == FHIR_PARAMETER_CATEGORIES.SPECIAL))
      //Handle Chained Params
      val chainedParamQueries: Future[Seq[Option[Bson]]] = Future.sequence(
        queryParams
          .filter(_.paramCategory == FHIR_PARAMETER_CATEGORIES.CHAINED)
          .map(p => handleChainParam(rtype, p))
      )
      //Handle Reverse Chained Params
      val revchainedParamQueries: Future[Seq[Option[Bson]]] = Future.sequence(
        queryParams
          .filter(_.paramCategory == FHIR_PARAMETER_CATEGORIES.REVCHAINED)
          .map(p => handleReverseChainParam(rtype, p))
      )

      //Merge all special query handlings
      val fotherQueries =
        for {
          r1 <- specialParamQueries
          r2 <- chainedParamQueries
          r3 <- revchainedParamQueries
        } yield r1 ++ r2 ++ r3

      //Get valid query parameters for the resource type
      val validQueryParams = fhirConfig.getSupportedParameters(rtype)
      //Construct final query by anding all of them
      fotherQueries.map(otherQueries => {
        //If there are other queries, but some empty it means rejection
        if (otherQueries.exists(_.isEmpty))
          None
        else {
          val normalQueries = queryParams
            .filter(p => p.paramCategory == FHIR_PARAMETER_CATEGORIES.NORMAL || p.paramCategory == FHIR_PARAMETER_CATEGORIES.COMPARTMENT)
            .map(p => {
              p.paramCategory match {
                case FHIR_PARAMETER_CATEGORIES.NORMAL =>
                  ResourceQueryBuilder.constructQueryForNormal(p, validQueryParams.apply(p.name), validQueryParams)
                case FHIR_PARAMETER_CATEGORIES.COMPARTMENT =>
                  ResourceQueryBuilder.constructQueryForCompartment(rtype, p, validQueryParams)
              }
            })
          DocumentManager.andQueries(normalQueries ++ otherQueries.flatten)
        }
      })
    }*/

  /**
   * Handle FHIR _revinclude to return revinclude resources
   *
   * @param rtype            Resource Type
   * @param matchedResources Matched Resources
   * @param revIncludeParams Parsed FHIR _revinclude parameters
   * @return Linked resources
   */
  private def handleRevIncludes(rtype: String, matchedResources: Seq[Resource], revIncludeParams: List[Parameter])(implicit transactionSession: Option[TransactionSession] = None): Future[Seq[Resource]] = {
    //TODO handle :iterate
    //Reference to matched resources and optionally their canonical urls and version
    val matchedResourceReferences: Seq[(String, Option[String], Option[String])] =
    matchedResources.map(mr =>
      (
        rtype + "/" + FHIRUtil.extractIdFromResource(mr),
        FHIRUtil.extractValueOption[String](mr, FHIR_COMMON_FIELDS.URL),
        FHIRUtil.extractValueOption[String](mr, FHIR_COMMON_FIELDS.VERSION)
      )
    )
    Future.sequence({
      val linkedResourcesAndParams: Seq[(String, String)] =
        revIncludeParams
          .flatMap(p => p.valuePrefixList.head match {
            case (linkedResourceType, "*") =>
              fhirConfig.resourceQueryParameters
                .get(linkedResourceType).map(_.toSeq).getOrElse(Nil)
                .filter(sp => sp._2.ptype == FHIR_PARAMETER_TYPES.REFERENCE)
                .map(p => linkedResourceType -> p._1)
            case (linkedResourceType, linkParam) =>
              Seq(linkedResourceType -> linkParam)
          })

      linkedResourcesAndParams.map {
        case (linkedResourceType, linkParam) =>
          val searchParameterConf = fhirConfig.findSupportedSearchParameter(linkedResourceType, linkParam).get
          val query = getResourceQueryBuilder(linkedResourceType).constructQueryForRevInclude(matchedResourceReferences, searchParameterConf)
          DocumentManager
            .searchDocuments(linkedResourceType, Some(query), Nil)
            .map(_.map(_.fromBson))
      }
    }).map(_.flatten)
  }


  /**
   * Handle FHIR _include to return to be included resources
   *
   * @param rtype            Resource Type
   * @param matchedResources Matched Resources
   * @param includeParams    parsed _include params
   * @return Included resources
   */
  private def handleIncludes(rtype: String, matchedResources: Seq[Resource], includeParams: List[Parameter])(implicit transactionSession: Option[TransactionSession] = None): Future[Seq[Resource]] = {
    val matchedResourceMap = Map(rtype ->
      matchedResources
        .map(mr => extractIdVersionIdAndCanonicalUrl(mr))
    )

    //Execute iterations
    executeIncludeIteration(rtype, matchedResourceMap, matchedResources, includeParams)
  }

  /**
   * Recuresivly handle _include iterates
   *
   * @param rtype         Resource type
   * @param allResources  All resources compiled until now (Resource type, resource id, canonical url)
   * @param newResources  new resources returned at the last iteration
   * @param includeParams Include parameters
   * @return
   */
  private def executeIncludeIteration(rtype: String, allResources: Map[String, Seq[(String, Long, Option[String])]], newResources: Seq[Resource], includeParams: List[Parameter])(implicit transactionSession: Option[TransactionSession] = None): Future[Seq[Resource]] = {
    val newResourceMap =
      newResources
        .map(mr => (rtype -> FHIRUtil.extractIdFromResource(mr)) -> mr).toMap
    //First execute single iteration includes (include without :iterate
    val includes: Map[String, Set[FhirReference]] = //ResourceType -> References to include
      includeParams
        .filter(_.valuePrefixList.head._1 == rtype) //Filter related include params
        .flatMap(p => findIncludeResources(allResources, newResourceMap, p))
        .groupBy(_._1)
        .map(g => g._1 -> g._2.map(_._2).toSet)

    //If there is nothing to include, return
    if (includes.isEmpty)
      return Future.apply(Seq.empty)
    //Retrieve the resources
    val fincludedResources: Future[Seq[(String, Seq[Resource])]] =
      Future.sequence(
        includes.map {
          case (rtype, includeSet) =>
            searchForIncludeSet(rtype, includeSet)
              .map(r => rtype -> r)
        }.toSeq
      ) //Convert them to resources

    //Now we go on iterated include params
    val iteratedIncludeParams = includeParams.filter(_.suffix == ":iterate")
    fincludedResources flatMap (includedResources => {
      //If there is no include, or no parameter with iterate
      if (includedResources.isEmpty || iteratedIncludeParams.isEmpty)
        Future.apply(includedResources.flatMap(_._2))
      else {
        val newIncludedResources = includedResources.map(ir => ir._1 -> ir._2.map(r => extractIdVersionIdAndCanonicalUrl(r))).toMap
        val newAllResources = mergeAllResources(allResources, newIncludedResources)
        Future.sequence(
          //Run iteration recursively for each ResourceType, run iterations only on new resources
          includedResources.map(ir => executeIncludeIteration(ir._1, newAllResources, ir._2, iteratedIncludeParams))
        ).map(includedResources.flatMap(_._2) ++ _.flatten) //And merge all included resources
      }
    })
  }

  /**
   * Merge resources
   *
   * @param allResources All resources until now (resource type -> Seq(rid, version, canonical url))
   * @param newResources New resources included
   * @return
   */
  private def mergeAllResources(allResources: Map[String, Seq[(String, Long, Option[String])]], newResources: Map[String, Seq[(String, Long, Option[String])]]) = {
    (allResources.toSeq ++ newResources.toSeq)
      .groupMap(_._1)(_._2)
      .map(g => g._1 -> g._2.flatten)

  }

  /**
   * Extract id, version id and optional url of the resource
   *
   * @param mr Matched/included resource
   * @return
   */
  private def extractIdVersionIdAndCanonicalUrl(mr: Resource) =
    (FHIRUtil.extractIdFromResource(mr), FHIRUtil.extractVersionFromResource(mr), FHIRUtil.extractValueOption[String](mr, FHIR_COMMON_FIELDS.URL))


  /**
   * Search resources with given ids or canonical urls
   *
   * @param rtype      Resource type
   * @param includeSet Set of ids and/or canonical urls
   * @return
   */
  private def searchForIncludeSet(rtype: String, includeSet: Set[FhirReference]): Future[Seq[Resource]] = {
    var canonicalReferences =
      includeSet
        .filter(_.isInstanceOf[FhirCanonicalReference])
        .map(_.asInstanceOf[FhirCanonicalReference])

    val literalReferences =
      includeSet.filter(_.isInstanceOf[FhirLiteralReference]).map(_.asInstanceOf[FhirLiteralReference]) ++
        canonicalReferences.filter(_.url == "").map(cr => FhirLiteralReference(None, cr.rtype, cr.rid, None)) //Add canonical ones that are literal references
    //Remove the ones that are not actually canonical url
    canonicalReferences = canonicalReferences.filterNot(_.url == "")

    val resolvedCanonicalRefs =
      if (canonicalReferences.nonEmpty)
        resolveCanonicalReferences(rtype, canonicalReferences)
      else
        Future.apply(Nil)

    val resolvedLiteralrefs =
      if (literalReferences.nonEmpty)
        resolveLiteralReferences(rtype, literalReferences)
      else
        Future.apply(Nil)

    for {
      nrefs <- resolvedCanonicalRefs
      crefs <- resolvedLiteralrefs
    } yield getDistinctResources(nrefs ++ crefs)
  }

  def getDistinctResources(resources: Seq[Resource]): Seq[Resource] = {
    resources
      .map(r => (FHIRUtil.extractIdFromResource(r), FHIRUtil.extractVersionFromResource(r)) -> r)
      .groupBy(_._1)
      .values.map(_.head._2).toSeq
  }

  /**
   * Search with given canonical urls
   *
   * @param rtype         Resource type to search e.g. QuestionnaireResponse
   * @param canonicalRefs Canonical urls to search on url and version e.g. http://example.com/Questionnaire/cgs|1.0
   * @return
   */

  private def resolveCanonicalReferences(rtype:String, canonicalRefs:Set[FhirCanonicalReference]):Future[Seq[Resource]] = {
    val canonicalQuery =
      ReferenceQueryBuilder.getQueryOnCanonicalRefs(canonicalRefs.map(cr => cr.getUrl() -> cr.version).toSeq)

    DocumentManager
      .searchDocuments(rtype, Some(canonicalQuery), Nil)
      .map(_.map(_.fromBson))
      .map(rs =>
        //Get the latest version of resource for each url (this is required when no version is given in canonical URL)
        rs
          .groupBy(FHIRUtil.extractValue[String](_, FHIR_COMMON_FIELDS.URL))
          .view
          .mapValues(_.sortBy(FHIRUtil.extractValue[String](_, FHIR_COMMON_FIELDS.VERSION).last))
          .values.flatten.toSeq
      )
  }

  /**
   * Resolve literal references all together for given resource type
   *
   * @param rtype       Resource type
   * @param literalRefs Referred resources
   * @return
   */
  private def resolveLiteralReferences(rtype: String, literalRefs: Set[FhirLiteralReference]): Future[Seq[Resource]] = {
    val literalReferencesWithVersion = literalRefs.filter(_.version.isDefined)
    val literalReferencesWithoutVersion = literalRefs.filter(_.version.isEmpty)

    val resolvedResourcesWithoutVersion =
      if (literalReferencesWithoutVersion.nonEmpty)
        getResourcesWithIds(rtype, literalReferencesWithoutVersion.map(lr => lr.rid))
      else
        Future.apply(Nil)

    val resolvedResourcesWithVersion =
      if (literalReferencesWithVersion.nonEmpty)
        Future.sequence(
          literalReferencesWithVersion.toSeq.map(lr => getResource(rtype, lr.rid, lr.version))
        ).map(_.flatten)
      else
        Future.apply(Nil)

    for {
      nrefs <- resolvedResourcesWithoutVersion
      crefs <- resolvedResourcesWithVersion
    } yield nrefs ++ crefs
  }


  /**
   * Find to be included resources based on the matched resources and the _include parameter
   *
   * @param allResources     All resources included until now (Resource Type, Resource id, Version Id, Canonical Url)
   * @param matchedResources Matched Resources (Resource Type, Rid) -> Resource content
   * @param parameter        Parsed _include parameter
   * @return Set of included resources as ResourceType and Rid
   */
  private def findIncludeResources(allResources: Map[String, Seq[(String, Long, Option[String])]], matchedResources: Map[(String, String), Resource], parameter: Parameter): Set[(String, FhirReference)] = {
    //Target resource type to include
    val targetResourceType = if (parameter.paramType == "") None else Some(parameter.paramType)

    //For all inclusions in this parameter
    parameter.valuePrefixList.flatMap {
      case (includeResourceType, includeParam) =>
        //Find parameter configuration
        val refParamConf = fhirConfig.findSupportedSearchParameter(includeResourceType, includeParam)
        //Find the path to the FHIR Reference elements and its target type (either Reference or canonical)
        val refPathAndTargetType: Option[(String, String)] =
          refParamConf.flatMap(pconf => {
            if (targetResourceType.forall(t => pconf.targets.contains(t) || pconf.targets.contains(FHIR_DATA_TYPES.RESOURCE)))
              Some(pconf.extractElementPaths().head -> pconf.targetTypes.head)
            else
              None
          })

        (refPathAndTargetType: @unchecked) match {
          case None => Nil
          //If target type is a reference
          case Some((refPath, FHIR_DATA_TYPES.REFERENCE)) =>
            //Extract type and ids
            val resourcesToInclude =
              matchedResources
                .filter(_._1._1 == includeResourceType) //Only evaluate the resources with the specified type
                .flatMap(mresource =>
                  FHIRUtil
                    .applySearchParameterPath(refPath, mresource._2) //Extract Reference values
                    .map(FHIRUtil.parseReference) //Parse the literal or contained resource reference
                    .filter(_.isInstanceOf[FhirLiteralReference])
                    .map(_.asInstanceOf[FhirLiteralReference])
                )
                .filter(flr => flr.url.forall(_ == OnfhirConfig.fhirRootUrl)) //Only get the ones that are persistent inside our repository for now
                .map(_.copy(url = None)) //clear url so that when converted to Set we really have unique references
                .toSet
                .filter(flr => targetResourceType.forall(_ == flr.rtype)) //Only get the ones that are compliant with expected target type
                .filter(flr => !allResources.getOrElse(flr.rtype, Nil).exists(ar => ar._1 == flr.rid && flr.version.forall(_ == ar._2.toString))) //take difference with existent ones
                .map(flr => flr.rtype -> flr)

            resourcesToInclude
          //If target type of search parameter is canonical
          case Some((refPath, FHIR_DATA_TYPES.CANONICAL)) =>
            //Extract type and urls
            val resourcesToInclude =
              matchedResources
                .filter(_._1._1 == includeResourceType)
                .flatMap(mresource =>
                  FHIRUtil
                    .applySearchParameterPath(refPath, mresource._2)
                    .map(v => FHIRUtil.parseCanonicalRef(v))
                    .filter {
                      case cr: FhirCanonicalReference => targetResourceType.forall(_ == cr.rtype)
                    }
                    .filterNot {
                      case cr: FhirCanonicalReference => allResources.getOrElse(cr.rtype, Nil).flatMap(_._3).contains(cr.getUrl())
                    }
                )
                .map {
                  case cr: FhirCanonicalReference => cr.rtype -> cr
                }
                .toSet

            resourcesToInclude
        }
    }.toSet
  }
/*
  /**
    * Handle special parameters
    * @param rtype              Resource Type
    * @param specialParameters  Parsed FHIR special parameters
    * @return
    */
  private def handleSpecialParams(rtype:String, specialParameters: List[Parameter])(implicit transactionSession: Option[TransactionSession] = None):Future[Seq[Option[Bson]]] = {
    Future.sequence(
      specialParameters.map(p => p.name match {
        //Search with ids
        case FHIR_SEARCH_SPECIAL_PARAMETERS.ID =>
          Future.apply(Some(getResourceQueryBuilder(rtype).constructQueryForIds(p)))
        //FHIR _list query
        case FHIR_SEARCH_SPECIAL_PARAMETERS.LIST =>
          handleListSearch(rtype, p)
        case FHIR_SEARCH_SPECIAL_PARAMETERS.TEXT | FHIR_SEARCH_SPECIAL_PARAMETERS.CONTENT | FHIR_SEARCH_SPECIAL_PARAMETERS.FILTER =>
          throw new UnsupportedParameterException(s"Parameter ${p.name} is not supported in onFhir.io!")
      })
    )
  }

  /**
    * FHIR _list search
    * @param rtype Resource Type
    * @param parameter Parsed parameter
    * @return
    */
  private def handleListSearch(rtype:String, parameter: Parameter)(implicit transactionSession: Option[TransactionSession] = None):Future[Option[Bson]] = {
    val listId = parameter.valuePrefixList.map(_._2).head
    listId match {
      case currentInd if currentInd.startsWith("$") => throw new UnsupportedParameterException("Parameter _list is not supported for $current-* like queries!")
      case lid =>
        //Try to retrieve the list
        DocumentManager
          .getDocument("List", lid, includingOrExcludingFields = Some(true -> Set("entry.item"))) //Retrieve the List document with given id (only item reference elements)
          .map(_.map(_.fromBson))
          .map(r => r.map(FHIRUtil.extractReferences("entry.item", _))) //extract the references
          .map(_.map(_.map(FHIRUtil.parseReferenceValue))) //Parse the references
          .map(_.map(parsedRefs =>
            parsedRefs
              .filter(_._1.forall(_ == OnfhirConfig.fhirRootUrl)) //Only the references in our server
              .filter(_._2 == rtype) //Only the ones refering the given resource type)
              .map(_._3) //Get resource id
              .toSet
          ))
          .map(_.map(DocumentManager.ridsQuery)) // Construct the query
    }
  }*/
  /*
   * Construct query and aggregation filtering phases
   *
   * @param rtype
   * @param specialParameters
   * @return
   */
  private def getQueryAndFilteringPhasesForSpecialParams(rtype: String, specialParameters: List[Parameter]): (Seq[Bson], Seq[Bson]) = {
    if(specialParameters.isEmpty)
      Nil -> Nil
    else {
      specialParameters
        .map(p => p.name match {
          //Search with ids
          case FHIR_SEARCH_SPECIAL_PARAMETERS.ID =>
            Seq(getResourceQueryBuilder(rtype).constructQueryForIds(p)) -> Nil
          //FHIR _list query
          case FHIR_SEARCH_SPECIAL_PARAMETERS.LIST =>
            Nil -> getFilteringPhasesForListSearch(rtype, p)
          case FHIR_SEARCH_SPECIAL_PARAMETERS.TEXT | FHIR_SEARCH_SPECIAL_PARAMETERS.CONTENT | FHIR_SEARCH_SPECIAL_PARAMETERS.FILTER =>
            throw new UnsupportedParameterException(s"Parameter ${p.name} is not supported in onFhir.io!")
        })
        .reduce((s1, s2) => (s1._1 ++ s2._1) -> (s1._2 ++ s2._2))
    }
  }

  /**
   * Return the Mongodb Aggregation pipeline phases to handle _list search
   *
   * @param rtype     Resource type we are searching on
   * @param parameter Parsed parameter expression
   * @return
   */
  def getFilteringPhasesForListSearch(rtype: String, parameter: Parameter): Seq[Bson] = {
    val listIds = parameter.valuePrefixList.map(_._2)
    if (listIds.exists(_.startsWith("$")))
      throw new UnsupportedParameterException("Parameter _list is not supported for $current-* like queries!")

    val lookupPhase =
      AggregationUtil
        .constructLookupPhaseExpression(
          col = "List",
          localFieldPath = "id",
          foreignFieldPath = "entry.item.reference.__rid", //Match id of resource with the List.entry.item.reference
          letVariablePathMap = Map("rid" -> "id"), //We will use these again for comparison
          pipeline =
            Seq(
              Aggregates.`match`(Filters.in("id", listIds: _*)).toBsonDocument, //Only with given List(s)
              Aggregates.unwind("$entry").toBsonDocument, //Unwind the entry array
              Aggregates.`match`(
                Filters.expr(Filters.and(
                  AggregationUtil.constructAggEqual(BsonString("$entry.item.reference.__rtype"), BsonString(rtype)),
                  AggregationUtil.constructAggEqual(BsonString("$entry.item.reference.__rid"), BsonString("$$rid")),
                  AggregationUtil.constructAggNotEqual(BsonString("$entry.deleted"), BsonBoolean(true))
                ))).toBsonDocument,
              Aggregates.count("count").toBsonDocument //Count the matched items
            ),
          as = "_list"
        )
    //Filter the ones that has at least one matching
    val checkPhase = Aggregates.filter(Filters.gt("_list.count", 0))
    val deletionOfExtraField = Aggregates.project(Projections.exclude("_list"))
    Seq(lookupPhase, checkPhase, deletionOfExtraField)
  }
  /*
    /**
     * Handle special parameters
     *
     * @param rtype             Resource Type
     * @param specialParameters Parsed FHIR special parameters
     * @return
     */
    private def handleSpecialParams(rtype: String, specialParameters: List[Parameter])(implicit transactionSession: Option[TransactionSession] = None): Future[Seq[Option[Bson]]] = {
      Future.sequence(
        specialParameters.map(p => p.name match {
          //Search with ids
          case FHIR_SEARCH_SPECIAL_PARAMETERS.ID =>
            Future.apply(Some(ResourceQueryBuilder.constructQueryForIds(p)))
          //FHIR _list query
          case FHIR_SEARCH_SPECIAL_PARAMETERS.LIST =>
            handleListSearch(rtype, p)
          case FHIR_SEARCH_SPECIAL_PARAMETERS.TEXT | FHIR_SEARCH_SPECIAL_PARAMETERS.CONTENT | FHIR_SEARCH_SPECIAL_PARAMETERS.FILTER =>
            throw new UnsupportedParameterException(s"Parameter ${p.name} is not supported in onFhir.io!")
        })
      )
    }

    /**
     * FHIR _list search
     *
     * @param rtype     Resource Type
     * @param parameter Parsed parameter
     * @return
     */
    private def handleListSearch(rtype: String, parameter: Parameter)(implicit transactionSession: Option[TransactionSession] = None): Future[Option[Bson]] = {
      val listId = parameter.valuePrefixList.map(_._2).head
      listId match {
        case currentInd if currentInd.startsWith("$") => throw new UnsupportedParameterException("Parameter _list is not supported for $current-* like queries!")
        case lid =>
          //Try to retrieve the list
          DocumentManager
            .getDocument("List", lid, includingOrExcludingFields = Some(true -> Set("entry.item"))) //Retrieve the List document with given id (only item reference elements)
            .map(_.map(_.fromBson))
            .map(r => r.map(FHIRUtil.extractReferences("entry.item", _))) //extract the references
            .map(_.map(_.map(FHIRUtil.parseReferenceValue))) //Parse the references
            .map(_.map(parsedRefs =>
              parsedRefs
                .filter(_._1.forall(_ == OnfhirConfig.fhirRootUrl)) //Only the references in our server
                .filter(_._2 == rtype) //Only the ones refering the given resource type)
                .map(_._3) //Get resource id
                .toSet
            ))
            .map(_.map(DocumentManager.ridsQuery)) // Construct the query
      }
    }*/

  /**
   * Construct the Mongodb filtering aggregation phases for reverse chain param
   *
   * @param rtype     Resource type that we are searching on
   * @param parameter Parsed parameter
   * @return
   */
  private def getReverseChainParamStages(rtype: String, parameter: Parameter): Seq[Bson] = {
    //Get the resource type to query (the end of revchain)
    //e.g. Patient?_has:Observation:patient:code=...
    //e.g. Patient?_has:Observation:patient:_has:AuditEvent:entity:agent=MyUserId
    //e.g. Practitioner?_has:Patient:general-practitioner:_has:Observation:patient:code=http://loinc.org|15074-8
    val rtypeToQuery = parameter.chain.last._1
    val searchParameterConf = fhirConfig.findSupportedSearchParameter(rtypeToQuery, parameter.name)
    if (searchParameterConf.isEmpty)
      throw new UnsupportedParameterException(s"Parameter ${parameter.name} is not supported on $rtypeToQuery within '_has' query!")

    //Construct the Query on the leaf of chain to find the resource references
    val query = getResourceQueryBuilder(rtypeToQuery).constructQueryForNormal(parameter, searchParameterConf.get, fhirConfig.getSupportedParameters(rtypeToQuery))
    //Find the path of reference
    val chainParameterConf = fhirConfig.findSupportedSearchParameter(rtypeToQuery, parameter.chain.last._2)
    if(chainParameterConf.isEmpty)
      throw new UnsupportedParameterException(s"Parameter ${parameter.chain.last._2} is not supported on $rtypeToQuery within '_has' query!")

    var previousPrefix: Option[String] = None
    val chainLookupPhases =
      parameter.chain
        .dropRight(1)
        .map {
          //e.g. (Patient, general-practitioner)
          case (c1rtype, c1param) =>
            val chainedSearchParamConf = fhirConfig.findSupportedSearchParameter(c1rtype, c1param)
            if (chainedSearchParamConf.isEmpty || chainedSearchParamConf.get.ptype != FHIR_PARAMETER_TYPES.REFERENCE)
              throw new UnsupportedParameterException(s"Parameter $c1param is not supported on $c1rtype or cannot be used for chaining!")
            //Get chained reference path for resource identifier that is chained
            // e.g. Patient --> generalPractitioner.reference.__rid
            val chainedPath = chainedSearchParamConf.get.extractElementPaths().head + ".reference.__rid"
            val idPath = previousPrefix.map(p => p + ".").getOrElse("") + "id"
            //Set previous resource type and prefix
            previousPrefix = Some(s"${c1rtype}_$c1param")
            //Construct the $lookup expression for chaining
            //e.g. { $lookup: {
            //  from: "Patient",
            //  localField: "id",
            //  foreignField: "generalPractitioner.reference.__rid",
            //  pipeline: [
            //    {
            //      $project: {"id": 1}
            //    }
            //  ],
            //  as: "Patient_general-practitioner",
            //}}
            AggregationUtil
              .constructLookupPhaseExpression(c1rtype, idPath, chainedPath, Seq(Aggregates.project(Projections.include("id")).toBsonDocument), s"${c1rtype}_$c1param")
        }

    //Leaf lookup e.g. (Observation, patient)
    val (crtype, cparam) = parameter.chain.last
    val chainedSearchParamConf = fhirConfig.findSupportedSearchParameter(crtype, cparam)
    if(chainedSearchParamConf.isEmpty)
      throw new UnsupportedParameterException(s"Parameter $cparam is not supported on $crtype or cannot be used for reverse chaining!")
    val chainedPath = chainedSearchParamConf.get.extractElementPaths().head + ".reference.__rid"
    val idPath = previousPrefix.map(p => p + ".").getOrElse("") + "id"
    //Construct last lookup phase for leaf
    //e.g.{
    //  from: "Observation",
    //  localField: "Patient_general-practitioner.id",
    //  foreignField: "subject.reference.__rid",
    //  pipeline: [
    //    {
    //      $match: { code.coding.code: "..." },
    //    },
    //    {
    //      $project: { _id: 1 },
    //    },
    //  ],
    //  as: "Observation_patient",
    //}
    val leafLookupPhases = Seq(
      AggregationUtil
        .constructLookupPhaseExpression(crtype, idPath, chainedPath, Seq(Aggregates.`match`(query).toBsonDocument, Aggregates.project(Projections.include("_id")).toBsonDocument), s"${crtype}_$cparam"),
      Aggregates.filter(AggregationUtil.constructGreaterThanSizeExpression(s"${crtype}_$cparam", 0)) //At least one resource should satisfy
    )

    val chainPhases: Seq[Bson] =
      chainLookupPhases ++ leafLookupPhases :+
        Aggregates.project(Projections.exclude(parameter.chain.map(c => s"${c._1}_${c._2}"): _*)) //Exclude the added fields in lookup phases


    chainPhases
  }
  /*
    /**
     * Handle FHIR _has search (Reverse chain)
     *
     * @param rtype     Resource Type to search
     * @param parameter Parsed parameter
     * @return
     */
    private def handleReverseChainParam(rtype: String, parameter: Parameter)(implicit transactionSession: Option[TransactionSession] = None): Future[Option[Bson]] = {
      //Get the resource type to query (the end of revchain)
      //e.g. Patient?_has:Observation:patient:_has:AuditEvent:entity:agent=MyUserId
      val rtypeToQuery = parameter.chain.last._1
      val searchParameterConf = fhirConfig.findSupportedSearchParameter(rtypeToQuery, parameter.name)
      if (searchParameterConf.isEmpty)
        throw new UnsupportedParameterException(s"Parameter ${parameter.name} is not supported on $rtypeToQuery within '_has' query!")

      //Construct the Query on the leaf of chain to find the resource references
      val query = ResourceQueryBuilder.constructQueryForNormal(parameter, searchParameterConf.get, fhirConfig.getSupportedParameters(rtypeToQuery))
      //Find the path of reference
      val chainParameterConf = fhirConfig.findSupportedSearchParameter(rtypeToQuery, parameter.chain.last._2)
      if (chainParameterConf.isEmpty)
        throw new UnsupportedParameterException(s"Parameter ${parameter.chain.last._2} is not supported on $rtypeToQuery within '_has' query!")

      //Find the paths of reference element to return
      val referencePaths = chainParameterConf.get.extractElementPaths().toSet
      //Run query but only return the references on chain parameter
      var fresourceReferences = DocumentManager
        .searchDocuments(rtypeToQuery, Some(query), includingOrExcludingFields = Some(true -> referencePaths))
        .map(_.map(_.fromBson))
        .map(
          _.flatMap(r =>
            referencePaths.flatMap(rpath => FHIRUtil.extractReferences(rpath, r))
          )
        )

      // Come from deep in revchain by evaluating from right
      fresourceReferences =
        parameter.chain
          .dropRight(1) // We already evaluate the last one
          .foldRight(fresourceReferences)(findResourceReferencesInResources)

      fresourceReferences.map {
        case Nil => None //No such resource
        case references =>
          val rids = references
            .map(FHIRUtil.parseReferenceValue) //Parse the reference value
            .filter(_._1.forall(_ == OnfhirConfig.fhirRootUrl)) //Only the references in our server
            .filter(_._2 == rtype) //Only the ones refering the given resource type
            .map(_._3)
            .toSet
          //Return the query
          Some(DocumentManager.ridsQuery(rids))
      }
    }


    /** *
     * Within the given resources (by references)  find resource references within the given parameter
     *
     * @param rtypeAndChainParamName Resource Type and Chain Parameter Name
     * @param freferences            References to the resources that search will be on
     * @return
     */
    private def findResourceReferencesInResources(rtypeAndChainParamName: (String, String), freferences: Future[Seq[String]])(implicit transactionSession: Option[TransactionSession] = None): Future[Seq[String]] = {
      freferences.flatMap(references => {
        val rids =
          references
            .map(FHIRUtil.parseReferenceValue) //Parse the reference value
            .filter(_._1.forall(_ == OnfhirConfig.fhirRootUrl)) //Only the references in our server
            .filter(_._2 == rtypeAndChainParamName._1) //Only the ones refering the given resource type
            .map(_._3)
            .toSet

        //Find the path of reference
        val chainParameterConf = fhirConfig.findSupportedSearchParameter(rtypeAndChainParamName._1, rtypeAndChainParamName._2)
        if (chainParameterConf.isEmpty)
          throw new UnsupportedParameterException(s"Parameter ${rtypeAndChainParamName._2} is not supported on ${rtypeAndChainParamName._1} within '_has' query!")

        //Find the paths of reference element to return
        val referencePaths = chainParameterConf.get.extractElementPaths().toSet
        //Go and get the references inside the given resources
        getResourcesWithIds(rtypeAndChainParamName._1, rids, Some(true -> referencePaths), excludeExtraFields = true)
          .map(
            _.flatMap(r =>
              referencePaths.flatMap(rpath => FHIRUtil.extractReferences(rpath, r))
            )
          )
      })
    }
  */

  /**
   * Return Mongodb Aggregation phases to handle the chain param for filtering
   *
   * @param rtype     Resource type we are running the search on
   * @param parameter Parsed chained parameter
   * @return
   */
  private def getChainParamStages(rtype: String, parameter: Parameter): Seq[Bson] = {
    //Get the resource type to query (the end of chain)
    // e.g. /DiagnosticReport?subject:Patient.name=peter --> chain=List(Patient, subject) --> Patient
    // e.g. /DiagnosticReport?subject:Patient.general-practitioner:Practitioner.name=peter --> chain=List(Patient -> subject, Practitioner -> general-practitioner)
    val rtypeToQuery = parameter.chain.last._1
    val searchParameterConf = fhirConfig.findSupportedSearchParameter(rtypeToQuery, parameter.name)
    if (searchParameterConf.isEmpty)
      throw new UnsupportedParameterException(s"Parameter ${parameter.name} is not supported on $rtypeToQuery within chained query!")


    //Run the Query on the leaf of chain to find the resource references
    val query = getResourceQueryBuilder(rtypeToQuery).constructQueryForNormal(parameter, searchParameterConf.get, fhirConfig.getSupportedParameters(rtypeToQuery))

    //Keep the resource type for each iteration
    var previousResourceType = rtype
    var previousPrefix: Option[String] = None
    val chainLookupPhases =
      parameter.chain
        .sliding(2)
        .filter(_.length == 2) //Eliminate for single chain
        .map(s => s.head -> s.last)
        .map {
          //e.g. (Patient, subject), (Practitioner, general-practitioner)
          case ((c1rtype, c1param), (_, c2param)) =>
            val chainedSearchParamConf = fhirConfig.findSupportedSearchParameter(previousResourceType, c1param)
            if (chainedSearchParamConf.isEmpty || chainedSearchParamConf.get.ptype != FHIR_PARAMETER_TYPES.REFERENCE)
              throw new UnsupportedParameterException(s"Parameter $c1param is not supported on $previousResourceType or cannot be used for chaining!")
            //Get chained reference path for resource identifier that is chained
            // e.g. Observation --> subject.reference.__rid
            val chainedPath = previousPrefix.map(p => p + ".").getOrElse("") + chainedSearchParamConf.get.extractElementPaths().head + ".reference.__rid"

            //Find the next chaining param e.g. general-practitioner
            val chained2SearchParamConf = fhirConfig.findSupportedSearchParameter(c1rtype, c2param)
            if (chainedSearchParamConf.isEmpty || chainedSearchParamConf.get.ptype != FHIR_PARAMETER_TYPES.REFERENCE)
              throw new UnsupportedParameterException(s"Parameter $c2param is not supported on $c1rtype or cannot be used for chaining!")
            //Find the parameter to keep for next chaining e.g. Patient--> generalPractitioner
            val elementToInclude = chained2SearchParamConf.get.extractElementPaths().head.split('.').head
            //Set previous resource type and prefix
            previousResourceType = c1rtype
            previousPrefix = Some(s"${c1rtype}_$c1param")
            //Construct the $lookup expression for chaining
            //e.g. { $lookup: {
            //  from: "Patient",
            //  localField: "subject.reference.__rid",
            //  foreignField: "id",
            //  pipeline: [
            //    {
            //      $project: {"generalPractitioner": 1}
            //    }
            //  ],
            //  as: "Patient_subject",
            //}}
            AggregationUtil
              .constructLookupPhaseExpression(c1rtype, chainedPath, "id", Seq(Aggregates.project(Projections.include(elementToInclude)).toBsonDocument), s"${c1rtype}_$c1param")
        }.toSeq

    //Leaf lookup
    val (crtype, cparam) = parameter.chain.last
    val chainedSearchParamConf = fhirConfig.findSupportedSearchParameter(previousResourceType, cparam)
    if(chainedSearchParamConf.isEmpty)
      throw new UnsupportedParameterException(s"Parameter $cparam is not supported on $previousResourceType or cannot be used for chaining!")

    val chainedPath = previousPrefix.map(p => p + ".").getOrElse("") + chainedSearchParamConf.get.extractElementPaths().head + ".reference.__rid"
    //Construct last lookup phase for leaf
    //e.g.{
    //  from: "Practitioner",
    //  localField: "Patient_subject.generalPractitioner.reference.__rid",
    //  foreignField: "id",
    //  pipeline: [
    //    {
    //      $match: { gender: "male" },
    //    },
    //    {
    //      $project: { _id: 1 },
    //    },
    //  ],
    //  as: "Practitioner_general-practitioner",
    //}
    val leafLookupPhases = Seq(
      AggregationUtil
        .constructLookupPhaseExpression(crtype, chainedPath, "id", Seq(Aggregates.`match`(query).toBsonDocument, Aggregates.project(Projections.include("_id")).toBsonDocument), s"${crtype}_$cparam"),
      Aggregates.filter(AggregationUtil.constructGreaterThanSizeExpression(s"${crtype}_$cparam", 0)) //At least one resource should satisfy
    )

    val chainPhases: Seq[Bson] =
      chainLookupPhases ++ leafLookupPhases :+
        Aggregates.project(Projections.exclude(parameter.chain.map(c => s"${c._1}_${c._2}"): _*)) //Exclude the added fields in lookup phases


    chainPhases
  }

  /*
    /**
     * Handle a chain parameter and returns a query indicating this chained search
     *
     * @param rtype     Resource Type to search
     * @param parameter Parsed Chained Parameter definition
     * @return
     */
    private def handleChainParam(rtype: String, parameter: Parameter)(implicit transactionSession: Option[TransactionSession] = None): Future[Option[Bson]] = {
      //Get the resource type to query (the end of chain)
      // e.g. /DiagnosticReport?subject:Patient.name=peter --> chain=List(Patient, subject) --> Patient
      // e.g. /DiagnosticReport?subject:Patient.general-practitioner.name=peter --> chain=List(Patient -> subject, Practitioner -> general-practitioner)
      val rtypeToQuery = parameter.chain.last._1
      val searchParameterConf = fhirConfig.findSupportedSearchParameter(rtypeToQuery, parameter.name)
      if (searchParameterConf.isEmpty)
        throw new UnsupportedParameterException(s"Parameter ${parameter.name} is not supported on $rtypeToQuery within chained query!")

      //Run the Query on the leaf of chain to find the resource references
      val query = ResourceQueryBuilder.constructQueryForNormal(parameter, searchParameterConf.get, fhirConfig.getSupportedParameters(rtypeToQuery))
      var fresourceReferences =
        DocumentManager.searchDocumentsReturnIds(rtypeToQuery, query)
          .map(rids => rids.map(rid => s"$rtypeToQuery/$rid")) //Only get ids and convert them to references

      //Resource Type chains by references e.g. DiagnosticReport or DiagnosticReport, Patient
      val rtypeChain = rtype +: parameter.chain.map(_._1).dropRight(1)
      //Reference param names chain e.g. subject or subject, general-practitioner
      val refParamChain = parameter.chain.map(_._2)
      //Zip these
      val chain = rtypeChain.zip(refParamChain)
      // Come from deep in chain by evaluating from right
      fresourceReferences = chain.tail.foldRight(fresourceReferences)(findResourceIdsReferingChained)
      //Construct last query
      fresourceReferences.map {
        case Nil => None //If the chain search result is empty, we don't have exra query
        case refs => Some(constructQueryForChained(chain.head._1, chain.head._2, refs))
      }
    }

    /**
     * Construct query for chained searches
     *
     * @param rtype      Resource type
     * @param pname      Parameter name
     * @param references All Resource references to search
     * @return
     */
    private def constructQueryForChained(rtype: String, pname: String, references: Seq[String]): Bson = {
      val parameter = Parameter(FHIR_PARAMETER_CATEGORIES.NORMAL, FHIR_PARAMETER_TYPES.REFERENCE, pname, references.map(r => "" -> r))
      val searchParamConf = fhirConfig.findSupportedSearchParameter(rtype, pname)
      if (searchParamConf.isEmpty)
        throw new UnsupportedParameterException(s"Parameter $pname is not supported on $rtype within chained query!")
      ResourceQueryBuilder.constructQueryForSimpleParameter(parameter, searchParamConf.get)
    }

    /**
     * Find resource ids that refer the given resources
     *
     * @param rtypeAndPName Resource Type and reference parameter name to search
     * @param fcids         given resource ids to refer
     * @return
     */
    private def findResourceIdsReferingChained(rtypeAndPName: (String, String), fcids: Future[Seq[String]])(implicit transactionSession: Option[TransactionSession] = None): Future[Seq[String]] = {
      fcids.flatMap(cids => {
        val query = constructQueryForChained(rtypeAndPName._1, rtypeAndPName._2, cids)
        DocumentManager.searchDocumentsReturnIds(rtypeAndPName._1, query)
          .map(rids =>
            rids.map(rid => s"${rtypeAndPName._1}/$rid")
          )
      })
    }*/
/*
  /**
    * Construct query for chained searches
    * @param rtype Resource type
    * @param pname Parameter name
    * @param references All Resource references to search
    * @return
    */
  private def constructQueryForChained(rtype:String, pname:String, references:Seq[String]):Bson = {
    val parameter = Parameter(FHIR_PARAMETER_CATEGORIES.NORMAL, FHIR_PARAMETER_TYPES.REFERENCE, pname, references.map(r => "" -> r))
    val searchParamConf = fhirConfig.findSupportedSearchParameter(rtype, pname)
    if(searchParamConf.isEmpty)
      throw new UnsupportedParameterException(s"Parameter $pname is not supported on $rtype within chained query!")
    getResourceQueryBuilder(rtype).constructQueryForSimpleParameter(parameter, searchParamConf.get)
  }

  /**
    * Find resource ids that refer the given resources
    * @param rtypeAndPName Resource Type and reference parameter name to search
    * @param fcids given resource ids to refer
    * @return
    */
  private def findResourceIdsReferingChained(rtypeAndPName:(String,String), fcids:Future[Seq[String]])(implicit transactionSession: Option[TransactionSession] = None):Future[Seq[String]] = {
    fcids.flatMap(cids => {
      val query = constructQueryForChained(rtypeAndPName._1, rtypeAndPName._2, cids)
      DocumentManager.searchDocumentsReturnIds(rtypeAndPName._1, query)
        .map(rids =>
          rids.map(rid => s"${rtypeAndPName._1}/$rid")
        )
    })
  }*/

  /**
    * Returns a specific version of a resource. If version id is not provided then the current version is return
    *
    * @param rtype type of the resource
    * @param id id of the resource
    * @param vid version id of the resource
    * @param includingOrExcludingFields Elements to include or exclude
    * @param excludeExtraFields If true exclude extra onfhir appended fields
    * @return a future document for the given resource
    */
  def getResource(rtype:String, id:String, vid:Option[String] = None, includingOrExcludingFields:Option[(Boolean, Set[String])] = None, excludeExtraFields:Boolean = false)(implicit transactionSession: Option[TransactionSession] = None) : Future[Option[Resource]] = {
    //Retrieve the document
    DocumentManager
      .getDocument(rtype, id, vid, includingOrExcludingFields, excludeExtraFields)
      .map(
        _.map(_.fromBson)
      )
  }

  /**
   * Check if given resource exist and active (not deleted)
   *
   * @param rtype Resource type
   * @param id    Resource id
   * @return
   */
  def isResourceExist(rtype: String, id: String): Future[Boolean] = {
    DocumentManager
      .getDocument(rtype, id, None, Some(true -> Set.empty), excludeExtraFields = false)
      .map(document =>
        document.map(_.fromBson)
      ).map(resource =>
      resource.exists(r => !FHIRUtil.isDeleted(r))
    )
  }

  /**
   * Get resources with given Id set
   *
   * @param rtype                      Resource type
   * @param rids                       Resource ids
   * @param includingOrExcludingFields Elements to include or exclude
   * @param excludeExtraFields         If true exclude extra fields
   * @return
   */
  def getResourcesWithIds(rtype: String, rids: Set[String], includingOrExcludingFields: Option[(Boolean, Set[String])] = None, excludeExtraFields: Boolean = false)(implicit transactionSession: Option[TransactionSession] = None): Future[Seq[Resource]] = {
    DocumentManager
      .searchDocuments(rtype, Some(DocumentManager.ridsQuery(rids)), Nil, includingOrExcludingFields = includingOrExcludingFields, excludeExtraFields = excludeExtraFields)
      .map(_.map(_.fromBson))
  }

  /**
    * FHIR _since query on history
    * @param since FHIR time to query history
    * @return
    */
  private def sinceQuery(since:String):Bson = {
    DateQueryBuilder.getQueryForTimePoint(
      s"${FHIR_COMMON_FIELDS.META}.${FHIR_COMMON_FIELDS.LAST_UPDATED}",
      since,
      FHIR_PREFIXES_MODIFIERS.GREATER_THAN_EQUAL)
  }

  /**
    * FHIR _at query on history
    * @param atTime Time query
    * @return
    */
  private def atQuery(atTime:String):Bson =
    DateQueryBuilder.getQueryForTimePoint(
      s"${FHIR_COMMON_FIELDS.META}.${FHIR_COMMON_FIELDS.LAST_UPDATED}",
      atTime,
      FHIR_PREFIXES_MODIFIERS.LESS_THAN)


  /**
   * Get history of a resource type or resource instance (FHIR History interactions)
   *
   * @param rtype            Resource Type
   * @param rid              Resource id
   * @param searchParameters FHIR search parameters for history search
   * @return
   */
  def getResourceHistory(rtype: String, rid: Option[String], searchParameters: List[Parameter])(implicit transactionSession: Option[TransactionSession] = None): Future[(Long, Seq[Resource])] = {
    //Resolve history parameters
    val since = searchParameters.find(_.name == FHIR_SEARCH_RESULT_PARAMETERS.SINCE).map(_.valuePrefixList.head._2)
    val at = searchParameters.find(_.name == FHIR_SEARCH_RESULT_PARAMETERS.AT).map(_.valuePrefixList.head._2)

    val (count, pageOrOffset) = fhirResultParameterResolver.resolveCountPageParameters(searchParameters)
    val page = pageOrOffset match {
      case Left(p) => p
      case Right(_) => throw new NotImplementedError("Offset based pagination is not supported for searching history!")
    }

    val listFilteringStages: Seq[Bson] =
      searchParameters
        .find(_.name == FHIR_SEARCH_SPECIAL_PARAMETERS.LIST)
        .map(p => getFilteringPhasesForListSearch(rtype, p))
        .getOrElse(Nil)

    val result =
      if (at.isDefined) {
        DocumentManager.searchHistoricDocumentsWithAt(rtype, rid, Some(atQuery(at.get)),listFilteringStages, count, page)
      } else {
        DocumentManager.searchHistoricDocuments(rtype, rid, since.map(sinceQuery),listFilteringStages, count, page)
      }

    result
      .map {
        case (total, docs) => total -> docs.map(_.fromBson)
      }
  }

  /**
   * Get the latest status of a resource
   *
   * @param rtype Resource type
   * @param id    Resource id
   * @return Latest Version id, Timestamp, and isDeleted
   */
  def getResourceStatus(rtype: String, id: String): Future[Option[(Long, DateTime, Boolean)]] = {
    DocumentManager
      .getDocument(rtype, id, includingOrExcludingFields = Some(true -> Set.empty))
      .map(
        _.map(_.fromBson)
          .map(resource =>
            (
              FHIRUtil.extractVersionFromResource(resource),
              FHIRUtil.extractLastUpdatedFromResource(resource),
              FHIRUtil.isDeleted(resource)
            )
          )
      )
  }

  /**
   * Creates the given FHIR resource into database
   *
   * @param rtype       Resource type
   * @param resource    FHIR resource
   * @param generatedId If given resource is created with this id, otherwise a uuid is generated
   * @param withUpdate  Indicates if this creation is done by an update operation
   * @return a future indicating the assigned resource id and version and modified time and the resource itself
   */
  def createResource(rtype: String, resource: Resource, generatedId: Option[String] = None, withUpdate: Boolean = false)(implicit transactionSession: Option[TransactionSession] = None): Future[(String, Long, DateTime, Resource)] = {
    //1) set resource version and last update time
    val newVersion = 1L //new version is always 1 for create operation
    val lastModified = Instant.now() //last modified will be "now"
    val newId = generatedId.getOrElse(FHIRUtil.generateResourceId()) //generate an identifier for the new resource
    val resourceWithMeta = FHIRUtil.populateResourceWithMeta(resource, Some(newId), newVersion, lastModified)

    //2) add "current" field with value true (after serializing to json)
    val populatedResource =
      FHIRUtil.populateResourceWithExtraFields(
        resourceWithMeta,
        if (withUpdate) FHIR_METHOD_NAMES.METHOD_PUT else FHIR_METHOD_NAMES.METHOD_POST, //how it is created
        StatusCodes.Created)

    //3) persist the resource
    DocumentManager
      .insertDocument(rtype, Document(populatedResource.toBson))
      .map(_ => resourceCreated(rtype, newId, resourceWithMeta)) //trigger the event
      .map(_ =>
        (newId, newVersion, DateTimeUtil.instantToDateTime(lastModified), resourceWithMeta)
      )
  }

  /**
   * Create the given resources
   *
   * @param rtype     Resource type
   * @param resources Resources to create
   * @return
   */
  def createResources(rtype: String, resources: Map[String, Resource]): Future[Seq[Resource]] = {
    val newVersion = 1L //new version is always 1 for create operation
    val lastModified = Instant.now() //last modified will be "now"
    val resourcesWithMeta = resources.map {
      case (rid, resource) => FHIRUtil.populateResourceWithMeta(resource, Some(rid), newVersion, lastModified)
    }.toSeq

    val populatedDocuments =
      resourcesWithMeta
        .map(r => FHIRUtil.populateResourceWithExtraFields(r, FHIR_METHOD_NAMES.METHOD_POST, StatusCodes.Created))
        .map(r => Document(r.toBson))

    DocumentManager
      .insertDocuments(rtype, populatedDocuments)
      .map(_ => resourcesWithMeta)
  }
  /*
    /**
      * Updates a given FHIR resource
      * @param rtype Resource type
      * @param rid Resource id to update
      * @param resource Updated resource
      * @param previousVersion Previous version id of the resource
      * @param wasDeleted If previously, this was deleted resource
      * @return Latest version, modified time, and the final resource content
      */
    def updateResource(rtype:String, rid:String, resource:Resource, previousVersion:Long = 0L, wasDeleted :Boolean = false)(implicit transactionSession: Option[TransactionSession] = None):Future[(Long, DateTime, Resource)] = {
      //1) Update the resource version and last update time
      val newVersion   = previousVersion + 1L   //new version always be 1 incremented of current version
      val lastModified = DateTime.now           //last modified will be "now"
      val resourceWithMeta = FHIRUtil.populateResourceWithMeta(resource, Some(rid), newVersion, lastModified)

      //2) Add "current" field with value. (after serializing to json)
      val populatedResource = FHIRUtil.populateResourceWithExtraFields(resourceWithMeta, FHIR_METHOD_NAMES.METHOD_PUT, if(previousVersion > 0 && !wasDeleted) StatusCodes.OK else StatusCodes.Created)

      //3) persist the resource
      DocumentManager
        .insertNewVersion(rtype, rid, Document(populatedResource.toBson))
        .map( c => resourceUpdated(rtype, rid, resource)) //trigger the event
        .map( _ =>
          (newVersion, lastModified, resourceWithMeta)
        )
    }*/

  /**
   * Updates a given FHIR resource
   *
   * @param rtype              Resource type
   * @param rid                Resource id to update
   * @param resource           Updated resource
   * @param previousVersion    Previous version of the document together with version id
   * @param wasDeleted         If previously, this was deleted resource
   * @param silentEvent        If true, ResourceUpdate event is not triggered (used internally)
   * @param transactionSession Transcation session
   * @return
   */
  def updateResource(rtype: String, rid: String, resource: Resource, previousVersion: (Long, Resource), wasDeleted: Boolean = false, silentEvent: Boolean = false)(implicit transactionSession: Option[TransactionSession] = None): Future[(Long, DateTime, Resource)] = {
    //1) Update the resource version and last update time
    val newVersion = previousVersion._1 + 1L //new version always be 1 incremented of current version
    val lastModified = Instant.now() //last modified will be "now"
    val resourceWithMeta = FHIRUtil.populateResourceWithMeta(resource, Some(rid), newVersion, lastModified)

    //2) Add "current" field with value. (after serializing to json)
    val populatedResource = FHIRUtil.populateResourceWithExtraFields(resourceWithMeta, FHIR_METHOD_NAMES.METHOD_PUT, if (previousVersion._1 > 0 && !wasDeleted) StatusCodes.OK else StatusCodes.Created)

    //3) Construct shard query if sharding is enabled and on a field other than id
    val shardQueryOpt = getResourceQueryBuilder(rtype).constructShardingQuery(resource)

    //4) Remove mongo id from old version
    val oldBsonDocument = previousVersion._2.toBson
    oldBsonDocument.remove(FHIR_COMMON_FIELDS.MONGO_ID)

    val fop =
    //If the resource type is versioned
      if (fhirConfig.isResourceTypeVersioned(rtype)) {
        //If deleted, just insert this new to current collection
        if (wasDeleted)
          DocumentManager.insertDocument(rtype, Document(populatedResource.toBson))
        else //If not deleted,  insert new version and move the old version to history
          DocumentManager
            .insertNewVersion(rtype, rid, Document(populatedResource.toBson), previousVersion._1 -> Document(oldBsonDocument), shardQueryOpt)
      } else
      //Otherwise, replace current version
        DocumentManager
          .replaceCurrent(rtype, rid, Document(populatedResource.toBson), shardQueryOpt)

    if (silentEvent)
      fop.map(_ =>
        (newVersion, DateTimeUtil.instantToDateTime(lastModified), resourceWithMeta)
      )
    else
      fop
        .map(_ => resourceUpdated(rtype, rid, resourceWithMeta, FHIRUtil.clearExtraFields(previousVersion._2))) //trigger the event
        .map(_ =>
          (newVersion, DateTimeUtil.instantToDateTime(lastModified), resourceWithMeta)
        )
  }

  /**
   * Upsert the new version of resource for no-versioning resource types
   *
   * @param rtype    FHIR resource type
   * @param rid      FHIR resource id
   * @param resource Updated content
   * @param transactionSession
   * @return
   */
  def upsertResource(rtype: String, rid: String, resource: Resource)(implicit transactionSession: Option[TransactionSession] = None): Future[(DateTime, Resource)] = {
    //1) Update the  last update time
    val lastModified = Instant.now() //last modified will be "now"
    val resourceWithMeta = FHIRUtil.populateResourceWithMeta(resource, Some(rid), lastModified)
    //2) Add "current" field with value. (after serializing to json)
    val populatedResource = FHIRUtil.populateResourceWithExtraFields(resourceWithMeta, FHIR_METHOD_NAMES.METHOD_PUT, StatusCodes.OK)
    //3) Construct shard query if sharding is enabled and on a field other than id
    val shardQueryOpt = getResourceQueryBuilder(rtype).constructShardingQuery(resource)
    DocumentManager
      .replaceCurrent(rtype, rid, Document(populatedResource.toBson), shardQueryOpt)
      .map(_ =>
        DateTimeUtil.instantToDateTime(lastModified) -> resourceWithMeta
      )
  }

  /**
   * Insert or replace given resources
   *
   * @param rtype     Resource type
   * @param resources Resources with resource id if replace
   * @param ordered   Whether order is important
   * @param transactionSession
   * @return
   */
  def bulkUpsertResources(rtype: String, resources: Seq[(Option[String], Resource)], ordered: Boolean = false)(implicit transactionSession: Option[TransactionSession] = None): Future[(Int, Int)] = {
    val lastModified = Instant.now()
    val populatedDocuments =
      resources
        .map(r => r._1 -> FHIRUtil.populateResourceWithMeta(r._2, r._1.orElse(Some(FHIRUtil.generateResourceId())), lastModified))
        .map(r => r._1 -> FHIRUtil.populateResourceWithExtraFields(r._2, FHIR_METHOD_NAMES.METHOD_PUT, StatusCodes.OK))
        .map(r => r._1 -> Document(r._2.toBson))

    DocumentManager.upsertDocuments(rtype, populatedDocuments, ordered)
  }

  /*/***
    * Deletes a given FHIR resource
    * @param rtype Resource type
    * @param rid Resource id to delete
    * @param previousVersion  Previous version id of the resource
    * @param statusCode Http Status to set for deletion result
    * @return
    */
  def deleteResource(rtype:String, rid:String, previousVersion:Long, statusCode:StatusCode = StatusCodes.NoContent)(implicit transactionSession: Option[TransactionSession] = None):Future[(Long, DateTime)]  = {
    //1) Create a empty document to represent deletion
    val newVersion     = previousVersion + 1L   //new version is 1 incremented
    val lastModified = DateTime.now
    val resource  = FHIRUtil.createEmptyResourceForDelete(rtype, rid, newVersion, lastModified, statusCode)  //create an empty resource

    //2) insert this new version
    DocumentManager
      .insertNewVersion(rtype, rid, Document(resource.toBson))
      .map( _ => resourceDeleted(rtype, rid)) //trigger the event
      .map( _ =>
        (newVersion, lastModified)
      )
  }*/

  /** *
   * Deletes a given FHIR resource
   *
   * @param rtype           Resource type
   * @param rid             Resource id to delete
   * @param previousVersion Previous version id of the resource
   * @param statusCode      Http Status to set for deletion result
   * @return
   */
  def deleteResource(rtype: String, rid: String, previousVersion: (Long, Resource), statusCode: StatusCode = StatusCodes.NoContent)(implicit transactionSession: Option[TransactionSession] = None): Future[(Long, DateTime)] = {
    //1) Create a empty document to represent deletion
    val newVersion = previousVersion._1 + 1L //new version is 1 incremented
    val lastModified = Instant.now()

    //2) Construct shard query if sharding is enabled and on a field other than id
    val shardQueryOpt = getResourceQueryBuilder(rtype).constructShardingQuery(previousVersion._2)

    val fop =
    // 4) If resource type is versioned, insert this deleted version, and move old version to history
      if (fhirConfig.isResourceTypeVersioned(rtype)) {
        //3) Remove mongo id from old version
        val oldBsonDocument = previousVersion._2.toBson
        oldBsonDocument.remove(FHIR_COMMON_FIELDS.MONGO_ID)

        var deletedResource = FHIRUtil.populateResourceWithMeta(previousVersion._2, None, newVersion, lastModified)
        deletedResource = FHIRUtil.populateResourceWithExtraFields(deletedResource, FHIR_METHOD_NAMES.METHOD_DELETE, statusCode)
        val deletedBsonDocument = deletedResource.toBson
        deletedBsonDocument.remove(FHIR_COMMON_FIELDS.MONGO_ID)

        DocumentManager
          .deleteCurrentAndMoveToHistory(rtype, rid, previousVersion._1, oldBsonDocument, deletedBsonDocument, shardQueryOpt)
      } else
      //Otherwise, mark the current as deleted
        DocumentManager.deleteCurrent(rtype, rid, shardQueryOpt)

    fop
      .map(_ => resourceDeleted(rtype, rid, FHIRUtil.clearExtraFields(previousVersion._2))) //trigger the event
      .map(_ =>
        (newVersion, DateTimeUtil.instantToDateTime(lastModified))
      )
  }

  /**
   * Replace a current resource with the given content (Used by onFHIR administrative parts) without adding old version to the history
   *
   * @param rtype    Resource Type
   * @param rid      Resource id
   * @param resource Replaced resource
   * @return
   */
  def replaceResource(rtype: String, rid: String, resource: Resource): Future[Boolean] = {
    //2) Construct shard query if sharding is enabled and on a field other than id
    val shardQueryOpt = getResourceQueryBuilder(rtype).constructShardingQuery(resource)

    DocumentManager.replaceCurrent(rtype, rid, Document(resource.toBson), shardQueryOpt)
  }

  /**
   * Event triggered when a resource is created
   *
   * @param rtype    Resource type
   * @param rid      Resource id
   * @param resource Created resource
   * @return
   */
  private def resourceCreated(rtype: String, rid: String, resource: Resource): Unit = {
    fhirEventBus.publish(ResourceCreated(rtype, rid, resource))
  }

  /**
   * Event triggered when a resource is updated
   *
   * @param rtype    Resource type
   * @param rid      Resource id
   * @param resource Last version of updated resource
   * @return
   */
  private def resourceUpdated(rtype: String, rid: String, resource: Resource, previous: Resource): Unit = {
    fhirEventBus.publish(ResourceUpdated(rtype, rid, resource, previous))
  }

  /**
   * Event triggered when a resource is deleted
   *
   * @param rtype Resource type
   * @param rid   Deleted resource id
   * @return
   */
  private def resourceDeleted(rtype: String, rid: String, previous: Resource): Unit = {
    fhirEventBus.publish(ResourceDeleted(rtype, rid, previous))
  }


  private def getResourceQueryBuilder(rtype:String):ResourceQueryBuilder = {
    new ResourceQueryBuilder(
      fhirConfig
        .resourceConfigurations.getOrElse(rtype, ResourceConf(rtype))
    )
  }
}
